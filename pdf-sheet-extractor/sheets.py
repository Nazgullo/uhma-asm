"""Core logic: find the sheet number on every page of a blueprint set and
pull out the Architectural (A) and Structural (S) sheets.

How a page's sheet number is found
----------------------------------
Construction drawings put the sheet number (A-101, A1.01, S201, S-0.1 ...)
in the title block, almost always near the bottom-right corner and in the
largest text there. Other sheet numbers also appear on a page (callouts,
"SEE A-501" notes, drawing indexes), so we score every candidate:

    score = font size  x  how close it is to the bottom-right corner
            (+ a bonus if it sits right next to the words "SHEET" / "NO.")

and keep the best one. If a page has no usable text (a scan), we fall back
to the PDF's bookmarks, then its page labels. Pages that still can't be
read are reported as "unknown" so you can tick them by hand in the web UI.
"""

from __future__ import annotations

import os
import re
import zipfile
from dataclasses import dataclass, asdict

import pymupdf

# Discipline letters we keep, and the folder/file name for each.
DISCIPLINES = {
    "A": "Architectural",
    "S": "Structural",
}

# A sheet number: 1-2 discipline letters, optional separator, then a number
# such as 101, 1.01, 0.1, 2-01, 101A.
SHEET_RE = re.compile(
    r"^(?P<prefix>[A-Z]{1,2})(?P<sep>[-.\u2010-\u2015 ]?)"
    r"(?P<num>\d{1,3}(?:[.\-]\d{1,3})?[A-Z]?)$"
)
# Letters-only token, used to join split IDs like "A" + "101" or "A-" + "101".
PREFIX_ONLY_RE = re.compile(r"^[A-Z]{1,2}[-.\u2010-\u2015]?$")
NUM_ONLY_RE = re.compile(r"^\d{1,3}(?:[.\-]\d{1,3})?[A-Z]?$")

# Common 2-letter prefixes that start with A or S but are NOT those
# disciplines (kept tiny on purpose; extend if your sets use others).
NOT_A_OR_S = {"SK"}  # SK = sketch

SHEET_LABEL_WORDS = {"SHEET", "SHEET:", "NO", "NO.", "NUMBER", "DWG", "DWG.", "DRAWING"}


@dataclass
class PageInfo:
    page: int            # 1-based page number
    sheet: str           # e.g. "A-101", or "" if unknown
    discipline: str      # "A", "S", other letter, or "" if unknown
    source: str          # "titleblock", "bookmark", "label", "none"
    selected: bool       # pre-selected for extraction?


def normalize(prefix: str, sep: str, num: str) -> str:
    """Keep the sheet number as printed (A101, A-101, A1.01); a space becomes '-'."""
    sep = "-" if sep == " " else sep
    return f"{prefix}{sep}{num}"


def discipline_of(sheet: str) -> str:
    m = re.match(r"^([A-Z]{1,2})", sheet or "")
    if not m:
        return ""
    prefix = m.group(1)
    if prefix in NOT_A_OR_S:
        return prefix
    return prefix[0]


def _parse_sheet(text: str):
    t = text.strip().upper().strip(":,;()[]")
    # "A -102" / "A - 102" -> "A-102"
    t = re.sub(r"\s*([-.\u2010-\u2015])\s*", r"\1", t)
    m = SHEET_RE.match(t)
    if not m:
        return None
    sep = m.group("sep")
    if sep and sep not in "-. ":
        sep = "-"  # fancy unicode dash
    return normalize(m.group("prefix"), sep, m.group("num"))


def _titleblock_candidates(page: pymupdf.Page):
    """Yield (score, sheet_id) for every sheet-number-looking text on the page."""
    rect = page.rect
    w, h = rect.width or 1, rect.height or 1
    data = page.get_text("dict")

    # Flatten to spans with position + size.
    spans = []
    for block in data.get("blocks", []):
        for line in block.get("lines", []):
            line_spans = [s for s in line.get("spans", []) if s.get("text", "").strip()]
            for s in line_spans:
                spans.append(s)
            # Also try the whole line joined (handles "A" "-101" split spans).
            if len(line_spans) > 1:
                joined = "".join(s["text"] for s in line_spans)
                x0 = min(s["bbox"][0] for s in line_spans)
                y0 = min(s["bbox"][1] for s in line_spans)
                x1 = max(s["bbox"][2] for s in line_spans)
                y1 = max(s["bbox"][3] for s in line_spans)
                size = max(s["size"] for s in line_spans)
                spans.append({"text": joined, "bbox": (x0, y0, x1, y1), "size": size})

    # Join spans that sit side by side on the same baseline but were written
    # separately (e.g. "A" and "-102" as two text objects).
    by_y = sorted(spans, key=lambda s: (round(s["bbox"][3]), s["bbox"][0]))
    extra = []
    for a in by_y:
        if not PREFIX_ONLY_RE.match(a["text"].strip().upper()):
            continue
        for b in by_y:
            if b is a:
                continue
            gap = b["bbox"][0] - a["bbox"][2]
            same_line = abs(b["bbox"][3] - a["bbox"][3]) < 0.4 * a["size"]
            if same_line and -0.2 * a["size"] < gap < 0.8 * a["size"]:
                extra.append({
                    "text": a["text"].strip() + b["text"].strip(),
                    "bbox": (a["bbox"][0], min(a["bbox"][1], b["bbox"][1]),
                             b["bbox"][2], max(a["bbox"][3], b["bbox"][3])),
                    "size": max(a["size"], b["size"]),
                })
    spans.extend(extra)

    label_boxes = []
    for s in spans:
        for word in s["text"].upper().split():
            if word in SHEET_LABEL_WORDS:
                label_boxes.append(s["bbox"])
                break

    def score(bbox, size):
        cx = (bbox[0] + bbox[2]) / 2 / w
        cy = (bbox[1] + bbox[3]) / 2 / h
        # 1.0 at bottom-right corner, ~0 at top-left.
        corner = max(0.0, cx) * 0.5 + max(0.0, cy) * 0.5
        sc = size * (0.2 + corner ** 2 * 3)
        # Bonus when right next to a "SHEET NO." label.
        for lb in label_boxes:
            dx = abs((lb[0] + lb[2]) / 2 - (bbox[0] + bbox[2]) / 2) / w
            dy = abs((lb[1] + lb[3]) / 2 - (bbox[1] + bbox[3]) / 2) / h
            if dx < 0.08 and dy < 0.06:
                sc *= 1.5
                break
        return sc

    for s in spans:
        text = s["text"]
        sid = _parse_sheet(text)
        if sid:
            yield score(s["bbox"], s["size"]), sid
            continue
        # A span may hold several words; try "A 101" style pairs inside it.
        words = text.upper().split()
        for wd in words:
            sid = _parse_sheet(wd)
            if sid:
                yield score(s["bbox"], s["size"]) * 0.9, sid
        for a, b in zip(words, words[1:]):
            if PREFIX_ONLY_RE.match(a) and NUM_ONLY_RE.match(b):
                sid = _parse_sheet(a.rstrip("-.") + "-" + b)
                if sid:
                    yield score(s["bbox"], s["size"]) * 0.9, sid


def _bookmark_map(doc: pymupdf.Document) -> dict[int, str]:
    out = {}
    try:
        toc = doc.get_toc(simple=True)
    except Exception:
        return out
    for _lvl, title, pno in toc:
        if pno < 1:
            continue
        first = (title or "").strip().split()
        if not first:
            continue
        sid = None
        for j, tok in enumerate(first[:3]):
            sid = _parse_sheet(tok) or (
                _parse_sheet(tok + " " + first[j + 1]) if j + 1 < len(first) else None
            )
            if sid:
                break
        if sid and pno not in out:
            out[pno] = sid
    return out


def analyze(pdf_path: str, keep=("A", "S")) -> list[PageInfo]:
    """Return sheet info for every page in the PDF."""
    doc = pymupdf.open(pdf_path)
    bookmarks = _bookmark_map(doc)
    results = []
    for i, page in enumerate(doc):
        pno = i + 1
        sheet, source = "", "none"
        try:
            cands = list(_titleblock_candidates(page))
        except Exception:
            cands = []
        if cands:
            cands.sort(key=lambda c: c[0], reverse=True)
            sheet, source = cands[0][1], "titleblock"
        elif pno in bookmarks:
            sheet, source = bookmarks[pno], "bookmark"
        else:
            label = (page.get_label() or "").strip()
            sid = _parse_sheet(label) if label else None
            if sid:
                sheet, source = sid, "label"
        disc = discipline_of(sheet)
        results.append(PageInfo(pno, sheet, disc, source, disc in keep))
    doc.close()
    return results


def _safe(name: str) -> str:
    return re.sub(r"[^A-Za-z0-9._-]+", "_", name).strip("_") or "sheet"


def extract(pdf_path: str, pages: list[dict], out_dir: str, name: str | None = None) -> dict:
    """Write the chosen pages out.

    `pages` is a list of {"page": int (1-based), "sheet": str, "discipline": str}.
    Creates in out_dir:
        Architectural.pdf, Structural.pdf     (all sheets of that discipline, in order)
        Architectural/A-101.pdf ...           (one file per sheet)
        Structural/S-201.pdf ...
        <name>_A_S_sheets.zip                 (everything above, for one-tap download)
    Returns a summary dict with the created files (relative to out_dir).
    """
    os.makedirs(out_dir, exist_ok=True)
    src = pymupdf.open(pdf_path)
    groups: dict[str, list[dict]] = {}
    for p in sorted(pages, key=lambda p: p["page"]):
        disc = (p.get("discipline") or discipline_of(p.get("sheet", "")) or "Other").upper()
        groups.setdefault(disc, []).append(p)

    files, combined_files = [], []
    for disc in sorted(groups, key=lambda d: (d not in DISCIPLINES, d)):
        plist = groups[disc]
        label = DISCIPLINES.get(disc, f"{disc}_sheets")
        sub = os.path.join(out_dir, label)
        os.makedirs(sub, exist_ok=True)

        combined = pymupdf.open()
        used = set()
        for p in plist:
            idx = p["page"] - 1
            if not (0 <= idx < src.page_count):
                continue
            combined.insert_pdf(src, from_page=idx, to_page=idx)
            fname = _safe(p.get("sheet") or f"page_{p['page']}")
            if fname in used:
                fname = f"{fname}_p{p['page']}"
            used.add(fname)
            single = pymupdf.open()
            single.insert_pdf(src, from_page=idx, to_page=idx)
            single.save(os.path.join(sub, fname + ".pdf"), garbage=3, deflate=True)
            single.close()
            files.append(os.path.join(label, fname + ".pdf"))
        if combined.page_count:
            combined.save(os.path.join(out_dir, label + ".pdf"), garbage=3, deflate=True)
            combined_files.append(label + ".pdf")
        combined.close()
    src.close()
    files = combined_files + files

    base = _safe(os.path.splitext(name or os.path.basename(pdf_path))[0])
    zip_name = f"{base}_A_S_sheets.zip"
    with zipfile.ZipFile(os.path.join(out_dir, zip_name), "w", zipfile.ZIP_DEFLATED) as z:
        for f in files:
            z.write(os.path.join(out_dir, f), f)
    return {
        "out_dir": out_dir,
        "zip": zip_name,
        "files": files,
        "counts": {DISCIPLINES.get(d, d): len(v) for d, v in groups.items()},
    }


def page_info_dicts(infos: list[PageInfo]) -> list[dict]:
    return [asdict(i) for i in infos]
