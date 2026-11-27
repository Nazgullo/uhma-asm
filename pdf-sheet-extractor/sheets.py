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

import contextlib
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


def _spans_from_dict(data: dict, dx: float = 0.0, dy: float = 0.0, scale: float = 1.0) -> list[dict]:
    """Flatten PyMuPDF text 'dict' output to spans in page coordinates.

    dx/dy/scale map coordinates of an OCR'd crop back onto the real page.
    """
    def tr(b):
        return (dx + b[0] * scale, dy + b[1] * scale, dx + b[2] * scale, dy + b[3] * scale)

    spans = []
    for block in data.get("blocks", []):
        for line in block.get("lines", []):
            line_spans = [
                {"text": s["text"], "bbox": tr(s["bbox"]), "size": s["size"] * scale}
                for s in line.get("spans", []) if s.get("text", "").strip()
            ]
            spans.extend(line_spans)
            # Also try the whole line joined (handles "A" "-101" split spans).
            if len(line_spans) > 1:
                spans.append({
                    "text": "".join(s["text"] for s in line_spans),
                    "bbox": (min(s["bbox"][0] for s in line_spans), min(s["bbox"][1] for s in line_spans),
                             max(s["bbox"][2] for s in line_spans), max(s["bbox"][3] for s in line_spans)),
                    "size": max(s["size"] for s in line_spans),
                })
    return spans


def _candidates(spans: list[dict], rect: pymupdf.Rect, ocr: bool = False):
    """Return [(score, sheet_id, (cx, cy))] for every sheet-number-looking text."""
    w, h = rect.width or 1, rect.height or 1
    parse = _parse_sheet_ocr if ocr else _parse_sheet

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
    spans = spans + extra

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
        return sc, (cx, cy)

    out = []
    for s in spans:
        text = s["text"]
        sid = parse(text)
        if sid:
            sc, pos = score(s["bbox"], s["size"])
            out.append((sc, sid, pos))
            continue
        # A span may hold several words; try each word and "A 101" style pairs.
        words = text.upper().split()
        for wd in words:
            sid = parse(wd)
            if sid:
                sc, pos = score(s["bbox"], s["size"])
                out.append((sc * 0.9, sid, pos))
        for a, b in zip(words, words[1:]):
            if PREFIX_ONLY_RE.match(a) and NUM_ONLY_RE.match(b):
                sid = parse(a.rstrip("-.") + "-" + b)
                if sid:
                    sc, pos = score(s["bbox"], s["size"])
                    out.append((sc * 0.9, sid, pos))
    out.sort(key=lambda c: c[0], reverse=True)
    return out


def _in_titleblock_area(pos) -> bool:
    cx, cy = pos
    return cx > 0.6 and cy > 0.5


# ---------------------------------------------------------------- OCR ----

_OCR_OK: bool | None = None
OCR_LANG = "eng"


def ocr_available() -> bool:
    """True if Tesseract can be used (checked once)."""
    global _OCR_OK
    if _OCR_OK is None:
        try:
            pix = pymupdf.Pixmap(pymupdf.csRGB, pymupdf.IRect(0, 0, 40, 20), False)
            pix.clear_with(255)
            pix.pdfocr_tobytes(language=OCR_LANG)
            _OCR_OK = True
        except Exception:
            _OCR_OK = False
    return _OCR_OK


# Characters OCR commonly confuses inside a sheet number.
_NUM_FIX = str.maketrans({"O": "0", "Q": "0", "D": "0", "I": "1", "L": "1", "|": "1", "!": "1",
                          "Z": "2", "B": "8", "G": "6"})
_PREFIX_FIX = str.maketrans({"5": "S", "$": "S", "0": "O", "8": "B", "4": "A"})
_OCR_TOKEN_RE = re.compile(
    r"^(?P<prefix>[A-Z5$48]{1,2})(?P<sep>[-.\u2010-\u2015_~ ]?)(?P<num>[0-9OQDILZBG|!]{1,3}(?:[.,\-][0-9OQDILZBG|!]{1,3})?)(?P<suf>[A-Z]?)$"
)


# US National CAD Standard discipline letters. OCR noise ("Y343H", "NM9") is
# thrown away unless it starts with one of these and has 2+ digits.
NCS_DISCIPLINES = set("GHVBCLSAIQFPDMEWTRXZO")


def _ocr_plausible(sid):
    if not sid or sid[0] not in NCS_DISCIPLINES:
        return None
    if len(re.findall(r"\d", sid)) < 2:
        return None
    return sid


def _parse_sheet_ocr(text: str):
    """Like _parse_sheet, but forgiving of typical OCR misreads (A-1O1, 5-201)."""
    sid = _parse_sheet(text)
    if sid:
        return _ocr_plausible(sid)
    t = text.strip().upper().strip(":,;()[]'\"")
    t = re.sub(r"\s*([-.\u2010-\u2015_~])\s*", r"\1", t)
    m = _OCR_TOKEN_RE.match(t)
    if not m:
        return None
    prefix = m.group("prefix").translate(_PREFIX_FIX)
    num = m.group("num").translate(_NUM_FIX).replace(",", ".")
    if not re.search(r"\d", m.group("num")):
        return None  # needs at least one real digit, or it's just a word
    sep = m.group("sep")
    sep = "-" if sep in (" ", "_", "~") or (sep and sep not in "-.") else sep
    return _ocr_plausible(_parse_sheet(prefix + sep + num + m.group("suf")))


@contextlib.contextmanager
def _quiet_stderr():
    """Tesseract prints chatter ("Line cannot be recognized") straight to fd 2."""
    try:
        saved = os.dup(2)
        devnull = os.open(os.devnull, os.O_WRONLY)
        os.dup2(devnull, 2)
    except OSError:
        yield
        return
    try:
        yield
    finally:
        os.dup2(saved, 2)
        os.close(saved)
        os.close(devnull)


def _ocr_pixmap(pix: pymupdf.Pixmap) -> pymupdf.Page:
    """OCR a pixmap; returns (doc, page) whose coordinates are pixels * 72/dpi."""
    with _quiet_stderr():
        data = pix.pdfocr_tobytes(language=OCR_LANG)
    doc = pymupdf.open("pdf", data)
    return doc, doc[0]


def _cap_dpi(rect: pymupdf.Rect, dpi: int, max_px: int = 6000) -> int:
    longest = max(rect.width, rect.height) / 72 * dpi
    return int(dpi * max_px / longest) if longest > max_px else dpi


def _ocr_region(page: pymupdf.Page, clip: pymupdf.Rect, dpi: int) -> list[dict]:
    """OCR part of a page and return its spans in page coordinates."""
    dpi = _cap_dpi(clip, dpi)
    pix = page.get_pixmap(dpi=dpi, clip=clip, alpha=False)
    pix.set_dpi(dpi, dpi)
    doc, opage = _ocr_pixmap(pix)
    scale = clip.width / (opage.rect.width or 1)
    spans = _spans_from_dict(opage.get_text("dict"), clip.x0, clip.y0, scale)
    doc.close()
    return spans


def _ocr_rotated(page: pymupdf.Page, angle: int, dpi: int):
    """OCR the whole page turned by `angle` (for sheets scanned sideways).
    Candidates are scored in the turned frame, so 'bottom-right' is correct."""
    dpi = _cap_dpi(page.rect, dpi)
    pix = page.get_pixmap(matrix=pymupdf.Matrix(dpi / 72, dpi / 72).prerotate(angle), alpha=False)
    pix.set_dpi(dpi, dpi)
    doc, opage = _ocr_pixmap(pix)
    cands = _candidates(_spans_from_dict(opage.get_text("dict")), opage.rect, ocr=True)
    doc.close()
    return cands


def _ocr_best(page: pymupdf.Page):
    """Find the sheet number with OCR.

    Tries the title-block corner, the bottom strip, the whole page, then the
    whole page turned 90/270/180 degrees. The first hit sitting in the
    title-block area wins; otherwise the best hit anywhere.
    """
    r = page.rect
    big = max(r.width, r.height) / 72  # longest side in inches
    full_dpi = 100 if big > 20 else 150
    attempts = [
        lambda: _candidates(_ocr_region(page, pymupdf.Rect(
            r.x0 + r.width * 0.70, r.y0 + r.height * 0.55, r.x1, r.y1), 200), r, ocr=True),
        lambda: _candidates(_ocr_region(page, pymupdf.Rect(
            r.x0, r.y0 + r.height * 0.82, r.x1, r.y1), 200), r, ocr=True),
        lambda: _candidates(_ocr_region(page, r, full_dpi), r, ocr=True),
        lambda: _ocr_rotated(page, 90, full_dpi),
        lambda: _ocr_rotated(page, 270, full_dpi),
        lambda: _ocr_rotated(page, 180, full_dpi),
    ]
    fallback = None
    for attempt in attempts:
        cands = attempt()
        for c in cands:
            if _in_titleblock_area(c[2]):
                return c
        if cands and fallback is None:
            fallback = cands[0]
    return fallback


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


def analyze(pdf_path: str, keep=("A", "S"), ocr: str = "auto", progress=None) -> list[PageInfo]:
    """Return sheet info for every page in the PDF.

    ocr: "auto"   - OCR a page only when its text layer has no sheet number in
                    the title-block area (scans, CAD text exported as lines)
         "always" - OCR every page
         "off"    - never OCR
    progress: optional callback(page_no, total, message)
    """
    doc = pymupdf.open(pdf_path)
    total = doc.page_count
    bookmarks = _bookmark_map(doc)
    use_ocr = ocr != "off" and ocr_available()
    results = []
    for i, page in enumerate(doc):
        pno = i + 1
        if progress:
            progress(pno, total, f"Reading page {pno} of {total}")
        sheet, source = "", "none"
        try:
            cands = _candidates(_spans_from_dict(page.get_text("dict")), page.rect)
        except Exception:
            cands = []
        best = cands[0] if cands else None

        need_ocr = use_ocr and (ocr == "always" or best is None or not _in_titleblock_area(best[2]))
        if need_ocr:
            if progress:
                progress(pno, total, f"OCR page {pno} of {total}")
            try:
                ocr_best = _ocr_best(page)
            except Exception:
                ocr_best = None
            # Prefer OCR when the text layer had nothing in the title block.
            if ocr_best and (best is None or not _in_titleblock_area(best[2])
                             or _in_titleblock_area(ocr_best[2]) and ocr == "always"):
                sheet, source = ocr_best[1], "ocr"
        if not sheet and best:
            sheet, source = best[1], "titleblock"
        if not sheet and pno in bookmarks:
            sheet, source = bookmarks[pno], "bookmark"
        if not sheet:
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
