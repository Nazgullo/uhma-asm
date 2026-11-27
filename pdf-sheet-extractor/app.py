#!/usr/bin/env python3
"""Blueprint A/S sheet extractor.

Web mode (open it from your iPhone over Tailscale):
    python3 app.py                      # serves on port 8000, all interfaces
    python3 app.py --host 100.x.y.z     # bind to your Tailscale IP only

Command-line mode (point it at a file on this computer):
    python3 app.py path/to/blueprints.pdf
    python3 app.py path/to/blueprints.pdf --out ~/Desktop/sheets
"""

from __future__ import annotations

import argparse
import json
import os
import re
import secrets
import shutil
import socket
import subprocess
import sys
import threading
import time

import pymupdf
from flask import Flask, abort, jsonify, request, send_file, send_from_directory

import sheets

HERE = os.path.dirname(os.path.abspath(__file__))
DEFAULT_OUT = os.path.join(HERE, "output")
JOBS_DIR = os.path.join(HERE, "uploads")

app = Flask(__name__, static_folder=os.path.join(HERE, "static"))
app.config["OUT_ROOT"] = DEFAULT_OUT

JOB_RE = re.compile(r"^[A-Za-z0-9_-]{8,40}$")


def job_dir(job: str) -> str:
    if not JOB_RE.match(job):
        abort(404)
    d = os.path.join(JOBS_DIR, job)
    if not os.path.isdir(d):
        abort(404)
    return d


def load_meta(job: str) -> dict:
    with open(os.path.join(job_dir(job), "meta.json")) as f:
        return json.load(f)


def save_meta(job: str, meta: dict) -> None:
    with open(os.path.join(job_dir(job), "meta.json"), "w") as f:
        json.dump(meta, f)


@app.get("/")
def index():
    return send_from_directory(app.static_folder, "index.html")


# MuPDF isn't safe to drive from several threads at once, so every PDF
# operation (analysis, thumbnails, extraction) takes this lock.
PDF_LOCK = threading.Lock()
STATUS: dict[str, dict] = {}  # job -> {"state", "page", "total", "message", ...}


@app.get("/api/config")
def api_config():
    return jsonify(ocr=sheets.ocr_available())


def _run_analysis(job: str, path: str, filename: str, ocr: str) -> None:
    st = STATUS[job]

    def progress(page, total, message):
        st.update(page=page, total=total, message=message)

    try:
        with PDF_LOCK:
            infos = sheets.analyze(path, ocr=ocr, progress=progress)
        meta = {"filename": filename, "pages": sheets.page_info_dicts(infos)}
        with open(os.path.join(JOBS_DIR, job, "meta.json"), "w") as fh:
            json.dump(meta, fh)
        st.update(state="done", **meta)
    except Exception as e:  # not a PDF, encrypted, corrupt...
        st.update(state="error", error=f"Could not read that PDF: {e}")


@app.post("/api/analyze")
def api_analyze():
    f = request.files.get("pdf")
    if not f or not f.filename:
        return jsonify(error="No file uploaded."), 400
    ocr = request.form.get("ocr", "auto")
    if ocr not in ("auto", "always", "off"):
        ocr = "auto"
    job = secrets.token_urlsafe(9)
    d = os.path.join(JOBS_DIR, job)
    os.makedirs(d)
    path = os.path.join(d, "input.pdf")
    f.save(path)
    STATUS[job] = {"state": "running", "page": 0, "total": 0, "message": "Starting…"}
    threading.Thread(target=_run_analysis, args=(job, path, f.filename, ocr), daemon=True).start()
    return jsonify(job=job)


@app.get("/api/status/<job>")
def api_status(job):
    st = STATUS.get(job)
    if st is None:
        # Server restarted after the analysis finished: fall back to disk.
        meta = load_meta(job)
        return jsonify(state="done", **meta)
    return jsonify(st)


@app.get("/api/thumb/<job>/<int:page>")
def api_thumb(job, page):
    d = job_dir(job)
    out = os.path.join(d, f"thumb_{page}.jpg")
    if not os.path.exists(out):
        with PDF_LOCK:
            doc = pymupdf.open(os.path.join(d, "input.pdf"))
            if not (1 <= page <= doc.page_count):
                doc.close()
                abort(404)
            pg = doc[page - 1]
            # Fit the long side to ~600px so title blocks are legible on a phone.
            zoom = 600 / max(pg.rect.width, pg.rect.height)
            pix = pg.get_pixmap(matrix=pymupdf.Matrix(zoom, zoom), alpha=False)
            pix.save(out, jpg_quality=70)
            doc.close()
    return send_file(out, mimetype="image/jpeg", max_age=3600)


@app.post("/api/extract/<job>")
def api_extract(job):
    d = job_dir(job)
    meta = load_meta(job)
    body = request.get_json(force=True, silent=True) or {}
    pages = body.get("pages") or []
    if not pages:
        return jsonify(error="No pages selected."), 400
    base = sheets._safe(os.path.splitext(meta["filename"])[0])
    stamp = time.strftime("%Y%m%d-%H%M%S")
    out_dir = os.path.join(app.config["OUT_ROOT"], f"{base}_{stamp}")
    with PDF_LOCK:
        result = sheets.extract(os.path.join(d, "input.pdf"), pages, out_dir, name=meta["filename"])
    meta["out_dir"] = out_dir
    save_meta(job, meta)
    result["job"] = job
    return jsonify(result)


@app.get("/api/download/<job>/<path:name>")
def api_download(job, name):
    meta = load_meta(job)
    out_dir = meta.get("out_dir")
    if not out_dir:
        abort(404)
    return send_from_directory(out_dir, name, as_attachment=True)


def tailscale_ip() -> str | None:
    try:
        r = subprocess.run(["tailscale", "ip", "-4"], capture_output=True, text=True, timeout=3)
        ip = r.stdout.strip().splitlines()
        return ip[0] if ip else None
    except Exception:
        return None


def run_cli(pdf: str, out_root: str, ocr: str = "auto") -> None:
    if ocr != "off" and not sheets.ocr_available():
        print("Note: Tesseract not found, so scanned pages can't be read (see README).\n")

    def progress(page, total, message):
        if message.startswith("OCR"):
            print(f"  {message}…", end="\r", flush=True)

    infos = sheets.analyze(pdf, ocr=ocr, progress=progress)
    print(" " * 40, end="\r")
    print(f"{'PAGE':>5}  {'SHEET':<12} {'FOUND VIA':<11} KEEP")
    for i in infos:
        print(f"{i.page:>5}  {i.sheet or '?':<12} {i.source:<11} {'yes' if i.selected else ''}")
    chosen = [sheets.asdict(i) for i in infos if i.selected]
    if not chosen:
        print("\nNo A or S sheets found. (Scanned PDF? Use the web UI to pick pages by hand.)")
        return
    base = sheets._safe(os.path.splitext(os.path.basename(pdf))[0])
    out_dir = os.path.join(out_root, f"{base}_{time.strftime('%Y%m%d-%H%M%S')}")
    res = sheets.extract(pdf, chosen, out_dir)
    print(f"\nSaved to {out_dir}")
    for k, v in res["counts"].items():
        print(f"  {k}: {v} sheet(s)")
    unknown = [i.page for i in infos if not i.sheet]
    if unknown:
        print(f"\nCouldn't read a sheet number on page(s): {', '.join(map(str, unknown))}")


def main():
    ap = argparse.ArgumentParser(description="Extract A (Architectural) and S (Structural) sheets from a blueprint PDF.")
    ap.add_argument("pdf", nargs="?", help="PDF to process on the command line (omit to start the web server)")
    ap.add_argument("--out", default=DEFAULT_OUT, help="folder for results (default: ./output)")
    ap.add_argument("--host", default="0.0.0.0", help="address to listen on (default: all interfaces)")
    ap.add_argument("--port", type=int, default=8000)
    ap.add_argument("--ocr", choices=["auto", "always", "off"], default="auto",
                    help="auto: OCR pages whose sheet number can't be read from text (default); "
                         "always: OCR every page; off: never")
    args = ap.parse_args()
    out_root = os.path.abspath(os.path.expanduser(args.out))

    if args.pdf:
        run_cli(args.pdf, out_root, args.ocr)
        return

    os.makedirs(JOBS_DIR, exist_ok=True)
    os.makedirs(out_root, exist_ok=True)
    app.config["OUT_ROOT"] = out_root
    ts = tailscale_ip()
    print("\nBlueprint sheet extractor is running.")
    if ts:
        print(f"  On your iPhone (Tailscale): http://{ts}:{args.port}")
    else:
        print(f"  On your iPhone: http://<this computer's Tailscale IP or name>:{args.port}")
    print(f"  On this computer:          http://localhost:{args.port}")
    print(f"  Results are saved in:      {out_root}")
    print(f"  OCR for scanned PDFs:      {'on' if sheets.ocr_available() else 'OFF - install Tesseract (see README)'}\n")
    app.run(host=args.host, port=args.port, threaded=True)


if __name__ == "__main__":
    main()
