#!/usr/bin/env bash
# One-time setup + start the Blueprint Sheet Extractor web server.
set -e
cd "$(dirname "$0")"
if [ ! -d .venv ]; then
  python3 -m venv .venv
  .venv/bin/pip install -q -r requirements.txt
fi
if ! command -v tesseract >/dev/null 2>&1; then
  echo "Tip: install Tesseract to read scanned PDFs:"
  echo "  macOS: brew install tesseract    Ubuntu/Debian: sudo apt install tesseract-ocr"
  echo "  Windows: https://github.com/UB-Mannheim/tesseract/wiki"
fi
exec .venv/bin/python app.py "$@"
