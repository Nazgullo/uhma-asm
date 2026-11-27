# Blueprint Sheet Extractor

Pulls the **Architectural (A)** and **Structural (S)** sheets out of a full
construction drawing set PDF and saves them in their own folder. You can run it
from your iPhone's browser over Tailscale, or from the command line.

## Setup (once, on the computer that runs it)

Needs Python 3.9+.

```bash
cd pdf-sheet-extractor
./start.sh            # makes a .venv, installs PyMuPDF + Flask, starts the server
```

(Or by hand: `pip install -r requirements.txt` and `python3 app.py`.)

**For scanned PDFs, also install Tesseract OCR** (optional, but needed if
your drawing sets are scans or have the title block text turned into lines):

| Computer | Command |
|---|---|
| Mac | `brew install tesseract` |
| Ubuntu / Debian / Raspberry Pi | `sudo apt install tesseract-ocr` |
| Windows | installer from https://github.com/UB-Mannheim/tesseract/wiki (tick "add to PATH") |

The startup message says `OCR for scanned PDFs: on` once it's found. If
Tesseract is installed somewhere unusual, set `TESSDATA_PREFIX` to its
`tessdata` folder.

When it starts it prints the address to open, e.g.

```
On your iPhone (Tailscale): http://100.101.102.103:8000
```

## Use it from your iPhone

1. Make sure Tailscale is on, on both the iPhone and the computer.
2. In Safari open `http://<computer's Tailscale IP or MagicDNS name>:8000`.
   (Tip: Share → Add to Home Screen for a one-tap icon.)
3. Tap **Choose PDF** and pick the drawing set from Files / iCloud Drive.
4. Check the list: every A and S sheet is pre-ticked, with a thumbnail
   (tap it to enlarge). Pages where no sheet number could be read are shown
   as "not found – check": tick them and type the sheet number if needed.
   **Show all pages** lets you add sheets from other disciplines.
5. Tap **Extract**. Then download the zip or individual PDFs to your phone.

Everything is also saved on the computer in `output/<pdf-name>_<date-time>/`:

```
Architectural.pdf          all A sheets in one file, in set order
Structural.pdf             all S sheets in one file
Architectural/A-101.pdf    one PDF per sheet, named by sheet number
Structural/S-201.pdf
<pdf-name>_A_S_sheets.zip  all of the above
```

## Command line

```bash
python3 app.py "Project Drawings.pdf"                 # -> ./output/...
python3 app.py "Project Drawings.pdf" --out ~/Desktop/sheets
python3 app.py "Old Scanned Set.pdf" --ocr always
```

It prints the sheet number it found for every page, then extracts the A and S ones.

## Options

```
--port 8000          change the port
--host 100.x.y.z     listen only on your Tailscale IP (not your home Wi-Fi/LAN)
--out  FOLDER        where results are saved (default ./output)
--ocr  auto|always|off
                     auto (default): OCR only pages whose sheet number can't be
                     read from the PDF's text; always: OCR every page; off: never
```

## How sheets are recognised

Each page's title block is read for a sheet number such as `A-101`, `A1.01`,
`A201`, `AD-101`, `S-0.01`, `S201`. Notes like "SEE A-501" also appear on
pages, so the number that wins is the one in the **largest text nearest the
bottom-right corner** (with a bonus next to the words "SHEET NO."). Sub-types
like AD (arch demo) or AS count as A. If a page has no text, the PDF's
bookmarks and page labels are tried.

### Scanned sets (OCR)

When a page has no readable sheet number in its title-block area (a scan, or
a CAD export where text became lines), the page is OCR'd with Tesseract:

1. the bottom-right corner at 200 dpi (fast, and where the number almost always is),
2. then the bottom strip, then the whole page,
3. then the whole page turned 90° / 270° / 180° for sheets scanned sideways.

Typical OCR misreads are corrected (`A-1O1` → `A-101`, `5-201` → `S-201`),
and results that don't start with a real discipline letter or have fewer than
two digits are thrown away as noise. Pages read this way get an **OCR** badge
in the list. Glance at those before extracting. Expect roughly 0.5–3 seconds
per scanned page; the page shows progress while it works.

**Limits:** very poor scans, handwritten sheet numbers, or title blocks in
unusual places (e.g. top-left) may be read wrong or not at all. Correct or
tick those in the list before extracting.

Uploaded PDFs are kept in `uploads/`; delete that folder whenever you like.
