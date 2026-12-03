# AutoCAD PDF Tools

Batch PDF plotting and automatic sheet numbering for drawings made in **Model space**, in AutoCAD 2021 or newer on Windows (full AutoCAD, not LT).

- **One command** plots every sheet to PDF and merges them into one PDF named after the drawing.
- **Separate sets** for a customer copy or any named version.
- **SHEETNUM** fills in sheet numbers on all title blocks at once.

![AUTOPDF icon](AUTOPDF_icon.png)

## Commands

| Command | What it does |
|---|---|
| `AUTOPDF` | Plots the chosen sheets to `PAGES\1.pdf, 2.pdf ...`, then merges them into `PDF\<drawing>.pdf` |
| `PDFMERGE` | Merges whatever PDFs are in `PAGES` into `PDF\<drawing>.pdf`, without plotting again |
| `PDFCUST` | Same as AUTOPDF for a customer copy: `PAGES\CUSTOMER COPY\` and `PDF\<drawing>_CUSTOMER COPY.pdf` |
| `PDFCUSTMERGE` | Re-merges the customer copy pages only |
| `PDFVER` | Same as AUTOPDF for any named set, e.g. `VERSION 2`: `PAGES\VERSION 2\` and `PDF\<drawing>_VERSION 2.pdf` |
| `PDFVERMERGE` | Re-merges a named set only |
| `SHEETNUM` | Window the title blocks, type the start number, and every sheet gets its sheet number and total sheets |

## Where the PDFs go

The tools expect a project folder with `DWG`, `PAGES` and `PDF` side by side:

```
MyProject\
├─ DWG\     MyDrawing.dwg
├─ PAGES\   1.pdf, 2.pdf, 3.pdf ...    <- one PDF per sheet
└─ PDF\     MyDrawing.pdf              <- all sheets merged, in order
```

If there is no `PAGES` folder, the pages are saved next to the drawing. If there is no `PDF` folder, the merged PDF is saved next to the pages.

## Features

- **Finds sheets automatically.** A sheet frame can be any of these:
  - loose lines (3 of the 4 edges are enough)
  - polylines or rectangles
  - a title-block **block** (nested blocks too)
- **Sheet order:** top row first, left to right.
- **Margins:** each sheet's real border is measured and a 0.5 % margin added, so outer lines are never cut.
- **Before plotting:** asks once before replacing existing PDFs (default No).
- **Open PDFs:** a page that is open in a PDF viewer is skipped. Close it and click Retry.
- **Merging:** the merged PDF is made only when every page was updated. Otherwise, use `PDFMERGE` later.
- **Paper:** colour (`acad.ctb`), ISO A4 landscape, fit to page, centred.

## Install (once per PC, about 10 minutes)

1. **Download:** click the green **Code** button, then **Download ZIP**, and unzip it.
2. **Copy files:** copy these 5 files into AutoCAD's Support folder, for example `C:\Program Files\Autodesk\AutoCAD 2021\Support`. Click **Continue** on the admin prompt:
   - `PLOTFRAMES.lsp`
   - `SHEETNUM.lsp`
   - `PDFTOOLS.cuix`
   - `AUTOPDF_16.bmp`
   - `AUTOPDF_32.bmp`

   The other icons (`_light`, PDFCUST, PDFMERGE, PDFVER, SVG) are optional extras for your own ribbon buttons.
3. **Load at start-up:**
   - Type `APPLOAD` → **Startup Suite** → **Contents…** → **Add…**.
   - Pick `PLOTFRAMES.lsp` and `SHEETNUM.lsp`, then click **Close** twice.
   - If a security warning appears, choose **Always Load**.
4. **qpdf (free, merges the pages):**
   - Open https://github.com/qpdf/qpdf/releases. Under the newest release, open **Assets** and download the file ending in **`-msvc64.zip`**.
   - Unzip it into `C:\Program Files\`, so that `C:\Program Files\qpdf-…-msvc64\bin\qpdf.exe` exists.

   ![Which qpdf file to download](qpdf_download.png)
5. **Stop a viewer opening after every page:**
   - Type `PLOTTERMANAGER` → open **DWG To PDF.pc3** → **Device and Document Settings** → **Custom Properties…**.
   - Untick **Show results in viewer** → **OK**, **OK**, **Yes**.
6. **Ribbon button (optional):**
   - Type `CUILOAD` → **Browse…** → `PDFTOOLS.cuix` → **Load** → **Close**.
   - A **PDF Tools** tab with the **AUTO PDF** button appears.
7. **Restart AutoCAD.** The command line shows `PLOTFRAMES v20 loaded` and `SHEETNUM v3 loaded`.

## Use

**Make the PDFs**

1. Open a saved drawing and type `AUTOPDF`, or `PDFCUST` / `PDFVER`.
2. Click one **outer** corner of any sheet, then the opposite outer corner. This gives the sheet size, and the clicks don't need to be exact.
3. Drag a window around the sheets you want. Pressing Enter takes every sheet of that size.
4. Yellow boxes show what will be plotted. Answer **Yes**.

**Number the sheets**

SHEETNUM works with any title-block block that has two attributes:

- `SHEET_NO`: sheet number
- `NO_OF_SH`: total sheets (optional)

1. Type `SHEETNUM` and drag a window around the sheets to number. Pressing Enter takes all of them.
2. **Start sheet number:** type the first number, for example `2` when sheet 1 is a cover or BOM page.
3. A pop-up confirms the update. Total sheets = start number − 1 + sheets selected. `U` undoes it.

## Settings

Change these at the top of `pf:run` in `PLOTFRAMES.lsp`:

| Setting | Default | Meaning |
|---|---|---|
| `PAPER` | `ISO full bleed A4 (297.00 x 210.00 MM)` | Paper size, e.g. `ISO full bleed A3 (420.00 x 297.00 MM)` |
| `CTB` | `acad.ctb` | Colour; `monochrome.ctb` for black and white |
| `ROT` | `0` | 0 = landscape, 1 = portrait |
| `QPDF` | `nil` | Full path to `qpdf.exe` if it isn't in Program Files |

## Troubleshooting

| What you see | Fix |
|---|---|
| `Unknown command` | Check install step 3, or run `APPLOAD` once |
| `qpdf.exe not found` | Install step 4 |
| A PDF opens after every page | Install step 5 |
| Merged PDF not made | Close the PDF in your viewer, then run `PDFMERGE` |
| Too many sheets found | Drag a window around only the sheets you want |
| Pages come out sideways | Set `ROT` to `1` |
| SHEETNUM: "No sheet numbers changed" | Each title block must be fully inside the window and have a `SHEET_NO` attribute |
| Drawings using Layouts (paper space) | Not supported. Use AutoCAD's `PUBLISH` instead |

## Licence

MIT. Free to use, change and share. See [LICENSE](LICENSE). qpdf is a separate project under the Apache 2.0 licence.
