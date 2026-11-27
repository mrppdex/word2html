---
name: word-html-parity-debug
description: >-
  Diagnoses and fixes visual or layout discrepancies between Microsoft Word (.docx/.rtf)
  ground truth and word2html HTML output. Use when a user reports line-breaking differences,
  table misalignment, shifted rules/images, wrong page counts, or Shiny viewer rendering mismatches.
---

# Word-vs-HTML Parity Debugging Runbook

Follow this exact sequence whenever a rendered `.docx` or `.rtf` diverges visually from Microsoft Word.

## 1. Inspect Raw Source Markup (Never Guess from Screenshots Alone)
For `.docx`, unzip/read the relevant OOXML parts directly via Python `zipfile` + `xml.etree.ElementTree`:
- `word/settings.xml`: check `w:defaultTabStop` (e.g., `720` US vs. `708` metric `1.25 cm`).
- `word/document.xml`: inspect the exact `<w:pPr>`, `<w:tabs>`, `<w:tblPr>`, `<w:trPr>`, `<w:tcPr>`, `<wp:anchor>`, `<w:br>`, and `<w:sectPr>` elements around the mismatch.
- `word/styles.xml` & `word/theme/theme1.xml`: inspect `docDefaults`, `Normal`, `TableNormal`, `contextualSpacing`, and `majorFont`/`minorFont`.
- `word/numbering.xml`: inspect `w:ind` (`left`/`hanging`) and `w:tabs` on list levels.

## 2. Measure Exact Geometry & Word Font Metrics
- When line breaks or tab stops differ, measure exact glyph advance widths against Microsoft Word's bundled `.ttf` fonts (on macOS: `/Applications/Microsoft Word.app/Contents/Resources/DFonts/Calibri.ttf`, `Calibrib.ttf`, `Aptos.ttf`, etc.) using `PIL.ImageFont.truetype(..., 1100).getlength(text) / 100.0`.
- Compare natural text width against page content width (`pgSz.w - pgMar.left - pgMar.right - indent_left`) and tab-stop multiples.
- When screenshots are provided, measure exact pixel bounding boxes with `PIL` + `numpy` to distinguish zoom differences from real layout/margin deltas.

## 3. Render & Visually Inspect Standalone HTML via Headless Chrome
1. Render standalone HTML with embedded Word fonts (in sandbox):
   ```r
   write_doc_html(input_path, "/tmp/debug_out.html", embed_fonts = TRUE)
   ```
2. Print to PDF and rasterize to PNGs at 150 DPI via headless Chrome + PyMuPDF (`fitz`):
   ```bash
   "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" \
     --headless=new --disable-gpu --no-sandbox --no-pdf-header-footer \
     --print-to-pdf=/tmp/debug_out.pdf file:///tmp/debug_out.html
   ```
3. Visually inspect each rendered PNG with `read_file` and verify page count, PDF dimensions (`pt`), alignment, and line breaks against Word.

## 4. Check Shiny vs. Standalone Divergence
If standalone HTML looks right in Chrome but the Shiny app looks stale or misaligned:
- Confirm `R/widget.R` emits fresh `mtime`-based dependency versions (`doc_viewer_js@0.2.<mtime>`).
- Confirm `inst/htmlwidgets/doc_viewer.js` hoists `@font-face` into `document.head` and re-runs `layoutTabsInRoot()` after `document.fonts.load()` / `loadingdone` and zoom updates.

## 5. Lock In a Pure Base-R Regression Test
- Construct a minimal synthetic `.docx` (using `pack_docx_dir()` in `tests/testthat/test-docx-ground-truth.R`) or `.rtf` test reproducing the exact XML construct.
- Run `Rscript tests/testthat.R` and confirm 0 failures, including `test-zero-deps.R`.
