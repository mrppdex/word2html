# `word2html` — Pure Base-R Native DOCX & RTF to Word-Faithful HTML + Modern Shiny Widget

`word2html` converts native Microsoft Word **`.docx` (OOXML)** and **`.rtf` (RTF 1.9)** documents into exact, Word-faithful HTML/CSS **without `pandoc`, `officer`, `striprtf`, `xml2`, or any third-party document-conversion packages**.

## Key Features

- **Zero-Dependency Core Engine (Pure Base R)**:
  - Custom namespace-preserving OOXML parser (`R/xml_parser.R`) + `utils::unzip()` archive extraction.
  - Full `.docx` rendering (`R/docx_parser.R`): theme colors (`themeTint`/`themeShade`) & theme fonts (`majorFont`/`minorFont`), `docDefaults` + `basedOn` style inheritance, conditional table formatting (`firstRow`, `lastRow`, `band1Horz`, etc.), exact `tblGrid` column widths, `gridSpan` (`colspan`), `vMerge` (`rowspan`), border precedence, cell padding & vertical alignment, nested tables, multi-level numbering & bullets (`Symbol`/`Wingdings` -> Unicode), page geometry/margins/orientation, headers & footers with dynamic `PAGE`/`NUMPAGES` fields, footnotes, hyperlinks, and Base64-embedded images.
  - Full `.rtf` 1.9 rendering (`R/rtf_parser.R`): group-stack state machine, `\fonttbl`, `\colortbl`, `\stylesheet`, `\listtable`/`\listoverridetable`, Windows-1252 (`\'hh`) & Unicode (`\uN` + `\ucN`) decoding, `\trowd`/`\cellx` column grids, horizontal (`\clmgf`/`\clmrg`) & vertical (`\clvmgf`/`\clvmrg`) merges, borders, shading, headers/footers, footnotes, page breaks (`\page`), and embedded images (`\pngblip`/`\jpegblip`).
  - Exact Word-to-CSS coordinate math: twips (`val/20 pt`), EMUs (`val/12700 pt`), half-points (`val/2 pt`), eighth-points (`val/8 pt`), and `@page` print CSS.
- **Modern Multi-Document Shiny / `htmlwidgets` Browser (`doc_viewer`)**:
  - Shadow DOM CSS isolation (zero Bootstrap/Shiny style leakage into Word typography or tables).
  - Multi-document tabs with `DOCX`/`RTF` format badges.
  - **Word Page Layout**, **Continuous Web Layout**, and **Side-by-Side Split Compare** (with synchronized scrolling).
  - Fit-width & percentage zoom controls, live full-text search with match highlighting & navigation, collapsible Outline (TOC) & Metadata/Font Inspector, standalone HTML export, printing, and light/dark viewer chrome.
- **Interactive Shiny Demo App (`app.R`)**:
  - Upload multiple `.docx` and `.rtf` files at once, browse built-in sample documents, compare `parity_benchmark.docx` vs. `parity_benchmark.rtf` side-by-side, inspect generated HTML/CSS/AST, and view live ground-truth parity checks.
- **Multi-Layer Ground-Truth Test Suite (`tests/`)**:
  - Zero-dependency clean-session test (`test-zero-deps.R`).
  - Exact DOCX & RTF structural/CSS/typography/table ground-truth assertions (`test-docx-ground-truth.R`, `test-rtf-ground-truth.R`).
  - Cross-format DOCX vs. RTF parity & headless Chrome visual pixel-level comparison (`test-parity-and-visual.R`, `tests/visual_compare.py`, `tests/export_word_ground_truth.R`).

## Quick Start

### 1. Convert DOCX or RTF to Exact HTML in Pure Base R

```r
for (f in c("R/utils.R", "R/xml_parser.R", "R/docx_parser.R", "R/rtf_parser.R", "R/word2html.R")) {
  source(f)
}

res <- doc_to_html("samples/executive_report.docx")
print(res)
write_doc_html("samples/clinical_memo.rtf", "output/clinical_memo.html")
```

### 2. Launch the Multi-Document Shiny Demo App

```r
shiny::runApp("app.R")
```

### 3. Embed the Widget in Any Shiny App or R Markdown / Quarto Report

```r
source("R/widget.R")
doc_viewer(
  docs = c("samples/executive_report.docx", "samples/clinical_memo.rtf"),
  mode = "split",
  zoom = "fit"
)
```

### 4. Run the Automated Ground-Truth Test Suite

```r
Rscript tests/testthat.R
```

To also compare rendered HTML pixels against local Microsoft Word / LibreOffice ground-truth PDFs:

```r
source("tests/export_word_ground_truth.R")
export_word_ground_truth()
Rscript tests/testthat.R
```
