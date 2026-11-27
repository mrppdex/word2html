# word2html Engineering & Word-Fidelity Rules

## 1. Zero-Dependency Core Engine
- Core conversion modules (`R/utils.R`, `R/xml_parser.R`, `R/docx_parser.R`, `R/rtf_parser.R`, `R/word2html.R`, `R/fixture_generator.R`) MUST use **only base R** (`base`, `utils`, `tools`, `grDevices`, `graphics`).
- Never introduce `pandoc`, `officer`, `striprtf`, `xml2`, `rmarkdown`, or any third-party document-conversion package into the core engine.
- Shiny/widget dependencies (`shiny`, `bslib`, `htmlwidgets`, `htmltools`, `jsonlite`) belong strictly in `R/widget.R`, `app.R`, and tests.

## 2. OOXML & RTF Layout Fidelity Invariants
- **Boolean toggles**: Parse OOXML toggle tags (`w:b`, `w:i`, `w:tblHeader`, `w:cantSplit`, `w:contextualSpacing`, etc.) with `docx_parse_bool()`, never by tag presence alone (`w:val="0"` / `"false"` is common).
- **Paragraph-mark `rPr` isolation (OOXML §17.3.1.29)**: Never merge `<w:pPr><w:rPr>` into child `<w:r>` runs; apply it only to empty paragraphs. For non-empty `<p>`, set `<p>`'s font-size strut from the smallest actual child run so an unused larger style default (e.g., `Normal = 12pt`) never inflates line pitch.
- **AutoFit vs. Fixed tables**: Word emits `<w:tblGrid><w:gridCol>` for all tables. Emit `table-layout: fixed` only when `<w:tblLayout w:type="fixed"/>` is explicit; default AutoFit tables must use `table-layout: auto` and `overflow-wrap: normal` (no mid-word breaks), and reset `th { font-weight: normal; text-align: inherit; }`.
- **Table left-margin offset (OOXML §17.4.51)**: Parse signed `w:tblInd` twips directly (preserving `0` and negative values) and position the outer left border at `tblInd - first_cell_left_pad`. Set `max-width: none` on hanging (`margin-left < 0`) tables.
- **`rowspan` row heights**: Always emit explicit `<w:trHeight>` directly on `rowspan == 1` `<td>` cells (not only `<tr>`) so Blink/Chrome honors exact vertical splits next to `rowspan="2"` cells (e.g., centered CV section rules).
- **Paragraph spacing**: Omitted `docDefaults` defaults to `0 pt` after-spacing and `240` (`1.0x`) line spacing. Suppress inherited `docDefaults` after-spacing inside table cells, and honor `<w:contextualSpacing/>` across consecutive same-style paragraphs in both body and cells.
- **Justification & tab stops**: Apply `word-spacing: -0.025em` on justified paragraphs (`w:jc="both"`) to match Word's space compression, but never justify lines containing tabs. Never emit literal `\t` or flat `min-width: 36pt` for `<w:tab/>`; snap sequentially to explicit `<w:tabs>` or `settings.xml` `defaultTabStop` (including metric `708 twips = 35.4 pt`), refined client-side via a live `100pt` DOM `pxPerPt` probe.
- **Anchored images & floats**: Convert DrawingML `<wp:anchor>` `positionV/posOffset`, `positionH/posOffset`, and `distT`/`distB`/`distL`/`distR` (EMUs -> `pt`), scope horizontal alignment to `<wp:positionH><wp:align>`, and keep `clear: both` on `h1`–`h3` headings and `.word2html-table-wrap`.
- **Sections & breaks**: Keep `<w:type w:val="continuous"/>` sections on the same `.word2html-page` inside `.word2html-section-flow` (honoring per-section left/right margin deltas), emit CSS `break-after: column` for `<w:br w:type="column"/>`, distinguish `"only"`/`"before"`/`"after"` page breaks, and omit phantom blank lines for pure page-break or empty section-break carrier paragraphs.

## 3. Shiny Widget & Shadow DOM Assets
- **Shadow DOM fonts**: Hoist `@font-face` rules into `document.head` so Chromium/WebKit resolve local Word fonts (`DFonts/Calibri.ttf`, etc.) inside Shadow DOM, and trigger `document.fonts.load()` + `loadingdone` listeners before final tab-stop measurement.
- **Cache-busting**: Always version `htmltools::htmlDependency()` assets in `R/widget.R` dynamically from file `mtime` (and bump `inst/htmlwidgets/doc_viewer.yaml` on widget edits) so browsers never serve stale JS/CSS across `shiny::runApp()` restarts.

## 4. Verification
- After any parser/renderer/widget change, run `Rscript tests/testthat.R` and ensure all tests (including `test-zero-deps.R`) pass with 0 failures.
