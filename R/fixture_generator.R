# =============================================================================
# word2html - Pure Base-R Native DOCX & RTF Sample / Ground-Truth Fixture Builder
# Creates 100% Word-compliant .docx and .rtf files with zero external packages
# =============================================================================

#' Helper: write UTF-8 file without BOM
#' @noRd
write_utf8_file <- function(text, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(text)), con)
}

#' Helper: create a crisp sample PNG chart using base grDevices
#' @noRd
create_sample_chart_png <- function(path, width = 560L, height = 280L) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(path, width = width, height = height, res = 120, bg = "#FFFFFF")
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(mar = c(3.4, 4.4, 2.6, 1.2), family = "sans", cex.axis = 0.85, cex.main = 0.95)
  quarters <- c("Q1 2025", "Q2 2025", "Q3 2025", "Q4 2025", "Q1 2026")
  vals <- rbind(
    c(42.5, 48.2, 53.7, 61.4, 67.8),
    c(31.0, 35.4, 39.1, 44.8, 51.2)
  )
  bp <- graphics::barplot(
    vals, beside = TRUE, names.arg = quarters,
    col = c("#1F4E79", "#5B9BD5"), border = NA,
    ylim = c(0, 80), ylab = "Revenue ($M)",
    main = "Quarterly Performance: Enterprise vs. Clinical"
  )
  graphics::grid(nx = NA, ny = NULL, col = "#E0E6ED", lty = 1)
  graphics::legend("topleft", legend = c("Enterprise", "Clinical"),
                   fill = c("#1F4E79", "#5B9BD5"), border = NA, bty = "n", cex = 0.85)
  graphics::text(bp, vals + 2.5, labels = sprintf("%.1f", vals), cex = 0.72, col = "#1F2937")
  invisible(path)
}

#' Helper: zip a directory tree cleanly into a .docx archive using utils::zip
#' @noRd
pack_docx_dir <- function(src_dir, out_docx) {
  dir.create(dirname(out_docx), recursive = TRUE, showWarnings = FALSE)
  out_docx <- file.path(normalizePath(dirname(out_docx), mustWork = TRUE), basename(out_docx))
  if (file.exists(out_docx)) unlink(out_docx)
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(src_dir)
  files <- list.files(".", recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
  files <- files[!grepl("(^|/)(\\.DS_Store|\\.\\.?)$", files)]
  status <- utils::zip(out_docx, files = files, flags = "-q -r")
  if (status != 0L) stop("Failed to create DOCX archive: ", out_docx, call. = FALSE)
  invisible(out_docx)
}

#' Helper: hex-encode raw PNG file for RTF \pngblip
#' @noRd
file_to_hex_string <- function(path) {
  sz <- file.info(path)$size
  raw_bytes <- readBin(path, what = "raw", n = sz)
  paste0(as.character(raw_bytes), collapse = "")
}

# --- 1. Executive Report (.docx) ---------------------------------------------

#' Build samples/executive_report.docx
#' @noRd
build_executive_report_docx <- function(out_path, chart_png) {
  tmp <- tempfile("docx_exec_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # [Content_Types].xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Default Extension="png" ContentType="image/png"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
  <Override PartName="/word/numbering.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml"/>
  <Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/>
  <Override PartName="/word/theme/theme1.xml" ContentType="application/vnd.openxmlformats-officedocument.theme+xml"/>
  <Override PartName="/word/header1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml"/>
  <Override PartName="/word/footer1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"/>
  <Override PartName="/word/footnotes.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footnotes+xml"/>
  <Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  # _rels/.rels
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  # docProps/core.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"
                   xmlns:dc="http://purl.org/dc/elements/1.1/">
  <dc:title>Q1 2026 Executive Performance &amp; Clinical Summary</dc:title>
  <dc:creator>Quantitative Analytics Group</dc:creator>
</cp:coreProperties>', file.path(tmp, "docProps", "core.xml"))

  # word/_rels/document.xml.rels
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/numbering" Target="numbering.xml"/>
  <Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings" Target="settings.xml"/>
  <Relationship Id="rId4" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/theme" Target="theme/theme1.xml"/>
  <Relationship Id="rId5" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/header" Target="header1.xml"/>
  <Relationship Id="rId6" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer" Target="footer1.xml"/>
  <Relationship Id="rId7" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footnotes" Target="footnotes.xml"/>
  <Relationship Id="rId8" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/chart1.png"/>
  <Relationship Id="rId9" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink" Target="https://www.r-project.org/" TargetMode="External"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  # Copy media/chart1.png
  dir.create(file.path(tmp, "word", "media"), recursive = TRUE, showWarnings = FALSE)
  file.copy(chart_png, file.path(tmp, "word", "media", "chart1.png"), overwrite = TRUE)

  # word/theme/theme1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<a:theme xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" name="Office Theme">
  <a:themeElements>
    <a:clrScheme name="Corporate">
      <a:dk1><a:srgbClr val="1A1A1A"/></a:dk1>
      <a:lt1><a:srgbClr val="FFFFFF"/></a:lt1>
      <a:dk2><a:srgbClr val="1F4E79"/></a:dk2>
      <a:lt2><a:srgbClr val="F2F5F9"/></a:lt2>
      <a:accent1><a:srgbClr val="1F4E79"/></a:accent1>
      <a:accent2><a:srgbClr val="C55A11"/></a:accent2>
      <a:accent3><a:srgbClr val="7F7F7F"/></a:accent3>
      <a:accent4><a:srgbClr val="BF9000"/></a:accent4>
      <a:accent5><a:srgbClr val="2E75B6"/></a:accent5>
      <a:accent6><a:srgbClr val="548235"/></a:accent6>
      <a:hlink><a:srgbClr val="0563C1"/></a:hlink>
      <a:folHlink><a:srgbClr val="954F72"/></a:folHlink>
    </a:clrScheme>
    <a:fontScheme name="CorporateFonts">
      <a:majorFont><a:latin typeface="Calibri Light"/><a:ea typeface="Calibri Light"/><a:cs typeface="Calibri Light"/></a:majorFont>
      <a:minorFont><a:latin typeface="Calibri"/><a:ea typeface="Calibri"/><a:cs typeface="Calibri"/></a:minorFont>
    </a:fontScheme>
  </a:themeElements>
</a:theme>', file.path(tmp, "word", "theme", "theme1.xml"))

  # word/settings.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:defaultTabStop w:val="720"/>
</w:settings>', file.path(tmp, "word", "settings.xml"))

  # word/styles.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault>
      <w:rPr>
        <w:rFonts w:asciiTheme="minorHAnsi" w:hAnsiTheme="minorHAnsi"/>
        <w:sz w:val="22"/>
        <w:color w:val="1A1A1A"/>
      </w:rPr>
    </w:rPrDefault>
    <w:pPrDefault>
      <w:pPr>
        <w:spacing w:after="160" w:line="276" w:lineRule="auto"/>
      </w:pPr>
    </w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal">
    <w:name w:val="Normal"/>
  </w:style>
  <w:style w:type="paragraph" w:styleId="Title">
    <w:name w:val="Title"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:spacing w:before="0" w:after="120"/>
      <w:pBdr><w:bottom w:val="single" w:sz="12" w:space="6" w:color="1F4E79"/></w:pBdr>
    </w:pPr>
    <w:rPr>
      <w:rFonts w:ascii="Calibri Light" w:hAnsi="Calibri Light"/>
      <w:b/>
      <w:sz w:val="40"/>
      <w:color w:themeColor="accent1"/>
    </w:rPr>
  </w:style>
  <w:style w:type="paragraph" w:styleId="Heading1">
    <w:name w:val="Heading 1"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:keepNext/>
      <w:spacing w:before="280" w:after="100"/>
      <w:outlineLvl w:val="0"/>
    </w:pPr>
    <w:rPr>
      <w:rFonts w:ascii="Calibri Light" w:hAnsi="Calibri Light"/>
      <w:b/>
      <w:sz w:val="30"/>
      <w:color w:themeColor="accent1"/>
    </w:rPr>
  </w:style>
  <w:style w:type="paragraph" w:styleId="Heading2">
    <w:name w:val="Heading 2"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:keepNext/>
      <w:spacing w:before="200" w:after="80"/>
      <w:outlineLvl w:val="1"/>
    </w:pPr>
    <w:rPr>
      <w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/>
      <w:b/>
      <w:sz w:val="24"/>
      <w:color w:themeColor="accent5"/>
    </w:rPr>
  </w:style>
  <w:style w:type="table" w:styleId="CorporateGrid">
    <w:name w:val="Corporate Grid"/>
    <w:tblPr>
      <w:tblBorders>
        <w:top w:val="single" w:sz="8" w:color="1F4E79"/>
        <w:bottom w:val="single" w:sz="8" w:color="1F4E79"/>
        <w:left w:val="single" w:sz="4" w:color="BFBFBF"/>
        <w:right w:val="single" w:sz="4" w:color="BFBFBF"/>
        <w:insideH w:val="single" w:sz="4" w:color="D9E1F2"/>
        <w:insideV w:val="single" w:sz="4" w:color="D9E1F2"/>
      </w:tblBorders>
      <w:tblCellMar>
        <w:top w:w="80" w:type="dxa"/>
        <w:bottom w:w="80" w:type="dxa"/>
        <w:left w:w="120" w:type="dxa"/>
        <w:right w:w="120" w:type="dxa"/>
      </w:tblCellMar>
    </w:tblPr>
    <w:tblStylePr w:type="firstRow">
      <w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr>
      <w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/></w:tcPr>
    </w:tblStylePr>
    <w:tblStylePr w:type="band1Horz">
      <w:tcPr><w:shd w:val="clear" w:fill="F4F7FB"/></w:tcPr>
    </w:tblStylePr>
  </w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  # word/numbering.xml (numId=1 bullets, numId=2 multilevel decimal)
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:numbering xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:abstractNum w:abstractNumId="0">
    <w:lvl w:ilvl="0">
      <w:start w:val="1"/>
      <w:numFmt w:val="bullet"/>
      <w:lvlText w:val="&#xF0B7;"/>
      <w:pPr><w:ind w:left="720" w:hanging="360"/></w:pPr>
      <w:rPr><w:rFonts w:ascii="Symbol" w:hAnsi="Symbol"/></w:rPr>
    </w:lvl>
    <w:lvl w:ilvl="1">
      <w:start w:val="1"/>
      <w:numFmt w:val="bullet"/>
      <w:lvlText w:val="&#x25E6;"/>
      <w:pPr><w:ind w:left="1440" w:hanging="360"/></w:pPr>
    </w:lvl>
  </w:abstractNum>
  <w:abstractNum w:abstractNumId="1">
    <w:lvl w:ilvl="0">
      <w:start w:val="1"/>
      <w:numFmt w:val="decimal"/>
      <w:lvlText w:val="%1."/>
      <w:pPr><w:ind w:left="720" w:hanging="360"/></w:pPr>
    </w:lvl>
    <w:lvl w:ilvl="1">
      <w:start w:val="1"/>
      <w:numFmt w:val="lowerLetter"/>
      <w:lvlText w:val="%2)"/>
      <w:pPr><w:ind w:left="1440" w:hanging="360"/></w:pPr>
    </w:lvl>
  </w:abstractNum>
  <w:num w:numId="1"><w:abstractNumId w:val="0"/></w:num>
  <w:num w:numId="2"><w:abstractNumId w:val="1"/></w:num>
</w:numbering>', file.path(tmp, "word", "numbering.xml"))

  # word/header1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:hdr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:p>
    <w:pPr>
      <w:jc w:val="right"/>
      <w:pBdr><w:bottom w:val="single" w:sz="4" w:space="3" w:color="D9E1F2"/></w:pBdr>
    </w:pPr>
    <w:r><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:i/><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr>
      <w:t>CONFIDENTIAL — Q1 2026 Executive Report</w:t>
    </w:r>
  </w:p>
</w:hdr>', file.path(tmp, "word", "header1.xml"))

  # word/footer1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:ftr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:p>
    <w:pPr>
      <w:jc w:val="center"/>
      <w:pBdr><w:top w:val="single" w:sz="4" w:space="3" w:color="D9E1F2"/></w:pBdr>
    </w:pPr>
    <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t xml:space="preserve">Page </w:t></w:r>
    <w:fldSimple w:instr=" PAGE "><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>1</w:t></w:r></w:fldSimple>
    <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t xml:space="preserve"> of </w:t></w:r>
    <w:fldSimple w:instr=" NUMPAGES "><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>2</w:t></w:r></w:fldSimple>
  </w:p>
</w:ftr>', file.path(tmp, "word", "footer1.xml"))

  # word/footnotes.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:footnotes xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:footnote w:type="separator" w:id="-1"><w:p/></w:footnote>
  <w:footnote w:id="1">
    <w:p><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="404040"/></w:rPr>
      <w:t>All revenue figures are unaudited GAAP estimates verified as of March 31, 2026 (CI 95%, p &lt; 0.001).</w:t>
    </w:r></w:p>
  </w:footnote>
</w:footnotes>', file.path(tmp, "word", "footnotes.xml"))

  # word/document.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
            xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"
            xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
            xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"
            xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture">
  <w:body>
    <w:p>
      <w:pPr><w:pStyle w:val="Title"/></w:pPr>
      <w:r><w:t>Q1 2026 Executive Performance &amp; Clinical Summary</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr><w:spacing w:after="160"/></w:pPr>
      <w:r><w:rPr><w:i/><w:color w:val="595959"/><w:sz w:val="20"/></w:rPr>
        <w:t>Prepared by Quantitative Analytics Group | Reference ID: QAG-2026-01</w:t>
      </w:r>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>1. Executive Summary</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr><w:jc w:val="both"/></w:pPr>
      <w:r><w:t xml:space="preserve">Consolidated revenue rose </w:t></w:r>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>+21.8% YoY</w:t></w:r>
      <w:r><w:t xml:space="preserve"> to </w:t></w:r>
      <w:r><w:rPr><w:b/><w:highlight w:val="yellow"/></w:rPr><w:t>$119.0M</w:t></w:r>
      <w:r><w:footnoteReference w:id="1"/></w:r>
      <w:r><w:t xml:space="preserve">, surpassing internal forecast targets (R</w:t></w:r>
      <w:r><w:rPr><w:vertAlign w:val="superscript"/></w:rPr><w:t>2</w:t></w:r>
      <w:r><w:t xml:space="preserve"> = 0.984, H</w:t></w:r>
      <w:r><w:rPr><w:vertAlign w:val="subscript"/></w:rPr><w:t>0</w:t></w:r>
      <w:r><w:t xml:space="preserve"> rejected). Previous guidance of </w:t></w:r>
      <w:r><w:rPr><w:strike/><w:color w:val="C00000"/></w:rPr><w:t>$108.5M</w:t></w:r>
      <w:r><w:t xml:space="preserve"> has been formally </w:t></w:r>
      <w:r><w:rPr><w:u w:val="double"/><w:b/></w:rPr><w:t>upgraded</w:t></w:r>
      <w:r><w:t xml:space="preserve">. Statistical methodology follows </w:t></w:r>
      <w:hyperlink r:id="rId9"><w:r><w:rPr><w:color w:val="0563C1"/><w:u w:val="single"/></w:rPr><w:t>R Core Standards</w:t></w:r></w:hyperlink>
      <w:r><w:t>.</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading2"/></w:pPr>
      <w:r><w:t>1.1 Key Highlights</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr><w:spacing w:after="60"/></w:pPr>
      <w:r><w:rPr><w:b/></w:rPr><w:t xml:space="preserve">Enterprise Division: </w:t></w:r>
      <w:r><w:t>$67.8M revenue with 96.4% gross retention.</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="1"/><w:numId w:val="1"/></w:numPr><w:spacing w:after="60"/></w:pPr>
      <w:r><w:t>EMEA expansion contributed €14.2M net new ARR.</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr><w:spacing w:after="120"/></w:pPr>
      <w:r><w:rPr><w:b/></w:rPr><w:t xml:space="preserve">Clinical Division: </w:t></w:r>
      <w:r><w:t>$51.2M across 14 Phase III validation sites (mean delta ± 0.42%).</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>2. Regional Financial Breakdown</w:t></w:r>
    </w:p>
    <w:tbl>
      <w:tblPr>
        <w:tblStyle w:val="CorporateGrid"/>
        <w:tblW w:w="9360" w:type="dxa"/>
        <w:tblLayout w:type="fixed"/>
        <w:tblLook w:firstRow="1" w:lastRow="1" w:firstColumn="1" w:lastColumn="0" w:noHBand="0" w:noVBand="1"/>
      </w:tblPr>
      <w:tblGrid>
        <w:gridCol w:w="1800"/>
        <w:gridCol w:w="2400"/>
        <w:gridCol w:w="1720"/>
        <w:gridCol w:w="1720"/>
        <w:gridCol w:w="1720"/>
      </w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/><w:trHeight w:val="420" w:hRule="atLeast"/></w:trPr>
        <w:tc><w:tcPr><w:tcW w:w="1800" w:type="dxa"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:r><w:t>Region</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="2400" w:type="dxa"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:r><w:t>Business Unit</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="3440" w:type="dxa"/><w:gridSpan w:val="2"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="center"/></w:pPr><w:r><w:t>Quarterly Revenue ($M)</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="1720" w:type="dxa"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>YoY Growth</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr><w:tblHeader/></w:trPr>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr>
          <w:p><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Territory</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr>
          <w:p><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Segment</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Q4 2025</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Q1 2026</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Delta (%)</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge w:val="restart"/><w:vAlign w:val="center"/><w:shd w:val="clear" w:fill="EDF2F8"/></w:tcPr>
          <w:p><w:r><w:rPr><w:b/></w:rPr><w:t>North America</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>Enterprise Cloud</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>38.40</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>43.10</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="38761D"/></w:rPr><w:t>+23.4%</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p/></w:tc>
        <w:tc><w:p><w:r><w:t>Clinical Biometrics</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>29.10</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>33.60</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="38761D"/></w:rPr><w:t>+19.8%</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge w:val="restart"/><w:vAlign w:val="center"/><w:shd w:val="clear" w:fill="EDF2F8"/></w:tcPr>
          <w:p><w:r><w:rPr><w:b/></w:rPr><w:t>EMEA &amp; APAC</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>Enterprise Cloud</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>23.00</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>24.70</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="38761D"/></w:rPr><w:t>+21.1%</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p/></w:tc>
        <w:tc><w:p><w:r><w:t>Clinical Biometrics</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>15.70</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>17.60</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="38761D"/></w:rPr><w:t>+22.5%</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:gridSpan w:val="2"/><w:shd w:val="clear" w:fill="E2EFDA"/>
          <w:tcBorders><w:top w:val="double" w:sz="6" w:color="1F4E79"/></w:tcBorders></w:tcPr>
          <w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Total Consolidated</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="E2EFDA"/>
          <w:tcBorders><w:top w:val="double" w:sz="6" w:color="1F4E79"/></w:tcBorders></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>106.20</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="E2EFDA"/>
          <w:tcBorders><w:top w:val="double" w:sz="6" w:color="1F4E79"/></w:tcBorders></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>119.00</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="E2EFDA"/>
          <w:tcBorders><w:top w:val="double" w:sz="6" w:color="1F4E79"/></w:tcBorders></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>+21.8%</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>

    <w:p><w:r><w:br w:type="page"/></w:r></w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>3. Visual Trend &amp; Strategic Roadmap</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr><w:jc w:val="center"/><w:spacing w:before="120" w:after="120"/></w:pPr>
      <w:r>
        <w:drawing>
          <wp:inline>
            <wp:extent cx="5334000" cy="2667000"/>
            <wp:docPr id="1" name="Quarterly Revenue Chart" descr="Bar chart comparing Enterprise vs Clinical quarterly revenue"/>
            <a:graphic><a:graphicData><pic:pic><pic:blipFill><a:blip r:embed="rId8"/></pic:blipFill></pic:pic></a:graphicData></a:graphic>
          </wp:inline>
        </w:drawing>
      </w:r>
    </w:p>
    <w:p>
      <w:pPr><w:pStyle w:val="Heading2"/></w:pPr>
      <w:r><w:t>3.1 Q2 2026 Action Plan</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="2"/></w:numPr><w:spacing w:after="60"/></w:pPr>
      <w:r><w:t>Complete regulatory dossier submission for Cohort B.</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="1"/><w:numId w:val="2"/></w:numPr><w:spacing w:after="60"/></w:pPr>
      <w:r><w:t>Validate automated table parity across DOCX and RTF exports.</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="1"/><w:numId w:val="2"/></w:numPr><w:spacing w:after="60"/></w:pPr>
      <w:r><w:t>Audit archival typography against FDA eCTD specifications.</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="2"/></w:numPr><w:spacing w:after="120"/></w:pPr>
      <w:r><w:t>Publish interactive quarterly review workbook to executive leadership.</w:t></w:r>
    </w:p>

    <w:sectPr>
      <w:headerReference w:type="default" r:id="rId5"/>
      <w:footerReference w:type="default" r:id="rId6"/>
      <w:pgSz w:w="12240" w:h="15840" w:orient="portrait"/>
      <w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="720" w:footer="720" w:gutter="0"/>
    </w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_path)
}

# --- 2. Landscape Technical Specification (.docx) ----------------------------

#' Build samples/technical_spec.docx (Landscape, callout box, nested table, code)
#' @noRd
build_technical_spec_docx <- function(out_path) {
  tmp <- tempfile("docx_spec_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
  <Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"
                   xmlns:dc="http://purl.org/dc/elements/1.1/">
  <dc:title>DOCX/RTF Rendering Architecture Specification (Landscape)</dc:title>
  <dc:creator>Systems Engineering</dc:creator>
</cp:coreProperties>', file.path(tmp, "docProps", "core.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/><w:color w:val="222222"/></w:rPr></w:rPrDefault>
    <w:pPrDefault><w:pPr><w:spacing w:after="120" w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
  <w:style w:type="paragraph" w:styleId="Heading1">
    <w:name w:val="Heading 1"/><w:basedOn w:val="Normal"/>
    <w:pPr><w:spacing w:before="200" w:after="80"/><w:outlineLvl w:val="0"/></w:pPr>
    <w:rPr><w:b/><w:sz w:val="28"/><w:color w:val="0B5394"/></w:rPr>
  </w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p><w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>Technical Specification: Landscape Layout &amp; Nested Table Grid</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr>
        <w:shd w:val="clear" w:fill="EEF5FC"/>
        <w:pBdr>
          <w:left w:val="thick" w:sz="24" w:space="8" w:color="0B5394"/>
          <w:top w:val="single" w:sz="4" w:space="6" w:color="CFE2F3"/>
          <w:bottom w:val="single" w:sz="4" w:space="6" w:color="CFE2F3"/>
          <w:right w:val="single" w:sz="4" w:space="6" w:color="CFE2F3"/>
        </w:pBdr>
        <w:spacing w:before="80" w:after="160"/>
      </w:pPr>
      <w:r><w:rPr><w:b/><w:color w:val="0B5394"/></w:rPr><w:t xml:space="preserve">DESIGN INVARIANT: </w:t></w:r>
      <w:r><w:t>All measurements (twips, EMUs, half-points, eighth-points) are converted deterministically to CSS points (pt) without external parsers.</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr>
        <w:shd w:val="clear" w:fill="F7F7F7"/>
        <w:pBdr>
          <w:top w:val="single" w:sz="4" w:space="4" w:color="CCCCCC"/>
          <w:bottom w:val="single" w:sz="4" w:space="4" w:color="CCCCCC"/>
          <w:left w:val="single" w:sz="4" w:space="4" w:color="CCCCCC"/>
          <w:right w:val="single" w:sz="4" w:space="4" w:color="CCCCCC"/>
        </w:pBdr>
      </w:pPr>
      <w:r><w:rPr><w:rFonts w:ascii="Courier New" w:hAnsi="Courier New"/><w:sz w:val="19"/><w:color w:val="1E293B"/></w:rPr>
        <w:t>res &lt;- doc_to_html("samples/technical_spec.docx", standalone = TRUE, page_view = TRUE)</w:t>
      </w:r>
    </w:p>

    <w:p><w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>Unit Conversion Matrix &amp; Nested Sub-Table</w:t></w:r>
    </w:p>
    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="14112" w:type="dxa"/>
        <w:tblLayout w:type="fixed"/>
        <w:tblBorders>
          <w:top w:val="single" w:sz="8" w:color="0B5394"/>
          <w:bottom w:val="single" w:sz="8" w:color="0B5394"/>
          <w:left w:val="single" w:sz="8" w:color="0B5394"/>
          <w:right w:val="single" w:sz="8" w:color="0B5394"/>
          <w:insideH w:val="single" w:sz="4" w:color="B4C6E7"/>
          <w:insideV w:val="single" w:sz="4" w:color="B4C6E7"/>
        </w:tblBorders>
        <w:tblCellMar><w:top w:w="100" w:type="dxa"/><w:bottom w:w="100" w:type="dxa"/><w:left w:w="140" w:type="dxa"/><w:right w:w="140" w:type="dxa"/></w:tblCellMar>
      </w:tblPr>
      <w:tblGrid>
        <w:gridCol w:w="2800"/><w:gridCol w:w="3200"/><w:gridCol w:w="8112"/>
      </w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/></w:trPr>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="0B5394"/></w:tcPr><w:p><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Unit</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="0B5394"/></w:tcPr><w:p><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Exact Formula</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="0B5394"/></w:tcPr><w:p><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Usage &amp; Embedded Verification</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Twip (dxa)</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:rFonts w:ascii="Courier New" w:hAnsi="Courier New"/><w:t>pt = val / 20</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>Page width/height, margins, indents, spacing, table gridCol, cell padding.</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>EMU</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:rFonts w:ascii="Courier New" w:hAnsi="Courier New"/><w:t>pt = val / 12700</w:t></w:r></w:p></w:tc>
        <w:tc>
          <w:p><w:r><w:t>DrawingML image extents (nested validation sub-table below):</w:t></w:r></w:p>
          <w:tbl>
            <w:tblPr>
              <w:tblW w:w="7600" w:type="dxa"/>
              <w:tblBorders>
                <w:top w:val="dashed" w:sz="4" w:color="666666"/><w:bottom w:val="dashed" w:sz="4" w:color="666666"/>
                <w:left w:val="dashed" w:sz="4" w:color="666666"/><w:right w:val="dashed" w:sz="4" w:color="666666"/>
                <w:insideH w:val="dotted" w:sz="4" w:color="999999"/><w:insideV w:val="dotted" w:sz="4" w:color="999999"/>
              </w:tblBorders>
            </w:tblPr>
            <w:tblGrid><w:gridCol w:w="3800"/><w:gridCol w:w="3800"/></w:tblGrid>
            <w:tr>
              <w:tc><w:tcPr><w:shd w:val="clear" w:fill="FFF2CC"/></w:tcPr><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>1 inch = 914,400 EMU</w:t></w:r></w:p></w:tc>
              <w:tc><w:tcPr><w:shd w:val="clear" w:fill="FFF2CC"/></w:tcPr><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>1 pt = 12,700 EMU</w:t></w:r></w:p></w:tc>
            </w:tr>
          </w:tbl>
        </w:tc>
      </w:tr>
    </w:tbl>

    <w:sectPr>
      <w:pgSz w:w="15840" w:h="12240" w:orient="landscape"/>
      <w:pgMar w:top="864" w:right="864" w:bottom="864" w:left="864" w:header="432" w:footer="432" w:gutter="0"/>
    </w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_path)
}

# --- 3. Native Clinical Memo (.rtf) ------------------------------------------

#' Build samples/clinical_memo.rtf (RTF 1.9 with tables, merges, Unicode, image, pages)
#' @noRd
build_clinical_memo_rtf <- function(out_path, chart_png) {
  img_hex <- file_to_hex_string(chart_png)
  rtf <- paste0(
    "{\\rtf1\\ansi\\ansicpg1252\\deff0\n",
    "{\\fonttbl",
      "{\\f0\\froman\\fcharset0 Times New Roman;}",
      "{\\f1\\fswiss\\fcharset0 Arial;}",
      "{\\f2\\fmodern\\fcharset0 Courier New;}",
      "{\\f3\\froman\\fcharset0 Georgia;}",
    "}\n",
    "{\\colortbl;",
      "\\red31\\green78\\blue121;",   # 1: #1F4E79
      "\\red255\\green255\\blue255;", # 2: #FFFFFF
      "\\red217\\green225\\blue242;", # 3: #D9E1F2
      "\\red244\\green247\\blue251;", # 4: #F4F7FB
      "\\red192\\green0\\blue0;",     # 5: #C00000
      "\\red56\\green118\\blue29;",   # 6: #38761D
      "\\red255\\green242\\blue204;", # 7: #FFF2CC
      "\\red89\\green89\\blue89;",    # 8: #595959
      "\\red191\\green191\\blue191;", # 9: #BFBFBF
    "}\n",
    "{\\info{\\title Clinical Study Memo - Protocol BIO-2026}{\\author Biometrics Team}}\n",
    "\\paperw12240\\paperh15840\\margl1440\\margr1440\\margt1440\\margb1440\\headery720\\footery720\n",
    "{\\header\\pard\\qr\\f1\\fs18\\i\\cf8 Protocol BIO-2026 \\emdash  Native RTF Clinical Memorandum\\par}\n",
    "{\\footer\\pard\\qc\\f1\\fs18\\cf8 Page {\\field{\\*\\fldinst PAGE}{\\fldrslt 1}} of {\\field{\\*\\fldinst NUMPAGES}{\\fldrslt 2}}\\par}\n",

    # Title
    "\\pard\\ql\\outlinelevel0\\sb0\\sa140\\brdrb\\brdrs\\brdrw24\\brdrcf1\\brsp100 ",
    "{\\f1\\fs36\\b\\cf1 Clinical Biometrics Study Memorandum}\\par\n",

    # Metadata block
    "\\pard\\ql\\sb60\\sa160\\f0\\fs22 ",
    "{\\b TO:} Clinical Review Committee\\line ",
    "{\\b FROM:} Biometrics & Statistical Programming\\line ",
    "{\\b STUDY:} BIO-2026 Phase III Biomarker Analysis (\\u945? = 0.05, \\u946? = 0.10, threshold \\u8805? 95%)\\par\n",

    # Paragraph with mixed formatting, Unicode, CP1252, footnote
    "\\pard\\qj\\sb0\\sa160\\sl276\\slmult1\\f0\\fs22 ",
    "Primary endpoint analysis demonstrates statistically significant efficacy with mean reduction of ",
    "{\\b\\cf6 34.6% \\'b1 2.1%}",
    "{\\footnote\\pard\\plain\\f0\\fs18\\cf8 Intent-to-treat population (N = 420) across 14 study centers.} ",
    "compared with placebo ({\\i p} < 0.001). Budget impact remains below ",
    "{\\b\\highlight7 \\'8012,450} per cohort, superseding the ",
    "{\\strike\\cf5 \\'8015,200} baseline estimate. Note: all values verified with {\\f2\\fs20 word2html} native RTF parser.\\par\n",

    # Section Heading
    "\\pard\\ql\\outlinelevel1\\sb200\\sa100{\\f1\\fs26\\b\\cf1 1. Cohort Summary Table (Merged Cells & Borders)}\\par\n",

    # Complex RTF table: 4 columns totaling 9360 twips (468pt = 6.5in)
    # Row 1: Header with horizontal merge across cols 3-4
    "\\trowd\\trhdr\\trrh400\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw15\\brdrcf1\\trbrdrb\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw10\\brdrcf9\\trbrdrr\\brdrs\\brdrw10\\brdrcf9",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clvertalc\\clcbpat1\\cellx2200",
    "\\clvertalc\\clcbpat1\\cellx4600",
    "\\clvertalc\\clcbpat1\\clmgf\\cellx7000",
    "\\clvertalc\\clcbpat1\\clmrg\\cellx9360\n",
    "\\pard\\intbl\\ql{\\f1\\fs20\\b\\cf2 Arm}\\cell\n",
    "\\pard\\intbl\\ql{\\f1\\fs20\\b\\cf2 Dosage Regimen}\\cell\n",
    "\\pard\\intbl\\qc{\\f1\\fs20\\b\\cf2 Efficacy Outcomes}\\cell\n",
    "\\pard\\intbl\\cell\\row\n",

    # Row 2: Sub-header
    "\\trowd\\trhdr\\trpaddt60\\trpaddb60\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw10\\brdrcf3\\trbrdrb\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw10\\brdrcf9\\trbrdrr\\brdrs\\brdrw10\\brdrcf9",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clcbpat3\\cellx2200\\clcbpat3\\cellx4600\\clcbpat3\\cellx7000\\clcbpat3\\cellx9360\n",
    "\\pard\\intbl\\ql{\\f1\\fs19\\b\\cf1 Group}\\cell",
    "\\pard\\intbl\\ql{\\f1\\fs19\\b\\cf1 Schedule}\\cell",
    "\\pard\\intbl\\qr{\\f1\\fs19\\b\\cf1 Response Rate}\\cell",
    "\\pard\\intbl\\qr{\\f1\\fs19\\b\\cf1 95% CI}\\cell\\row\n",

    # Row 3: Vertical merge start on Col 1
    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw10\\brdrcf3\\trbrdrb\\brdrs\\brdrw10\\brdrcf3",
    "\\trbrdrl\\brdrs\\brdrw10\\brdrcf9\\trbrdrr\\brdrs\\brdrw10\\brdrcf9",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clvertalc\\clvmgf\\clcbpat4\\cellx2200\\cellx4600\\cellx7000\\cellx9360\n",
    "\\pard\\intbl\\ql{\\f0\\fs20\\b Active Treatment}\\cell",
    "\\pard\\intbl\\ql{\\f0\\fs20 50 mg QD (Low)}\\cell",
    "\\pard\\intbl\\qr{\\f0\\fs20\\b\\cf6 68.4%}\\cell",
    "\\pard\\intbl\\qr{\\f0\\fs20 [62.1%, 74.7%]}\\cell\\row\n",

    # Row 4: Vertical merge continue on Col 1
    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw10\\brdrcf3\\trbrdrb\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw10\\brdrcf9\\trbrdrr\\brdrs\\brdrw10\\brdrcf9",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clvmrg\\clcbpat4\\cellx2200\\clcbpat4\\cellx4600\\clcbpat4\\cellx7000\\clcbpat4\\cellx9360\n",
    "\\pard\\intbl\\cell",
    "\\pard\\intbl\\ql{\\f0\\fs20 100 mg QD (High)}\\cell",
    "\\pard\\intbl\\qr{\\f0\\fs20\\b\\cf6 79.2%}\\cell",
    "\\pard\\intbl\\qr{\\f0\\fs20 [73.8%, 84.6%]}\\cell\\row\n",

    # Row 5: Control arm
    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw10\\brdrcf3\\trbrdrb\\brdrdb\\brdrw15\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw10\\brdrcf9\\trbrdrr\\brdrs\\brdrw10\\brdrcf9",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clcbpat7\\cellx2200\\clcbpat7\\cellx4600\\clcbpat7\\cellx7000\\clcbpat7\\cellx9360\n",
    "\\pard\\intbl\\ql{\\f0\\fs20\\b Placebo Control}\\cell",
    "\\pard\\intbl\\ql{\\f0\\fs20 Matched Vehicle QD}\\cell",
    "\\pard\\intbl\\qr{\\f0\\fs20\\cf5 33.8%}\\cell",
    "\\pard\\intbl\\qr{\\f0\\fs20 [27.5%, 40.1%]}\\cell\\row\n",

    # Page 2
    "\\page\n",
    "\\pard\\ql\\outlinelevel1\\sb0\\sa120{\\f1\\fs26\\b\\cf1 2. Embedded Figure & Key Takeaways}\\par\n",
    "\\pard\\qc\\sb80\\sa140{\\pict\\pngblip\\picwgoal7200\\pichgoal3600 ", img_hex, "}\\par\n",
    "\\pard\\ql\\li720\\fi-360\\sb0\\sa60{\\pntext\\bullet }\\f3\\fs22 All typography, borders, and merged cells mirror Word natively.\\par\n",
    "\\pard\\ql\\li720\\fi-360\\sb0\\sa60{\\pntext\\bullet }\\f3\\fs22 Smart quotes: \\ldblquote Exact Parity\\rdblquote  and \\lquote Zero Pandoc\\rquote .\\par\n",
    "}"
  )
  write_utf8_file(rtf, out_path)
  invisible(out_path)
}

# --- 4. Parity Benchmark Pair (.docx AND .rtf) -------------------------------

#' Build samples/parity_benchmark.docx & samples/parity_benchmark.rtf
#' Identical layout, fonts, sizes, colors, page geometry, and merged table
#' @noRd
build_parity_pair <- function(docx_path, rtf_path) {
  # ---- DOCX version ----
  tmp <- tempfile("docx_parity_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
  <Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"
                   xmlns:dc="http://purl.org/dc/elements/1.1/">
  <dc:title>DOCX vs RTF Ground-Truth Parity Benchmark</dc:title>
  <dc:creator>word2html Test Suite</dc:creator>
</cp:coreProperties>', file.path(tmp, "docProps", "core.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="22"/><w:color w:val="000000"/></w:rPr></w:rPrDefault>
    <w:pPrDefault><w:pPr><w:spacing w:before="0" w:after="120" w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p>
      <w:pPr><w:outlineLvl w:val="0"/><w:spacing w:before="0" w:after="160"/>
        <w:pBdr><w:bottom w:val="single" w:sz="12" w:space="6" w:color="1F4E79"/></w:pBdr>
      </w:pPr>
      <w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="32"/><w:color w:val="1F4E79"/></w:rPr>
        <w:t>Cross-Format Ground-Truth Parity Benchmark</w:t>
      </w:r>
    </w:p>
    <w:p>
      <w:pPr><w:jc w:val="left"/><w:spacing w:before="0" w:after="140"/></w:pPr>
      <w:r><w:rPr><w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman"/><w:sz w:val="22"/><w:color w:val="000000"/></w:rPr>
        <w:t xml:space="preserve">Standard body text with </w:t>
      </w:r>
      <w:r><w:rPr><w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman"/><w:b/><w:sz w:val="22"/><w:color w:val="1F4E79"/></w:rPr>
        <w:t>bold navy</w:t>
      </w:r>
      <w:r><w:rPr><w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman"/><w:sz w:val="22"/><w:color w:val="000000"/></w:rPr>
        <w:t xml:space="preserve">, </w:t>
      </w:r>
      <w:r><w:rPr><w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman"/><w:i/><w:u w:val="single"/><w:sz w:val="22"/><w:color w:val="C00000"/></w:rPr>
        <w:t>italic underlined crimson</w:t>
      </w:r>
      <w:r><w:rPr><w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman"/><w:sz w:val="22"/><w:color w:val="000000"/></w:rPr>
        <w:t xml:space="preserve">, and </w:t>
      </w:r>
      <w:r><w:rPr><w:rFonts w:ascii="Courier New" w:hAnsi="Courier New"/><w:sz w:val="20"/><w:color w:val="000000"/><w:shd w:val="clear" w:fill="FFF2CC"/></w:rPr>
        <w:t>monospace_token</w:t>
      </w:r>
      <w:r><w:rPr><w:rFonts w:ascii="Times New Roman" w:hAnsi="Times New Roman"/><w:sz w:val="22"/><w:color w:val="000000"/></w:rPr>
        <w:t>.</w:t>
      </w:r>
    </w:p>
    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="10080" w:type="dxa"/>
        <w:tblLayout w:type="fixed"/>
        <w:tblBorders>
          <w:top w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:bottom w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:left w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:right w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:insideH w:val="single" w:sz="4" w:color="BFBFBF"/>
          <w:insideV w:val="single" w:sz="4" w:color="BFBFBF"/>
        </w:tblBorders>
        <w:tblCellMar>
          <w:top w:w="80" w:type="dxa"/><w:bottom w:w="80" w:type="dxa"/>
          <w:left w:w="120" w:type="dxa"/><w:right w:w="120" w:type="dxa"/>
        </w:tblCellMar>
      </w:tblPr>
      <w:tblGrid>
        <w:gridCol w:w="2200"/><w:gridCol w:w="2800"/><w:gridCol w:w="2400"/><w:gridCol w:w="2680"/>
      </w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/><w:trHeight w:val="360" w:hRule="atLeast"/></w:trPr>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="20"/><w:color w:val="FFFFFF"/></w:rPr><w:t>Metric</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="20"/><w:color w:val="FFFFFF"/></w:rPr><w:t>Specification</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:gridSpan w:val="2"/><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="center"/><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="20"/><w:color w:val="FFFFFF"/></w:rPr><w:t>Measured Values</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge w:val="restart"/><w:vAlign w:val="center"/><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr>
          <w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="20"/></w:rPr><w:t>Geometry</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>Page Width</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>612.0 pt</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>8.50 in</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge/><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr><w:p><w:pPr><w:spacing w:after="0"/></w:pPr></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>Page Height</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>792.0 pt</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>11.00 in</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="FFF2CC"/></w:tcPr>
          <w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="20"/></w:rPr><w:t>Tolerance</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="FFF2CC"/></w:tcPr>
          <w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:sz w:val="20"/></w:rPr><w:t>Layout Precision</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:gridSpan w:val="2"/><w:shd w:val="clear" w:fill="FFF2CC"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="center"/><w:spacing w:after="0"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/><w:b/><w:sz w:val="20"/><w:color w:val="1F4E79"/></w:rPr><w:t>EXACT (&lt; 0.05 pt)</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>
    <w:sectPr>
      <w:pgSz w:w="12240" w:h="15840" w:orient="portrait"/>
      <w:pgMar w:top="1080" w:right="1080" w:bottom="1080" w:left="1080" w:header="720" w:footer="720" w:gutter="0"/>
    </w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, docx_path)

  # ---- RTF version (exact twin of parity_benchmark.docx) ----
  rtf <- paste0(
    "{\\rtf1\\ansi\\ansicpg1252\\deff0\n",
    "{\\fonttbl{\\f0\\fswiss\\fcharset0 Arial;}{\\f1\\froman\\fcharset0 Times New Roman;}{\\f2\\fmodern\\fcharset0 Courier New;}}\n",
    "{\\colortbl;\\red31\\green78\\blue121;\\red255\\green255\\blue255;\\red217\\green225\\blue242;\\red192\\green0\\blue0;\\red255\\green242\\blue204;\\red191\\green191\\blue191;}\n",
    "{\\info{\\title DOCX vs RTF Ground-Truth Parity Benchmark}{\\author word2html Test Suite}}\n",
    "\\paperw12240\\paperh15840\\margl1080\\margr1080\\margt1080\\margb1080\\headery720\\footery720\n",

    # Heading
    "\\pard\\ql\\outlinelevel0\\sb0\\sa160\\sl240\\slmult1\\brdrb\\brdrs\\brdrw30\\brdrcf1\\brsp120 ",
    "{\\f0\\fs32\\b\\cf1 Cross-Format Ground-Truth Parity Benchmark}\\par\n",

    # Paragraph
    "\\pard\\ql\\sb0\\sa140\\sl240\\slmult1 ",
    "{\\f1\\fs22 Standard body text with }{\\f1\\fs22\\b\\cf1 bold navy}{\\f1\\fs22 , }",
    "{\\f1\\fs22\\i\\ul\\cf4 italic underlined crimson}{\\f1\\fs22 , and }",
    "{\\f2\\fs20\\chcbpat5 monospace_token}{\\f1\\fs22 .}\\par\n",

    # Table (col widths: 2200, 2800, 2400, 2680 -> cum: 2200, 5000, 7400, 10080)
    "\\trowd\\trhdr\\trrh360\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw20\\brdrcf1\\trbrdrb\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw20\\brdrcf1\\trbrdrr\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf6\\trbrdrv\\brdrs\\brdrw10\\brdrcf6",
    "\\clvertalc\\clcbpat1\\cellx2200\\clvertalc\\clcbpat1\\cellx5000",
    "\\clvertalc\\clcbpat1\\clmgf\\cellx7400\\clvertalc\\clcbpat1\\clmrg\\cellx10080\n",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20\\b\\cf2 Metric}\\cell",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20\\b\\cf2 Specification}\\cell",
    "\\pard\\intbl\\qc\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20\\b\\cf2 Measured Values}\\cell",
    "\\pard\\intbl\\cell\\row\n",

    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw20\\brdrcf1\\trbrdrb\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw20\\brdrcf1\\trbrdrr\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf6\\trbrdrv\\brdrs\\brdrw10\\brdrcf6",
    "\\clvertalc\\clvmgf\\clcbpat3\\cellx2200\\cellx5000\\cellx7400\\cellx10080\n",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20\\b Geometry}\\cell",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 Page Width}\\cell",
    "\\pard\\intbl\\qr\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 612.0 pt}\\cell",
    "\\pard\\intbl\\qr\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 8.50 in}\\cell\\row\n",

    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw20\\brdrcf1\\trbrdrb\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw20\\brdrcf1\\trbrdrr\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf6\\trbrdrv\\brdrs\\brdrw10\\brdrcf6",
    "\\clvmrg\\clcbpat3\\cellx2200\\cellx5000\\cellx7400\\cellx10080\n",
    "\\pard\\intbl\\sb0\\sa0\\cell",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 Page Height}\\cell",
    "\\pard\\intbl\\qr\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 792.0 pt}\\cell",
    "\\pard\\intbl\\qr\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 11.00 in}\\cell\\row\n",

    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw20\\brdrcf1\\trbrdrb\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw20\\brdrcf1\\trbrdrr\\brdrs\\brdrw20\\brdrcf1",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf6\\trbrdrv\\brdrs\\brdrw10\\brdrcf6",
    "\\clcbpat5\\cellx2200\\clcbpat5\\cellx5000\\clcbpat5\\clmgf\\cellx7400\\clcbpat5\\clmrg\\cellx10080\n",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20\\b Tolerance}\\cell",
    "\\pard\\intbl\\ql\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20 Layout Precision}\\cell",
    "\\pard\\intbl\\qc\\sb0\\sa0\\sl240\\slmult1{\\f0\\fs20\\b\\cf1 EXACT (< 0.05 pt)}\\cell",
    "\\pard\\intbl\\cell\\row\n",
    "}"
  )
  write_utf8_file(rtf, rtf_path)
  invisible(list(docx = docx_path, rtf = rtf_path))
}

# --- 5. Torture Test 1: Redlined Legal / Quantitative Contract (.docx) -------

#' Build samples/torture_redline_contract.docx
#' Exercises Tracked Changes (Final View), mc:AlternateContent textbox/VML fallback,
#' complex fldChar HYPERLINK + XSS sanitization, OMML math (oMathPara + inline oMath),
#' gridBefore + diagonal border + deleted table row, pBdr/between boxed callout,
#' RTL bidi paragraph, clear tab stop override + right dot leader, footnotes, header/footer.
#' @noRd
build_torture_redline_contract_docx <- function(out_path) {
  tmp <- tempfile("docx_torture_redline_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # [Content_Types].xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
  <Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/>
  <Override PartName="/word/theme/theme1.xml" ContentType="application/vnd.openxmlformats-officedocument.theme+xml"/>
  <Override PartName="/word/header1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml"/>
  <Override PartName="/word/footer1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"/>
  <Override PartName="/word/footnotes.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footnotes+xml"/>
  <Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  # _rels/.rels
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  # docProps/core.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"
                   xmlns:dc="http://purl.org/dc/elements/1.1/">
  <dc:title>Master Services &amp; Quantitative Indemnity Agreement (Redlined Final)</dc:title>
  <dc:creator>Office of General Counsel</dc:creator>
</cp:coreProperties>', file.path(tmp, "docProps", "core.xml"))

  # word/_rels/document.xml.rels
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings" Target="settings.xml"/>
  <Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/theme" Target="theme/theme1.xml"/>
  <Relationship Id="rId4" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/header" Target="header1.xml"/>
  <Relationship Id="rId5" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer" Target="footer1.xml"/>
  <Relationship Id="rId6" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footnotes" Target="footnotes.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  # word/theme/theme1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<a:theme xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" name="Legal Theme">
  <a:themeElements>
    <a:clrScheme name="Legal">
      <a:dk1><a:srgbClr val="1A1A1A"/></a:dk1>
      <a:lt1><a:srgbClr val="FFFFFF"/></a:lt1>
      <a:dk2><a:srgbClr val="1F4E79"/></a:dk2>
      <a:lt2><a:srgbClr val="F4F7FB"/></a:lt2>
      <a:accent1><a:srgbClr val="1F4E79"/></a:accent1>
      <a:accent2><a:srgbClr val="8B1E1E"/></a:accent2>
      <a:accent3><a:srgbClr val="595959"/></a:accent3>
      <a:accent4><a:srgbClr val="BF9000"/></a:accent4>
      <a:accent5><a:srgbClr val="2E75B6"/></a:accent5>
      <a:accent6><a:srgbClr val="38761D"/></a:accent6>
      <a:hlink><a:srgbClr val="0563C1"/></a:hlink>
      <a:folHlink><a:srgbClr val="954F72"/></a:folHlink>
    </a:clrScheme>
    <a:fontScheme name="LegalFonts">
      <a:majorFont><a:latin typeface="Georgia"/><a:ea typeface="Georgia"/><a:cs typeface="Arial"/></a:majorFont>
      <a:minorFont><a:latin typeface="Calibri"/><a:ea typeface="Calibri"/><a:cs typeface="Arial"/></a:minorFont>
    </a:fontScheme>
  </a:themeElements>
</a:theme>', file.path(tmp, "word", "theme", "theme1.xml"))

  # word/settings.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:defaultTabStop w:val="720"/>
</w:settings>', file.path(tmp, "word", "settings.xml"))

  # word/styles.xml (includes ScheduleLine style with inherited tab stop to be cleared)
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault>
      <w:rPr>
        <w:rFonts w:ascii="Calibri" w:hAnsi="Calibri" w:cs="Arial"/>
        <w:sz w:val="22"/>
        <w:color w:val="1A1A1A"/>
      </w:rPr>
    </w:rPrDefault>
    <w:pPrDefault>
      <w:pPr>
        <w:spacing w:after="120" w:line="264" w:lineRule="auto"/>
      </w:pPr>
    </w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal">
    <w:name w:val="Normal"/>
  </w:style>
  <w:style w:type="paragraph" w:styleId="Title">
    <w:name w:val="Title"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:spacing w:before="0" w:after="140"/>
      <w:pBdr><w:bottom w:val="single" w:sz="12" w:space="6" w:color="1F4E79"/></w:pBdr>
    </w:pPr>
    <w:rPr>
      <w:rFonts w:ascii="Georgia" w:hAnsi="Georgia"/>
      <w:b/><w:sz w:val="36"/><w:color w:themeColor="accent1"/>
    </w:rPr>
  </w:style>
  <w:style w:type="paragraph" w:styleId="Heading1">
    <w:name w:val="Heading 1"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:keepNext/>
      <w:spacing w:before="220" w:after="80"/>
      <w:outlineLvl w:val="0"/>
    </w:pPr>
    <w:rPr>
      <w:rFonts w:ascii="Georgia" w:hAnsi="Georgia"/>
      <w:b/><w:sz w:val="28"/><w:color w:themeColor="accent1"/>
    </w:rPr>
  </w:style>
  <w:style w:type="paragraph" w:styleId="ScheduleLine">
    <w:name w:val="Schedule Line"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:tabs>
        <w:tab w:val="left" w:pos="3600"/>
        <w:tab w:val="right" w:leader="dot" w:pos="9360"/>
      </w:tabs>
      <w:spacing w:before="0" w:after="60"/>
    </w:pPr>
  </w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  # word/header1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:hdr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:p>
    <w:pPr>
      <w:jc w:val="right"/>
      <w:pBdr><w:bottom w:val="single" w:sz="4" w:space="3" w:color="BFBFBF"/></w:pBdr>
    </w:pPr>
    <w:r><w:rPr><w:i/><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr>
      <w:t>EXECUTION COPY — MSA-2026-REDLINE (FINAL VIEW)</w:t>
    </w:r>
  </w:p>
</w:hdr>', file.path(tmp, "word", "header1.xml"))

  # word/footer1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:ftr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:p>
    <w:pPr>
      <w:jc w:val="center"/>
      <w:pBdr><w:top w:val="single" w:sz="4" w:space="3" w:color="BFBFBF"/></w:pBdr>
    </w:pPr>
    <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t xml:space="preserve">Confidential Contract — Page </w:t></w:r>
    <w:fldSimple w:instr=" PAGE "><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>1</w:t></w:r></w:fldSimple>
    <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t xml:space="preserve"> of </w:t></w:r>
    <w:fldSimple w:instr=" NUMPAGES "><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>2</w:t></w:r></w:fldSimple>
  </w:p>
</w:ftr>', file.path(tmp, "word", "footer1.xml"))

  # word/footnotes.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:footnotes xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:footnote w:type="separator" w:id="-1"><w:p/></w:footnote>
  <w:footnote w:type="continuationSeparator" w:id="0"><w:p/></w:footnote>
  <w:footnote w:id="1">
    <w:p>
      <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="404040"/></w:rPr>
        <w:t>Indemnity cap amendments were ratified by Joint Risk Committee Resolution 2026-09 on March 15, 2026.</w:t>
      </w:r>
    </w:p>
  </w:footnote>
</w:footnotes>', file.path(tmp, "word", "footnotes.xml"))

  # word/document.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
            xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"
            xmlns:mc="http://schemas.openxmlformats.org/markup-compatibility/2006"
            xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
            xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"
            xmlns:wps="http://schemas.microsoft.com/office/word/2010/wordprocessingShape"
            xmlns:v="urn:schemas-microsoft-com:vml"
            xmlns:o="urn:schemas-microsoft-com:office:office"
            xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math">
  <w:body>
    <w:p>
      <w:pPr><w:pStyle w:val="Title"/></w:pPr>
      <w:r><w:t>Master Services &amp; Quantitative Indemnity Agreement</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr><w:bidi/></w:pPr>
      <w:r><w:rPr><w:rtl/><w:b/><w:color w:val="1F4E79"/></w:rPr>
        <w:t>مرجع العقد: 2026-MSA — اتفاقية الخدمات الرئيسية</w:t>
      </w:r>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>1. Redlined Indemnity &amp; Arbitration Clauses (Final View)</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr><w:jc w:val="both"/></w:pPr>
      <w:r><w:t xml:space="preserve">Pursuant to Amendment No. 3, the operative liability ceiling is established as follows: </w:t></w:r>
      <w:del w:id="2" w:author="General Counsel" w:date="2026-03-15T10:01:00Z">
        <w:r><w:delText>OBSOLETE_DELETED_CLAUSE_DO_NOT_SHOW</w:delText></w:r>
      </w:del>
      <w:ins w:id="1" w:author="General Counsel" w:date="2026-03-15T10:00:00Z">
        <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Section 4.2 Amended Indemnity Cap: $2,500,000</w:t></w:r>
      </w:ins>
      <w:r><w:footnoteReference w:id="1"/></w:r>
      <w:r><w:t xml:space="preserve">. </w:t></w:r>
      <w:moveFrom w:id="3" w:author="General Counsel" w:date="2026-03-15T10:02:00Z">
        <w:r><w:t>MOVED_FROM_OLD_POSITION</w:t></w:r>
      </w:moveFrom>
      <w:moveTo w:id="4" w:author="General Counsel" w:date="2026-03-15T10:02:00Z">
        <w:r><w:rPr><w:b/></w:rPr><w:t>Relocated Arbitration Venue: Zurich, Switzerland</w:t></w:r>
      </w:moveTo>
      <w:r><w:t xml:space="preserve"> under ICC Rules. Executed filings are archived at the </w:t></w:r>
      <w:r><w:fldChar w:fldCharType="begin"/></w:r>
      <w:r><w:instrText xml:space="preserve"> HYPERLINK "https://example.org/msa-2026" </w:instrText></w:r>
      <w:r><w:fldChar w:fldCharType="separate"/></w:r>
      <w:r><w:rPr><w:color w:val="0563C1"/><w:u w:val="single"/></w:rPr><w:t>Master Services Agreement Portal</w:t></w:r>
      <w:r><w:fldChar w:fldCharType="end"/></w:r>
      <w:r><w:t xml:space="preserve"> (see also </w:t></w:r>
      <w:r><w:fldChar w:fldCharType="begin"/></w:r>
      <w:r><w:instrText xml:space="preserve"> HYPERLINK \\l "sec_math" </w:instrText></w:r>
      <w:r><w:fldChar w:fldCharType="separate"/></w:r>
      <w:r><w:rPr><w:color w:val="0563C1"/><w:u w:val="single"/></w:rPr><w:t>Section 3 Present Value Formula</w:t></w:r>
      <w:r><w:fldChar w:fldCharType="end"/></w:r>
      <w:r><w:t xml:space="preserve"> and </w:t></w:r>
      <w:r><w:fldChar w:fldCharType="begin"/></w:r>
      <w:r><w:instrText xml:space="preserve"> HYPERLINK "javascript:alert(1)" </w:instrText></w:r>
      <w:r><w:fldChar w:fldCharType="separate"/></w:r>
      <w:r><w:t>Sanitized Legacy Reference</w:t></w:r>
      <w:r><w:fldChar w:fldCharType="end"/></w:r>
      <w:r><w:t>).</w:t></w:r>
    </w:p>

    <w:p>
      <w:r>
        <mc:AlternateContent>
          <mc:Choice Requires="wps">
            <w:drawing>
              <wp:anchor distT="76200" distB="76200" distL="114300" distR="114300"
                         simplePos="0" relativeHeight="251658240" behindDoc="0"
                         locked="0" layoutInCell="1" allowOverlap="1">
                <wp:simplePos x="0" y="0"/>
                <wp:positionH relativeFrom="column"><wp:align>center</wp:align></wp:positionH>
                <wp:positionV relativeFrom="paragraph"><wp:posOffset>0</wp:posOffset></wp:positionV>
                <wp:extent cx="5486400" cy="762000"/>
                <wp:effectExtent l="0" t="0" r="0" b="0"/>
                <wp:wrapTopAndBottom/>
                <wp:docPr id="10" name="Counterparts Execution Callout"/>
                <wp:cNvGraphicFramePr/>
                <a:graphic>
                  <a:graphicData uri="http://schemas.microsoft.com/office/word/2010/wordprocessingShape">
                    <wps:wsp>
                      <wps:cNvSpPr txBox="1"/>
                      <wps:spPr>
                        <a:xfrm><a:off x="0" y="0"/><a:ext cx="5486400" cy="762000"/></a:xfrm>
                        <a:prstGeom prst="rect"><a:avLst/></a:prstGeom>
                        <a:solidFill><a:srgbClr val="EEF5FC"/></a:solidFill>
                        <a:ln w="12700"><a:solidFill><a:srgbClr val="1F4E79"/></a:solidFill></a:ln>
                      </wps:spPr>
                      <wps:txbx>
                        <w:txbxContent>
                          <w:p>
                            <w:pPr><w:spacing w:before="0" w:after="0"/></w:pPr>
                            <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t xml:space="preserve">EXECUTION CALLOUT — </w:t></w:r>
                            <w:r><w:t>Notice: Signed counterparts take effect immediately upon electronic exchange of PDF signature pages.</w:t></w:r>
                          </w:p>
                        </w:txbxContent>
                      </wps:txbx>
                      <wps:bodyPr lIns="114300" tIns="76200" rIns="114300" bIns="76200"/>
                    </wps:wsp>
                  </a:graphicData>
                </a:graphic>
              </wp:anchor>
            </w:drawing>
          </mc:Choice>
          <mc:Fallback>
            <w:pict>
              <v:shape id="_x0000_s1026" style="width:432pt;height:60pt" fillcolor="#eef5fc" strokecolor="#1f4e79">
                <v:textbox>
                  <w:txbxContent>
                    <w:p><w:r><w:t>VML_FALLBACK_DUPLICATE_GUARD</w:t></w:r></w:p>
                  </w:txbxContent>
                </v:textbox>
              </v:shape>
            </w:pict>
          </mc:Fallback>
        </mc:AlternateContent>
      </w:r>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>2. Fee Schedule (Diagonal Header, Deleted Row &amp; GridBefore Offset)</w:t></w:r>
    </w:p>

    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="9360" w:type="dxa"/>
        <w:tblLayout w:type="fixed"/>
        <w:tblBorders>
          <w:top w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:bottom w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:left w:val="single" w:sz="6" w:color="1F4E79"/>
          <w:right w:val="single" w:sz="6" w:color="1F4E79"/>
          <w:insideH w:val="single" w:sz="4" w:color="BFBFBF"/>
          <w:insideV w:val="single" w:sz="4" w:color="BFBFBF"/>
        </w:tblBorders>
        <w:tblCellMar>
          <w:top w:w="80" w:type="dxa"/><w:bottom w:w="80" w:type="dxa"/>
          <w:left w:w="120" w:type="dxa"/><w:right w:w="120" w:type="dxa"/>
        </w:tblCellMar>
      </w:tblPr>
      <w:tblGrid>
        <w:gridCol w:w="2760"/><w:gridCol w:w="2200"/><w:gridCol w:w="2200"/><w:gridCol w:w="2200"/>
      </w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/><w:trHeight w:val="400" w:hRule="atLeast"/></w:trPr>
        <w:tc>
          <w:tcPr>
            <w:shd w:val="clear" w:fill="D9E1F2"/>
            <w:tcBorders><w:tl2br w:val="single" w:sz="6" w:color="1F4E79"/></w:tcBorders>
            <w:vAlign w:val="center"/>
          </w:tcPr>
          <w:p><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Tier \\ Contract Year</w:t></w:r></w:p>
        </w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Year 1</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Year 2</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Year 3</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Enterprise SLA Tier</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>$120,000</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>$125,000</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>$130,000</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr><w:del w:id="99" w:author="Counsel" w:date="2026-03-15T10:05:00Z"/></w:trPr>
        <w:tc><w:p><w:r><w:delText>OBSOLETE_DELETED_ROW</w:delText></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:delText>$999,000</w:delText></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:delText>$999,000</w:delText></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:delText>$999,000</w:delText></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr>
          <w:gridBefore w:val="1"/>
          <w:wBefore w:w="2760" w:type="dxa"/>
        </w:trPr>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="E2EFDA"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>Net $114,000</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="E2EFDA"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>Net $118,750</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="E2EFDA"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>Net $123,500</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>

    <w:p><w:r><w:br w:type="page"/></w:r></w:p>

    <w:p>
      <w:bookmarkStart w:id="0" w:name="sec_math"/>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>3. Quantitative Present Value &amp; Risk Formulas (OMML)</w:t></w:r>
      <w:bookmarkEnd w:id="0"/>
    </w:p>

    <w:p>
      <w:r><w:t xml:space="preserve">Discounted settlement obligations are calculated under continuous compounding using the present value identity below, where discriminant sensitivity is bounded by </w:t></w:r>
      <m:oMath>
        <m:rad>
          <m:radPr><m:degHide m:val="1"/></m:radPr>
          <m:deg/>
          <m:e>
            <m:sSup>
              <m:e><m:r><m:t>b</m:t></m:r></m:e>
              <m:sup><m:r><m:t>2</m:t></m:r></m:sup>
            </m:sSup>
            <m:r><m:t xml:space="preserve"> &#x2212; 4</m:t></m:r>
            <m:r><m:t>ac</m:t></m:r>
          </m:e>
        </m:rad>
      </m:oMath>
      <w:r><w:t>:</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr><w:jc w:val="center"/><w:spacing w:before="100" w:after="140"/></w:pPr>
      <m:oMathPara>
        <m:oMath>
          <m:r><m:t>PV</m:t></m:r>
          <m:r><m:t xml:space="preserve"> = </m:t></m:r>
          <m:nary>
            <m:naryPr>
              <m:chr m:val="&#x2211;"/>
              <m:limLoc m:val="undOvr"/>
            </m:naryPr>
            <m:sub>
              <m:r><m:t>t</m:t></m:r>
              <m:r><m:t>=1</m:t></m:r>
            </m:sub>
            <m:sup>
              <m:r><m:t>n</m:t></m:r>
            </m:sup>
            <m:e>
              <m:f>
                <m:fPr><m:type m:val="bar"/></m:fPr>
                <m:num>
                  <m:sSub>
                    <m:e><m:r><m:t>CF</m:t></m:r></m:e>
                    <m:sub><m:r><m:t>t</m:t></m:r></m:sub>
                  </m:sSub>
                </m:num>
                <m:den>
                  <m:sSup>
                    <m:e>
                      <m:d>
                        <m:dPr><m:begChr m:val="("/><m:endChr m:val=")"/></m:dPr>
                        <m:e><m:r><m:t xml:space="preserve">1 + </m:t></m:r><m:r><m:t>r</m:t></m:r></m:e>
                      </m:d>
                    </m:e>
                    <m:sup><m:r><m:t>t</m:t></m:r></m:sup>
                  </m:sSup>
                </m:den>
              </m:f>
            </m:e>
          </m:nary>
        </m:oMath>
      </m:oMathPara>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>4. Merged Boxed Legal Covenants &amp; Tab-Stop Index</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr>
        <w:shd w:val="clear" w:fill="F4F7FB"/>
        <w:pBdr>
          <w:top w:val="single" w:sz="8" w:space="6" w:color="1F4E79"/>
          <w:bottom w:val="single" w:sz="8" w:space="6" w:color="1F4E79"/>
          <w:left w:val="single" w:sz="12" w:space="8" w:color="1F4E79"/>
          <w:right w:val="single" w:sz="8" w:space="6" w:color="1F4E79"/>
          <w:between w:val="single" w:sz="4" w:space="4" w:color="B4C6E7"/>
        </w:pBdr>
        <w:spacing w:before="80" w:after="0"/>
      </w:pPr>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t xml:space="preserve">COVENANT A (Confidentiality): </w:t></w:r>
      <w:r><w:t>Each party shall maintain strict confidentiality over quantitative pricing models for five (5) years.</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr>
        <w:shd w:val="clear" w:fill="F4F7FB"/>
        <w:pBdr>
          <w:top w:val="single" w:sz="8" w:space="6" w:color="1F4E79"/>
          <w:bottom w:val="single" w:sz="8" w:space="6" w:color="1F4E79"/>
          <w:left w:val="single" w:sz="12" w:space="8" w:color="1F4E79"/>
          <w:right w:val="single" w:sz="8" w:space="6" w:color="1F4E79"/>
          <w:between w:val="single" w:sz="4" w:space="4" w:color="B4C6E7"/>
        </w:pBdr>
        <w:spacing w:before="0" w:after="160"/>
      </w:pPr>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t xml:space="preserve">COVENANT B (Audit Rights): </w:t></w:r>
      <w:r><w:t>Independent auditors may verify compliance upon thirty (30) days written notice.</w:t></w:r>
    </w:p>

    <w:p>
      <w:pPr><w:pStyle w:val="ScheduleLine"/></w:pPr>
      <w:r><w:t>Exhibit A: Service Level Agreement</w:t></w:r>
      <w:r><w:tab/></w:r>
      <w:r><w:t>Clause 12</w:t></w:r>
      <w:r><w:tab/></w:r>
      <w:r><w:t>Page 14</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr>
        <w:pStyle w:val="ScheduleLine"/>
        <w:tabs>
          <w:tab w:val="clear" w:pos="3600"/>
          <w:tab w:val="right" w:leader="dot" w:pos="9360"/>
        </w:tabs>
      </w:pPr>
      <w:r><w:rPr><w:b/></w:rPr><w:t>Exhibit B: Amended Indemnity Cap Schedule</w:t></w:r>
      <w:r><w:tab/></w:r>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>$2,500,000</w:t></w:r>
    </w:p>

    <w:sectPr>
      <w:headerReference w:type="default" r:id="rId4"/>
      <w:footerReference w:type="default" r:id="rId5"/>
      <w:pgSz w:w="12240" w:h="15840" w:orient="portrait"/>
      <w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="720" w:footer="720" w:gutter="0"/>
    </w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_path)
}

# --- 6. Torture Test 2: Mixed Portrait + Landscape Executive Dashboard (.docx)

#' Build samples/torture_dashboard_mixed.docx
#' Exercises mixed portrait + landscape sections, w:sdt content controls wrapping
#' headings/inline runs/table cells, continuous 2-column section with column break,
#' nested table inside merged cell (gridSpan + vMerge), vertical textDirection (btLr),
#' legacy VML v:imagedata alongside clickable DrawingML image inside w:hyperlink,
#' and header table + footer PAGE of NUMPAGES.
#' @noRd
build_torture_dashboard_mixed_docx <- function(out_path, chart_png) {
  tmp <- tempfile("docx_torture_dash_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # [Content_Types].xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Default Extension="png" ContentType="image/png"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
  <Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/>
  <Override PartName="/word/header1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml"/>
  <Override PartName="/word/footer1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"/>
  <Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  # _rels/.rels
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  # docProps/core.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties"
                   xmlns:dc="http://purl.org/dc/elements/1.1/">
  <dc:title>FY 2026 Executive Analytics Dashboard (Mixed Orientation)</dc:title>
  <dc:creator>Enterprise BI &amp; Strategy</dc:creator>
</cp:coreProperties>', file.path(tmp, "docProps", "core.xml"))

  # word/_rels/document.xml.rels
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings" Target="settings.xml"/>
  <Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/header" Target="header1.xml"/>
  <Relationship Id="rId4" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer" Target="footer1.xml"/>
  <Relationship Id="rId5" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/chart1.png"/>
  <Relationship Id="rId6" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink" Target="https://example.org/bi-dashboard" TargetMode="External"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  dir.create(file.path(tmp, "word", "media"), recursive = TRUE, showWarnings = FALSE)
  file.copy(chart_png, file.path(tmp, "word", "media", "chart1.png"), overwrite = TRUE)

  # word/settings.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:defaultTabStop w:val="720"/>
</w:settings>', file.path(tmp, "word", "settings.xml"))

  # word/styles.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault>
      <w:rPr>
        <w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/>
        <w:sz w:val="21"/>
        <w:color w:val="1F2937"/>
      </w:rPr>
    </w:rPrDefault>
    <w:pPrDefault>
      <w:pPr><w:spacing w:after="100" w:line="252" w:lineRule="auto"/></w:pPr>
    </w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
  <w:style w:type="paragraph" w:styleId="Title">
    <w:name w:val="Title"/><w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:spacing w:before="0" w:after="100"/>
      <w:pBdr><w:bottom w:val="single" w:sz="12" w:space="6" w:color="1F4E79"/></w:pBdr>
    </w:pPr>
    <w:rPr><w:b/><w:sz w:val="36"/><w:color w:val="1F4E79"/></w:rPr>
  </w:style>
  <w:style w:type="paragraph" w:styleId="Heading1">
    <w:name w:val="Heading 1"/><w:basedOn w:val="Normal"/>
    <w:pPr><w:keepNext/><w:spacing w:before="180" w:after="80"/><w:outlineLvl w:val="0"/></w:pPr>
    <w:rPr><w:b/><w:sz w:val="26"/><w:color w:val="1F4E79"/></w:rPr>
  </w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  # word/header1.xml (Header Table)
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:hdr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:tbl>
    <w:tblPr>
      <w:tblW w:w="5000" w:type="pct"/>
      <w:tblBorders>
        <w:top w:val="none"/><w:left w:val="none"/><w:right w:val="none"/>
        <w:insideH w:val="none"/><w:insideV w:val="none"/>
        <w:bottom w:val="single" w:sz="6" w:color="1F4E79"/>
      </w:tblBorders>
    </w:tblPr>
    <w:tblGrid><w:gridCol w:w="5040"/><w:gridCol w:w="5040"/></w:tblGrid>
    <w:tr>
      <w:tc><w:p><w:pPr><w:spacing w:after="40"/></w:pPr>
        <w:r><w:rPr><w:b/><w:sz w:val="18"/><w:color w:val="1F4E79"/></w:rPr><w:t>ENTERPRISE BI DASHBOARD</w:t></w:r>
      </w:p></w:tc>
      <w:tc><w:p><w:pPr><w:jc w:val="right"/><w:spacing w:after="40"/></w:pPr>
        <w:r><w:rPr><w:i/><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>FY 2026 Board Packet — Restricted</w:t></w:r>
      </w:p></w:tc>
    </w:tr>
  </w:tbl>
</w:hdr>', file.path(tmp, "word", "header1.xml"))

  # word/footer1.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:ftr xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:p>
    <w:pPr>
      <w:jc w:val="center"/>
      <w:pBdr><w:top w:val="single" w:sz="4" w:space="3" w:color="D9E1F2"/></w:pBdr>
    </w:pPr>
    <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t xml:space="preserve">Page </w:t></w:r>
    <w:fldSimple w:instr=" PAGE "><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>1</w:t></w:r></w:fldSimple>
    <w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t xml:space="preserve"> of </w:t></w:r>
    <w:fldSimple w:instr=" NUMPAGES "><w:r><w:rPr><w:sz w:val="18"/><w:color w:val="595959"/></w:rPr><w:t>2</w:t></w:r></w:fldSimple>
  </w:p>
</w:ftr>', file.path(tmp, "word", "footer1.xml"))

  # word/document.xml
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
            xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"
            xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
            xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"
            xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"
            xmlns:v="urn:schemas-microsoft-com:vml"
            xmlns:o="urn:schemas-microsoft-com:office:office">
  <w:body>
    <!-- Section 1a: Portrait Cover Header wrapped in w:sdt Content Controls -->
    <w:sdt>
      <w:sdtPr><w:alias w:val="Dashboard Title"/></w:sdtPr>
      <w:sdtContent>
        <w:p>
          <w:pPr><w:pStyle w:val="Title"/></w:pPr>
          <w:r><w:t>FY 2026 Executive Analytics Dashboard</w:t></w:r>
        </w:p>
      </w:sdtContent>
    </w:sdt>

    <w:p>
      <w:r><w:t xml:space="preserve">Reporting Period: </w:t></w:r>
      <w:sdt>
        <w:sdtPr><w:alias w:val="ReportingPeriod"/></w:sdtPr>
        <w:sdtContent>
          <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Q4 FY2026 (Audited Consolidated)</w:t></w:r>
        </w:sdtContent>
      </w:sdt>
      <w:r><w:t xml:space="preserve"> | Click the interactive performance chart below to open the live BI workbook.</w:t></w:r>
    </w:p>

    <!-- Clickable Modern DrawingML Image inside w:hyperlink -->
    <w:p>
      <w:pPr><w:jc w:val="center"/><w:spacing w:before="80" w:after="120"/></w:pPr>
      <w:hyperlink r:id="rId6">
        <w:r>
          <w:drawing>
            <wp:inline distT="0" distB="0" distL="0" distR="0">
              <wp:extent cx="4389120" cy="2194560"/>
              <wp:docPr id="1" name="Interactive BI Revenue Chart" descr="Clickable DrawingML quarterly revenue chart"/>
              <a:graphic>
                <a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">
                  <pic:pic>
                    <pic:nvPicPr>
                      <pic:cNvPr id="1" name="chart1.png"/>
                      <pic:cNvPicPr/>
                    </pic:nvPicPr>
                    <pic:blipFill>
                      <a:blip r:embed="rId5"/>
                      <a:stretch><a:fillRect/></a:stretch>
                    </pic:blipFill>
                    <pic:spPr>
                      <a:xfrm><a:off x="0" y="0"/><a:ext cx="4389120" cy="2194560"/></a:xfrm>
                      <a:prstGeom prst="rect"><a:avLst/></a:prstGeom>
                    </pic:spPr>
                  </pic:pic>
                </a:graphicData>
              </a:graphic>
            </wp:inline>
          </w:drawing>
        </w:r>
      </w:hyperlink>
    </w:p>

    <!-- End Section 1a (single column portrait) -->
    <w:p>
      <w:pPr>
        <w:sectPr>
          <w:headerReference w:type="default" r:id="rId3"/>
          <w:footerReference w:type="default" r:id="rId4"/>
          <w:pgSz w:w="12240" w:h="15840" w:orient="portrait"/>
          <w:pgMar w:top="1080" w:right="1080" w:bottom="1080" w:left="1080" w:header="540" w:footer="540" w:gutter="0"/>
          <w:cols w:space="720"/>
        </w:sectPr>
      </w:pPr>
    </w:p>

    <!-- Section 1b: Continuous 2-Column Executive Highlights on Page 1 -->
    <w:p>
      <w:pPr><w:spacing w:before="40" w:after="60"/></w:pPr>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Column 1: Growth Momentum</w:t></w:r>
    </w:p>
    <w:p>
      <w:r><w:t>Annual Recurring Revenue expanded +24.3% YoY driven by multi-year enterprise platform renewals and zero-churn clinical telemetry deployments across North America and EMEA.</w:t></w:r>
      <w:r><w:br w:type="column"/></w:r>
    </w:p>
    <w:p>
      <w:pPr><w:spacing w:before="40" w:after="60"/></w:pPr>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Column 2: Operating Efficiency</w:t></w:r>
    </w:p>
    <w:p>
      <w:r><w:t>Gross margin reached 81.6% (+310 bps YoY) while cloud compute cost per million document conversions declined by 42% following pure-engine vectorization.</w:t></w:r>
    </w:p>

    <!-- End Section 1b (continuous 2-column portrait) -> next section starts Landscape Page 2 -->
    <w:p>
      <w:pPr>
        <w:sectPr>
          <w:headerReference w:type="default" r:id="rId3"/>
          <w:footerReference w:type="default" r:id="rId4"/>
          <w:type w:val="continuous"/>
          <w:pgSz w:w="12240" w:h="15840" w:orient="portrait"/>
          <w:pgMar w:top="1080" w:right="1080" w:bottom="1080" w:left="1080" w:header="540" w:footer="540" w:gutter="0"/>
          <w:cols w:num="2" w:space="432"/>
        </w:sectPr>
      </w:pPr>
    </w:p>

    <!-- Section 2: Landscape Page 2 Wide KPI Matrix + Legacy VML Image -->
    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:t>Landscape Q4 KPI Matrix (Vertical Text, SDT Cell &amp; Nested Sub-Table)</w:t></w:r>
    </w:p>

    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="14112" w:type="dxa"/>
        <w:tblLayout w:type="fixed"/>
        <w:tblBorders>
          <w:top w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:bottom w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:left w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:right w:val="single" w:sz="8" w:color="1F4E79"/>
          <w:insideH w:val="single" w:sz="4" w:color="B4C6E7"/>
          <w:insideV w:val="single" w:sz="4" w:color="B4C6E7"/>
        </w:tblBorders>
        <w:tblCellMar>
          <w:top w:w="80" w:type="dxa"/><w:bottom w:w="80" w:type="dxa"/>
          <w:left w:w="120" w:type="dxa"/><w:right w:w="120" w:type="dxa"/>
        </w:tblCellMar>
      </w:tblPr>
      <w:tblGrid>
        <w:gridCol w:w="1080"/><w:gridCol w:w="3032"/><w:gridCol w:w="5000"/><w:gridCol w:w="5000"/>
      </w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/><w:trHeight w:val="400" w:hRule="atLeast"/></w:trPr>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="center"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Band</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>KPI Domain</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:gridSpan w:val="2"/><w:shd w:val="clear" w:fill="1F4E79"/><w:vAlign w:val="center"/></w:tcPr>
          <w:p><w:pPr><w:jc w:val="center"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Consolidated Performance Breakdown</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc>
          <w:tcPr>
            <w:vMerge w:val="restart"/>
            <w:textDirection w:val="btLr"/>
            <w:vAlign w:val="center"/>
            <w:shd w:val="clear" w:fill="1F4E79"/>
          </w:tcPr>
          <w:p><w:pPr><w:jc w:val="center"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="FFFFFF"/></w:rPr><w:t>Q4 METRICS</w:t></w:r></w:p>
        </w:tc>
        <!-- SDT Content Control wrapping a w:tc table cell -->
        <w:sdt>
          <w:sdtPr><w:alias w:val="PrimaryKPIDomain"/></w:sdtPr>
          <w:sdtContent>
            <w:tc><w:tcPr><w:shd w:val="clear" w:fill="EEF5FC"/><w:vAlign w:val="center"/></w:tcPr>
              <w:p><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Revenue &amp; Retention (SDT Cell)</w:t></w:r></w:p>
            </w:tc>
          </w:sdtContent>
        </w:sdt>
        <!-- Merged cell (gridSpan=2) containing a Nested Table -->
        <w:tc>
          <w:tcPr><w:gridSpan w:val="2"/></w:tcPr>
          <w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Regional Sub-Metrics (Nested Table Inside Merged Cell):</w:t></w:r></w:p>
          <w:tbl>
            <w:tblPr>
              <w:tblW w:w="9400" w:type="dxa"/>
              <w:tblLayout w:type="fixed"/>
              <w:tblBorders>
                <w:top w:val="single" w:sz="4" w:color="2E75B6"/>
                <w:bottom w:val="single" w:sz="4" w:color="2E75B6"/>
                <w:left w:val="single" w:sz="4" w:color="2E75B6"/>
                <w:right w:val="single" w:sz="4" w:color="2E75B6"/>
                <w:insideH w:val="dotted" w:sz="4" w:color="999999"/>
                <w:insideV w:val="dotted" w:sz="4" w:color="999999"/>
              </w:tblBorders>
              <w:tblCellMar>
                <w:top w:w="60" w:type="dxa"/><w:bottom w:w="60" w:type="dxa"/>
                <w:left w:w="100" w:type="dxa"/><w:right w:w="100" w:type="dxa"/>
              </w:tblCellMar>
            </w:tblPr>
            <w:tblGrid><w:gridCol w:w="3400"/><w:gridCol w:w="3000"/><w:gridCol w:w="3000"/></w:tblGrid>
            <w:tr>
              <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Region</w:t></w:r></w:p></w:tc>
              <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>Net ARR</w:t></w:r></w:p></w:tc>
              <w:tc><w:tcPr><w:shd w:val="clear" w:fill="D9E1F2"/></w:tcPr><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/></w:rPr><w:t>NRR (%)</w:t></w:r></w:p></w:tc>
            </w:tr>
            <w:tr>
              <w:tc><w:p><w:r><w:t>North America</w:t></w:r></w:p></w:tc>
              <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>$76.7M</w:t></w:r></w:p></w:tc>
              <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="38761D"/></w:rPr><w:t>121.4%</w:t></w:r></w:p></w:tc>
            </w:tr>
            <w:tr>
              <w:tc><w:p><w:r><w:t>EMEA &amp; APAC</w:t></w:r></w:p></w:tc>
              <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:t>$42.3M</w:t></w:r></w:p></w:tc>
              <w:tc><w:p><w:pPr><w:jc w:val="right"/></w:pPr><w:r><w:rPr><w:b/><w:color w:val="38761D"/></w:rPr><w:t>118.9%</w:t></w:r></w:p></w:tc>
            </w:tr>
          </w:tbl>
        </w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:tcPr><w:vMerge/><w:shd w:val="clear" w:fill="1F4E79"/></w:tcPr><w:p/></w:tc>
        <w:tc><w:tcPr><w:shd w:val="clear" w:fill="EEF5FC"/></w:tcPr><w:p><w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Platform Reliability</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>Availability SLA: 99.992% across 3 active regions</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>Median Conversion Time: 18.4 ms (zero external binaries)</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>

    <!-- Legacy VML Embedded Chart Image (<w:pict><v:shape><v:imagedata r:id="rId5"/>) -->
    <w:p>
      <w:pPr><w:spacing w:before="140" w:after="40"/></w:pPr>
      <w:r><w:rPr><w:b/><w:color w:val="1F4E79"/></w:rPr><w:t>Legacy VML Archive Snapshot (v:imagedata):</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr><w:jc w:val="center"/></w:pPr>
      <w:r>
        <w:pict>
          <v:shape id="_x0000_i1025" type="#_x0000_t75" style="width:320pt;height:160pt" alt="Legacy VML Revenue Snapshot">
            <v:imagedata r:id="rId5" o:title="Legacy VML Revenue Snapshot"/>
          </v:shape>
        </w:pict>
      </w:r>
    </w:p>

    <w:sectPr>
      <w:headerReference w:type="default" r:id="rId3"/>
      <w:footerReference w:type="default" r:id="rId4"/>
      <w:type w:val="nextPage"/>
      <w:pgSz w:w="15840" w:h="12240" w:orient="landscape"/>
      <w:pgMar w:top="864" w:right="864" w:bottom="864" w:left="864" w:header="432" w:footer="432" w:gutter="0"/>
    </w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_path)
}

# --- 7. Torture Test 3: Complex RTF 1.9 Document (.rtf) ----------------------

#' Build samples/torture_complex.rtf
#' Exercises stylesheet with \sbasedonN inheritance, nested RTF table (\itap2,
#' \nestcell, \nestrow, \*\nesttableprops) with \*\nonesttables suppression guard,
#' RTF callout shape textbox (\shp/\*\shpinst/\shptxt), UTF-16 surrogate pair emoji
#' + CP1252 smart quotes/em-dash, RTF tracked deletion (\deleted), \box paragraph
#' border, RTL paragraph (\rtlpar), justified paragraph (\qj), HYPERLINK field,
#' and \shppict / \nonshppict image deduplication.
#' @noRd
build_torture_complex_rtf <- function(out_path, chart_png) {
  img_hex <- file_to_hex_string(chart_png)

  rtf <- paste0(
    "{\\rtf1\\ansi\\ansicpg1252\\deff0\\uc1\n",
    "{\\fonttbl",
      "{\\f0\\fswiss\\fcharset0 Calibri;}",
      "{\\f1\\froman\\fcharset0 Georgia;}",
      "{\\f2\\fmodern\\fcharset0 Courier New;}",
    "}\n",
    "{\\colortbl;",
      "\\red31\\green78\\blue121;",   # 1: #1F4E79 (Navy)
      "\\red255\\green255\\blue255;", # 2: #FFFFFF (White)
      "\\red217\\green225\\blue242;", # 3: #D9E1F2 (Light Blue)
      "\\red244\\green247\\blue251;", # 4: #F4F7FB (Ice Tint)
      "\\red192\\green0\\blue0;",     # 5: #C00000 (Crimson)
      "\\red56\\green118\\blue29;",   # 6: #38761D (Green)
      "\\red26\\green26\\blue26;",    # 7: #1A1A1A (Charcoal)
      "\\red89\\green89\\blue89;",    # 8: #595959 (Muted Gray)
    "}\n",
    # Full stylesheet with \sbasedon0 inheritance
    "{\\stylesheet",
      "{\\s0\\ql\\f0\\fs22\\cf7\\sa120\\sl264\\slmult1 Normal;}",
      "{\\s1\\sbasedon0\\outlinelevel0\\ql\\sb220\\sa100\\b\\fs30\\cf1 Heading 1;}",
      "{\\s2\\sbasedon0\\ql\\li480\\ri240\\sb80\\sa120\\i\\cf1 Callout;}",
    "}\n",
    "{\\info{\\title Complex RTF 1.9 Torture Benchmark}{\\author word2html Verification Suite}}\n",
    "\\paperw12240\\paperh15840\\margl1440\\margr1440\\margt1440\\margb1440\\headery720\\footery720\n",
    "{\\header\\pard\\qr\\f0\\fs18\\i\\cf8 RTF 1.9 Torture Benchmark \\'97 Native Word Specification\\par}\n",
    "{\\footer\\pard\\qc\\f0\\fs18\\cf8 Page {\\field{\\*\\fldinst PAGE}{\\fldrslt 1}} of {\\field{\\*\\fldinst NUMPAGES}{\\fldrslt 1}}\\par}\n",

    # Heading 1 via \s1 (inherits font from \s0)
    "\\pard\\s1 Complex RTF 1.9 Torture Benchmark\\par\n",

    # Callout paragraph via \s2 (inherits font/size from \s0, adds indent & navy italic)
    "\\pard\\s2 Inherited Callout Style (\\f2\\fs20 \\\\s2 \\\\sbasedon0\\f0\\fs22 ): ",
    "Verified release status \\u-10179?\\u-8576? \\u9989? \\'97 \\'93Zero External Parsers\\'94 per the ",
    "{\\field{\\*\\fldinst HYPERLINK \"https://example.org/rtf-spec\"}{\\fldrslt {\\cf1\\ul RTF 1.9 Specification}}}.\\par\n",

    # Justified paragraph with RTF Tracked Deletion (\deleted) + CP1252 smart quotes
    "\\pard\\s0\\qj ",
    "This justified compliance paragraph exercises native RTF revision filtering: ",
    "{\\deleted DELETED_RTF_TEXT_HIDDEN}",
    "only accepted final clauses appear here, preserving CP1252 typography (\\'91single quotes\\'92, ",
    "\\'93double quotes\\'94, and em-dash\\'97without mojibake) alongside supplementary-plane UTF-16 ",
    "surrogate pairs (\\u-10179?\\u-8576? Launch Verified \\u9989?).\\par\n",

    # RTL paragraph (\rtlpar)
    "\\pard\\s0\\rtlpar\\qr\\sb60\\sa100 ",
    "{\\b\\cf1 \\u1605?\\u1585?\\u1580?\\u1593? \\u1575?\\u1604?\\u1578?\\u1602?\\u1585?\\u1610?\\u1585?: RTF-2026-RTL}\\par\n",

    # 4-sided \box paragraph border
    "\\pard\\s0\\ql\\box\\brdrs\\brdrw15\\brdrcf1\\brsp80\\cbpat4\\sb80\\sa120 ",
    "{\\b\\cf1 BOXED NOTICE (\\\\box):} Four-sided RTF paragraph border with pale ice shading and 4pt border spacing.\\par\n",

    # RTF Callout Shape Textbox ({\shp{\*\shpinst ... {\shptxt ...}}})
    "{\\shp{\\*\\shpinst\\shpleft0\\shpright8000\\shptop0\\shpbottom1200",
      "{\\sp{\\sn fillColor}{\\sv 16250871}}",
      "{\\sp{\\sn lineColor}{\\sv 12874308}}",
      "{\\shptxt\\pard\\ql\\f0\\fs20\\sb0\\sa0 ",
        "{\\b\\cf1 RTF Shape Callout Box:} Embedded vector textbox inside {\\f2\\fs18 \\\\shpinst} ",
        "with BGR fillColor (16250871) and Office Blue lineColor (12874308).\\par}",
    "}}\n",

    # Section Heading for Nested Table
    "\\pard\\s1 1. Nested RTF Table (\\\\itap2 / \\\\nestcell / \\\\nestrow)\\par\n",

    # Outer Table Row 1: Header
    "\\trowd\\trhdr\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw15\\brdrcf1\\trbrdrb\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw15\\brdrcf1\\trbrdrr\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clvertalc\\clcbpat1\\cellx2800\\clvertalc\\clcbpat1\\cellx9360\n",
    "\\pard\\intbl\\itap1\\ql{\\f0\\fs20\\b\\cf2 Subsystem}\\cell\n",
    "\\pard\\intbl\\itap1\\ql{\\f0\\fs20\\b\\cf2 Telemetry Matrix (With Embedded Nested Table)}\\cell\\row\n",

    # Outer Table Row 2: Col 2 contains a nested 2x2 table + \*\nonesttables fallback guard
    "\\trowd\\trpaddt80\\trpaddb80\\trpaddl120\\trpaddr120",
    "\\trbrdrt\\brdrs\\brdrw10\\brdrcf3\\trbrdrb\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrl\\brdrs\\brdrw15\\brdrcf1\\trbrdrr\\brdrs\\brdrw15\\brdrcf1",
    "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
    "\\clvertalc\\clcbpat4\\cellx2800\\cellx9360\n",
    "\\pard\\intbl\\itap1\\ql{\\f0\\fs20\\b Parser Engine}\\cell\n",
    "\\pard\\intbl\\itap1\\ql{\\f0\\fs20 Live benchmark telemetry (nested RTF sub-table below):}\\par\n",
    # Inner nested table row 1
    "\\pard\\intbl\\itap2\\ql{\\f0\\fs19\\b\\cf1 Metric}\\nestcell\n",
    "\\pard\\intbl\\itap2\\qr{\\f0\\fs19\\b\\cf1 Measured}\\nestcell\n",
    "{\\*\\nesttableprops\\trowd\\trpaddt60\\trpaddb60\\trpaddl100\\trpaddr100",
      "\\trbrdrt\\brdrs\\brdrw10\\brdrcf1\\trbrdrb\\brdrs\\brdrw10\\brdrcf1",
      "\\trbrdrl\\brdrs\\brdrw10\\brdrcf1\\trbrdrr\\brdrs\\brdrw10\\brdrcf1",
      "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
      "\\clcbpat3\\cellx3000\\clcbpat3\\cellx6000\\nestrow}\n",
    # Inner nested table row 2
    "\\pard\\intbl\\itap2\\ql{\\f0\\fs19 P99 Parse Latency}\\nestcell\n",
    "\\pard\\intbl\\itap2\\qr{\\f0\\fs19\\b\\cf6 14.2 ms}\\nestcell\n",
    "{\\*\\nesttableprops\\trowd\\trpaddt60\\trpaddb60\\trpaddl100\\trpaddr100",
      "\\trbrdrt\\brdrs\\brdrw10\\brdrcf3\\trbrdrb\\brdrs\\brdrw10\\brdrcf1",
      "\\trbrdrl\\brdrs\\brdrw10\\brdrcf1\\trbrdrr\\brdrs\\brdrw10\\brdrcf1",
      "\\trbrdrh\\brdrs\\brdrw10\\brdrcf3\\trbrdrv\\brdrs\\brdrw10\\brdrcf3",
      "\\clcbpat4\\cellx3000\\clcbpat4\\cellx6000\\nestrow}\n",
    # Nonesttables fallback guard (MUST be suppressed)
    "{\\*\\nonesttables {\\par NONESTTABLES_DUPLICATE_GUARD\\par}}\n",
    "\\pard\\intbl\\itap1\\cell\\row\n",

    # Embedded PNG image with \shppict + \nonshppict dedup check
    "\\pard\\s1 2. Embedded PNG Figure (\\\\shppict / \\\\nonshppict Deduplication)\\par\n",
    "\\pard\\s0\\qc\\sb60\\sa120",
    "{\\shppict{\\pict\\pngblip\\picwgoal6480\\pichgoal3240 ", img_hex, "}}",
    "{\\nonshppict{\\pict\\pngblip\\picwgoal6480\\pichgoal3240 ", img_hex, "}}",
    "\\par\n",
    "}"
  )

  write_utf8_file(rtf, out_path)
  invisible(out_path)
}

#' Build all sample DOCX and RTF documents in `samples_dir`
#'
#' @param samples_dir Output directory (defaults to `"samples"`).
#' @return Named character vector of generated sample document paths.
#' @export
build_sample_documents <- function(samples_dir = "samples") {
  dir.create(samples_dir, recursive = TRUE, showWarnings = FALSE)
  chart_png <- file.path(tempdir(), "word2html_sample_chart.png")
  create_sample_chart_png(chart_png)

  p1 <- file.path(samples_dir, "executive_report.docx")
  p2 <- file.path(samples_dir, "technical_spec.docx")
  p3 <- file.path(samples_dir, "clinical_memo.rtf")
  p4 <- file.path(samples_dir, "parity_benchmark.docx")
  p5 <- file.path(samples_dir, "parity_benchmark.rtf")
  p6 <- file.path(samples_dir, "torture_redline_contract.docx")
  p7 <- file.path(samples_dir, "torture_dashboard_mixed.docx")
  p8 <- file.path(samples_dir, "torture_complex.rtf")

  build_executive_report_docx(p1, chart_png)
  build_technical_spec_docx(p2)
  build_clinical_memo_rtf(p3, chart_png)
  build_parity_pair(p4, p5)
  build_torture_redline_contract_docx(p6)
  build_torture_dashboard_mixed_docx(p7, chart_png)
  build_torture_complex_rtf(p8, chart_png)

  c(
    executive_report         = p1,
    technical_spec           = p2,
    clinical_memo            = p3,
    parity_docx              = p4,
    parity_rtf               = p5,
    torture_redline_contract = p6,
    torture_dashboard_mixed  = p7,
    torture_complex          = p8
  )
}
