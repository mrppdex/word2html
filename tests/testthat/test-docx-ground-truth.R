test_that("DOCX executive_report matches exact Word ground-truth specification", {
  res <- doc_to_html(SAMPLE_PATHS[["executive_report"]])
  expect_s3_class(res, "word2html_result")
  expect_equal(res$meta$format, "docx")

  # 1. Page geometry & margins (US Letter, 1in = 72pt margins, 2 explicit pages)
  expect_equal(res$meta$page_count, 2L)
  expect_equal(res$meta$page_size_pt$width, 612, tolerance = 0.05)
  expect_equal(res$meta$page_size_pt$height, 792, tolerance = 0.05)
  expect_equal(res$meta$page_size_pt$orientation, "portrait")
  expect_equal(res$meta$margins_pt$top, 72, tolerance = 0.05)
  expect_equal(res$meta$margins_pt$right, 72, tolerance = 0.05)
  expect_equal(res$meta$margins_pt$bottom, 72, tolerance = 0.05)
  expect_equal(res$meta$margins_pt$left, 72, tolerance = 0.05)

  # Parse rendered HTML using our own pure-R XML/HTML inspection & regex checks
  html <- res$html
  expect_true(grepl('data-page="1"[^>]*style="[^"]*width: 612pt; min-height: 792pt; padding-top: 72pt; padding-right: 72pt; padding-bottom: 72pt; padding-left: 72pt', html))
  expect_true(grepl('data-page="2"', html, fixed = TRUE))

  # 2. Fonts & Theme resolution
  expect_true(all(c("Calibri", "Calibri Light") %in% res$meta$fonts_used))
  expect_true(grepl("font-family: 'Calibri Light'", html, fixed = TRUE))
  expect_true(grepl("font-family: 'Calibri'", html, fixed = TRUE))

  # 3. Inline formatting ground truth: bold navy, yellow highlight, superscript, subscript, strikethrough crimson, double underline, hyperlink
  expect_true(grepl("color: #1F4E79", html, fixed = TRUE))
  expect_true(grepl("background-color: #FFFF00", html, fixed = TRUE))
  expect_true(grepl("vertical-align: super", html, fixed = TRUE))
  expect_true(grepl("vertical-align: sub", html, fixed = TRUE))
  expect_true(grepl("text-decoration-line: line-through", html, fixed = TRUE))
  expect_true(grepl("color: #C00000", html, fixed = TRUE))
  expect_true(grepl("text-decoration-line: underline; text-decoration-style: double", html, fixed = TRUE))
  expect_true(grepl('href="https://www.r-project.org/"', html, fixed = TRUE))

  # 4. Complex table ground truth (7 rows x 5 cols, colspan=2, rowspan=2, exact col widths, conditional header shading)
  expect_equal(res$meta$tables_count, 1L)
  tbl_ast <- NULL
  for (blk in res$ast$pages[[1L]]$blocks) {
    if (identical(blk$type, "table")) { tbl_ast <- blk; break }
  }
  expect_false(is.null(tbl_ast))
  expect_equal(tbl_ast$rows_count, 7L)
  expect_equal(tbl_ast$cols_count, 5L)
  expect_equal(tbl_ast$col_widths_pt, c(90, 120, 86, 86, 86), tolerance = 0.05)

  # Header colspan = 2
  expect_equal(tbl_ast$rows[[1L]]$cells[[3L]]$colspan, 2L)
  expect_equal(tbl_ast$rows[[1L]]$cells[[1L]]$bg, "#1F4E79")
  # Vertical merge rowspan = 2 on rows 3 and 5
  expect_equal(tbl_ast$rows[[3L]]$cells[[1L]]$rowspan, 2L)
  expect_equal(tbl_ast$rows[[5L]]$cells[[1L]]$rowspan, 2L)
  # Total row colspan = 2 and double top border
  expect_equal(tbl_ast$rows[[7L]]$cells[[1L]]$colspan, 2L)
  expect_equal(tbl_ast$rows[[7L]]$cells[[1L]]$bg, "#E2EFDA")
  expect_true(grepl("double #1F4E79", tbl_ast$rows[[7L]]$cells[[1L]]$borders$top, fixed = TRUE))

  # Verify HTML table attributes
  expect_true(grepl('colspan="2"', html, fixed = TRUE))
  expect_true(grepl('rowspan="2"', html, fixed = TRUE))
  expect_true(grepl('<col style="width: 90pt;" /><col style="width: 120pt;" /><col style="width: 86pt;" />', html, fixed = TRUE))

  # 5. Multi-level bullet & numbered lists
  expect_true(grepl('data-list-marker="\u2022"', html, fixed = TRUE))
  expect_true(grepl('data-list-marker="1."', html, fixed = TRUE))
  expect_true(grepl('data-list-marker="a)"', html, fixed = TRUE))
  expect_true(grepl('data-list-marker="b)"', html, fixed = TRUE))
  expect_true(grepl('data-list-marker="2."', html, fixed = TRUE))

  # 6. Headers, dynamic PAGE/NUMPAGES footers, footnotes, embedded PNG image
  expect_true(grepl("CONFIDENTIAL", html, fixed = TRUE))
  expect_true(grepl("Page </span><span[^>]*>1</span><span[^>]*> of </span><span[^>]*>2</span>", html))
  expect_true(grepl("Page </span><span[^>]*>2</span><span[^>]*> of </span><span[^>]*>2</span>", html))
  expect_true(grepl("unaudited GAAP estimates", html, fixed = TRUE))
  expect_equal(res$meta$images_count, 1L)
  expect_true(grepl("data:image/png;base64,", html, fixed = TRUE))
  expect_equal(res$ast$images[[1L]]$width_pt, 420, tolerance = 0.1)
  expect_equal(res$ast$images[[1L]]$height_pt, 210, tolerance = 0.1)
})

test_that("DOCX technical_spec matches landscape geometry, callout box, monospace, and nested table", {
  res <- doc_to_html(SAMPLE_PATHS[["technical_spec"]])
  expect_equal(res$meta$page_size_pt$width, 792, tolerance = 0.05)
  expect_equal(res$meta$page_size_pt$height, 612, tolerance = 0.05)
  expect_equal(res$meta$page_size_pt$orientation, "landscape")
  expect_equal(res$meta$margins_pt$top, 43.2, tolerance = 0.05)
  expect_equal(res$meta$tables_count, 2L) # outer table + nested table
  expect_true(all(c("Arial", "Courier New") %in% res$meta$fonts_used))
  expect_true(grepl("border-left: 3pt solid #0B5394", res$html, fixed = TRUE))
  expect_true(grepl("background-color: #EEF5FC", res$html, fixed = TRUE))
  expect_true(grepl("1 inch = 914,400 EMU", res$html, fixed = TRUE))
  expect_true(grepl("dashed #666666", res$html, fixed = TRUE))
})

test_that("DOCX AutoFit table prevents mid-word breaks, ignores tblHeader=0 and pPr/rPr bold leak", {
  tmp <- tempfile("docx_autofit_")
  dir.create(tmp, recursive = TRUE)
  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(tmp, out_docx), recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:sz w:val="22"/></w:rPr></w:rPrDefault>
    <w:pPrDefault><w:pPr><w:spacing w:after="160" w:line="259" w:lineRule="auto"/></w:pPr></w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  # Replicates exact real-world Word AutoFit table:
  # - no w:tblLayout (Word default = autofit), w:tblW type="auto"
  # - tight gridCol/tcW hints (1350, 1080, 900 twips)
  # - row 1 has w:tblHeader (bold header), body rows have w:tblHeader w:val="0" and pPr/rPr/b (paragraph mark bold)
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="0" w:type="auto"/>
        <w:tblBorders>
          <w:top w:val="single" w:sz="4" w:color="000000"/><w:bottom w:val="single" w:sz="4" w:color="000000"/>
          <w:left w:val="single" w:sz="4" w:color="000000"/><w:right w:val="single" w:sz="4" w:color="000000"/>
          <w:insideH w:val="single" w:sz="4" w:color="000000"/><w:insideV w:val="single" w:sz="4" w:color="000000"/>
        </w:tblBorders>
      </w:tblPr>
      <w:tblGrid><w:gridCol w:w="1350"/><w:gridCol w:w="1080"/><w:gridCol w:w="900"/></w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/></w:trPr>
        <w:tc><w:tcPr><w:tcW w:w="1350" w:type="dxa"/></w:tcPr><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Screen Reader</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="1080" w:type="dxa"/></w:tcPr><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Responses</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="900" w:type="dxa"/></w:tcPr><w:p><w:r><w:rPr><w:b/></w:rPr><w:t>Share</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr><w:tblHeader w:val="0"/></w:trPr>
        <w:tc><w:tcPr><w:tcW w:w="1350" w:type="dxa"/></w:tcPr><w:p><w:pPr><w:rPr><w:b/></w:rPr></w:pPr><w:r><w:t>Window-Eyes</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="1080" w:type="dxa"/></w:tcPr><w:p><w:pPr><w:rPr><w:b/></w:rPr></w:pPr><w:r><w:t>214</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="900" w:type="dxa"/></w:tcPr><w:p><w:pPr><w:rPr><w:b/></w:rPr></w:pPr><w:r><w:t>12%</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr><w:tblHeader w:val="false"/></w:trPr>
        <w:tc><w:tcPr><w:tcW w:w="1350" w:type="dxa"/></w:tcPr><w:p><w:r><w:t>System Access</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="1080" w:type="dxa"/></w:tcPr><w:p><w:r><w:t>181</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcW w:w="900" w:type="dxa"/></w:tcPr><w:p><w:r><w:t>10%</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  # 1. AutoFit table uses table-layout: auto & word2html-tbl-autofit (never forced fixed)
  expect_true(grepl("word2html-tbl-autofit", res$html, fixed = TRUE))
  expect_true(grepl("table-layout: auto", res$html, fixed = TRUE))
  expect_true(grepl("overflow-wrap: normal", res$css, fixed = TRUE))

  # 2. Only row 1 is header (tblHeader w:val="0" / "false" are body <td>, not <th>!)
  tbl <- res$ast$pages[[1L]]$blocks[[1L]]
  expect_true(tbl$rows[[1L]]$is_header)
  expect_false(tbl$rows[[2L]]$is_header)
  expect_false(tbl$rows[[3L]]$is_header)

  # 3. Paragraph-mark <w:pPr><w:rPr><w:b/></w:rPr></w:pPr> must NOT bold body cell runs
  expect_false(grepl('font-weight: 700[^>]*>Window-Eyes', res$html))
  expect_false(grepl('font-weight: 700[^>]*>214', res$html))
  expect_true(grepl('font-weight: 700[^>]*>Screen Reader', res$html))

  # 4. Table cell paragraphs suppress docDefaults 8pt space_after_pt -> margin-bottom: 0pt
  expect_true(grepl('margin-bottom: 0pt[^>]*><span[^>]*>Window-Eyes', res$html))

  # 5. Metric-calibrated Calibri fallback @font-face is present
  expect_true(grepl("CalibriMetricFallback", res$css, fixed = TRUE))
})

test_that("DOCX table left-margin alignment (tblInd - cell_left_pad), heading clear:both, and pre-text page break", {
  tmp <- tempfile("docx_align_")
  dir.create(tmp, recursive = TRUE)
  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(tmp, out_docx), recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
  <w:style w:type="paragraph" w:styleId="Heading1"><w:name w:val="Heading 1"/><w:pPr><w:outlineLvl w:val="0"/></w:pPr><w:rPr><w:b/><w:sz w:val="32"/></w:rPr></w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p><w:r><w:t>Intro text on page 1.</w:t></w:r></w:p>
    <w:p>
      <w:pPr><w:pStyle w:val="Heading1"/></w:pPr>
      <w:r><w:br w:type="page"/></w:r>
      <w:r><w:t>Tables</w:t></w:r>
    </w:p>
    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="0" w:type="auto"/>
        <w:tblInd w:w="108" w:type="dxa"/>
      </w:tblPr>
      <w:tblGrid><w:gridCol w:w="1800"/></w:tblGrid>
      <w:tr><w:tc><w:p><w:r><w:t>Flush Border</w:t></w:r></w:p></w:tc></w:tr>
    </w:tbl>
    <w:tbl>
      <w:tblPr>
        <w:tblW w:w="0" w:type="auto"/>
        <w:tblInd w:w="0" w:type="dxa"/>
      </w:tblPr>
      <w:tblGrid><w:gridCol w:w="1800"/></w:tblGrid>
      <w:tr><w:tc><w:p><w:r><w:t>Flush Text</w:t></w:r></w:p></w:tc></w:tr>
    </w:tbl>
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  # 1. Pre-text <w:br w:type="page"/> puts "Tables" on Page 2 (not Page 1!)
  expect_equal(res$meta$page_count, 2L)
  expect_equal(res$ast$pages[[1L]]$blocks[[1L]]$text, "Intro text on page 1.")
  expect_equal(res$ast$pages[[2L]]$blocks[[1L]]$text, "Tables")

  # 2. Heading CSS clears preceding floats so "Tables" is always flush left
  expect_true(grepl("h1.word2html-p,\nh2.word2html-p,\nh3.word2html-p {\n  clear: both;\n}", res$css, fixed = TRUE))

  # 3. Table 1 (tblInd=108 twips = 5.4pt with 5.4pt cell margin -> border at 0pt -> no positive margin-left!)
  expect_false(grepl('margin-left: 5.4pt[^>]*><tbody><tr[^>]*><td[^>]*>.*Flush Border', res$html))

  # 4. Table 2 (tblInd=0 twips with 5.4pt cell margin -> outer border hangs -5.4pt so col-1 text aligns flush!)
  expect_true(grepl('margin-left: -5.4pt', res$html, fixed = TRUE))
})

test_that("DOCX anchored image positionV/distR offsets, continuous 2-col section, and pure page-break paragraph", {
  tmp <- tempfile("docx_cont_")
  dir.create(file.path(tmp, "word", "media"), recursive = TRUE)
  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(tmp, out_docx), recursive = TRUE, force = TRUE), add = TRUE)

  # Create a tiny valid PNG inside word/media/img.png
  create_sample_chart_png(file.path(tmp, "word", "media", "img.png"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Default Extension="png" ContentType="image/png"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId9" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/img.png"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
            xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"
            xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
            xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"
            xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture">
  <w:body>
    <w:p><w:r><w:t>Page 1 body</w:t></w:r></w:p>
    <w:p><w:r><w:br w:type="page"/></w:r></w:p>
    <w:p>
      <w:r><w:drawing>
        <wp:anchor distT="0" distB="0" distL="114300" distR="114300">
          <wp:positionH relativeFrom="column"><wp:posOffset>0</wp:posOffset></wp:positionH>
          <wp:positionV relativeFrom="paragraph"><wp:posOffset>-195580</wp:posOffset></wp:positionV>
          <wp:extent cx="2700655" cy="1329055"/>
          <wp:wrapSquare wrapText="bothSides"/>
          <wp:docPr id="1" name="PieChart" descr="Pie chart"/>
          <a:graphic><a:graphicData><pic:pic><pic:blipFill><a:blip r:embed="rId9"/></pic:blipFill></pic:pic></a:graphicData></a:graphic>
        </wp:anchor>
      </w:drawing></w:r>
      <w:r><w:t>Text aligned beside pie chart.</w:t></w:r>
    </w:p>
    <w:p><w:pPr><w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="720" w:left="1440"/></w:sectPr></w:pPr></w:p>
    <w:p>
      <w:r><w:t>Column 1 text.</w:t></w:r>
      <w:r><w:br w:type="column"/></w:r>
      <w:r><w:t>Column 2 text.</w:t></w:r>
    </w:p>
    <w:sectPr>
      <w:type w:val="continuous"/>
      <w:pgSz w:w="12240" w:h="15840"/>
      <w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/>
      <w:cols w:num="2" w:space="720"/>
    </w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  # 1. Exactly 2 pages (continuous 2-col section stays on Page 2, no fake Page 3!)
  expect_equal(res$meta$page_count, 2L)
  # 2. Pure page-break paragraph did not leave a phantom empty paragraph at top of Page 2
  expect_equal(res$ast$pages[[2L]]$blocks[[1L]]$text, "Text aligned beside pie chart.")
  # 3. Exact DrawingML vertical offset (-195580 EMU = -15.4pt) & distR (114300 EMU = 9pt)
  expect_true(grepl("margin-top: -15.4pt", res$html, fixed = TRUE))
  expect_true(grepl("margin-right: 9pt", res$html, fixed = TRUE))
  # 4. Continuous 2-column section flow & column break on Page 2
  expect_true(grepl('data-cols="2" style="column-count: 2; column-gap: 36pt"', res$html, fixed = TRUE))
  expect_true(grepl('class="word2html-col-break"', res$html, fixed = TRUE))
})

test_that("DOCX honors contextualSpacing, OOXML default 0pt after-spacing, and centered HR cell rules", {
  tmp <- tempfile("docx_ctx_")
  dir.create(tmp, recursive = TRUE)
  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(tmp, out_docx), recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
  <w:style w:type="paragraph" w:styleId="ListItem">
    <w:name w:val="ListItem"/>
    <w:pPr><w:spacing w:before="80" w:after="160"/><w:contextualSpacing/></w:pPr>
  </w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p><w:r><w:t>Tight line 1</w:t></w:r></w:p>
    <w:p><w:r><w:t>Tight line 2</w:t></w:r></w:p>
    <w:p><w:pPr><w:pStyle w:val="ListItem"/></w:pPr><w:r><w:t>Item A</w:t></w:r></w:p>
    <w:p><w:pPr><w:pStyle w:val="ListItem"/></w:pPr><w:r><w:t>Item B</w:t></w:r></w:p>
    <w:tbl>
      <w:tblPr><w:tblW w:w="9360" w:type="dxa"/></w:tblPr>
      <w:tblGrid><w:gridCol w:w="3600"/><w:gridCol w:w="5760"/></w:tblGrid>
      <w:tr>
        <w:tc><w:tcPr><w:vAlign w:val="center"/></w:tcPr><w:p><w:r><w:rPr><w:b/><w:sz w:val="28"/></w:rPr><w:t>EDUCATIONAL BACKGROUND</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:vAlign w:val="center"/></w:tcPr><w:p><w:pPr><w:pBdr><w:top w:val="single" w:sz="12" w:color="000000"/></w:pBdr></w:pPr></w:p></w:tc>
      </w:tr>
    </w:tbl>
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  # 1. Omitted docDefaults spacing defaults to 0pt after & 1.0x line (240), not hardcoded 8pt / 259
  b1 <- res$ast$pages[[1L]]$blocks[[1L]]
  expect_equal(b1$ppr$space_after_pt, 0)
  expect_equal(b1$ppr$line_val, 240)

  # 2. contextualSpacing suppresses after-spacing on Item A and before-spacing on Item B
  item_a <- res$ast$pages[[1L]]$blocks[[3L]]
  item_b <- res$ast$pages[[1L]]$blocks[[4L]]
  expect_equal(item_a$ppr$space_after_pt, 0)
  expect_equal(item_b$ppr$space_before_pt, 0)
  expect_equal(item_b$ppr$space_after_pt, 8) # last item keeps its after-spacing!

  # 3. Empty border-carrier paragraph inside vAlign=center cell collapses to 0pt height for true vertical centering
  expect_true(grepl("word2html-hr-p", res$html, fixed = TRUE))
  expect_true(grepl("height: 0pt; line-height: 0; font-size: 0pt", res$html, fixed = TRUE))
})

test_that("DOCX justified space compression, run-matched paragraph strut font-size, and rowspan-adjacent td height", {
  tmp <- tempfile("docx_cv_")
  dir.create(tmp, recursive = TRUE)
  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(tmp, out_docx), recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal">
    <w:name w:val="Normal"/>
    <w:rPr><w:sz w:val="24"/></w:rPr>
  </w:style>
</w:styles>', file.path(tmp, "word", "styles.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p>
      <w:pPr><w:jc w:val="both"/></w:pPr>
      <w:r><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:sz w:val="22"/></w:rPr><w:t>Justified 11pt text inside 12pt Normal style.</w:t></w:r>
    </w:p>
    <w:tbl>
      <w:tblPr><w:tblW w:w="5000" w:type="pct"/></w:tblPr>
      <w:tblGrid><w:gridCol w:w="4400"/><w:gridCol w:w="5600"/></w:tblGrid>
      <w:tr>
        <w:trPr><w:trHeight w:val="342"/></w:trPr>
        <w:tc><w:tcPr><w:vMerge w:val="restart"/><w:vAlign w:val="center"/></w:tcPr><w:p><w:r><w:rPr><w:b/><w:sz w:val="28"/></w:rPr><w:t>EDUCATIONAL BACKGROUND</w:t></w:r></w:p></w:tc>
        <w:tc><w:tcPr><w:tcBorders><w:bottom w:val="single" w:sz="12" w:color="000000"/></w:tcBorders></w:tcPr><w:p><w:pPr><w:rPr><w:sz w:val="8"/></w:rPr></w:pPr></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr><w:trHeight w:val="210"/></w:trPr>
        <w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p/></w:tc>
        <w:tc><w:tcPr><w:tcBorders><w:top w:val="single" w:sz="12" w:color="000000"/></w:tcBorders></w:tcPr><w:p><w:pPr><w:rPr><w:sz w:val="8"/></w:rPr></w:pPr></w:p></w:tc>
      </w:tr>
    </w:tbl>
    <w:sectPr><w:pgSz w:w="11909" w:h="16834"/><w:pgMar w:top="864" w:right="864" w:bottom="864" w:left="864"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  # 1. Justified paragraph includes Word-matching word-spacing compression
  expect_true(grepl("text-align: justify; word-spacing: -0.025em", res$html, fixed = TRUE))
  # 2. Paragraph <p> uses actual run size (11pt), not inflated Normal default (12pt)
  expect_true(grepl('font-size: 11pt"><span[^>]*>Justified 11pt text', res$html))
  # 3. Non-rowspan cells receive explicit trHeight (17.1pt and 10.5pt) directly on <td>
  expect_true(grepl("vertical-align: top; height: 17.1pt", res$html, fixed = TRUE))
  expect_true(grepl("vertical-align: top; height: 10.5pt", res$html, fixed = TRUE))
})

test_that("DOCX Word tab-stop grid snapping aligns trailing dates on one line without overflow", {
  tmp <- tempfile("docx_tabs_")
  dir.create(tmp, recursive = TRUE)
  out_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(tmp, out_docx), recursive = TRUE, force = TRUE), add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings" Target="settings.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:defaultTabStop w:val="720"/>
</w:settings>', file.path(tmp, "word", "settings.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p>
      <w:r><w:t>University College Dublin, Dublin, Ireland</w:t></w:r>
      <w:r><w:tab/><w:tab/><w:tab/><w:tab/><w:tab/><w:tab/></w:r>
      <w:r><w:t>2019 &#8211; 2021</w:t></w:r>
    </w:p>
    <w:p>
      <w:r><w:t>Dublin Institute of Technology, Dublin, Ireland</w:t></w:r>
      <w:r><w:tab/><w:tab/><w:tab/><w:tab/><w:tab/><w:tab/></w:r>
      <w:r><w:t>2017 &#8211; 2019</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr><w:tabs><w:tab w:val="right" w:pos="9360" w:leader="dot"/></w:tabs></w:pPr>
      <w:r><w:t>GCP Essential Guidelines</w:t></w:r>
      <w:r><w:tab/></w:r>
      <w:r><w:t>2021</w:t></w:r>
    </w:p>
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  # 1. Tabs must NOT embed literal \t characters or flat min-width: 36pt
  expect_false(grepl(">\t</span>", res$html, fixed = TRUE))
  expect_false(grepl("min-width: 36pt", res$html, fixed = TRUE))
  # 2. Paragraphs carry data-has-tabs & defaultTabStop metadata + client-side layout solver
  expect_true(grepl('data-has-tabs="1" data-default-tab-pt="36"', res$html, fixed = TRUE))
  expect_true(grepl('data-tabs="468:right:dot"', res$html, fixed = TRUE))
  expect_true(grepl("layoutTabs", res$html, fixed = TRUE))

  # 3. First tab after text snaps to next 36pt grid line (strictly < 36pt, not fixed 36pt!)
  m <- regmatches(res$html, gregexpr('<span class="word2html-tab" style="width: ([0-9.]+)pt;">', res$html, perl = TRUE))[[1L]]
  widths <- as.numeric(sub('^.*width: ([0-9.]+)pt.*$', '\\1', m))
  expect_true(widths[1L] < 36)
  expect_true(widths[7L] < 36)
})

test_that("DOCX honors lastRenderedPageBreak (para, mid-run, and inside tbl) without blank pages", {
  tmp <- tempfile("docx_soft_pb_")
  dir.create(tmp, recursive = TRUE)
  out_docx <- tempfile("docx_soft_pb_", fileext = ".docx")
  on.exit({ unlink(tmp, recursive = TRUE, force = TRUE); unlink(out_docx, force = TRUE) }, add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
  <Override PartName="/word/numbering.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml"/>
</Types>', file.path(tmp, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:numbering xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:abstractNum w:abstractNumId="1">
    <w:lvl w:ilvl="0"><w:start w:val="1"/><w:numFmt w:val="decimal"/><w:lvlText w:val="%1."/></w:lvl>
  </w:abstractNum>
  <w:num w:numId="1"><w:abstractNumId w:val="1"/></w:num>
</w:numbering>', file.path(tmp, "word", "numbering.xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/numbering" Target="numbering.xml"/>
</Relationships>', file.path(tmp, "word", "_rels", "document.xml.rels"))

  # 1. Paragraph breaks:
  # - Page 1: P1_START + numbered list item split mid-run by <w:lastRenderedPageBreak/>
  # - Page 2: continuation of numbered item (must NOT repeat list marker or firstLine indent)
  #           + hard <w:br w:type="page"/>
  # - Page 3: starts with redundant <w:lastRenderedPageBreak/> (must NOT create a blank Page 3!)
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:p><w:r><w:t>P1_START</w:t></w:r></w:p>
    <w:p>
      <w:pPr>
        <w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr>
        <w:ind w:left="360" w:firstLine="360"/>
      </w:pPr>
      <w:r><w:t>SPLIT_BEFORE</w:t><w:lastRenderedPageBreak/><w:t>SPLIT_AFTER</w:t></w:r>
    </w:p>
    <w:p><w:r><w:br w:type="page"/></w:r></w:p>
    <w:p><w:r><w:lastRenderedPageBreak/><w:t>P3_AFTER_HARD_AND_SOFT</w:t></w:r></w:p>
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp, "word", "document.xml"))

  pack_docx_dir(tmp, out_docx)
  res <- doc_to_html(out_docx)

  expect_equal(res$meta$page_count, 3L)
  expect_true(grepl("P1_START", res$ast$pages[[1L]]$blocks[[1L]]$text, fixed = TRUE))
  expect_true(grepl("SPLIT_BEFORE", res$ast$pages[[1L]]$blocks[[2L]]$text, fixed = TRUE))
  expect_false(grepl("SPLIT_AFTER", res$ast$pages[[1L]]$blocks[[2L]]$text, fixed = TRUE))
  expect_true(grepl("SPLIT_AFTER", res$ast$pages[[2L]]$blocks[[1L]]$text, fixed = TRUE))
  # List marker "1." appears only on Page 1, not repeated on Page 2 continuation
  expect_equal(length(gregexpr("word2html-list-marker", res$body_html, fixed = TRUE)[[1L]]), 1L)
  expect_true(grepl("P3_AFTER_HARD_AND_SOFT", res$ast$pages[[3L]]$blocks[[1L]]$text, fixed = TRUE))
  expect_true(grepl("paginateOverflowingPages", res$html, fixed = TRUE))

  # 2. Multi-page table with <w:tblHeader/> and row-level <w:lastRenderedPageBreak/> + <w:pageBreakBefore/>
  tmp_tbl <- tempfile("docx_tbl_pb_")
  dir.create(tmp_tbl, recursive = TRUE)
  out_tbl <- tempfile("docx_tbl_pb_", fileext = ".docx")
  on.exit({ unlink(tmp_tbl, recursive = TRUE, force = TRUE); unlink(out_tbl, force = TRUE) }, add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
</Types>', file.path(tmp_tbl, "[Content_Types].xml"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp_tbl, "_rels", ".rels"))

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    <w:tbl>
      <w:tblGrid><w:gridCol w:w="4000"/><w:gridCol w:w="4000"/></w:tblGrid>
      <w:tr>
        <w:trPr><w:tblHeader/></w:trPr>
        <w:tc><w:p><w:r><w:t>HDR_COL1</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>HDR_COL2</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:p><w:r><w:t>ROW_P1</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>VAL1</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:p><w:r><w:lastRenderedPageBreak/><w:t>ROW_P2</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>VAL2</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:tc><w:p><w:pPr><w:pageBreakBefore/></w:pPr><w:r><w:t>ROW_P3</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>VAL3</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp_tbl, "word", "document.xml"))

  pack_docx_dir(tmp_tbl, out_tbl)
  res_tbl <- doc_to_html(out_tbl)

  expect_equal(res_tbl$meta$page_count, 3L)
  expect_equal(length(gregexpr("HDR_COL1", res_tbl$html, fixed = TRUE)[[1L]]), 3L)
  expect_true(grepl("ROW_P1", res_tbl$ast$pages[[1L]]$blocks[[1L]]$rows[[2L]]$cells[[1L]]$text, fixed = TRUE))
  expect_true(grepl("ROW_P2", res_tbl$ast$pages[[2L]]$blocks[[1L]]$rows[[2L]]$cells[[1L]]$text, fixed = TRUE))
  expect_true(grepl("ROW_P3", res_tbl$ast$pages[[3L]]$blocks[[1L]]$rows[[2L]]$cells[[1L]]$text, fixed = TRUE))
})

test_that("DOCX renders <w:altChunk> (RTF table+figure and nested DOCX), implicit landscape pgSz, and apply_page_layout_override()", {
  png_hex <- "89504e470d0a1a0a0000000d4948445200000001000000010802000000907753de0000000c4944415408d763f8cfc000000301010018dd8db00000000049454e44ae426082"

  # 1. DOCX with <w:altChunk> pointing to an embedded RTF containing a table + PNG figure
  tmp1 <- tempfile("docx_alt_rtf_")
  dir.create(tmp1, recursive = TRUE)
  out1 <- tempfile("docx_alt_rtf_", fileext = ".docx")
  on.exit({ unlink(tmp1, recursive = TRUE, force = TRUE); unlink(out1, force = TRUE) }, add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Default Extension="rtf" ContentType="application/rtf"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
</Types>', file.path(tmp1, "[Content_Types].xml"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp1, "_rels", ".rels"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rIdChunk" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/aFChunk" Target="afchunk.rtf"/>
</Relationships>', file.path(tmp1, "word", "_rels", "document.xml.rels"))

  rtf_chunk <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\\landscape\\paperw11906\\paperh16838",
    "\\trowd\\cellx5000\\pard\\intbl AltChunkTableCell\\cell\\row",
    "\\pard{\\pict\\pngblip\\picwgoal1440\\pichgoal1440 ", png_hex, "}\\par}"
  )
  write_utf8_file(rtf_chunk, file.path(tmp1, "word", "afchunk.rtf"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
            xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">
  <w:body>
    <w:altChunk r:id="rIdChunk"/>
    <w:sectPr/>
  </w:body>
</w:document>', file.path(tmp1, "word", "document.xml"))

  pack_docx_dir(tmp1, out1)
  res1 <- doc_to_html(out1)
  expect_equal(res1$meta$tables_count, 1L)
  expect_equal(res1$meta$images_count, 1L)
  expect_true(grepl("AltChunkTableCell", res1$html, fixed = TRUE))
  expect_true(grepl("data:image/png;base64,", res1$html, fixed = TRUE))
  # Inherited A4 landscape from embedded chunk when parent <w:sectPr> had no <w:pgSz>
  expect_equal(res1$meta$page_size_pt$orientation, "landscape")
  expect_equal(res1$meta$page_size_pt$width, 16838 / 20, tolerance = 0.05)

  # 2. Nested DOCX altChunk + implicit landscape pgSz (width > height without w:orient)
  tmp_inner <- tempfile("docx_alt_inner_")
  dir.create(tmp_inner, recursive = TRUE)
  out_inner <- tempfile("docx_alt_inner_", fileext = ".docx")
  tmp2 <- tempfile("docx_alt_outer_")
  dir.create(tmp2, recursive = TRUE)
  out2 <- tempfile("docx_alt_outer_", fileext = ".docx")
  on.exit({
    unlink(c(tmp_inner, out_inner, tmp2, out2), recursive = TRUE, force = TRUE)
  }, add = TRUE)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
</Types>', file.path(tmp_inner, "[Content_Types].xml"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp_inner, "_rels", ".rels"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body><w:p><w:r><w:t>NestedDocxChunkContent</w:t></w:r></w:p><w:sectPr/></w:body>
</w:document>', file.path(tmp_inner, "word", "document.xml"))
  pack_docx_dir(tmp_inner, out_inner)

  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Default Extension="docx" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
</Types>', file.path(tmp2, "[Content_Types].xml"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp2, "_rels", ".rels"))
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rIdDocxChunk" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/aFChunk" Target="afchunk.docx"/>
</Relationships>', file.path(tmp2, "word", "_rels", "document.xml.rels"))
  file.copy(out_inner, file.path(tmp2, "word", "afchunk.docx"), overwrite = TRUE)
  write_utf8_file('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
            xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">
  <w:body>
    <w:altChunk r:id="rIdDocxChunk"/>
    <w:sectPr><w:pgSz w:w="16838" w:h="11906"/></w:sectPr>
  </w:body>
</w:document>', file.path(tmp2, "word", "document.xml"))
  pack_docx_dir(tmp2, out2)

  res2 <- doc_to_html(out2)
  expect_true(grepl("NestedDocxChunkContent", res2$html, fixed = TRUE))
  expect_equal(res2$meta$page_size_pt$orientation, "landscape")

  # 3. apply_page_layout_override() updates meta, <section>, and @page cleanly
  ov <- apply_page_layout_override(res2, page_size = "a4", orientation = "landscape")
  expect_equal(ov$meta$page_size_pt$width, 841.89, tolerance = 0.01)
  expect_equal(ov$meta$page_size_pt$height, 595.28, tolerance = 0.01)
  expect_equal(ov$meta$page_size_pt$orientation, "landscape")
  expect_true(grepl('data-width-pt="841.89"', ov$body_html, fixed = TRUE))
  expect_true(grepl('data-height-pt="595.28"', ov$body_html, fixed = TRUE))
  expect_true(grepl('data-orientation="landscape"', ov$body_html, fixed = TRUE))
  expect_true(grepl("@page { size: 841.89pt 595.28pt; margin: 0; }", ov$css, fixed = TRUE))
})
