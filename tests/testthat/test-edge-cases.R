# =============================================================================
# Edge-Case, Hardening, Security & Widget Test Suite for word2html
# Covers: XML parser, DOCX OOXML edge cases, RTF 1.9 edge cases, torture-test
# fixtures (when present), and Shiny htmlwidget / proxy API.
# =============================================================================

# --- Local Test Helpers ------------------------------------------------------

# Valid minimal 1x1 transparent PNG (67 bytes, pure raw literal, zero deps)
tiny_png_raw <- function() {
  as.raw(c(
    0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A,
    0x00, 0x00, 0x00, 0x0D, 0x49, 0x48, 0x44, 0x52,
    0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01,
    0x08, 0x06, 0x00, 0x00, 0x00, 0x1F, 0x15, 0xC4,
    0x89, 0x00, 0x00, 0x00, 0x0A, 0x49, 0x44, 0x41,
    0x54, 0x78, 0x9C, 0x63, 0x00, 0x01, 0x00, 0x00,
    0x05, 0x00, 0x01, 0x0D, 0x0A, 0x2D, 0xB4, 0x00,
    0x00, 0x00, 0x00, 0x49, 0x45, 0x4E, 0x44, 0xAE,
    0x42, 0x60, 0x82
  ))
}

tiny_png_hex <- function() {
  paste0(as.character(tiny_png_raw()), collapse = "")
}

# Build a self-contained temporary .docx file and return its path
make_edge_docx <- function(body_xml,
                           styles_xml = NULL,
                           extra_rels = "",
                           media = list(),
                           include_styles = TRUE,
                           include_settings = TRUE) {
  tmp_dir  <- tempfile("edge_docx_dir_")
  out_docx <- tempfile("edge_docx_", fileext = ".docx")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  ct_overrides <- c(
    '  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>',
    if (include_styles) '  <Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>',
    if (include_settings) '  <Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/>'
  )

  write_utf8_file(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n',
    '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">\n',
    '  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>\n',
    '  <Default Extension="xml" ContentType="application/xml"/>\n',
    '  <Default Extension="png" ContentType="image/png"/>\n',
    paste(ct_overrides, collapse = "\n"), "\n",
    '</Types>'
  ), file.path(tmp_dir, "[Content_Types].xml"))

  write_utf8_file(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>',
    file.path(tmp_dir, "_rels", ".rels")
  )

  doc_rels <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">\n',
    if (include_styles) '  <Relationship Id="rIdStyles" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>\n' else "",
    if (include_settings) '  <Relationship Id="rIdSettings" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings" Target="settings.xml"/>\n' else "",
    extra_rels, "\n",
    '</Relationships>'
  )
  write_utf8_file(doc_rels, file.path(tmp_dir, "word", "_rels", "document.xml.rels"))

  if (include_styles) {
    if (is.null(styles_xml)) {
      styles_xml <- '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:docDefaults>
    <w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:sz w:val="22"/></w:rPr></w:rPrDefault>
    <w:pPrDefault><w:pPr><w:spacing w:after="0" w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault>
  </w:docDefaults>
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
</w:styles>'
    }
    write_utf8_file(styles_xml, file.path(tmp_dir, "word", "styles.xml"))
  }

  if (include_settings) {
    write_utf8_file(
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:defaultTabStop w:val="720"/>
</w:settings>',
      file.path(tmp_dir, "word", "settings.xml")
    )
  }

  if (length(media) > 0L) {
    dir.create(file.path(tmp_dir, "word", "media"), recursive = TRUE, showWarnings = FALSE)
    for (nm in names(media)) {
      con <- file(file.path(tmp_dir, "word", "media", nm), open = "wb")
      writeBin(media[[nm]], con)
      close(con)
    }
  }

  doc_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n',
    '<w:document',
    ' xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"',
    ' xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"',
    ' xmlns:mc="http://schemas.openxmlformats.org/markup-compatibility/2006"',
    ' xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"',
    ' xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"',
    ' xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"',
    ' xmlns:wps="http://schemas.microsoft.com/office/word/2010/wordprocessingShape"',
    ' xmlns:v="urn:schemas-microsoft-com:vml"',
    ' xmlns:o="urn:schemas-microsoft-com:office:office"',
    ' xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math">\n',
    '  <w:body>\n',
    body_xml, '\n',
    '    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>\n',
    '  </w:body>\n',
    '</w:document>'
  )
  write_utf8_file(doc_xml, file.path(tmp_dir, "word", "document.xml"))
  pack_docx_dir(tmp_dir, out_docx)
  out_docx
}

# Write a temporary RTF file (supports raw bytes or UTF-8/ASCII strings)
make_edge_rtf <- function(content, raw_bytes = NULL) {
  path <- tempfile("edge_rtf_", fileext = ".rtf")
  if (!is.null(raw_bytes)) {
    con <- file(path, open = "wb")
    on.exit(close(con), add = TRUE)
    writeBin(raw_bytes, con)
  } else {
    write_utf8_file(content, path)
  }
  path
}

# Extract payload list from doc_viewer() result (both htmlwidget & htmltools fallback)
extract_viewer_payload <- function(w) {
  if (inherits(w, "htmlwidget")) {
    return(w$x)
  }
  rendered <- as.character(w)
  m <- regexec('<script type="application/json"[^>]*>(.*?)</script>', rendered, perl = TRUE)
  rm <- regmatches(rendered, m)[[1L]]
  if (length(rm) < 2L) return(NULL)
  json_txt <- gsub("<\\/", "</", rm[2L], fixed = TRUE)
  jsonlite::fromJSON(json_txt, simplifyVector = FALSE)
}

# Count fixed-string occurrences in a scalar character string
count_fixed <- function(haystack, needle) {
  m <- gregexpr(needle, haystack, fixed = TRUE)[[1L]]
  if (length(m) == 1L && m[1L] == -1L) 0L else length(m)
}


# =============================================================================
# 1. XML Parser Hardening (R/xml_parser.R)
# =============================================================================

test_that("XML parser handles multi-line comments and multi-line CDATA without dropping siblings", {
  xml_str <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>\n',
    '<root>\n',
    '  <first>Alpha</first>\n',
    '  <!-- multi-line comment line 1\n',
    '       <fakeTag attr="x">ignored</fakeTag>\n',
    '       comment line 3 -->\n',
    '  <middle><![CDATA[CDATA line 1\n',
    '    <raw> & "quoted" line 2\n',
    '    line 3]]></middle>\n',
    '  <last>Omega</last>\n',
    '</root>'
  )

  doc <- parse_xml_string(xml_str)
  expect_false(is.null(doc))
  expect_equal(doc$tag, "root")

  kids <- xml_children(doc)
  expect_equal(length(kids), 3L)
  expect_equal(vapply(kids, function(k) k$local, character(1L)), c("first", "middle", "last"))
  expect_equal(xml_text(kids[[1L]]), "Alpha")
  expect_true(grepl("CDATA line 1\n", xml_text(kids[[2L]]), fixed = TRUE))
  expect_true(grepl('<raw> & "quoted" line 2', xml_text(kids[[2L]]), fixed = TRUE))
  expect_true(grepl("line 3", xml_text(kids[[2L]]), fixed = TRUE))
  expect_equal(xml_text(kids[[3L]]), "Omega")
  expect_null(xml_find_first(doc, local = "fakeTag"))
})

test_that("XML parser preserves '>' and '/' inside double- and single-quoted attributes", {
  xml_str <- paste0(
    '<w:root xmlns:w="http://example.com/ns">\n',
    '  <w:fldSimple w:instr="a > b / c" url=\'https://a/b?x=1>2&amp;y=3\' flag="ok"/>\n',
    '  <w:link href="https://example.org/path/>sub" title=\'1 > 0 / 2\'>Text</w:link>\n',
    '</w:root>'
  )

  doc <- parse_xml_string(xml_str)
  expect_false(is.null(doc))

  fld <- xml_child(doc, local = "fldSimple")
  expect_false(is.null(fld))
  expect_equal(xml_attr(fld, "w:instr"), "a > b / c")
  expect_equal(xml_attr(fld, "url"), "https://a/b?x=1>2&y=3")
  expect_equal(xml_attr(fld, "flag"), "ok")

  lnk <- xml_child(doc, local = "link")
  expect_false(is.null(lnk))
  expect_equal(xml_attr(lnk, "href"), "https://example.org/path/>sub")
  expect_equal(xml_attr(lnk, "title"), "1 > 0 / 2")
  expect_equal(xml_text(lnk), "Text")
})

test_that("XML parser degrades gracefully on malformed XML, BOM, and empty inputs", {
  # Empty, whitespace, NULL, NA
  expect_null(parse_xml_string(""))
  expect_null(parse_xml_string("   \n\t  "))
  expect_null(parse_xml_string(NULL))
  expect_null(parse_xml_string(NA_character_))

  # UTF-8 BOM + CRLF
  bom_xml <- paste0("\uFEFF<doc>\r\n<item>Hello</item>\r\n</doc>")
  bom_doc <- parse_xml_string(bom_xml)
  expect_false(is.null(bom_doc))
  expect_equal(bom_doc$local, "doc")
  expect_equal(xml_text(xml_child(bom_doc, local = "item")), "Hello")

  # Unclosed inner tag + stray extra closing tag
  malformed <- '<root><p><span>InsideUnclosed</p></strayTag><after>Recovered</after></root>'
  m_doc <- expect_no_error(parse_xml_string(malformed))
  expect_false(is.null(m_doc))
  expect_equal(m_doc$local, "root")
  expect_true(grepl("InsideUnclosed", xml_text(m_doc), fixed = TRUE))
  expect_equal(xml_text(xml_find_first(m_doc, local = "after")), "Recovered")
})


# =============================================================================
# 2. DOCX OOXML Edge Cases (R/docx_parser.R)
# =============================================================================

test_that("DOCX <mc:AlternateContent> deduplicates Choice vs Fallback and falls back when Choice unsupported", {
  body_xml <- '
    <w:p>
      <w:r>
        <mc:AlternateContent>
          <mc:Choice Requires="wps">
            <w:drawing>
              <wp:anchor distT="0" distB="0" distL="0" distR="0" simplePos="0" relativeHeight="1" behindDoc="0" locked="0" layoutInCell="1" allowOverlap="1">
                <wp:extent cx="2540000" cy="635000"/>
                <a:graphic><a:graphicData uri="http://schemas.microsoft.com/office/word/2010/wordprocessingShape">
                  <wps:wsp>
                    <wps:txbx><w:txbxContent><w:p><w:r><w:t>CHOICE_TEXTBOX_ONLY</w:t></w:r></w:p></w:txbxContent></wps:txbx>
                  </wps:wsp>
                </a:graphicData></a:graphic>
              </wp:anchor>
            </w:drawing>
          </mc:Choice>
          <mc:Fallback>
            <w:pict>
              <v:shape style="width:200pt;height:50pt">
                <v:textbox><w:txbxContent><w:p><w:r><w:t>FALLBACK_DUPLICATE_MUST_NOT_APPEAR</w:t></w:r></w:p></w:txbxContent></v:textbox>
              </v:shape>
            </w:pict>
          </mc:Fallback>
        </mc:AlternateContent>
      </w:r>
    </w:p>
    <w:p>
      <mc:AlternateContent>
        <mc:Choice Requires="w14"><w14:unsupportedEmpty/></mc:Choice>
        <mc:Fallback><w:r><w:t>FALLBACK_RECOVERED_OK</w:t></w:r></mc:Fallback>
      </mc:AlternateContent>
    </w:p>'

  docx <- make_edge_docx(body_xml)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)
  expect_equal(count_fixed(res$html, "CHOICE_TEXTBOX_ONLY"), 1L)
  expect_false(grepl("FALLBACK_DUPLICATE_MUST_NOT_APPEAR", res$html, fixed = TRUE))
  expect_equal(count_fixed(res$html, "FALLBACK_RECOVERED_OK"), 1L)
})

test_that("DOCX Tracked Changes Final View keeps ins/moveTo and suppresses del/moveFrom/deleted rows & paras", {
  body_xml <- '
    <w:p>
      <w:r><w:t>Base </w:t></w:r>
      <w:ins w:id="1" w:author="QA"><w:r><w:t>INSERTED_TEXT </w:t></w:r></w:ins>
      <w:del w:id="2" w:author="QA"><w:r><w:delText>DELETED_RUN_TEXT</w:delText></w:r></w:del>
      <w:moveFrom w:id="3" w:author="QA"><w:r><w:t>MOVED_FROM_SECRET</w:t></w:r></w:moveFrom>
      <w:moveTo w:id="4" w:author="QA"><w:r><w:t>MOVED_TO_VISIBLE</w:t></w:r></w:moveTo>
    </w:p>
    <w:p>
      <w:pPr><w:rPr><w:del w:id="5" w:author="QA"/></w:rPr></w:pPr>
      <w:del w:id="6" w:author="QA"><w:r><w:delText>ENTIRE_DELETED_PARAGRAPH</w:delText></w:r></w:del>
    </w:p>
    <w:tbl>
      <w:tblGrid><w:gridCol w:w="4000"/><w:gridCol w:w="4000"/></w:tblGrid>
      <w:tr>
        <w:tc><w:p><w:r><w:t>KEPT_ROW_CELL_A</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>KEPT_ROW_CELL_B</w:t></w:r></w:p></w:tc>
      </w:tr>
      <w:tr>
        <w:trPr><w:del w:id="7" w:author="QA"/></w:trPr>
        <w:tc><w:p><w:r><w:t>DELETED_ROW_CELL_A</w:t></w:r></w:p></w:tc>
        <w:tc><w:p><w:r><w:t>DELETED_ROW_CELL_B</w:t></w:r></w:p></w:tc>
      </w:tr>
    </w:tbl>'

  docx <- make_edge_docx(body_xml)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)
  expect_true(grepl("INSERTED_TEXT", res$html, fixed = TRUE))
  expect_true(grepl("MOVED_TO_VISIBLE", res$html, fixed = TRUE))
  expect_true(grepl("KEPT_ROW_CELL_A", res$html, fixed = TRUE))

  expect_false(grepl("DELETED_RUN_TEXT", res$html, fixed = TRUE))
  expect_false(grepl("MOVED_FROM_SECRET", res$html, fixed = TRUE))
  expect_false(grepl("ENTIRE_DELETED_PARAGRAPH", res$html, fixed = TRUE))
  expect_false(grepl("DELETED_ROW_CELL_A", res$html, fixed = TRUE))
  expect_false(grepl("DELETED_ROW_CELL_B", res$html, fixed = TRUE))

  # Table should have only 1 kept row (not 2)
  expect_true(grepl('data-rows="1"', res$html, fixed = TRUE))
  # Completely deleted paragraph should not create an extra empty body <p>
  expect_equal(res$meta$paragraphs_count, 1L)
})

test_that("DOCX recursively unwraps w:sdt, w:smartTag, and w:customXml in body, paragraphs, rows, and cells", {
  body_xml <- '
    <w:sdt>
      <w:sdtContent>
        <w:p>
          <w:smartTag w:element="person">
            <w:customXml w:element="field">
              <w:sdt><w:sdtContent><w:r><w:t>BODY_SDT_SMARTTAG_CUSTOMXML</w:t></w:r></w:sdtContent></w:sdt>
            </w:customXml>
          </w:smartTag>
        </w:p>
      </w:sdtContent>
    </w:sdt>
    <w:tbl>
      <w:tblGrid><w:gridCol w:w="4000"/><w:gridCol w:w="4000"/></w:tblGrid>
      <w:sdt>
        <w:sdtContent>
          <w:tr>
            <w:sdt>
              <w:sdtContent>
                <w:tc>
                  <w:customXml w:element="cellWrap">
                    <w:p><w:r><w:t>ROW_AND_CELL_SDT_A</w:t></w:r></w:p>
                  </w:customXml>
                </w:tc>
              </w:sdtContent>
            </w:sdt>
            <w:tc>
              <w:sdt><w:sdtContent>
                <w:p><w:smartTag w:element="tag"><w:r><w:t>CELL_CONTENT_SDT_B</w:t></w:r></w:smartTag></w:p>
              </w:sdtContent></w:sdt>
            </w:tc>
          </w:tr>
        </w:sdtContent>
      </w:sdt>
    </w:tbl>'

  docx <- make_edge_docx(body_xml)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)
  expect_true(grepl("BODY_SDT_SMARTTAG_CUSTOMXML", res$html, fixed = TRUE))
  expect_true(grepl("ROW_AND_CELL_SDT_A", res$html, fixed = TRUE))
  expect_true(grepl("CELL_CONTENT_SDT_B", res$html, fixed = TRUE))
  expect_equal(res$meta$tables_count, 1L)
})

test_that("DOCX renders DrawingML wps:txbx textboxes and legacy VML images & textboxes", {
  extra_rels <- '  <Relationship Id="rIdImg1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/vml_pic.png"/>'
  body_xml <- '
    <w:p>
      <w:r>
        <w:drawing>
          <wp:anchor distT="0" distB="0" distL="0" distR="0" simplePos="0" relativeHeight="1" behindDoc="0" locked="0" layoutInCell="1" allowOverlap="1">
            <wp:extent cx="2540000" cy="762000"/>
            <a:graphic><a:graphicData uri="http://schemas.microsoft.com/office/word/2010/wordprocessingShape">
              <wps:wsp>
                <wps:spPr>
                  <a:solidFill><a:srgbClr val="EEF5FC"/></a:solidFill>
                  <a:ln w="19050"><a:solidFill><a:srgbClr val="1F4E79"/></a:solidFill></a:ln>
                </wps:spPr>
                <wps:txbx><w:txbxContent><w:p><w:r><w:t>DML_TEXTBOX_BODY</w:t></w:r></w:p></w:txbxContent></wps:txbx>
              </wps:wsp>
            </a:graphicData></a:graphic>
          </wp:anchor>
        </w:drawing>
      </w:r>
    </w:p>
    <w:p>
      <w:r>
        <w:pict>
          <v:shape style="width:120pt;height:60pt" alt="Legacy VML Icon">
            <v:imagedata r:id="rIdImg1" o:title="Legacy VML Icon"/>
          </v:shape>
        </w:pict>
      </w:r>
    </w:p>
    <w:p>
      <w:r>
        <w:pict>
          <v:rect style="width:180pt;height:48pt" fillcolor="#FFF2CC" strokecolor="#BF9000" strokeweight="1.5pt">
            <v:textbox><w:txbxContent><w:p><w:r><w:t>LEGACY_VML_TEXTBOX</w:t></w:r></w:p></w:txbxContent></v:textbox>
          </v:rect>
        </w:pict>
      </w:r>
    </w:p>'

  docx <- make_edge_docx(body_xml, extra_rels = extra_rels, media = list("vml_pic.png" = tiny_png_raw()))
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)
  expect_true(grepl("word2html-textbox", res$html, fixed = TRUE))
  expect_true(grepl("DML_TEXTBOX_BODY", res$html, fixed = TRUE))
  expect_true(grepl("background-color: #EEF5FC", res$html, fixed = TRUE))
  expect_true(grepl("border: 1.5pt solid #1F4E79", res$html, fixed = TRUE))

  expect_true(grepl("LEGACY_VML_TEXTBOX", res$html, fixed = TRUE))
  expect_true(grepl("background-color: #FFF2CC", res$html, fixed = TRUE))
  expect_true(grepl("border: 1.5pt solid #BF9000", res$html, fixed = TRUE))

  # Legacy VML image rendered as base64 PNG with exact dimensions
  expect_equal(res$meta$images_count, 1L)
  expect_true(grepl("<img[^>]+src=\"data:image/png;base64,", res$html))
  expect_true(grepl("width: 120pt", res$html, fixed = TRUE))
  expect_true(grepl("height: 60pt", res$html, fixed = TRUE))
})

test_that("DOCX complex fldChar HYPERLINK works and sanitizes XSS links in both w:hyperlink and fldChar", {
  extra_rels <- paste0(
    '  <Relationship Id="rIdJs" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink" Target="javascript:alert(1)" TargetMode="External"/>\n',
    '  <Relationship Id="rIdVbs" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink" Target="vbscript:msgbox(1)" TargetMode="External"/>\n',
    '  <Relationship Id="rIdData" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink" Target="data:text/html,&lt;script&gt;alert(1)&lt;/script&gt;" TargetMode="External"/>\n',
    '  <Relationship Id="rIdMixed" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink" Target="  JaVaScRiPt:alert(2)" TargetMode="External"/>'
  )

  fld_link <- function(instr_xml, label) {
    paste0(
      '<w:r><w:fldChar w:fldCharType="begin"/></w:r>',
      '<w:r><w:instrText xml:space="preserve">', instr_xml, '</w:instrText></w:r>',
      '<w:r><w:fldChar w:fldCharType="separate"/></w:r>',
      '<w:r><w:t>', label, '</w:t></w:r>',
      '<w:r><w:fldChar w:fldCharType="end"/></w:r>'
    )
  }

  body_xml <- paste0(
    '<w:p>', fld_link(' HYPERLINK "https://example.com/ok" ', 'Good Link'), '</w:p>',
    '<w:p>', fld_link(' HYPERLINK \\l "sec1" ', 'Jump Section 1'), '</w:p>',
    '<w:p>',
      '<w:hyperlink r:id="rIdJs"><w:r><w:t>XML_JS_LABEL</w:t></w:r></w:hyperlink> ',
      '<w:hyperlink r:id="rIdVbs"><w:r><w:t>XML_VBS_LABEL</w:t></w:r></w:hyperlink> ',
      '<w:hyperlink r:id="rIdData"><w:r><w:t>XML_DATA_LABEL</w:t></w:r></w:hyperlink> ',
      '<w:hyperlink r:id="rIdMixed"><w:r><w:t>XML_MIXED_LABEL</w:t></w:r></w:hyperlink>',
    '</w:p>',
    '<w:p>',
      fld_link(' HYPERLINK "javascript:alert(1)" ', 'FLD_JS_LABEL'),
      fld_link(' HYPERLINK "vbscript:msgbox(1)" ', 'FLD_VBS_LABEL'),
      fld_link(' HYPERLINK "data:text/html,&lt;script&gt;alert(1)&lt;/script&gt;" ', 'FLD_DATA_LABEL'),
      fld_link(' HYPERLINK "  JaVaScRiPt:alert(2)" ', 'FLD_MIXED_LABEL'),
    '</w:p>'
  )

  docx <- make_edge_docx(body_xml, extra_rels = extra_rels)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)

  # Valid complex hyperlink & bookmark
  expect_true(grepl('<a[^>]*href="https://example\\.com/ok"[^>]*>.*Good Link.*</a>', res$html))
  expect_true(grepl('<a[^>]*href="#sec1"[^>]*>.*Jump Section 1.*</a>', res$html))

  # Zero dangerous hrefs anywhere in HTML
  expect_false(grepl('href\\s*=\\s*"\\s*javascript:', res$html, ignore.case = TRUE))
  expect_false(grepl('href\\s*=\\s*"\\s*vbscript:', res$html, ignore.case = TRUE))
  expect_false(grepl('href\\s*=\\s*"\\s*data:', res$html, ignore.case = TRUE))

  # All visible labels preserved
  for (lbl in c("XML_JS_LABEL", "XML_VBS_LABEL", "XML_DATA_LABEL", "XML_MIXED_LABEL",
                "FLD_JS_LABEL", "FLD_VBS_LABEL", "FLD_DATA_LABEL", "FLD_MIXED_LABEL")) {
    expect_true(grepl(lbl, res$html, fixed = TRUE), info = paste("Missing label:", lbl))
  }
})

test_that("DOCX renders OMML Math (m:oMathPara & m:oMath: frac, sup, sub, rad, nary, delim)", {
  body_xml <- '
    <m:oMathPara>
      <m:oMath>
        <m:nary>
          <m:naryPr><m:chr m:val="&#x2211;"/></m:naryPr>
          <m:sub><m:r><m:t>i=1</m:t></m:r></m:sub>
          <m:sup><m:r><m:t>n</m:t></m:r></m:sup>
          <m:e>
            <m:f>
              <m:num><m:sSup><m:e><m:r><m:t>x</m:t></m:r></m:e><m:sup><m:r><m:t>2</m:t></m:r></m:sup></m:sSup></m:num>
              <m:den><m:rad><m:e><m:sSub><m:e><m:r><m:t>y</m:t></m:r></m:e><m:sub><m:r><m:t>i</m:t></m:r></m:sub></m:sSub></m:e></m:rad></m:den>
            </m:f>
          </m:e>
        </m:nary>
        <m:d>
          <m:dPr><m:begChr m:val="["/><m:endChr m:val="]"/></m:dPr>
          <m:e><m:r><m:t>a+b</m:t></m:r></m:e>
        </m:d>
      </m:oMath>
    </m:oMathPara>'

  docx <- make_edge_docx(body_xml)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)
  expect_true(grepl("word2html-math-para", res$html, fixed = TRUE))
  expect_true(grepl("word2html-math-nary", res$html, fixed = TRUE))
  expect_true(grepl("word2html-math-frac", res$html, fixed = TRUE))
  expect_true(grepl("word2html-math-rad", res$html, fixed = TRUE))
  expect_true(grepl("\u2211", res$html, fixed = TRUE))
  expect_true(grepl("&radic;", res$html, fixed = TRUE))
  expect_true(grepl("<sup>", res$html, fixed = TRUE))
  expect_true(grepl("<sub>", res$html, fixed = TRUE))
  expect_true(grepl("[", res$html, fixed = TRUE) && grepl("]", res$html, fixed = TRUE))
})

test_that("DOCX table & paragraph edge cases (gridBefore/After, btLr, tl2br, bidi/rtl, clear tab, pBdr/between, w scaleX)", {
  styles_xml <- '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>
  <w:style w:type="paragraph" w:styleId="TabbedStyle">
    <w:name w:val="TabbedStyle"/>
    <w:basedOn w:val="Normal"/>
    <w:pPr>
      <w:tabs>
        <w:tab w:val="left" w:pos="2880"/>
        <w:tab w:val="right" w:pos="5760"/>
      </w:tabs>
    </w:pPr>
  </w:style>
</w:styles>'

  bdr_block <- '
    <w:pBdr>
      <w:top w:val="single" w:sz="8" w:color="1F4E79"/>
      <w:bottom w:val="single" w:sz="8" w:color="1F4E79"/>
      <w:left w:val="single" w:sz="8" w:color="1F4E79"/>
      <w:right w:val="single" w:sz="8" w:color="1F4E79"/>
      <w:between w:val="dashed" w:sz="4" w:color="999999"/>
    </w:pBdr>'

  body_xml <- paste0('
    <w:tbl>
      <w:tblGrid><w:gridCol w:w="2000"/><w:gridCol w:w="2000"/><w:gridCol w:w="2000"/></w:tblGrid>
      <w:tr>
        <w:trPr><w:gridBefore w:val="1"/><w:gridAfter w:val="1"/></w:trPr>
        <w:tc>
          <w:tcPr>
            <w:textDirection w:val="btLr"/>
            <w:tcBorders><w:tl2br w:val="single" w:sz="8" w:color="C00000"/></w:tcBorders>
          </w:tcPr>
          <w:p><w:r><w:t>CENTER_GRID_CELL</w:t></w:r></w:p>
        </w:tc>
      </w:tr>
    </w:tbl>
    <w:p>
      <w:pPr><w:bidi/></w:pPr>
      <w:r><w:rPr><w:rtl/></w:rPr><w:t>RTL_PARA_AND_RUN</w:t></w:r>
    </w:p>
    <w:p>
      <w:pPr>
        <w:pStyle w:val="TabbedStyle"/>
        <w:tabs><w:tab w:val="clear" w:pos="2880"/></w:tabs>
      </w:pPr>
      <w:r><w:t>Left</w:t><w:tab/><w:t>Right</w:t></w:r>
    </w:p>
    <w:p><w:pPr>', bdr_block, '</w:pPr><w:r><w:t>BETWEEN_FIRST</w:t></w:r></w:p>
    <w:p><w:pPr>', bdr_block, '</w:pPr><w:r><w:t>BETWEEN_SECOND</w:t></w:r></w:p>
    <w:p><w:r><w:rPr><w:w w:val="80"/></w:rPr><w:t>CONDENSED_80</w:t></w:r></w:p>
  ')

  docx <- make_edge_docx(body_xml, styles_xml = styles_xml)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)

  # gridBefore=1 + real cell + gridAfter=1 -> 2 spacer cells surrounding center cell
  expect_equal(count_fixed(res$html, "word2html-grid-spacer"), 2L)
  expect_true(grepl('word2html-grid-spacer[^>]*></td><td[^>]*>.*CENTER_GRID_CELL.*</td><td class="word2html-grid-spacer', res$html))

  # Vertical text btLr & diagonal border tl2br
  expect_true(grepl("word2html-vtext-btlr", res$html, fixed = TRUE))
  expect_true(grepl("linear-gradient", res$html, fixed = TRUE))

  # BiDi / RTL paragraph & run
  expect_true(grepl('<p[^>]*dir="rtl"[^>]*>', res$html))
  expect_true(grepl('<span[^>]*dir="rtl"[^>]*>RTL_PARA_AND_RUN</span>', res$html))

  # Tab clear at 2880 twips (144pt) removes 144pt while preserving 288pt (5760 twips)
  tab_m <- regexec('data-tabs="([^"]+)"', res$html, perl = TRUE)
  tab_val <- regmatches(res$html, tab_m)[[1L]][2L]
  expect_false(grepl("144:", tab_val, fixed = TRUE))
  expect_true(grepl("288:right", tab_val, fixed = TRUE))

  # pBdr/between merges borders between consecutive identically bordered paragraphs:
  # First paragraph gets dashed bottom (between), second loses top border
  p1_m <- regexec('<p[^>]*style="([^"]+)"[^>]*>[^<]*<span[^>]*>BETWEEN_FIRST', res$html, perl = TRUE)
  p1_style <- regmatches(res$html, p1_m)[[1L]][2L]
  p2_m <- regexec('<p[^>]*style="([^"]+)"[^>]*>[^<]*<span[^>]*>BETWEEN_SECOND', res$html, perl = TRUE)
  p2_style <- regmatches(res$html, p2_m)[[1L]][2L]
  expect_true(grepl("dashed #999999", css_get_prop(p1_style, "border-bottom"), fixed = TRUE))
  expect_null(css_get_prop(p2_style, "border-top"))

  # Horizontal character scale w:w="80" -> scaleX(0.8)
  expect_true(grepl("scaleX(0.8)", res$html, fixed = TRUE))
})

test_that("Minimal/malformed DOCX without styles/theme/numbering/settings and with broken image rId converts cleanly", {
  extra_rels <- '  <Relationship Id="rIdBroken" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/does_not_exist.png"/>'
  body_xml <- '
    <w:p><w:r><w:t>SURVIVED_MINIMAL_DOCX</w:t></w:r></w:p>
    <w:p>
      <w:r>
        <w:drawing>
          <wp:inline>
            <wp:extent cx="914400" cy="914400"/>
            <a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">
              <pic:pic><pic:blipFill><a:blip r:embed="rIdBroken"/></pic:blipFill></pic:pic>
            </a:graphicData></a:graphic>
          </wp:inline>
        </w:drawing>
      </w:r>
    </w:p>'

  docx <- make_edge_docx(
    body_xml,
    extra_rels = extra_rels,
    include_styles = FALSE,
    include_settings = FALSE
  )
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- expect_no_error(doc_to_html(docx))
  expect_s3_class(res, "word2html_result")
  expect_true(grepl("SURVIVED_MINIMAL_DOCX", res$html, fixed = TRUE))
  expect_equal(res$meta$images_count, 0L)
})


# =============================================================================
# 3. RTF 1.9 Edge Cases (R/rtf_parser.R)
# =============================================================================

test_that("RTF nested tables (\\itap2/\\nestcell/\\nestrow/\\nesttableprops) render nested <table> and suppress nonesttables", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\n",
    "\\trowd\\cellx3600\\cellx7200\n",
    "\\pard\\intbl\\itap1 Outer Left\\cell\n",
    "\\pard\\intbl\\itap2 Inner A1\\nestcell\n",
    "\\pard\\intbl\\itap2 Inner B1\\nestcell\n",
    "{\\*\\nesttableprops\\trowd\\cellx1800\\cellx3600\\nestrow}\n",
    "{\\*\\nonesttables{\\par NONEST_FALLBACK_MUST_HIDE\\par}}\n",
    "\\pard\\intbl\\itap1\\cell\\row\n",
    "}"
  )
  p <- make_edge_rtf(rtf)
  on.exit(unlink(p, force = TRUE), add = TRUE)

  res <- doc_to_html(p)
  expect_equal(res$meta$tables_count, 2L)
  expect_true(grepl("<td[^>]*>.*<table[^>]*>.*Inner A1.*Inner B1.*</table>.*</td>", res$html))
  expect_false(grepl("NONEST_FALLBACK_MUST_HIDE", res$html, fixed = TRUE))
})

test_that("RTF shapes render .word2html-textbox and shppict/nonshppict deduplicates images", {
  hex <- tiny_png_hex()
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\n",
    "{\\shp{\\*\\shpinst\\shpleft0\\shptop0\\shpright3600\\shpbottom1200",
    "{\\sp{\\sn fillColor}{\\sv 16578538}}{\\sp{\\sn lineColor}{\\sv 7949855}}",
    "{\\shptxt\\pard RTF_SHAPE_TEXTBOX_CONTENT\\par}}}\n",
    "\\pard ",
    "{\\*\\shppict{\\pict\\pngblip\\picw10\\pich10\\picwgoal1440\\pichgoal720 ", hex, "}}",
    "{\\nonshppict{\\pict\\pngblip\\picw10\\pich10\\picwgoal1440\\pichgoal720 ", hex, "}}\\par\n",
    "}"
  )
  p <- make_edge_rtf(rtf)
  on.exit(unlink(p, force = TRUE), add = TRUE)

  res <- doc_to_html(p)
  expect_true(grepl("word2html-textbox", res$html, fixed = TRUE))
  expect_true(grepl("RTF_SHAPE_TEXTBOX_CONTENT", res$html, fixed = TRUE))

  # Exactly ONE <img> emitted (nonshppict suppressed after valid shppict)
  expect_equal(res$meta$images_count, 1L)
  expect_equal(count_fixed(res$html, "<img "), 1L)
})

test_that("RTF stylesheet inheritance resolves \\sbasedon0, allows direct overrides, and survives cycles", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0\n",
    "{\\fonttbl{\\f0 Arial;}{\\f1 Georgia;}}\n",
    "{\\colortbl;\\red31\\green78\\blue121;\\red192\\green0\\blue0;}\n",
    "{\\stylesheet\n",
    "  {\\s0\\f1\\fs28\\cf1\\sa200 BaseStyle;}\n",
    "  {\\s1\\sbasedon0\\b ChildStyle;}\n",
    "  {\\s2\\sbasedon3 CycleA;}\n",
    "  {\\s3\\sbasedon2 CycleB;}\n",
    "}\n",
    "\\pard\\s1 InheritedStyledText\\par\n",
    "\\pard\\s1\\cf2\\fs20 DirectOverrideText\\par\n",
    "\\pard\\s2 CyclicStyleText\\par\n",
    "}"
  )
  p <- make_edge_rtf(rtf)
  on.exit(unlink(p, force = TRUE), add = TRUE)

  res <- expect_no_error(doc_to_html(p))
  expect_true(grepl("InheritedStyledText", res$html, fixed = TRUE))
  expect_true(grepl("DirectOverrideText", res$html, fixed = TRUE))
  expect_true(grepl("CyclicStyleText", res$html, fixed = TRUE))

  # Verify s1 inherited Georgia, 14pt (fs28), #1F4E79 (cf1), margin-bottom 10pt (sa200), and bold (700)
  expect_true(grepl("font-family: 'Georgia'[^\"<>]*font-size: 14pt[^\"<>]*font-weight: 700[^\"<>]*color: #1F4E79[^>]*>InheritedStyledText", res$html))
  expect_true(grepl("margin-bottom: 10pt[^>]*>[^<]*<span[^>]*>InheritedStyledText", res$html))

  # Direct override on second paragraph switches color to #C00000 and size to 10pt
  expect_true(grepl("font-size: 10pt[^\"<>]*color: #C00000[^>]*>DirectOverrideText", res$html))
})

test_that("RTF decodes UTF-16 surrogate pairs, skips \\binN raw bytes safely, and handles \\deleted toggles", {
  # Construct RTF containing:
  # - UTF-16 surrogate pair \u-10179?\u-8576? -> U+1F680 (rocket emoji)
  # - \bin4 followed by 4 hazardous raw bytes: { } \ x (plus a second \bin4 with NUL & braces)
  # - {\deleted SECRET_DELETED} and {\deleted\deleted0 VISIBLE_AGAIN}
  part1 <- charToRaw(paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\n",
    "\\pard Rocket: \\u-10179?\\u-8576?\\par\n",
    "\\pard BeforeBin \\bin4"
  ))
  bin_payload1 <- charToRaw("{}\\x") # 4 hazardous bytes: '{', '}', '\', 'x'
  part2 <- charToRaw(" AfterBin1 \\bin4 ")
  bin_payload2 <- as.raw(c(0x7B, 0x00, 0x7D, 0x5C)) # '{', NUL, '}', '\'
  part3 <- charToRaw(paste0(
    "AfterBin2\\par\n",
    "\\pard Keep {\\deleted SECRET_DELETED} and {\\deleted\\deleted0 VISIBLE_AGAIN}\\par\n",
    "}"
  ))

  p <- make_edge_rtf(raw_bytes = c(part1, bin_payload1, part2, bin_payload2, part3))
  on.exit(unlink(p, force = TRUE), add = TRUE)

  res <- expect_no_error(doc_to_html(p))
  expect_true(grepl("\U0001F680", res$html, fixed = TRUE))
  expect_true(grepl("BeforeBin", res$html, fixed = TRUE))
  expect_true(grepl("AfterBin1", res$html, fixed = TRUE))
  expect_true(grepl("AfterBin2", res$html, fixed = TRUE))
  expect_false(grepl("SECRET_DELETED", res$html, fixed = TRUE))
  expect_true(grepl("VISIBLE_AGAIN", res$html, fixed = TRUE))
})

test_that("RTF parity & security: \\qj word-spacing/tab, \\rtlpar, \\box, negative \\trleft, XSS link, malformed RTF", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}{\\colortbl;\\red31\\green78\\blue121;}\n",
    "\\pard\\qj Justified paragraph without tabs for spacing compression.\\par\n",
    "\\pard\\qj Tabbed\\tab justified line suppresses justify.\\par\n",
    "\\pard\\rtlpar RightToLeftPara\\par\n",
    "\\pard\\box\\brdrs\\brdrw20\\brdrcf1 BoxedFourSides\\par\n",
    "\\trowd\\trleft-180\\cellx2000\\cellx4000\n",
    "\\pard\\intbl HangingA\\cell\\pard\\intbl HangingB\\cell\\row\n",
    "\\pard {\\field{\\*\\fldinst HYPERLINK \"javascript:alert(1)\"}{\\fldrslt XSS_RTF_VISIBLE}}\\par\n",
    "}"
  )
  p <- make_edge_rtf(rtf)
  on.exit(unlink(p, force = TRUE), add = TRUE)

  res <- doc_to_html(p)

  # \qj without tabs emits text-align: justify + word-spacing: -0.025em
  expect_true(grepl("text-align: justify[^\"<>]*word-spacing: -0\\.025em[^>]*>[^<]*<span[^>]*>Justified paragraph without tabs", res$html))
  # \qj with \tab suppresses text-align: justify
  tab_p_m <- regexec('<p[^>]*style="([^"]+)"[^>]*>[^<]*<span[^>]*>Tabbed', res$html, perl = TRUE)
  tab_p_style <- regmatches(res$html, tab_p_m)[[1L]][2L]
  expect_false(identical(css_get_prop(tab_p_style, "text-align"), "justify"))

  # \rtlpar -> dir="rtl"
  expect_true(grepl('<p[^>]*dir="rtl"[^>]*>[^<]*<span[^>]*>RightToLeftPara', res$html))

  # \box -> borders on all 4 sides
  box_m <- regexec('<p[^>]*style="([^"]+)"[^>]*>[^<]*<span[^>]*>BoxedFourSides', res$html, perl = TRUE)
  box_style <- regmatches(res$html, box_m)[[1L]][2L]
  expect_false(is.null(css_get_prop(box_style, "border-top")))
  expect_false(is.null(css_get_prop(box_style, "border-bottom")))
  expect_false(is.null(css_get_prop(box_style, "border-left")))
  expect_false(is.null(css_get_prop(box_style, "border-right")))

  # Negative \trleft-180 -> margin-left: -9pt and max-width: none
  expect_true(grepl("margin-left: -9pt", res$html, fixed = TRUE))
  expect_true(grepl("max-width: none", res$html, fixed = TRUE))

  # Malicious javascript: hyperlink stripped while preserving label
  expect_false(grepl('href\\s*=\\s*"\\s*javascript:', res$html, ignore.case = TRUE))
  expect_true(grepl("XSS_RTF_VISIBLE", res$html, fixed = TRUE))

  # Truncated / unbalanced-brace / UTF-8 BOM-prefixed RTF resilience
  bom_broken_raw <- c(
    as.raw(c(0xEF, 0xBB, 0xBF)),
    charToRaw("{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\\pard BOM_AND_UNBALANCED {\\b BoldTruncated")
  )
  p_bad <- make_edge_rtf(raw_bytes = bom_broken_raw)
  on.exit(unlink(p_bad, force = TRUE), add = TRUE)

  res_bad <- expect_no_error(doc_to_html(p_bad))
  expect_s3_class(res_bad, "word2html_result")
  expect_true(grepl("BOM_AND_UNBALANCED", res_bad$html, fixed = TRUE))
  expect_true(grepl("BoldTruncated", res_bad$html, fixed = TRUE))
})


# =============================================================================
# 4. Torture-Test Fixtures in samples/ (executed when fixtures exist)
# =============================================================================

test_that("Torture fixture: samples/torture_redline_contract.docx converts cleanly when present", {
  p <- file.path(SAMPLES_DIR, "torture_redline_contract.docx")
  skip_if_not(file.exists(p), "torture_redline_contract.docx not present in samples/")

  res <- expect_no_error(doc_to_html(p))
  expect_s3_class(res, "word2html_result")
  expect_equal(res$meta$format, "docx")
  expect_gte(res$meta$page_count, 1L)
  expect_true(grepl("word2html-textbox", res$html, fixed = TRUE))
  expect_true(grepl("word2html-math-para", res$html, fixed = TRUE))
  expect_false(grepl('href\\s*=\\s*"\\s*(javascript|vbscript|data):', res$html, ignore.case = TRUE))
  expect_false(grepl("OBSOLETE_DELETED_CLAUSE_DO_NOT_SHOW", res$html, fixed = TRUE))
  expect_false(grepl("VML_FALLBACK_DUPLICATE_GUARD", res$html, fixed = TRUE))
  expect_false(grepl("OBSOLETE_DELETED_ROW", res$html, fixed = TRUE))
})

test_that("Torture fixture: samples/torture_dashboard_mixed.docx converts cleanly when present", {
  p <- file.path(SAMPLES_DIR, "torture_dashboard_mixed.docx")
  skip_if_not(file.exists(p), "torture_dashboard_mixed.docx not present in samples/")

  res <- expect_no_error(doc_to_html(p))
  expect_s3_class(res, "word2html_result")
  expect_equal(res$meta$format, "docx")
  expect_gte(res$meta$page_count, 2L)
  expect_true(grepl('data-orientation="portrait"', res$html, fixed = TRUE))
  expect_true(grepl('data-orientation="landscape"', res$html, fixed = TRUE))
  expect_gte(res$meta$tables_count, 1L)
  expect_false(grepl('href\\s*=\\s*"\\s*(javascript|vbscript|data):', res$html, ignore.case = TRUE))
})

test_that("Torture fixture: samples/torture_complex.rtf converts cleanly when present", {
  p <- file.path(SAMPLES_DIR, "torture_complex.rtf")
  skip_if_not(file.exists(p), "torture_complex.rtf not present in samples/")

  res <- expect_no_error(doc_to_html(p))
  expect_s3_class(res, "word2html_result")
  expect_equal(res$meta$format, "rtf")
  expect_gte(res$meta$page_count, 1L)
  expect_gte(res$meta$tables_count, 2L)
  expect_true(grepl("word2html-textbox", res$html, fixed = TRUE))
  expect_true(grepl("\U0001F680", res$html, fixed = TRUE))
  expect_false(grepl('href\\s*=\\s*"\\s*(javascript|vbscript|data):', res$html, ignore.case = TRUE))
  expect_false(grepl("DELETED_RTF_TEXT_HIDDEN", res$html, fixed = TRUE))
  expect_false(grepl("NONESTTABLES_DUPLICATE_GUARD", res$html, fixed = TRUE))
})


# =============================================================================
# 5. Widget & Shiny Proxy API (R/widget.R)
# =============================================================================

test_that("doc_viewer() supports legacy args, new aliases, empty docs, and word_count metadata", {
  skip_if_not_installed("htmltools")
  skip_if_not_installed("jsonlite")

  d1 <- doc_to_html(SAMPLE_PATHS[["parity_docx"]])
  d2 <- doc_to_html(SAMPLE_PATHS[["parity_rtf"]])

  # 1. Legacy arguments
  w_legacy <- doc_viewer(
    docs = list(d1, d2),
    active = 2L,
    mode = "web",
    zoom = 125,
    show_outline = FALSE,
    theme = "dark"
  )
  p_legacy <- extract_viewer_payload(w_legacy)
  expect_false(is.null(p_legacy))
  expect_equal(length(p_legacy$docs), 2L)
  expect_equal(p_legacy$active, 2L)
  expect_equal(p_legacy$mode, "web")
  expect_equal(p_legacy$zoom, 125)
  expect_false(isTRUE(p_legacy$show_outline))
  expect_true(isTRUE(p_legacy$show_toolbar))
  expect_equal(p_legacy$theme, "dark")
  expect_gt(p_legacy$docs[[1L]]$meta$word_count, 0L)
  expect_gt(p_legacy$docs[[2L]]$meta$word_count, 0L)

  # 2. Modern aliases (view_mode, initial_zoom, show_sidebar, show_toolbar, active_doc by filename)
  w_alias <- doc_viewer(
    docs = list("alpha.docx" = d1, "beta.rtf" = d2),
    view_mode = "split",
    initial_zoom = "fit-page",
    show_sidebar = FALSE,
    show_toolbar = FALSE,
    active_doc = "beta.rtf",
    theme = "light"
  )
  p_alias <- extract_viewer_payload(w_alias)
  expect_equal(p_alias$mode, "split")
  expect_equal(p_alias$zoom, "fit-page")
  expect_false(isTRUE(p_alias$show_outline))
  expect_false(isTRUE(p_alias$show_toolbar))
  expect_equal(p_alias$active, 2L)
  expect_equal(p_alias$docs[[2L]]$filename, "beta.rtf")

  # 3. Empty docs list
  w_empty <- doc_viewer(docs = list())
  p_empty <- extract_viewer_payload(w_empty)
  expect_equal(length(p_empty$docs), 0L)
  expect_equal(p_empty$active, 1L)
})

test_that("Shiny output/render bindings and doc_viewer_proxy() API work cleanly", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("htmltools")
  skip_if_not_installed("jsonlite")

  # Output & render bindings (both snake_case and camelCase)
  expect_identical(doc_viewer_output, doc_viewerOutput)
  expect_identical(render_doc_viewer, renderDoc_viewer)

  ui_out <- doc_viewer_output("my_viewer", width = "100%", height = "600px")
  expect_true(grepl("my_viewer", as.character(ui_out), fixed = TRUE))

  rend <- render_doc_viewer({ doc_viewer(list()) })
  expect_true(is.function(rend))

  # Proxy error outside Shiny session
  expect_error(doc_viewer_proxy("my_viewer", session = NULL), "Shiny server")

  # Proxy commands with mock Shiny session
  sent <- list()
  mock_session <- list(
    ns = function(id) paste0("mod-", id),
    sendCustomMessage = function(type, message) {
      sent[[length(sent) + 1L]] <<- list(type = type, message = message)
    }
  )

  proxy <- doc_viewer_proxy("viewer1", session = mock_session)
  expect_s3_class(proxy, "doc_viewer_proxy")
  expect_equal(proxy$id, "mod-viewer1")

  d1 <- doc_to_html(SAMPLE_PATHS[["parity_docx"]])
  add_doc_tab(proxy, d1, select = TRUE)
  select_doc_tab(proxy, 1L)
  set_doc_view_mode(proxy, "split")
  set_doc_zoom(proxy, 150)
  set_doc_theme(proxy, "dark")

  expect_equal(length(sent), 5L)
  expect_equal(vapply(sent, `[[`, character(1L), "type"), rep("w2h_proxy", 5L))
  expect_equal(
    vapply(sent, function(x) x$message$method, character(1L)),
    c("add_doc_tab", "select_doc_tab", "set_view_mode", "set_zoom", "set_theme")
  )
  expect_equal(sent[[1L]]$message$id, "mod-viewer1")
  expect_true(isTRUE(sent[[1L]]$message$args$select))
  expect_gt(sent[[1L]]$message$args$doc$meta$word_count, 0L)
  expect_equal(sent[[2L]]$message$args$index, 1L)
  expect_equal(sent[[3L]]$message$args$mode, "split")
  expect_equal(sent[[4L]]$message$args$zoom, 150)
  expect_equal(sent[[5L]]$message$args$theme, "dark")
})

test_that("DOCX vertical merges preserve column indices after preceding non-merged rows and in col 2", {
  non_merged_row <- paste0(
    '<w:tr>',
    '<w:tc><w:p><w:r><w:t>H1</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:p><w:r><w:t>H2</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:p><w:r><w:t>H3</w:t></w:r></w:p></w:tc>',
    '</w:tr>'
  )

  body_xml <- paste0(
    '<w:tbl>',
    '<w:tblGrid><w:gridCol w:w="2400"/><w:gridCol w:w="2400"/><w:gridCol w:w="2400"/></w:tblGrid>',
    non_merged_row, non_merged_row, non_merged_row, non_merged_row,
    '<w:tr>',
    '<w:tc><w:p><w:r><w:t>Row5C1</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:tcPr><w:vMerge w:val="restart"/></w:tcPr><w:p><w:r><w:t>Col2Merged</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:p><w:r><w:t>Row5C3</w:t></w:r></w:p></w:tc>',
    '</w:tr>',
    '<w:tr>',
    '<w:tc><w:p><w:r><w:t>Row6C1</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p><w:r><w:t>Col2Merged</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:p><w:r><w:t>Row6C3</w:t></w:r></w:p></w:tc>',
    '</w:tr>',
    '<w:tr>',
    '<w:tc><w:p><w:r><w:t>Row7C1</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p><w:r><w:t>Col2Merged</w:t></w:r></w:p></w:tc>',
    '<w:tc><w:p><w:r><w:t>Row7C3</w:t></w:r></w:p></w:tc>',
    '</w:tr>',
    '</w:tbl>'
  )

  docx <- make_edge_docx(body_xml)
  on.exit(unlink(docx, force = TRUE), add = TRUE)

  res <- doc_to_html(docx)
  tbl <- res$ast$pages[[1L]]$blocks[[1L]]
  expect_equal(tbl$rows_count, 7L)
  expect_equal(tbl$rows[[5L]]$cells[[2L]]$rowspan, 3L)
  expect_equal(length(tbl$rows[[6L]]$cells), 2L)
  expect_equal(length(tbl$rows[[7L]]$cells), 2L)
  expect_equal(count_fixed(res$html, "Col2Merged"), 1L)
  expect_true(grepl('rowspan="3"', res$html, fixed = TRUE))
})

test_that("Figure-only DOCX, NULL fonts_used in widget, OLE <w:object>, and backslash media targets work cleanly", {
  # 1. Direct <w:drawing> under <w:p> without <w:r> (empty ctx$fonts_used -> character(0L), never NULL)
  extra_rels1 <- '  <Relationship Id="rIdImg1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/image1.png"/>'
  body_xml1 <- paste0(
    '<w:p>',
    '<w:drawing><wp:inline><wp:extent cx="914400" cy="914400"/><wp:docPr id="1" name="Fig 1"/>',
    '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">',
    '<pic:pic><pic:blipFill><a:blip r:embed="rIdImg1"/></pic:blipFill></pic:pic>',
    '</a:graphicData></a:graphic></wp:inline></w:drawing>',
    '</w:p>'
  )
  docx1 <- make_edge_docx(
    body_xml1,
    extra_rels = extra_rels1,
    media = list("image1.png" = tiny_png_raw()),
    include_styles = FALSE,
    include_settings = FALSE
  )
  on.exit(unlink(docx1, force = TRUE), add = TRUE)

  res1 <- doc_to_html(docx1)
  expect_identical(res1$meta$fonts_used, character(0L))
  expect_equal(res1$meta$images_count, 1L)

  item1 <- format_widget_doc_item(res1)
  expect_true(inherits(item1$meta$fonts_used, "AsIs"))
  json1 <- jsonlite::toJSON(item1$meta, auto_unbox = TRUE)
  expect_true(grepl('"fonts_used":[]', json1, fixed = TRUE))
  expect_no_error(doc_viewer(res1))

  # 2. format_widget_doc_item() resilience even when meta$fonts_used is explicitly NULL
  res_null <- res1
  res_null$meta$fonts_used <- NULL
  expect_no_error(item_null <- format_widget_doc_item(res_null))
  expect_identical(as.character(item_null$meta$fonts_used), character(0L))

  # 3. OLE <w:object> preview image with Windows backslash media target
  extra_rels2 <- '  <Relationship Id="rIdOleImg" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media\\image1.png"/>'
  body_xml2 <- paste0(
    '<w:p><w:r><w:object>',
    '<v:shape style="width:120pt;height:90pt"><v:imagedata r:id="rIdOleImg"/></v:shape>',
    '</w:object></w:r></w:p>'
  )
  docx2 <- make_edge_docx(
    body_xml2,
    extra_rels = extra_rels2,
    media = list("image1.png" = tiny_png_raw())
  )
  on.exit(unlink(docx2, force = TRUE), add = TRUE)

  res2 <- doc_to_html(docx2)
  expect_equal(res2$meta$images_count, 1L)
  expect_true(grepl("data:image/png;base64,", res2$html, fixed = TRUE))
})

test_that("EMF (\\emfblip and DOCX image/emf) converts natively to SVG/BMP data URIs in pure base R", {
  i32 <- function(x) writeBin(as.integer(x), raw(), size = 4L, endian = "little")
  i16 <- function(x) writeBin(as.integer(x), raw(), size = 2L, endian = "little")
  u16 <- function(x) writeBin(as.integer(x), raw(), size = 2L, endian = "little")
  pad4 <- function(r) {
    rem <- length(r) %% 4L
    if (rem == 0L) r else c(r, raw(4L - rem))
  }
  rec <- function(itype, payload) {
    sz <- 8L + length(payload)
    c(i32(itype), i32(sz), payload)
  }

  # 1. Build synthetic EMF with vector rect, polyline16, rotated Unicode text, and StretchDIBits bitmap
  hdr_payload <- c(
    i32(c(0L, 0L, 400L, 300L)),   # rclBounds
    i32(c(0L, 0L, 10000L, 7500L)),# rclFrame
    i32(1179469088L),             # " EMF"
    i32(65536L),                  # nVersion
    i32(0L), i32(0L), i32(1L),    # nBytes, nRecords, nHandles (placeholder, works cleanly)
    i16(0L), i16(0L), i32(0L),    # sReserved, nDescription, offDescription
    i32(0L),                      # nPalEntries
    i32(c(1920L, 1080L)),         # szlDevice
    i32(c(508L, 286L))            # szlMillimeters
  )
  # Create pen (ih=1, width=2, blue #0000FF = 0x00FF0000) & brush (ih=2, light gray #E0E0E0)
  r_pen <- rec(38L, c(i32(1L), i32(0L), i32(2L), i32(0L), i32(0x00FF0000L)))
  r_br  <- rec(39L, c(i32(2L), i32(0L), i32(0x00E0E0E0L), i32(0L)))
  r_sel1 <- rec(37L, i32(1L))
  r_sel2 <- rec(37L, i32(2L))
  r_rect <- rec(43L, i32(c(20L, 20L, 380L, 280L)))
  r_poly <- rec(87L, c(i32(c(30L, 100L, 350L, 250L)), i32(3L), i16(c(30L, 250L, 180L, 120L, 350L, 100L))))

  # Font (ih=3): height=-14, escapement=900 (90 deg), bold=700, "Arial"
  face_u16 <- c(utf8ToInt("Arial"), rep(0L, 32L - 5L))
  r_fnt <- rec(82L, c(
    i32(3L), i32(-14L), i32(0L), i32(900L), i32(900L), i32(700L),
    as.raw(c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L)),
    unlist(lapply(face_u16, u16), use.names = FALSE)
  ))
  r_sel3 <- rec(37L, i32(3L))
  txt_codes <- utf8ToInt("Y-Axis")
  txt_raw <- pad4(unlist(lapply(txt_codes, u16), use.names = FALSE))
  # EMR_EXTTEXTOUTW (84): 76-byte header + string
  r_txt <- rec(84L, c(
    i32(c(0L, 0L, 400L, 300L)), # rclBounds
    i32(1L),                    # iGraphicsMode
    writeBin(1.0, raw(), size = 4L, endian = "little"),
    writeBin(1.0, raw(), size = 4L, endian = "little"),
    i32(c(15L, 150L)),          # ptlReference
    i32(length(txt_codes)),     # nChars
    i32(76L),                   # offString
    i32(0L),                    # fOptions
    i32(c(0L, 0L, 0L, 0L)),     # rcl
    i32(0L),                    # offDx
    txt_raw
  ))

  # EMR_STRETCHDIBITS (81) with a 2x2 24-bit DIB
  bmi_raw <- c(i32(40L), i32(2L), i32(2L), i16(1L), i16(24L), i32(0L), i32(16L), i32(0L), i32(0L), i32(0L), i32(0L))
  bits_raw <- as.raw(c(255,0,0, 0,255,0, 0,0, 0,0,255, 255,255,255, 0,0))
  # 80-byte header -> offBmiSrc=80, offBitsSrc=80+40=120
  r_dib <- rec(81L, c(
    i32(c(0L, 0L, 100L, 100L)), # rclBounds
    i32(c(50L, 50L)),           # xDest, yDest
    i32(c(0L, 0L, 2L, 2L)),     # xSrc, ySrc, cxSrc, cySrc
    i32(80L), i32(length(bmi_raw)),
    i32(120L), i32(length(bits_raw)),
    i32(0L),                    # iUsageSrc
    i32(0x00CC0020L),           # SRCCOPY
    i32(c(64L, 48L)),           # cxDest, cyDest
    bmi_raw, bits_raw
  ))
  r_eof <- rec(14L, c(i32(0L), i32(0L), i32(20L)))

  emf_raw <- c(rec(1L, hdr_payload), r_pen, r_br, r_sel1, r_sel2, r_rect, r_poly, r_fnt, r_sel3, r_txt, r_dib, r_eof)

  # Test inside DOCX
  extra_rels <- '  <Relationship Id="rIdEmf1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/fig1.emf"/>'
  body_xml <- paste0(
    '<w:p><w:r><w:drawing><wp:inline><wp:extent cx="3657600" cy="2743200"/><wp:docPr id="1" name="Fig1"/>',
    '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">',
    '<pic:pic><pic:blipFill><a:blip r:embed="rIdEmf1"/></pic:blipFill></pic:pic>',
    '</a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>'
  )
  docx_emf <- make_edge_docx(body_xml, extra_rels = extra_rels, media = list("fig1.emf" = emf_raw))
  on.exit(unlink(docx_emf, force = TRUE), add = TRUE)

  res_d <- doc_to_html(docx_emf)
  expect_equal(res_d$meta$images_count, 1L)
  expect_false(grepl("data:image/emf", res_d$html, fixed = TRUE))
  expect_true(grepl("data:image/svg+xml;base64,", res_d$html, fixed = TRUE))

  # Decode SVG base64 payload and verify vector + rotated text + embedded DIB bitmap
  b64_m <- regmatches(res_d$html, regexpr("data:image/svg\\+xml;base64,([A-Za-z0-9+/=]+)", res_d$html, perl = TRUE))
  b64_str <- sub("^data:image/svg\\+xml;base64,", "", b64_m)
  b64_decode <- function(s) {
    alph <- c(LETTERS, letters, as.character(0:9), "+", "/")
    chars <- strsplit(gsub("=+$", "", s), "")[[1L]]
    vals <- match(chars, alph) - 1L
    out <- raw(0L)
    i <- 1L
    while (i + 1L <= length(vals)) {
      v1 <- vals[i]; v2 <- vals[i + 1L]
      out <- c(out, as.raw(bitwOr(bitwShiftL(v1, 2L), bitwShiftR(v2, 4L))))
      if (i + 2L <= length(vals)) {
        v3 <- vals[i + 2L]
        out <- c(out, as.raw(bitwOr(bitwShiftL(bitwAnd(v2, 15L), 4L), bitwShiftR(v3, 2L))))
        if (i + 3L <= length(vals)) {
          v4 <- vals[i + 3L]
          out <- c(out, as.raw(bitwOr(bitwShiftL(bitwAnd(v3, 3L), 6L), v4)))
        }
      }
      i <- i + 4L
    }
    rawToChar(out)
  }
  svg_txt <- b64_decode(b64_str)
  expect_true(grepl("<svg ", svg_txt, fixed = TRUE))
  expect_true(grepl("<rect ", svg_txt, fixed = TRUE))
  expect_true(grepl("<polyline ", svg_txt, fixed = TRUE))
  expect_true(grepl('transform="rotate(-90 ', svg_txt, fixed = TRUE))
  expect_true(grepl(">Y-Axis</text>", svg_txt, fixed = TRUE))
  expect_true(grepl("data:image/bmp;base64,", svg_txt, fixed = TRUE))

  # Test inside RTF (\emfblip)
  emf_hex <- paste0(as.character(emf_raw), collapse = "")
  rtf_emf <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}",
    "\\pard{\\pict\\emfblip\\picwgoal5760\\pichgoal4320 ", emf_hex, "}\\par}"
  )
  tf_rtf <- tempfile(fileext = ".rtf"); on.exit(unlink(tf_rtf, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf_emf)), tf_rtf)
  res_r <- doc_to_html(tf_rtf)
  expect_equal(res_r$meta$images_count, 1L)
  expect_true(grepl("data:image/svg+xml;base64,", res_r$html, fixed = TRUE))
})

test_that("emf_to_svg_data_uri decodes EMF+ lines/rects/dashes and clears full-bounds EMR_EXTSELECTCLIPRGN", {
  u32 <- function(x) {
    v <- as.numeric(x)
    s <- ifelse(v >= 2147483648, v - 4294967296, v)
    writeBin(as.integer(s), raw(), size = 4L, endian = "little")
  }
  i32 <- function(x) writeBin(as.integer(x), raw(), size = 4L, endian = "little")
  u16 <- function(x) writeBin(as.integer(x), raw(), size = 2L, endian = "little")
  f32 <- function(x) writeBin(as.numeric(x), raw(), size = 4L, endian = "little")
  emr_rec <- function(itype, payload) {
    sz <- 8L + length(payload)
    c(u32(itype), u32(sz), payload)
  }
  ep_rec <- function(rtype, rflags, rdata) {
    sz <- 12L + length(rdata)
    c(u16(rtype), u16(rflags), u32(sz), u32(length(rdata)), rdata)
  }

  # 1. EMF+ records inside EMR_COMMENT (70)
  ep_hdr <- ep_rec(0x4001L, 0L, c(u32(0xDBC01002), u32(1L), f32(96), f32(96)))
  # Pen object id=0 (otype=2 -> flags = 0x0200), custom dash [4, 2], width=2, color=#FF1F77B4
  pen_data <- c(
    u32(0xDBC01002), u32(0L), u32(0x0120L), u32(2L), f32(2.0),
    u32(5L), u32(2L), f32(c(4.0, 2.0)),
    u32(0xDBC01002), u32(0L), u32(0xFF1F77B4)
  )
  ep_pen <- ep_rec(0x4008L, 0x0200L, pen_data)
  ep_rect <- ep_rec(0x400BL, 0L, c(u32(1L), f32(c(50, 20, 700, 320))))
  ep_line <- ep_rec(0x400DL, 0L, c(u32(3L), f32(c(60, 300, 300, 200, 650, 100))))
  ep_stream <- c(ep_hdr, ep_pen, ep_rect, ep_line)
  rec_comment <- emr_rec(70L, c(u32(4L + length(ep_stream)), u32(0x2B464D45), ep_stream))

  # 2. Small clip then full-bounds clip via EMR_EXTSELECTCLIPRGN (75)
  make_clip_rgn <- function(l, t, r, b) {
    rgnhdr <- c(u32(32L), u32(1L), u32(1L), u32(16L), i32(c(l, t, r, b)))
    rgnrect <- i32(c(l, t, r, b))
    emr_rec(75L, c(u32(48L), u32(5L), rgnhdr, rgnrect))
  }
  rec_clip_small <- make_clip_rgn(0L, 0L, 100L, 400L)
  rec_clip_full  <- make_clip_rgn(0L, 0L, 800L, 400L)

  # 3. GDI text after full-bounds clip restore: must NOT be clipped
  lbl_utf16 <- unlist(lapply(utf8ToInt("Cumulative Probability"), function(cp) u16(cp)))
  n_chars <- length(lbl_utf16) %/% 2L
  rec_txt <- emr_rec(84L, c(
    i32(c(0L, 0L, 800L, 400L)), u32(1L), f32(1.0), f32(1.0),
    i32(c(15L, 200L)), u32(n_chars), u32(76L), u32(0L),
    i32(c(0L, 0L, 0L, 0L)), u32(0L), lbl_utf16
  ))

  rec_eof <- emr_rec(14L, c(u32(0L), u32(16L), u32(20L)))
  body <- c(rec_comment, rec_clip_small, rec_clip_full, rec_txt, rec_eof)
  total_sz <- 88L + length(body)
  hdr <- c(
    u32(1L), u32(88L), i32(c(0L, 0L, 800L, 400L)), i32(c(0L, 0L, 21167L, 10583L)),
    u32(0x464D4520), u32(0x00010000), u32(total_sz), u32(7L), u16(0L), u16(0L),
    u32(0L), u32(88L), u32(0L), i32(c(800L, 400L)), i32(c(212L, 106L))
  )
  emf_raw <- c(hdr, body)

  uri <- emf_to_svg_data_uri(emf_raw)
  expect_true(is.character(uri) && startsWith(uri, "data:image/svg+xml;base64,"))
  b64_str <- sub("^data:image/svg\\+xml;base64,", "", uri)
  b64_decode <- function(s) {
    tbl <- c(LETTERS, letters, as.character(0:9), "+", "/")
    ch <- strsplit(gsub("[^A-Za-z0-9+/=]", "", s), "", fixed = TRUE)[[1L]]
    out <- raw(0L); i <- 1L
    while (i + 3L <= length(ch)) {
      v <- match(ch[i:(i + 3L)], tbl) - 1L; v[is.na(v)] <- 0L
      b1 <- bitwOr(bitwShiftL(v[1L], 2L), bitwShiftR(v[2L], 4L))
      b2 <- bitwOr(bitwShiftL(bitwAnd(v[2L], 15L), 4L), bitwShiftR(v[3L], 2L))
      b3 <- bitwOr(bitwShiftL(bitwAnd(v[3L], 3L), 6L), v[4L])
      if (ch[i + 2L] == "=") out <- c(out, as.raw(b1))
      else if (ch[i + 3L] == "=") out <- c(out, as.raw(c(b1, b2)))
      else out <- c(out, as.raw(c(b1, b2, b3)))
      i <- i + 4L
    }
    rawToChar(out)
  }
  svg_txt <- b64_decode(b64_str)
  expect_true(grepl("<rect ", svg_txt, fixed = TRUE))
  expect_true(grepl("<polyline ", svg_txt, fixed = TRUE))
  expect_true(grepl('stroke-dasharray="8,4"', svg_txt, fixed = TRUE))
  expect_true(grepl(">Cumulative Probability</text>", svg_txt, fixed = TRUE))
  expect_false(grepl('clip-path="url(#emfclip1)"[^>]*>Cumulative Probability</text>', svg_txt))
})
