test_that("RTF clinical_memo matches exact Word RTF 1.9 ground-truth specification", {
  res <- doc_to_html(SAMPLE_PATHS[["clinical_memo"]])
  expect_s3_class(res, "word2html_result")
  expect_equal(res$meta$format, "rtf")

  # 1. Exact 2 pages, US Letter dimensions, 72pt margins
  expect_equal(res$meta$page_count, 2L)
  expect_equal(res$meta$page_size_pt$width, 612, tolerance = 0.05)
  expect_equal(res$meta$page_size_pt$height, 792, tolerance = 0.05)
  expect_equal(res$meta$margins_pt$top, 72, tolerance = 0.05)
  expect_equal(res$meta$margins_pt$left, 72, tolerance = 0.05)

  # 2. Font table & color table accuracy
  expect_true(all(c("Arial", "Courier New", "Georgia", "Times New Roman") %in% res$meta$fonts_used))
  html <- res$html
  expect_true(grepl("color: #1F4E79", html, fixed = TRUE))
  expect_true(grepl("color: #38761D", html, fixed = TRUE))
  expect_true(grepl("color: #C00000", html, fixed = TRUE))
  expect_true(grepl("background-color: #FFF2CC", html, fixed = TRUE))
  expect_true(grepl("text-decoration-line: line-through", html, fixed = TRUE))

  # 3. Unicode (\uN) and Windows-1252 (\'hh) decoding + smart quotes & em-dash
  expect_true(grepl("\u03B1 = 0.05", html, fixed = TRUE))       # alpha
  expect_true(grepl("\u03B2 = 0.10", html, fixed = TRUE))       # beta
  expect_true(grepl("\u2265 95%", html, fixed = TRUE))          # >=
  expect_true(grepl("34.6% \u00B1 2.1%", html, fixed = TRUE))   # +-
  expect_true(grepl("\u20AC12,450", html, fixed = TRUE))        # Euro sign CP1252 0x80
  expect_true(grepl("\u201CExact Parity\u201D", html, fixed = TRUE))
  expect_true(grepl("\u2018Zero Pandoc\u2019", html, fixed = TRUE))
  expect_true(grepl("\u2014", html, fixed = TRUE))              # emdash

  # 4. RTF table ground truth (5 rows x 4 cols, exact widths, colspan & rowspan merges)
  expect_equal(res$meta$tables_count, 1L)
  tbl_ast <- NULL
  for (blk in res$ast$pages[[1L]]$blocks) {
    if (identical(blk$type, "table")) { tbl_ast <- blk; break }
  }
  expect_false(is.null(tbl_ast))
  expect_equal(tbl_ast$rows_count, 5L)
  expect_equal(tbl_ast$cols_count, 4L)
  expect_equal(tbl_ast$col_widths_pt, c(110, 120, 120, 118), tolerance = 0.05)

  # Horizontal merge (\clmgf / \clmrg) in header row cols 3-4
  expect_equal(tbl_ast$rows[[1L]]$cells[[3L]]$colspan, 2L)
  expect_equal(tbl_ast$rows[[1L]]$cells[[1L]]$bg, "#1F4E79")
  # Vertical merge (\clvmgf / \clvmrg) on rows 3-4 col 1
  expect_equal(tbl_ast$rows[[3L]]$cells[[1L]]$rowspan, 2L)
  expect_equal(tbl_ast$rows[[5L]]$cells[[1L]]$bg, "#FFF2CC")
  expect_true(grepl("double #1F4E79", tbl_ast$rows[[5L]]$cells[[1L]]$borders$bottom, fixed = TRUE))

  # 5. Embedded RTF \pngblip image & footnotes & headers/footers
  expect_equal(res$meta$images_count, 1L)
  expect_true(grepl("data:image/png;base64,", html, fixed = TRUE))
  expect_equal(res$ast$images[[1L]]$width_pt, 360, tolerance = 0.1)
  expect_equal(res$ast$images[[1L]]$height_pt, 180, tolerance = 0.1)
  expect_true(grepl("Intent-to-treat population", html, fixed = TRUE))
  expect_true(grepl("Protocol BIO-2026", html, fixed = TRUE))
})

test_that("RTF monospace space-aligned tables preserve exact spacing, line pitch, and landscape geometry", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0\n",
    "{\\fonttbl\\f0\\fmodern\\fprq1{\\*\\panose 02070309020205020404}SAS Monospace;\\f1\\fmodern\\fprq1 Letter Gothic;\\f2\\fmodern\\fprq1 Lucida Console;}\n",
    "\\landscape\\paperw12240\\paperh15840\\margl720\\margr720\\margt720\\margb720\n",
    "\\pard\\qj\\sl-180\\f0\\fs18 ",
    "Parameter                 Arm A (N=100)       Arm B (N=100)       \\~\\~\\~\\~\\par\n",
    "\\pard\\ql\\sl-180\\f0\\fs18 ",
    "{\\ul ------------------------------------------------------------}   \\par\n",
    "\\pard\\ql\\sl-180\\f0\\fs18 ",
    "  Age (years)\tMean\\enspace\\emspace 45.2   \\expnd4\\charscalex90 46.1    \\par\n",
    "}"
  )
  tf <- tempfile(fileext = ".rtf")
  on.exit(unlink(tf, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf)), tf)

  res <- doc_to_html(tf)
  expect_equal(res$meta$page_size_pt$orientation, "landscape")
  expect_equal(res$meta$page_size_pt$width, 792, tolerance = 0.05)
  expect_equal(res$meta$page_size_pt$height, 612, tolerance = 0.05)

  # Flat fonttbl with nested \*\panose parsed all 3 monospace fonts
  expect_true("SAS Monospace" %in% res$meta$fonts_used)
  expect_true(grepl("'SAS Monospace', 'Courier New', 'Liberation Mono', 'Courier', monospace", res$html, fixed = TRUE))
  expect_true(grepl("font-kerning: none", res$html, fixed = TRUE))
  expect_true(grepl("font-variant-ligatures: none", res$html, fixed = TRUE))

  # \sl-180 without \slmult0 -> exact 9pt line-height
  expect_true(grepl("line-height: 9pt", res$html, fixed = TRUE))

  # \qj on monospace never emits word-spacing: -0.025em
  expect_false(grepl("word-spacing: -0.025em", res$html, fixed = TRUE))

  # Trailing unstyled spaces/\~ stripped on left/justified line, while underlined dashes & leading/internal spaces preserved
  expect_false(grepl("Arm B \\(N=100\\)\\s+\u00A0", res$html))
  expect_true(grepl("  Age (years)", res$html, fixed = TRUE))
  expect_true(grepl("------------------------------------------------------------", res$html, fixed = TRUE))

  # Literal ASCII tab (\t) became .word2html-tab; \enspace/\emspace, \expnd4 (1pt), \charscalex90 (scaleX(0.9)) rendered
  expect_true(grepl("word2html-tab", res$html, fixed = TRUE))
  expect_true(grepl("\u2002\u2003", res$html, fixed = TRUE))
  expect_true(grepl("letter-spacing: 1pt", res$html, fixed = TRUE))
  expect_true(grepl("scaleX(0.9)", res$html, fixed = TRUE))
})

test_that("RTF prevents phantom blank lines from \\contextualspace, \\s0 in tables, \\trpaddft0, and stray \\par", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0\n",
    "{\\fonttbl{\\f0\\fmodern\\fprq1 Courier New;}}\n",
    "{\\stylesheet{\\s0\\f0\\fs20\\sa200 Normal;}{\\s1\\sbasedon0\\sb120\\sa120\\contextualspace TableRow;}}\n",
    "\\pard\\s1 Line One\\par\n",
    "\\pard\\s1 Line Two\\par\n",
    "\\trowd\\trgaph0\\trpaddt144\\trpaddft0\\trpaddb144\\trpaddfb0\\cellx3600\\cellx7200\n",
    "\\pard\\intbl\\s0 Cell A\\cell\\pard\\intbl\\s0 Cell B\\cell\\row\n",
    "\\par\n",
    "\\pard\\intbl\\s0 Cell C\\cell\\pard\\intbl\\s0 Cell D\\cell\\row\n",
    "\\pard\\page\\par\n",
    "\\pard PageTwoText\\par\n",
    "}"
  )
  tf <- tempfile(fileext = ".rtf")
  on.exit(unlink(tf, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf)), tf)

  res <- doc_to_html(tf)
  # \contextualspace suppressed margin-bottom on Line One and margin-top on Line Two
  expect_true(grepl("margin-top: 6pt; margin-bottom: 0pt[^>]*>[^<]*<span[^>]*>Line One", res$html))
  expect_true(grepl("margin-top: 0pt; margin-bottom: 6pt[^>]*>[^<]*<span[^>]*>Line Two", res$html))

  # Stray \par after \row did NOT split the table or inject an empty paragraph
  expect_equal(res$meta$tables_count, 1L)
  expect_false(grepl("word2html-empty-p", res$body_html, fixed = TRUE))

  # \s0 \sa200 suppressed in table cells (margin-bottom: 0pt) and \trpaddft0 -> padding-top: 0pt
  expect_true(grepl("padding-top: 0pt; padding-right: 0pt; padding-bottom: 0pt; padding-left: 0pt[^>]*><p[^>]*margin-bottom: 0pt[^>]*>[^<]*<span[^>]*>Cell A", res$html))

  # \pard\page\par produced 2 pages without a leading empty paragraph on page 2
  expect_equal(res$meta$page_count, 2L)
  expect_equal(length(res$ast$pages[[2L]]$blocks), 1L)
})

test_that("RTF grouped-column vertical merges collapse repeated labels (with or without \\clvmgf) and handle \\v hidden text", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0\n",
    "{\\fonttbl{\\f0 Arial;}}\n",
    "{\\stylesheet{\\s0\\f0\\fs20 Normal;}{\\s5\\v HiddenMarker;}}\n",
    "\\trowd\\trhdr\\cellx2160\\cellx5400\n",
    "\\pard\\intbl Group\\cell\\pard\\intbl Value\\cell\\row\n",
    # Case 1: explicit \clvmgf + \clvmrg with copied label in row 2
    "\\trowd\\cellx2160\\cellx5400\n",
    "\\pard\\intbl Cohort A\\cell\\pard\\intbl 12 (12.0%)\\cell\\row\n",
    "\\trowd\\clvmrg\\clbrdrb\\brdrs\\brdrw15\\cellx2175\\cellx5400\n",
    "\\pard\\intbl Cohort A\\cell\\pard\\intbl 18 (18.0%)\\cell\\row\n",
    # Case 2: \clvmgf + \clvmrg with copied label
    "\\trowd\\clvmgf\\cellx2160\\cellx5400\n",
    "\\pard\\intbl Cohort B\\cell\\pard\\intbl 25 (25.0%)\\cell\\row\n",
    "\\trowd\\clvmrg\\cellx2160\\cellx5400\n",
    "\\pard\\intbl Cohort B\\cell\\pard\\intbl 30 (30.0%)\\cell\\row\n",
    "\\pard\\s5 HIDDEN_TEXT {\\v0 VISIBLE_OVERRIDE}\\par\n",
    "}"
  )
  tf <- tempfile(fileext = ".rtf")
  on.exit(unlink(tf, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf)), tf)

  res <- doc_to_html(tf)
  tbl <- res$ast$pages[[1L]]$blocks[[1L]]
  expect_equal(tbl$cols_count, 2L)
  expect_equal(tbl$rows_count, 5L)

  # Both Cohort A (omitted \clvmgf + 15 twip \cellx jitter) and Cohort B collapsed to rowspan = 2
  expect_equal(tbl$rows[[2L]]$cells[[1L]]$rowspan, 2L)
  expect_equal(length(tbl$rows[[3L]]$cells), 1L)
  expect_equal(tbl$rows[[3L]]$cells[[1L]]$text, "18 (18.0%)")
  expect_false(is.null(tbl$rows[[2L]]$cells[[1L]]$borders$bottom))

  expect_equal(tbl$rows[[4L]]$cells[[1L]]$rowspan, 2L)
  expect_equal(length(tbl$rows[[5L]]$cells), 1L)
  expect_equal(tbl$rows[[5L]]$cells[[1L]]$text, "30 (30.0%)")

  # Only one visible occurrence of Cohort A and Cohort B in rendered HTML
  expect_equal(length(gregexpr("Cohort A", res$html, fixed = TRUE)[[1L]]), 1L)
  expect_equal(length(gregexpr("Cohort B", res$html, fixed = TRUE)[[1L]]), 1L)

  # \s5 \v hidden text has display: none and is omitted from AST text, while \v0 is visible
  expect_true(grepl("display: none[^>]*>HIDDEN_TEXT", res$html))
  p_ast <- res$ast$pages[[1L]]$blocks[[2L]]
  expect_false(grepl("HIDDEN_TEXT", p_ast$text, fixed = TRUE))
  expect_true(grepl("VISIBLE_OVERRIDE", p_ast$text, fixed = TRUE))
})

test_that("RTF honors Word swapped \\clpadt/\\clpadl padding, direct overrides before \\sN, \\csN styles, and hidden inter-row anchors", {
  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0\n",
    "{\\fonttbl{\\f0\\fmodern\\fprq1 Courier New;}}\n",
    "{\\colortbl;\\red0\\green0\\blue0;\\red255\\green255\\blue255;}\n",
    "{\\stylesheet\n",
    "  {\\s0\\f0\\fs18\\cf1 Normal;}\n",
    "  {\\s15\\sbasedon0\\f0\\fs18\\cf1 TableCell;}\n",
    "  {\\*\\cs16\\cf2 WhiteCharStyle;}\n",
    "}\n",
    # Row 1: \clpadt360\clpadft3 -> left: 18pt, top: 0pt; \clpadl120\clpadfl3 -> top: 6pt
    "\\trowd\\trgaph0\\clvmgf\\clpadt360\\clpadft3\\clpadl120\\clpadfl3\\cellx3600\\cellx7200\n",
    "\\pard\\intbl\\s15 GroupLabel\\cell\\pard\\intbl\\s15 Row1Val\\cell\\row\n",
    # Hidden anchor paragraph between table rows must NOT split table or break \clvmrg
    "\\pard{\\v IDX_ANCHOR}\\par\n",
    # Row 2: \clpadt720\clpadft3 -> left: 36pt; \clvmrg collapses GroupLabel; \cf2 before \s15 stays white (#FFFFFF)
    "\\trowd\\trgaph0\\clvmrg\\clpadt720\\clpadft3\\cellx3600\\cellx7200\n",
    "\\pard\\intbl\\cf2\\s15 GroupLabel\\cell\\pard\\intbl\\s15 {\\cs16 WhiteStyled}\\cell\\row\n",
    # Standalone paragraph verifying \cf2 before \s15 stays #FFFFFF
    "\\pard\\cf2\\s15 DirectWhiteBeforeStyle\\par\n",
    "}"
  )
  tf <- tempfile(fileext = ".rtf")
  on.exit(unlink(tf, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf)), tf)

  res <- doc_to_html(tf)

  # 1. Word swapped \clpadt/\clpadl: \clpadt360 -> padding-left: 18pt, \clpadl120 -> padding-top: 6pt
  expect_true(grepl("padding-top: 6pt; padding-right: 0pt; padding-bottom: 0pt; padding-left: 18pt", res$html, fixed = TRUE))

  # 2. Hidden inter-row anchor did NOT split the table & \clvmrg collapsed GroupLabel
  expect_equal(res$meta$tables_count, 1L)
  tbl <- res$ast$pages[[1L]]$blocks[[1L]]
  expect_equal(tbl$rows_count, 2L)
  expect_equal(tbl$rows[[1L]]$cells[[1L]]$rowspan, 2L)
  expect_equal(length(tbl$rows[[2L]]$cells), 1L)
  expect_equal(length(gregexpr("GroupLabel", res$html, fixed = TRUE)[[1L]]), 1L)

  # 3. Direct \cf2 before \s15 and \cs16 character style both produce color: #FFFFFF
  expect_true(grepl("color: #FFFFFF[^>]*>WhiteStyled", res$html))
  expect_true(grepl("color: #FFFFFF[^>]*>DirectWhiteBeforeStyle", res$html))
})

test_that("SAS ODS RTF vertical merges collapse after preceding title and \\trhdr rows", {
  make_group <- function(label) {
    statuses <- c("TE ADA+", "TE ADA-", "Inconclusive", "N/E")
    rows <- character(length(statuses))
    for (i in seq_along(statuses)) {
      vtag <- if (i == 1L) "\\clvmgf" else "\\clvmrg"
      rows[i] <- paste0(
        "\\trowd\\trkeep\\trql\\trgaph0",
        "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\ql\\f1{", label, "\\cell}",
        "\\cltxlrtb\\clvertalt", vtag, "\\clpadt40\\clpadft3\\cellx5740",
        "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\ql\\f1{", statuses[i], "\\cell}",
        "\\cltxlrtb\\clvertalt\\clpadt40\\clpadft3\\cellx8898",
        "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{10\\cell}",
        "\\cltxlrtb\\clvertalt\\clpadt40\\clpadft3\\cellx10045",
        "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{1\\cell}",
        "\\cltxlrtb\\clvertalt\\clpadt40\\clpadft3\\cellx11192",
        "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{(10)\\cell}",
        "\\cltxlrtb\\clvertalt\\clpadt40\\clpadft3\\cellx12914{\\row}"
      )
    }
    paste(rows, collapse = "")
  }

  rtf <- paste0(
    "{\\rtf1\\ansi\\deff0",
    "{\\fonttbl{\\f0\\fmodern Courier New;}{\\f1\\fmodern Courier New;}}",
    "{\\colortbl;\\red0\\green0\\blue0;}",
    "\\landscape\\paperw15840\\paperh12240\\margl1440\\margr1440\\margt1440\\margb1440",
    "\\trowd\\trkeep\\trql\\trgaph0\\pard\\plain\\intbl\\sb0\\sa0\\fs16\\cf1\\ql\\f1{Title 1\\cell}\\cltxlrtb\\clvertalt\\cellx12960{\\row}",
    "\\trowd\\trkeep\\trql\\trgaph0\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\ql\\f1{Title 2\\cell}\\cltxlrtb\\clvertalt\\cellx12960{\\row}",
    "\\trowd\\trkeep\\trql\\trgaph0\\pard\\plain\\intbl\\sb0\\sa0\\fs16\\cf1\\ql\\f1{Title 3\\cell}\\cltxlrtb\\clvertalt\\cellx12960{\\row}",
    "\\trowd\\trkeep\\trhdr\\trql\\trgaph0",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{\\cell}\\clbrdrt\\brdrs\\brdrw20\\brdrcf1\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx8898",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{{TZP MTD}{\\line}(N=108)\\cell}\\clbrdrt\\brdrs\\brdrw20\\brdrcf1\\clbrdrb\\brdrs\\brdrw19\\brdrcf0\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx12914{\\row}",
    "\\trowd\\trkeep\\trhdr\\trql\\trgaph0",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\ql\\f1{Event\\cell}\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx5740",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\ql\\f1{Status\\cell}\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx8898",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{M\\cell}\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx10045",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{m\\cell}\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx11192",
    "\\pard\\plain\\intbl\\keepn\\sb0\\sa0\\fs16\\cf1\\qc\\f1{(%)\\cell}\\cltxlrtb\\clvertalb\\clpadt40\\clpadft3\\cellx12914{\\row}",
    make_group("GroupAlpha"),
    make_group("GroupBeta"),
    "}"
  )

  tf <- tempfile(fileext = ".rtf")
  on.exit(unlink(tf, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf)), tf)

  res <- doc_to_html(tf)
  expect_equal(res$meta$tables_count, 1L)
  tbl <- res$ast$pages[[1L]]$blocks[[1L]]
  expect_equal(tbl$rows_count, 13L)

  expect_equal(tbl$rows[[6L]]$cells[[1L]]$rowspan, 4L)
  for (r in 7:9) expect_equal(length(tbl$rows[[r]]$cells), 4L)

  expect_equal(tbl$rows[[10L]]$cells[[1L]]$rowspan, 4L)
  for (r in 11:13) expect_equal(length(tbl$rows[[r]]$cells), 4L)

  expect_equal(length(gregexpr("GroupAlpha", res$html, fixed = TRUE)[[1L]]), 1L)
  expect_equal(length(gregexpr("GroupBeta", res$html, fixed = TRUE)[[1L]]), 1L)
  expect_true(grepl('rowspan="4"', res$html, fixed = TRUE))
})

test_that("RTF preserves document-level \\landscape across \\sectd, implicit A4 landscape, \\lndscpsxn, and himetric \\picw/\\pich", {
  # 1. \landscape\paperw11906\paperh16838 followed by \sectd -> A4 landscape (841.9 x 595.3 pt)
  rtf1 <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\\landscape\\paperw11906\\paperh16838",
    "\\sectd\\pard Page 1\\par}"
  )
  tf1 <- tempfile(fileext = ".rtf"); on.exit(unlink(tf1, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf1)), tf1)
  res1 <- doc_to_html(tf1)
  expect_equal(res1$meta$page_size_pt$orientation, "landscape")
  expect_equal(res1$meta$page_size_pt$width, 16838 / 20, tolerance = 0.05)
  expect_equal(res1$meta$page_size_pt$height, 11906 / 20, tolerance = 0.05)

  # 2. Implicit landscape (\paperw16838\paperh11906\sectd without \landscape)
  rtf2 <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\\paperw16838\\paperh11906",
    "\\sectd\\pard A4 Landscape\\par}"
  )
  tf2 <- tempfile(fileext = ".rtf"); on.exit(unlink(tf2, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf2)), tf2)
  res2 <- doc_to_html(tf2)
  expect_equal(res2$meta$page_size_pt$orientation, "landscape")
  expect_equal(res2$meta$page_size_pt$width, 16838 / 20, tolerance = 0.05)

  # 3. Section-level \sectd\lndscpsxn\pgwsxn11906\pghsxn16838
  rtf3 <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}",
    "\\sectd\\lndscpsxn\\pgwsxn11906\\pghsxn16838\\pard Section Landscape\\par}"
  )
  tf3 <- tempfile(fileext = ".rtf"); on.exit(unlink(tf3, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf3)), tf3)
  res3 <- doc_to_html(tf3)
  expect_equal(res3$meta$page_size_pt$orientation, "landscape")
  expect_equal(res3$meta$page_size_pt$width, 16838 / 20, tolerance = 0.05)
  expect_equal(res3$meta$page_size_pt$height, 11906 / 20, tolerance = 0.05)

  # 4. Himetric \picw15240\pich10160 without \picwgoal/\pichgoal -> ~432 x 288 pt
  png_hex <- "89504e470d0a1a0a0000000d4948445200000001000000010802000000907753de0000000c4944415408d763f8cfc000000301010018dd8db00000000049454e44ae426082"
  rtf4 <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}",
    "\\pard{\\pict\\pngblip\\picw15240\\pich10160 ", png_hex, "}\\par}"
  )
  tf4 <- tempfile(fileext = ".rtf"); on.exit(unlink(tf4, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf4)), tf4)
  res4 <- doc_to_html(tf4)
  expect_equal(res4$meta$images_count, 1L)
  expect_equal(res4$ast$images[[1L]]$width_pt, 15240 * 72 / 2540, tolerance = 0.2)
  expect_equal(res4$ast$images[[1L]]$height_pt, 10160 * 72 / 2540, tolerance = 0.2)

  # 5. Continuous section breaks (\sect\sectd\sbknone) keep Title + Figure + Footnotes on Page 1
  rtf5 <- paste0(
    "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\\landscape\\paperw11906\\paperh16838",
    "\\pard TitleBar\\par",
    "\\sect\\sectd\\sbknone\\pard{\\pict\\pngblip\\picwgoal1440\\pichgoal720 ", png_hex, "}\\par",
    "\\sect\\sectd\\sbknone\\pard AbbreviationsFooter\\par",
    "\\sect\\sectd\\sbkpage\\pard FinalNotesPage\\par}"
  )
  tf5 <- tempfile(fileext = ".rtf"); on.exit(unlink(tf5, force = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(rtf5)), tf5)
  res5 <- doc_to_html(tf5)
  expect_equal(res5$meta$page_count, 2L)
  expect_true(grepl("TitleBar", res5$ast$pages[[1L]]$blocks[[1L]]$text, fixed = TRUE))
  expect_equal(res5$meta$images_count, 1L)
  expect_true(grepl("AbbreviationsFooter", res5$ast$pages[[1L]]$blocks[[3L]]$text, fixed = TRUE))
  expect_true(grepl("FinalNotesPage", res5$ast$pages[[2L]]$blocks[[1L]]$text, fixed = TRUE))
})
