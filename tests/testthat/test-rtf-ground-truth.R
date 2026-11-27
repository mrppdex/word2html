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
