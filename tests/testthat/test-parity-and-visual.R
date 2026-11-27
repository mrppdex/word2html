test_that("DOCX and RTF parity benchmark pair produces identical structural & CSS ground truth", {
  d_docx <- doc_to_html(SAMPLE_PATHS[["parity_docx"]])
  d_rtf  <- doc_to_html(SAMPLE_PATHS[["parity_rtf"]])

  # Page geometry & margins identical
  expect_equal(d_docx$meta$page_count, d_rtf$meta$page_count)
  expect_equal(d_docx$meta$page_size_pt$width, d_rtf$meta$page_size_pt$width, tolerance = 0.01)
  expect_equal(d_docx$meta$page_size_pt$height, d_rtf$meta$page_size_pt$height, tolerance = 0.01)
  expect_equal(d_docx$meta$margins_pt, d_rtf$meta$margins_pt)
  expect_equal(d_docx$meta$fonts_used, d_rtf$meta$fonts_used)
  expect_equal(d_docx$meta$paragraphs_count, d_rtf$meta$paragraphs_count)
  expect_equal(d_docx$meta$tables_count, d_rtf$meta$tables_count)

  # Heading & body text identical
  b_docx <- d_docx$ast$pages[[1L]]$blocks
  b_rtf  <- d_rtf$ast$pages[[1L]]$blocks
  expect_equal(length(b_docx), length(b_rtf))
  expect_equal(b_docx[[1L]]$text, b_rtf[[1L]]$text)
  expect_equal(b_docx[[2L]]$text, b_rtf[[2L]]$text)

  # Run-level styles identical (font, size, bold, italic, underline, color, shading)
  runs_d <- b_docx[[2L]]$runs
  runs_r <- b_rtf[[2L]]$runs
  expect_equal(length(runs_d), length(runs_r))
  for (i in seq_along(runs_d)) {
    expect_equal(runs_d[[i]]$text, runs_r[[i]]$text)
    expect_equal(runs_d[[i]]$rpr$font, runs_r[[i]]$rpr$font)
    expect_equal(runs_d[[i]]$rpr$size_pt, runs_r[[i]]$rpr$size_pt, tolerance = 0.01)
    expect_equal(runs_d[[i]]$rpr$color, runs_r[[i]]$rpr$color)
    expect_equal(isTRUE(runs_d[[i]]$rpr$bold), isTRUE(runs_r[[i]]$rpr$bold))
    expect_equal(isTRUE(runs_d[[i]]$rpr$italic), isTRUE(runs_r[[i]]$rpr$italic))
    expect_equal(runs_d[[i]]$rpr$bg, runs_r[[i]]$rpr$bg)
  }

  # Table dimensions, exact column widths, merges, cell texts, backgrounds, and vertical alignment identical
  td <- b_docx[[3L]]
  tr <- b_rtf[[3L]]
  expect_equal(td$rows_count, tr$rows_count)
  expect_equal(td$cols_count, tr$cols_count)
  expect_equal(td$col_widths_pt, tr$col_widths_pt, tolerance = 0.05)

  for (r in seq_len(td$rows_count)) {
    expect_equal(length(td$rows[[r]]$cells), length(tr$rows[[r]]$cells))
    for (ci in seq_along(td$rows[[r]]$cells)) {
      cd <- td$rows[[r]]$cells[[ci]]
      cr <- tr$rows[[r]]$cells[[ci]]
      expect_equal(cd$text, cr$text)
      expect_equal(cd$colspan, cr$colspan)
      expect_equal(cd$rowspan, cr$rowspan)
      expect_equal(cd$bg, cr$bg)
      expect_equal(cd$vAlign, cr$vAlign)
    }
  }
})

test_that("Modern Shiny doc_viewer widget builds multi-document payload cleanly", {
  w <- doc_viewer(
    docs = c(
      SAMPLE_PATHS[["executive_report"]],
      SAMPLE_PATHS[["clinical_memo"]],
      SAMPLE_PATHS[["parity_docx"]]
    ),
    mode = "split",
    zoom = "fit"
  )
  expect_true(inherits(w, "htmlwidget") || inherits(w, "shiny.tag.list"))
})

test_that("Headless Chrome visual rendering matches ground-truth geometry, colors, and DOCX/RTF pixel parity", {
  chrome_bin <- "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
  py_script  <- file.path(PROJ_ROOT, "tests", "visual_compare.py")
  skip_if_not(file.exists(chrome_bin), "Google Chrome not installed for visual rendering check")
  skip_if_not(file.exists(py_script), "visual_compare.py missing")

  # Write fresh rendered HTML files to temp dir
  tmp_vis <- tempfile("word2html_vis_")
  dir.create(tmp_vis, recursive = TRUE)
  on.exit(unlink(tmp_vis, recursive = TRUE, force = TRUE), add = TRUE)

  for (nm in names(SAMPLE_PATHS)) {
    write_doc_html(SAMPLE_PATHS[[nm]], file.path(tmp_vis, paste0(nm, ".html")))
  }

  out <- suppressWarnings(system2(
    "python3",
    c(shQuote(py_script), shQuote(tmp_vis), shQuote(chrome_bin)),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status") %||% 0L
  if (status != 0L && any(grepl("SANDBOX_BLOCKED|chrome_failed", out))) {
    skip("Headless Chrome blocked inside sandbox; run tests/visual_compare.py directly outside sandbox.")
  }
  expect_equal(status, 0L, info = paste(out, collapse = "\n"))

  # Parse JSON metrics emitted by visual_compare.py
  json_line <- grep("^VISUAL_METRICS_JSON:", out, value = TRUE)
  expect_length(json_line, 1L)
  metrics <- jsonlite::fromJSON(sub("^VISUAL_METRICS_JSON:", "", json_line))

  # Rendered PDF page geometry matches Word ground truth within 0.5pt
  expect_equal(metrics$executive_report$pdf_width_pt, 612, tolerance = 0.5)
  expect_equal(metrics$executive_report$pdf_height_pt, 792, tolerance = 0.5)
  expect_equal(metrics$technical_spec$pdf_width_pt, 792, tolerance = 0.5)
  expect_equal(metrics$technical_spec$pdf_height_pt, 612, tolerance = 0.5)
  expect_equal(metrics$clinical_memo$pdf_width_pt, 612, tolerance = 0.5)
  expect_equal(metrics$clinical_memo$pdf_height_pt, 792, tolerance = 0.5)

  # Rendered pixel ground-truth color checks (header #1F4E79, shaded #FFF2CC present in actual raster!)
  expect_true(metrics$parity_docx$has_navy_header_pixels)
  expect_true(metrics$parity_rtf$has_navy_header_pixels)
  expect_true(metrics$parity_docx$has_gold_shading_pixels)
  expect_true(metrics$parity_rtf$has_gold_shading_pixels)

  # Pixel-level similarity between DOCX-HTML and RTF-HTML parity benchmark > 99.0%
  expect_gt(metrics$parity_pixel_similarity, 0.99)
})
