test_that("Core DOCX and RTF conversion runs in pure base R with zero external packages", {
  tf <- tempfile(fileext = ".R")
  on.exit(unlink(tf), add = TRUE)
  writeLines(c(
    sprintf('proj <- "%s"', PROJ_ROOT),
    'for (f in c("R/utils.R", "R/xml_parser.R", "R/docx_parser.R", "R/rtf_parser.R", "R/word2html.R")) {',
    '  source(file.path(proj, f))',
    '}',
    'r1 <- doc_to_html(file.path(proj, "samples", "executive_report.docx"))',
    'r2 <- doc_to_html(file.path(proj, "samples", "clinical_memo.rtf"))',
    'ns <- sort(loadedNamespaces())',
    'base_only <- c("base", "compiler", "datasets", "graphics", "grDevices", "methods", "stats", "tools", "utils")',
    'extra <- setdiff(ns, base_only)',
    'cat("EXTRA:", paste(extra, collapse = ","), "\\n", sep = "")',
    'cat("DOCX_OK:", nzchar(r1$html), " RTF_OK:", nzchar(r2$html), "\\n", sep = "")'
  ), tf)

  out <- system2("Rscript", c("--vanilla", shQuote(tf)), stdout = TRUE, stderr = TRUE)
  extra_line <- grep("^EXTRA:", out, value = TRUE)
  ok_line    <- grep("^DOCX_OK:", out, value = TRUE)

  expect_length(extra_line, 1L)
  expect_equal(trimws(sub("^EXTRA:", "", extra_line)), "")
  expect_true(grepl("DOCX_OK:TRUE RTF_OK:TRUE", ok_line, fixed = TRUE))
})
