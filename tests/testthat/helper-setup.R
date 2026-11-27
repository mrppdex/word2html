# Helper setup for word2html test suite
find_project_root <- function() {
  cand <- getwd()
  for (i in 1:4) {
    if (file.exists(file.path(cand, "DESCRIPTION")) && file.exists(file.path(cand, "R", "word2html.R"))) {
      return(normalizePath(cand))
    }
    cand <- dirname(cand)
  }
  stop("Cannot locate word2html project root.")
}

PROJ_ROOT <- find_project_root()

for (f in c("R/utils.R", "R/xml_parser.R", "R/docx_parser.R", "R/rtf_parser.R",
            "R/word2html.R", "R/fixture_generator.R", "R/widget.R")) {
  source(file.path(PROJ_ROOT, f), local = FALSE)
}

# Build fresh sample/fixture documents before running tests
SAMPLES_DIR <- file.path(PROJ_ROOT, "samples")
SAMPLE_PATHS <- build_sample_documents(SAMPLES_DIR)

# Helper: extract CSS property value from an HTML inline style string
css_get_prop <- function(style_str, prop) {
  if (is.null(style_str) || !nzchar(style_str)) return(NULL)
  parts <- strsplit(style_str, ";", fixed = TRUE)[[1L]]
  for (p in parts) {
    kv <- strsplit(p, ":", fixed = TRUE)[[1L]]
    if (length(kv) >= 2L && identical(tolower(trimws(kv[1L])), tolower(prop))) {
      return(trimws(paste(kv[-1L], collapse = ":")))
    }
  }
  NULL
}
