# =============================================================================
# Zero-Data Diagnostics for DOCX EMF Figures and RTF Page Breaks
# Prints only numeric record IDs, SVG tag counts, and RTF control-word names.
# Never prints document text, numbers, or clinical data.
#
# Usage in R console:
#   source("scripts/diagnose_layout.R")
#   diagnose_docx_emf("path/to/figure.docx")
#   diagnose_rtf_breaks("path/to/figure.rtf")
#
# Usage from CLI:
#   Rscript scripts/diagnose_layout.R path/to/file.docx path/to/file.rtf
# =============================================================================

.diag_load_word2html <- function() {
  if (exists("doc_to_html", mode = "function")) return(invisible(NULL))
  if (nzchar(system.file("DESCRIPTION", package = "word2html"))) {
    library(word2html)
    return(invisible(NULL))
  }
  for (f in c("R/utils.R", "R/xml_parser.R", "R/docx_parser.R",
              "R/rtf_parser.R", "R/word2html.R")) {
    if (file.exists(f)) source(f, local = FALSE)
  }
  invisible(NULL)
}

.diag_b64_decode <- function(s) {
  alph <- c(LETTERS, letters, as.character(0:9), "+", "/")
  chars <- strsplit(gsub("=+$", "", s), "")[[1L]]
  if (length(chars) == 0L) return(raw(0L))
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
  out
}

.diag_emf_record_hist <- function(rv) {
  pos <- 0L
  types <- integer(0L)
  n <- length(rv)
  while (pos + 8L <= n) {
    it <- readBin(rv[(pos + 1L):(pos + 4L)], "integer", 1L, 4L, endian = "little")
    ns <- readBin(rv[(pos + 5L):(pos + 8L)], "integer", 1L, 4L, endian = "little")
    if (is.na(ns) || ns < 8L || pos + ns > n) break
    types <- c(types, it)
    pos <- pos + ns
    if (it == 14L) break
  }
  table(types)
}

diagnose_docx_emf <- function(docx_path) {
  .diag_load_word2html()
  res_d <- doc_to_html(docx_path)
  cat("=== DOCX EMF DIAGNOSTIC ===\n")
  cat(sprintf(
    "meta: pages=%d tables=%d images=%d size=%.1fx%.1f (%s)\n",
    res_d$meta$page_count, res_d$meta$tables_count, res_d$meta$images_count,
    res_d$meta$page_size_pt$width, res_d$meta$page_size_pt$height,
    res_d$meta$page_size_pt$orientation
  ))

  b64_m <- regmatches(res_d$html, regexpr("data:image/svg\\+xml;base64,[A-Za-z0-9+/=]+", res_d$html, perl = TRUE))
  if (length(b64_m) == 1L && nzchar(b64_m)) {
    cat("SVG base64 len:", nchar(b64_m), "\n")
    raw_svg <- .diag_b64_decode(sub("^data:image/svg\\+xml;base64,", "", b64_m))
    svg_str <- rawToChar(raw_svg)
    vb <- regmatches(svg_str, regexpr('viewBox="[^"]+"', svg_str))
    cat("viewBox:", if (length(vb) > 0L) vb else "(none)", "\n")
    tags <- c("rect", "line", "polyline", "polygon", "path", "ellipse", "text", "image", "clipPath")
    counts <- vapply(tags, function(t) {
      m <- gregexpr(paste0("<", t, "[ >]"), svg_str)[[1L]]
      if (length(m) == 1L && m[1L] == -1L) 0L else length(m)
    }, integer(1L))
    print(counts)
    sws <- unique(regmatches(svg_str, gregexpr('stroke-width="[^"]+"', svg_str))[[1L]])
    cat("stroke-widths:", paste(utils::head(sws, 10L), collapse = ", "), "\n")
    stks <- unique(regmatches(svg_str, gregexpr('stroke="[^"]+"', svg_str))[[1L]])
    cat("strokes:", paste(utils::head(stks, 10L), collapse = ", "), "\n")
  } else {
    mimes <- unique(regmatches(res_d$html, gregexpr('src="[^,;"]{1,40}', res_d$html))[[1L]])
    cat("No SVG found. img src prefixes:", paste(mimes, collapse = " | "), "\n")
  }

  td <- tempfile("diag_docx_")
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(docx_path, exdir = td)
  emfs <- list.files(td, pattern = "\\.emf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(emfs) == 0L) {
    sub_zips <- list.files(td, pattern = "\\.docx$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    for (sz in sub_zips) utils::unzip(sz, exdir = file.path(td, "sub"))
    emfs <- list.files(td, pattern = "\\.emf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  }
  if (length(emfs) > 0L) {
    rv <- readBin(emfs[1L], "raw", file.info(emfs[1L])$size)
    cat("EMF record types (from .emf file):\n")
    print(.diag_emf_record_hist(rv))
  } else {
    rtfs <- list.files(td, pattern = "\\.rtf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if (length(rtfs) > 0L) {
      cat("Embedded RTF altChunk found:", length(rtfs), "\n")
      rb <- readBin(rtfs[1L], "raw", file.info(rtfs[1L])$size)
      txt_b <- rawToChar(rb[rb != as.raw(0L)])
      m <- regexpr("\\\\emfblip[^{}]*?\\s+([0-9A-Fa-f\\r\\n]+)\\}", txt_b, perl = TRUE, useBytes = TRUE)
      if (m[1L] > 0L) {
        blk <- regmatches(txt_b, m)
        hex_str <- gsub("[^0-9A-Fa-f]", "", sub("^\\\\emfblip[^{}]*?\\s+", "", blk, perl = TRUE))
        if (nchar(hex_str) >= 88L) {
          starts <- seq(1L, nchar(hex_str), by = 2L)
          rv <- as.raw(strtoi(substring(hex_str, starts, starts + 1L), 16L))
          cat("EMF record types (from embedded RTF \\emfblip):\n")
          print(.diag_emf_record_hist(rv))
        }
      }
    } else {
      cat("No .emf or .rtf files found inside archive.\n")
    }
  }
  invisible(TRUE)
}

diagnose_rtf_breaks <- function(rtf_path) {
  .diag_load_word2html()
  cat("=== RTF BREAK DIAGNOSTIC ===\n")
  rb <- readBin(rtf_path, "raw", file.info(rtf_path)$size)
  fmt <- detect_doc_format(rtf_path)
  cat("format:", fmt, "bytes:", length(rb), "\n")
  if (identical(fmt, "rtf")) {
    txt_b <- rawToChar(rb[rb != as.raw(0L)])
    m <- gregexpr(
      "\\\\(sect|sectd|sbknone|sbkpage|page|pagebb|pict|trowd|header|footer|landscape|lndscpsxn|paperw|paperh|pgwsxn|pghsxn)(?![A-Za-z])",
      txt_b, perl = TRUE, useBytes = TRUE
    )
    hits <- regmatches(txt_b, m)[[1L]]
    cat("RTF structural sequence (first 120):\n")
    cat(paste(utils::head(hits, 120L), collapse = " "), "\n")
  }
  res_r <- doc_to_html(rtf_path)
  cat(sprintf(
    "meta: pages=%d images=%d size=%.1fx%.1f (%s)\n",
    res_r$meta$page_count, res_r$meta$images_count,
    res_r$meta$page_size_pt$width, res_r$meta$page_size_pt$height,
    res_r$meta$page_size_pt$orientation
  ))
  for (i in seq_along(res_r$ast$pages)) {
    pg <- res_r$ast$pages[[i]]
    btypes <- vapply(pg$blocks, function(b) b$type %||% "?", character(1L))
    cat(sprintf(
      "Page %d (hdr=%s ftr=%s %.0fx%.0f): %s\n",
      i, pg$has_header, pg$has_footer, pg$page_size$width_pt, pg$page_size$height_pt,
      paste(btypes, collapse = ", ")
    ))
  }
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  for (p in args) {
    if (!file.exists(p)) {
      cat("File not found:", p, "\n")
      next
    }
    .diag_load_word2html()
    fmt <- detect_doc_format(p)
    if (identical(fmt, "docx")) diagnose_docx_emf(p) else diagnose_rtf_breaks(p)
  }
}
