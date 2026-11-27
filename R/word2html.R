# =============================================================================
# word2html - Unified Public API
# Auto-detects native DOCX (ZIP/OOXML) and RTF documents by magic bytes
# =============================================================================

#' Detect document format ("docx" or "rtf") by magic bytes with extension fallback
#' @noRd
detect_doc_format <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  hdr <- readBin(path, what = "raw", n = 32L)
  if (length(hdr) >= 4L &&
      (identical(hdr[1L:4L], as.raw(c(0x50, 0x4B, 0x03, 0x04))) ||
       identical(hdr[1L:4L], as.raw(c(0x50, 0x4B, 0x05, 0x06))))) {
    return("docx")
  }
  if (length(hdr) >= 5L) {
    # Skip optional UTF-8 BOM (EF BB BF) and leading ASCII whitespace before {\rtf
    idx <- 1L
    if (length(hdr) >= 3L && identical(hdr[1L:3L], as.raw(c(0xEF, 0xBB, 0xBF)))) {
      idx <- 4L
    }
    while (idx <= length(hdr) && as.integer(hdr[idx]) %in% c(9L, 10L, 13L, 32L)) {
      idx <- idx + 1L
    }
    if (idx + 4L <= length(hdr)) {
      sig <- rawToChar(hdr[idx:(idx + 4L)])
      if (identical(sig, "{\\rtf")) return("rtf")
    }
  }
  ext <- tolower(tools::file_ext(path))
  if (ext == "docx") return("docx")
  if (ext == "rtf")  return("rtf")
  stop("Unsupported document format (expected .docx or .rtf): ", path, call. = FALSE)
}

#' Convert a native DOCX or RTF document to Word-faithful HTML
#'
#' Automatically detects whether `path` is a `.docx` (OOXML) or `.rtf` (RTF 1.9)
#' file and parses/renders it using pure base-R parsers with zero reliance on
#' pandoc or third-party conversion packages.
#'
#' @param path Path to a `.docx` or `.rtf` document.
#' @param standalone Logical; return a complete standalone HTML5 document (`TRUE`)
#'   or an embeddable HTML fragment (`FALSE`).
#' @param embed_css Logical; include the scoped `<style>` stylesheet.
#' @param page_view Logical; frame content in exact-dimension Word pages with margins
#'   and subtle drop shadows (`TRUE`), or continuous web layout (`FALSE`).
#' @param title Optional HTML `<title>` override.
#' @return A list of class `"word2html_result"` with components `html`, `body_html`,
#'   `css`, `meta`, and `ast`.
#' @export
doc_to_html <- function(path, standalone = TRUE, embed_css = TRUE,
                        page_view = TRUE, title = NULL,
                        font_url_prefix = NULL, embed_fonts = FALSE) {
  fmt <- detect_doc_format(path)
  if (fmt == "docx") {
    docx_to_html(path, standalone = standalone, embed_css = embed_css,
                 page_view = page_view, title = title,
                 font_url_prefix = font_url_prefix, embed_fonts = embed_fonts)
  } else {
    rtf_to_html(path, standalone = standalone, embed_css = embed_css,
                page_view = page_view, title = title,
                font_url_prefix = font_url_prefix, embed_fonts = embed_fonts)
  }
}

#' Convert a DOCX/RTF file and write the rendered HTML to disk
#'
#' @param path Path to input `.docx` or `.rtf` file.
#' @param output_path Path to output `.html` file.
#' @param ... Additional arguments passed to [doc_to_html()].
#' @return Invisibly returns the `"word2html_result"` object.
#' @export
write_doc_html <- function(path, output_path, ...) {
  res <- doc_to_html(path, ...)
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  con <- file(output_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(res$html)), con)
  invisible(res)
}

#' Print summary of a word2html_result object
#' @export
print.word2html_result <- function(x, ...) {
  m <- x$meta
  cat(sprintf(
    "<word2html_result [%s]> %s\n",
    toupper(m$format), m$filename
  ))
  cat(sprintf(
    "  Pages: %d (%.1fpt x %.1fpt, %s) | Margins: T=%.1f R=%.1f B=%.1f L=%.1f pt\n",
    m$page_count, m$page_size_pt$width, m$page_size_pt$height, m$page_size_pt$orientation,
    m$margins_pt$top, m$margins_pt$right, m$margins_pt$bottom, m$margins_pt$left
  ))
  cat(sprintf(
    "  Elements: %d paragraphs, %d tables, %d images, %d headings\n",
    m$paragraphs_count, m$tables_count, m$images_count, length(m$headings)
  ))
  cat(sprintf(
    "  Fonts: %s\n",
    if (length(m$fonts_used) > 0L) paste(m$fonts_used, collapse = ", ") else "(default)"
  ))
  invisible(x)
}
