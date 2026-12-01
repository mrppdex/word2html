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

#' Override page size and/or orientation on a rendered word2html_result
#'
#' @param doc A `"word2html_result"` object returned by [doc_to_html()].
#' @param page_size One of `"auto"`, `"a4"`, `"letter"`, or `"legal"`.
#' @param orientation One of `"auto"`, `"portrait"`, or `"landscape"`.
#' @return Updated `"word2html_result"` object.
#' @export
apply_page_layout_override <- function(doc,
                                       page_size = c("auto", "a4", "letter", "legal"),
                                       orientation = c("auto", "portrait", "landscape")) {
  if (!inherits(doc, "word2html_result")) return(doc)
  page_size <- match.arg(tolower(page_size[1L] %||% "auto"), c("auto", "a4", "letter", "legal"))
  orientation <- match.arg(tolower(orientation[1L] %||% "auto"), c("auto", "portrait", "landscape"))
  if (identical(page_size, "auto") && identical(orientation, "auto")) return(doc)

  cur_psz <- doc$meta$page_size_pt %||% list(width = 612, height = 792, orientation = "portrait")
  cur_w <- as.numeric(cur_psz$width %||% 612)
  cur_h <- as.numeric(cur_psz$height %||% 792)
  cur_ori <- tolower(cur_psz$orientation %||% (if (cur_w > cur_h) "landscape" else "portrait"))

  presets <- list(
    a4     = c(595.28, 841.89),
    letter = c(612.00, 792.00),
    legal  = c(612.00, 1008.00)
  )
  target_ori <- if (identical(orientation, "auto")) cur_ori else orientation
  if (identical(page_size, "auto")) {
    w_pt <- cur_w
    h_pt <- cur_h
  } else {
    dims <- presets[[page_size]]
    w_pt <- dims[1L]
    h_pt <- dims[2L]
  }
  if (identical(target_ori, "landscape") && w_pt < h_pt) {
    tmp <- w_pt; w_pt <- h_pt; h_pt <- tmp
  } else if (identical(target_ori, "portrait") && w_pt > h_pt) {
    tmp <- w_pt; w_pt <- h_pt; h_pt <- tmp
  }

  w_num <- fmt_num(w_pt, 2L)
  h_num <- fmt_num(h_pt, 2L)
  w_css <- fmt_pt(w_pt)
  h_css <- fmt_pt(h_pt)

  rewrite_page_sections <- function(html_str) {
    if (is.null(html_str) || !nzchar(html_str)) return(html_str)
    m <- gregexpr('<section class="word2html-page[^>]*>', html_str, perl = TRUE)
    hits <- regmatches(html_str, m)[[1L]]
    if (length(hits) == 0L) return(html_str)
    repl <- vapply(hits, function(tag) {
      t <- sub('data-width-pt="[^"]*"', paste0('data-width-pt="', w_num, '"'), tag, perl = TRUE)
      t <- sub('data-height-pt="[^"]*"', paste0('data-height-pt="', h_num, '"'), t, perl = TRUE)
      t <- sub('data-orientation="[^"]*"', paste0('data-orientation="', target_ori, '"'), t, perl = TRUE)
      t <- sub('width:\\s*[^;"]+', paste0('width: ', w_css), t, perl = TRUE)
      t <- sub('min-height:\\s*[^;"]+', paste0('min-height: ', h_css), t, perl = TRUE)
      t
    }, character(1L))
    regmatches(html_str, m) <- list(repl)
    html_str
  }

  page_rule <- paste0("@page { size: ", w_css, " ", h_css, "; margin: 0; }")
  doc$css <- sub("@page\\s*\\{[^}]*\\}", page_rule, doc$css %||% "", perl = TRUE)
  doc$body_html <- rewrite_page_sections(doc$body_html)
  doc$html <- sub("@page\\s*\\{[^}]*\\}", page_rule, doc$html %||% "", perl = TRUE)
  doc$html <- rewrite_page_sections(doc$html)

  doc$meta$page_size_pt <- list(width = w_pt, height = h_pt, orientation = target_ori)
  if (length(doc$ast$pages) > 0L) {
    for (i in seq_along(doc$ast$pages)) {
      doc$ast$pages[[i]]$page_size <- list(width_pt = w_pt, height_pt = h_pt, orientation = target_ori)
    }
  }
  doc
}
