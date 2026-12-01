# =============================================================================
# word2html - Modern Multi-Document Shiny / htmlwidgets Widget
# Works both when installed as an R package (via htmlwidgets) AND when sourced
# directly in a local Shiny app (via htmltools + htmlDependency).
# =============================================================================

#' Estimate word count from rendered body HTML when not precomputed
#' @noRd
estimate_body_word_count <- function(body_html) {
  if (is.null(body_html) || !nzchar(body_html)) return(0L)
  txt <- gsub("<style[^>]*>.*?</style>", " ", body_html, perl = TRUE, ignore.case = TRUE)
  txt <- gsub("<[^>]+>", " ", txt, perl = TRUE)
  txt <- gsub("&[a-zA-Z0-9#]+;", " ", txt, perl = TRUE)
  txt <- trimws(gsub("\\s+", " ", txt, perl = TRUE))
  if (!nzchar(txt)) return(0L)
  length(strsplit(txt, " ", fixed = TRUE)[[1L]])
}

#' Format a single word2html_result into the widget JSON item schema
#' @noRd
format_widget_doc_item <- function(d, id_index = 1L) {
  wc <- d$meta$word_count
  if (is.null(wc) || is.na(wc)) {
    wc <- estimate_body_word_count(d$body_html)
  }
  list(
    id        = paste0("doc-", id_index),
    filename  = d$meta$filename %||% paste0("document_", id_index),
    title     = d$meta$title %||% d$meta$filename %||% paste0("Document ", id_index),
    format    = d$meta$format,
    body_html = d$body_html,
    css       = d$css,
    full_html = d$html,
    meta      = list(
      format           = d$meta$format,
      filename         = d$meta$filename,
      title            = d$meta$title,
      author           = d$meta$author,
      page_count       = d$meta$page_count,
      page_size_pt     = d$meta$page_size_pt,
      margins_pt       = d$meta$margins_pt,
      fonts_used       = I(as.character(d$meta$fonts_used %||% character(0L))),
      paragraphs_count = d$meta$paragraphs_count,
      tables_count     = d$meta$tables_count,
      images_count     = d$meta$images_count,
      word_count       = as.integer(wc),
      parse_ms         = d$meta$parse_ms,
      headings         = d$meta$headings
    )
  )
}

#' Normalize user input (file paths or word2html_result objects) for widget payload
#' @noRd
prepare_widget_docs <- function(docs) {
  if (inherits(docs, "word2html_result")) {
    docs <- list(docs)
  } else if (is.character(docs)) {
    nms <- names(docs)
    docs <- lapply(seq_along(docs), function(i) {
      res <- doc_to_html(docs[[i]], standalone = TRUE, embed_css = TRUE, page_view = TRUE)
      if (!is.null(nms) && nzchar(nms[i])) res$meta$filename <- nms[i]
      res
    })
  } else if (is.list(docs)) {
    nms <- names(docs)
    docs <- lapply(seq_along(docs), function(i) {
      item <- docs[[i]]
      if (inherits(item, "word2html_result")) {
        res <- item
      } else if (is.character(item) && length(item) == 1L) {
        res <- doc_to_html(item, standalone = TRUE, embed_css = TRUE, page_view = TRUE)
      } else {
        stop("Each element of `docs` must be a file path or a `word2html_result` object.", call. = FALSE)
      }
      if (!is.null(nms) && nzchar(nms[i])) res$meta$filename <- nms[i]
      res
    })
  } else {
    docs <- list()
  }

  lapply(seq_along(docs), function(i) {
    format_widget_doc_item(docs[[i]], id_index = i)
  })
}

#' Locate local inst/htmlwidgets directory when package is not installed
#' @noRd
find_local_htmlwidgets_dir <- function() {
  cand <- getwd()
  for (i in 1L:5L) {
    hw <- file.path(cand, "inst", "htmlwidgets")
    if (file.exists(file.path(hw, "doc_viewer.js"))) return(normalizePath(hw))
    parent <- dirname(cand)
    if (identical(parent, cand)) break
    cand <- parent
  }
  NULL
}

#' Create a modern interactive Word/RTF document viewer widget
#'
#' Renders one or multiple `.docx` and `.rtf` documents inside a CSS-isolated
#' Shadow DOM viewer with multi-document tabs, side-by-side split comparison,
#' exact Word page layout or web layout, interactive page navigation, zoom
#' controls, live thumbnails, full-text search, clickable outline navigation,
#' metadata inspector, keyboard shortcuts, HTML export, and printing.
#'
#' @param docs A file path, character vector of paths, a `word2html_result`,
#'   or a list of `word2html_result` objects.
#' @param active 1-based index of the initially active document tab.
#' @param mode Initial display mode: `"page"`, `"web"`, or `"split"`.
#' @param zoom Initial zoom level: `"fit"`, `"fit-page"`, or numeric percentage (e.g., `100`).
#' @param show_outline Logical; show the collapsible Thumbnails / Outline / Inspector sidebar.
#' @param theme Viewer chrome theme: `"light"` or `"dark"`.
#' @param show_toolbar Logical; show the primary viewer toolbar.
#' @param width CSS width of the widget (e.g., `"100%"`).
#' @param height CSS height of the widget (e.g., `"760px"`).
#' @param elementId Optional DOM element ID.
#' @param view_mode Optional alias for `mode`.
#' @param show_sidebar Optional alias for `show_outline`.
#' @param initial_zoom Optional alias for `zoom`.
#' @param active_doc Optional alias for `active` (1-based index or filename).
#' @export
doc_viewer <- function(docs = list(), active = 1L,
                       mode = c("page", "web", "split"),
                       zoom = "fit", show_outline = TRUE,
                       theme = c("light", "dark"),
                       show_toolbar = TRUE,
                       width = "100%", height = "760px",
                       elementId = NULL,
                       view_mode = NULL,
                       show_sidebar = NULL,
                       initial_zoom = NULL,
                       active_doc = NULL) {
  if (!is.null(view_mode)) mode <- view_mode
  if (!is.null(show_sidebar)) show_outline <- show_sidebar
  if (!is.null(initial_zoom)) zoom <- initial_zoom
  if (!is.null(active_doc)) active <- active_doc

  mode  <- match.arg(mode, c("page", "web", "split"))
  theme <- match.arg(theme, c("light", "dark"))

  prepared <- prepare_widget_docs(docs)

  if (is.character(active) && length(active) == 1L && length(prepared) > 0L) {
    fnames <- vapply(prepared, function(d) d$filename %||% "", character(1L))
    hit <- match(active, fnames)
    active_idx <- if (!is.na(hit)) hit else 1L
  } else {
    active_idx <- suppressWarnings(as.integer(active))
    if (length(active_idx) == 0L || is.na(active_idx)) active_idx <- 1L
  }

  payload <- list(
    docs         = prepared,
    active       = active_idx,
    mode         = mode,
    zoom         = zoom,
    show_outline = isTRUE(show_outline),
    show_toolbar = isTRUE(show_toolbar),
    theme        = theme
  )

  # Use native htmlwidgets when package is installed (or loaded via pkgload)
  pkg_yaml <- tryCatch(
    system.file("htmlwidgets", "doc_viewer.yaml", package = "word2html"),
    error = function(e) ""
  )
  if (nzchar(pkg_yaml) && requireNamespace("htmlwidgets", quietly = TRUE)) {
    return(htmlwidgets::createWidget(
      name      = "doc_viewer",
      x         = payload,
      width     = width,
      height    = height,
      package   = "word2html",
      elementId = elementId,
      sizingPolicy = htmlwidgets::sizingPolicy(
        padding       = 0,
        browser.fill  = TRUE,
        viewer.fill   = TRUE,
        knitr.defaultWidth  = "100%",
        knitr.defaultHeight = "760px"
      )
    ))
  }

  # Fallback when sourced directly without R CMD INSTALL: identical JS/CSS via htmltools
  if (!requireNamespace("htmltools", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Packages 'htmltools' and 'jsonlite' are required for doc_viewer().", call. = FALSE)
  }
  hw_dir <- find_local_htmlwidgets_dir()
  if (is.null(hw_dir)) {
    stop("Cannot find inst/htmlwidgets/doc_viewer.js. Install package or run from project root.", call. = FALSE)
  }

  el_id <- elementId %||% paste0("doc_viewer_", sprintf("%06d", sample.int(999999L, 1L)))
  json_str <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
  # Escape </script> inside JSON payload safely
  json_str <- gsub("</", "<\\/", json_str, fixed = TRUE)

  css_ver <- paste0("0.3.", as.integer(file.info(file.path(hw_dir, "lib", "doc_viewer.css"))$mtime) %% 1000000L)
  js_ver  <- paste0("0.3.", as.integer(file.info(file.path(hw_dir, "doc_viewer.js"))$mtime) %% 1000000L)

  dep_css <- htmltools::htmlDependency(
    name       = "doc_viewer_css",
    version    = css_ver,
    src        = c(file = file.path(hw_dir, "lib")),
    stylesheet = "doc_viewer.css"
  )
  dep_js <- htmltools::htmlDependency(
    name    = "doc_viewer_js",
    version = js_ver,
    src     = c(file = hw_dir),
    script  = "doc_viewer.js"
  )

  ui <- htmltools::tagList(
    htmltools::tags$div(
      id    = el_id,
      class = "doc_viewer html-widget",
      style = paste0("width:", width, "; height:", height, ";")
    ),
    htmltools::tags$script(
      type = "application/json",
      id   = paste0(el_id, "_data"),
      htmltools::HTML(json_str)
    ),
    htmltools::tags$script(htmltools::HTML(sprintf(
      "(function(){
        function init(){
          var el = document.getElementById('%s');
          var dataEl = document.getElementById('%s_data');
          if (el && dataEl && window.Word2HtmlViewer) {
            window.Word2HtmlViewer.mount(el, JSON.parse(dataEl.textContent));
          }
        }
        if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
        else init();
      })();",
      el_id, el_id
    )))
  )
  htmltools::browsable(htmltools::attachDependencies(ui, list(dep_css, dep_js)))
}

#' Shiny output binding for doc_viewer
#'
#' @param outputId Output variable ID.
#' @param width CSS width.
#' @param height CSS height.
#' @export
doc_viewerOutput <- function(outputId, width = "100%", height = "760px") {
  pkg_yaml <- tryCatch(
    system.file("htmlwidgets", "doc_viewer.yaml", package = "word2html"),
    error = function(e) ""
  )
  if (nzchar(pkg_yaml) && requireNamespace("htmlwidgets", quietly = TRUE)) {
    htmlwidgets::shinyWidgetOutput(outputId, "doc_viewer", width, height, package = "word2html")
  } else {
    shiny::uiOutput(outputId, style = paste0("width:", width, "; height:", height, ";"))
  }
}

#' Snake-case alias for [doc_viewerOutput()]
#' @inheritParams doc_viewerOutput
#' @export
doc_viewer_output <- doc_viewerOutput

#' Shiny render function for doc_viewer
#'
#' @param expr Expression returning a [doc_viewer()] widget.
#' @param env Evaluation environment.
#' @param quoted Logical; is `expr` already quoted?
#' @export
renderDoc_viewer <- function(expr, env = parent.frame(), quoted = FALSE) {
  pkg_yaml <- tryCatch(
    system.file("htmlwidgets", "doc_viewer.yaml", package = "word2html"),
    error = function(e) ""
  )
  if (nzchar(pkg_yaml) && requireNamespace("htmlwidgets", quietly = TRUE)) {
    if (!quoted) expr <- substitute(expr)
    htmlwidgets::shinyRenderWidget(expr, doc_viewerOutput, env, quoted = TRUE)
  } else {
    if (!quoted) expr <- substitute(expr)
    shiny::renderUI(expr, env = env, quoted = TRUE)
  }
}

#' Snake-case alias for [renderDoc_viewer()]
#' @inheritParams renderDoc_viewer
#' @export
render_doc_viewer <- renderDoc_viewer

# --- Shiny Proxy API ---------------------------------------------------------

#' Create a proxy object to modify an existing doc_viewer widget in Shiny
#'
#' @param outputId The Shiny output ID of the `doc_viewer` widget.
#' @param session The Shiny session object.
#' @return An object of class `"doc_viewer_proxy"`.
#' @export
doc_viewer_proxy <- function(outputId, session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) {
    stop("doc_viewer_proxy() must be called inside a Shiny server function.", call. = FALSE)
  }
  structure(
    list(id = session$ns(outputId), session = session),
    class = "doc_viewer_proxy"
  )
}

#' Send a proxy command to a live doc_viewer instance
#' @noRd
send_doc_viewer_proxy <- function(proxy, method, args = list()) {
  if (!inherits(proxy, "doc_viewer_proxy")) {
    stop("Expected a `doc_viewer_proxy` created by doc_viewer_proxy().", call. = FALSE)
  }
  proxy$session$sendCustomMessage("w2h_proxy", list(
    id     = proxy$id,
    method = method,
    args   = args
  ))
  invisible(proxy)
}

#' Append a document tab to a live doc_viewer widget
#'
#' @param proxy A `doc_viewer_proxy` object.
#' @param doc A file path or `word2html_result` object.
#' @param select Logical; activate the newly added tab.
#' @export
add_doc_tab <- function(proxy, doc, select = TRUE) {
  items <- prepare_widget_docs(doc)
  if (length(items) == 0L) return(invisible(proxy))
  send_doc_viewer_proxy(proxy, "add_doc_tab", list(doc = items[[1L]], select = isTRUE(select)))
}

#' Select an open document tab by 1-based index or filename
#'
#' @param proxy A `doc_viewer_proxy` object.
#' @param index 1-based tab index or matching filename string.
#' @export
select_doc_tab <- function(proxy, index) {
  send_doc_viewer_proxy(proxy, "select_doc_tab", list(index = index))
}

#' Change the view mode of a live doc_viewer widget
#'
#' @param proxy A `doc_viewer_proxy` object.
#' @param mode One of `"page"`, `"web"`, or `"split"`.
#' @export
set_doc_view_mode <- function(proxy, mode = c("page", "web", "split")) {
  mode <- match.arg(mode)
  send_doc_viewer_proxy(proxy, "set_view_mode", list(mode = mode))
}

#' Change the zoom level of a live doc_viewer widget
#'
#' @param proxy A `doc_viewer_proxy` object.
#' @param zoom `"fit"`, `"fit-page"`, or numeric percentage (50–200).
#' @export
set_doc_zoom <- function(proxy, zoom = "fit") {
  send_doc_viewer_proxy(proxy, "set_zoom", list(zoom = zoom))
}

#' Change the chrome theme of a live doc_viewer widget
#'
#' @param proxy A `doc_viewer_proxy` object.
#' @param theme Either `"light"` or `"dark"`.
#' @export
set_doc_theme <- function(proxy, theme = c("light", "dark")) {
  theme <- match.arg(theme)
  send_doc_viewer_proxy(proxy, "set_theme", list(theme = theme))
}
