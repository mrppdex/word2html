# =============================================================================
# word2html - Pure Base-R XML Parser (Zero External Dependencies)
# Fast, iterative, namespace-preserving XML tree builder tailored for OOXML
# =============================================================================

#' Unescape XML entities (&amp;, &lt;, &gt;, &quot;, &apos;, &#dec;, &#xhex;)
#' @noRd
xml_unescape <- function(x) {
  if (is.null(x) || length(x) == 0L || !nzchar(x)) return(x)
  if (!grepl("&", x, fixed = TRUE)) return(x)

  # Numeric hex entities &#x...;
  if (grepl("&#[xX][0-9A-Fa-f]+;", x, perl = TRUE)) {
    m <- gregexpr("&#[xX]([0-9A-Fa-f]+);", x, perl = TRUE)
    matches <- regmatches(x, m)[[1L]]
    if (length(matches) > 0L) {
      repl <- vapply(matches, function(tok) {
        hex <- sub("^&#[xX]([0-9A-Fa-f]+);$", "\\1", tok)
        cp <- suppressWarnings(strtoi(hex, 16L))
        if (is.na(cp) || cp <= 0L || cp > 0x10FFFFL || (cp >= 0xD800L && cp <= 0xDFFFL)) "" else intToUtf8(cp)
      }, character(1L))
      regmatches(x, m) <- list(repl)
    }
  }

  # Numeric decimal entities &#...;
  if (grepl("&#[0-9]+;", x, perl = TRUE)) {
    m <- gregexpr("&#([0-9]+);", x, perl = TRUE)
    matches <- regmatches(x, m)[[1L]]
    if (length(matches) > 0L) {
      repl <- vapply(matches, function(tok) {
        dec <- sub("^&#([0-9]+);$", "\\1", tok)
        cp <- suppressWarnings(as.integer(dec))
        if (is.na(cp) || cp <= 0L || cp > 0x10FFFFL || (cp >= 0xD800L && cp <= 0xDFFFL)) "" else intToUtf8(cp)
      }, character(1L))
      regmatches(x, m) <- list(repl)
    }
  }

  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x
}

#' Parse XML attribute string into a named character vector
#' @noRd
xml_parse_attrs <- function(attr_str) {
  if (is.null(attr_str) || !nzchar(trimws(attr_str))) {
    return(character(0L))
  }
  pattern <- "([A-Za-z_][A-Za-z0-9_.:-]*)\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)')"
  m <- gregexpr(pattern, attr_str, perl = TRUE)[[1L]]
  if (length(m) == 1L && m[1L] == -1L) return(character(0L))

  cap_starts <- attr(m, "capture.start")
  cap_lens   <- attr(m, "capture.length")
  n <- nrow(cap_starts)
  nms  <- character(n)
  vals <- character(n)

  for (i in seq_len(n)) {
    ns <- cap_starts[i, 1L]
    nl <- cap_lens[i, 1L]
    nms[i] <- substr(attr_str, ns, ns + nl - 1L)

    if (cap_starts[i, 2L] > 0L && cap_lens[i, 2L] >= 0L) {
      vs <- cap_starts[i, 2L]
      vl <- cap_lens[i, 2L]
      vals[i] <- if (vl == 0L) "" else xml_unescape(substr(attr_str, vs, vs + vl - 1L))
    } else if (cap_starts[i, 3L] > 0L && cap_lens[i, 3L] >= 0L) {
      vs <- cap_starts[i, 3L]
      vl <- cap_lens[i, 3L]
      vals[i] <- if (vl == 0L) "" else xml_unescape(substr(attr_str, vs, vs + vl - 1L))
    } else {
      vals[i] <- ""
    }
  }
  names(vals) <- nms
  vals
}

#' Create an XML node (environment-backed for O(1) child appending)
#' @noRd
new_xml_node <- function(tag, attrs = character(0L), text = NULL) {
  node <- new.env(parent = emptyenv())
  node$type     <- if (is.null(tag)) "text" else "element"
  node$tag      <- tag
  node$local    <- if (is.null(tag)) NULL else sub("^[^:]+:", "", tag)
  node$attrs    <- attrs
  node$text     <- text
  node$children <- list()
  node$n_child  <- 0L
  node
}

#' Append child to XML node environment
#' @noRd
xml_append_child <- function(parent, child) {
  idx <- parent$n_child + 1L
  parent$children[[idx]] <- child
  parent$n_child <- idx
  invisible(NULL)
}

#' Parse an XML string into a lightweight tree of environments
#' @noRd
parse_xml_string <- function(xml_str) {
  if (is.null(xml_str) || length(xml_str) == 0L) return(NULL)
  if (length(xml_str) > 1L) xml_str <- paste0(xml_str[!is.na(xml_str)], collapse = "\n")
  if (length(xml_str) == 0L || is.na(xml_str) || !nzchar(xml_str)) return(NULL)
  # Strip UTF-8 BOM if present
  xml_str <- sub("^\uFEFF", "", xml_str)
  # Normalize CRLF and lone CR to LF
  xml_str <- gsub("\r\n", "\n", xml_str, fixed = TRUE)
  xml_str <- gsub("\r", "\n", xml_str, fixed = TRUE)
  if (!nzchar(trimws(xml_str))) return(NULL)

  # Tokenize XML tags, multi-line comments, multi-line CDATA, processing instructions,
  # DOCTYPE, and quote-aware tags (safely allowing '>' inside double/single-quoted attributes).
  # Uses (?s) so '.' spans newlines, and possessive quantifiers to avoid backtracking on malformed XML.
  token_pat <- paste0(
    "(?s)",
    "<!--.*?-->|",
    "<!\\[CDATA\\[.*?\\]\\]>|",
    "<\\?.*?\\?>|",
    "<!DOCTYPE(?:[^<>\\[\\]\"']++|\"[^\"]*\"|'[^']*'|\\[.*?\\])*>|",
    "<(?:[^<>\"']++|\"[^\"]*\"|'[^']*')+>"
  )
  m <- tryCatch(gregexpr(token_pat, xml_str, perl = TRUE)[[1L]], error = function(e) -1L)
  if (length(m) == 1L && m[1L] == -1L) return(NULL)

  starts <- as.integer(m)
  lens   <- as.integer(attr(m, "match.length"))
  n_tok  <- length(starts)

  root <- new_xml_node("#document")
  stack <- list(root)
  sp <- 1L
  pos <- 1L

  for (i in seq_len(n_tok)) {
    ts <- starts[i]
    tl <- lens[i]

    # Leading text before this token
    if (ts > pos && sp > 1L) {
      raw_txt <- substr(xml_str, pos, ts - 1L)
      if (nzchar(raw_txt)) {
        cur <- stack[[sp]]
        # Keep whitespace inside <w:t>/<m:t>/<w:instrText>/<w:delText>, xml:space="preserve",
        # or whenever text contains non-whitespace characters
        preserve_ws <- (cur$local %in% c("t", "instrText", "delText")) ||
          ("xml:space" %in% names(cur$attrs) && identical(unname(cur$attrs[["xml:space"]]), "preserve"))
        if (preserve_ws || grepl("[^ \t\n\r]", raw_txt)) {
          xml_append_child(cur, new_xml_node(NULL, text = xml_unescape(raw_txt)))
        }
      }
    }

    tok <- substr(xml_str, ts, ts + tl - 1L)
    pos <- ts + tl
    if (nchar(tok) < 3L) next

    c2 <- substr(tok, 2L, 2L)
    if (c2 == "?") {
      # XML declaration or processing instruction -> skip
      next
    }
    if (c2 == "!") {
      if (startsWith(tok, "<![CDATA[") && nchar(tok) >= 12L) {
        cdata <- substr(tok, 10L, nchar(tok) - 3L)
        if (sp > 1L) xml_append_child(stack[[sp]], new_xml_node(NULL, text = cdata))
      }
      # Comments and DOCTYPE -> skip
      next
    }
    if (c2 == "/") {
      # Closing tag: gracefully handle mismatched or stray closing tags
      if (sp > 1L) {
        close_name <- trimws(substr(tok, 3L, nchar(tok) - 1L))
        if (!nzchar(close_name) || identical(stack[[sp]]$tag, close_name)) {
          sp <- sp - 1L
        } else {
          # Search down stack for matching open tag (recovers from unclosed inner tag)
          close_local <- sub("^[^:]+:", "", close_name)
          found_idx <- 0L
          if (sp > 2L) {
            for (k in seq(sp - 1L, 2L, by = -1L)) {
              if (identical(stack[[k]]$tag, close_name) || identical(stack[[k]]$local, close_local)) {
                found_idx <- k
                break
              }
            }
          }
          if (found_idx >= 2L) {
            sp <- found_idx - 1L
          }
          # If not found on stack, treat as extra stray closing tag and ignore
        }
      }
      next
    }

    # Opening or self-closing tag
    self_closing <- endsWith(tok, "/>")
    inner <- trimws(substr(tok, 2L, nchar(tok) - if (self_closing) 2L else 1L))
    if (!nzchar(inner)) next

    # Split tag name from attributes at first whitespace
    ws_pos <- regexpr("[ \t\n\r]", inner, perl = TRUE)[1L]
    if (ws_pos == -1L) {
      tag_name <- inner
      attrs <- character(0L)
    } else {
      tag_name <- substr(inner, 1L, ws_pos - 1L)
      attr_part <- substr(inner, ws_pos + 1L, nchar(inner))
      attrs <- xml_parse_attrs(attr_part)
    }
    if (!nzchar(tag_name)) next

    node <- new_xml_node(tag_name, attrs = attrs)
    xml_append_child(stack[[sp]], node)
    if (!self_closing) {
      sp <- sp + 1L
      stack[[sp]] <- node
    }
  }

  # Return first element child of #document
  for (ch in root$children) {
    if (identical(ch$type, "element")) return(ch)
  }
  root
}

#' Alias for parse_xml_string()
#' @noRd
xml_parse <- parse_xml_string

#' Parse an XML file from disk (UTF-8 safe)
#' @noRd
parse_xml_file <- function(path) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  tryCatch({
    sz <- file.info(path)$size
    if (is.na(sz) || sz == 0L) return(NULL)
    raw_bytes <- readBin(path, what = "raw", n = sz)
    if (length(raw_bytes) == 0L) return(NULL)
    if (any(raw_bytes == as.raw(0L))) {
      raw_bytes <- raw_bytes[raw_bytes != as.raw(0L)]
      if (length(raw_bytes) == 0L) return(NULL)
    }
    txt <- rawToChar(raw_bytes)
    Encoding(txt) <- "UTF-8"
    parse_xml_string(txt)
  }, error = function(e) NULL)
}

#' Get direct element children (optionally matching tag or local name)
#' @noRd
xml_children <- function(node, tag = NULL, local = NULL) {
  if (is.null(node) || node$n_child == 0L) return(list())
  res <- list()
  k <- 0L
  for (ch in node$children) {
    if (!identical(ch$type, "element")) next
    if (!is.null(tag) && !identical(ch$tag, tag)) next
    if (!is.null(local) && !identical(ch$local, local)) next
    k <- k + 1L
    res[[k]] <- ch
  }
  res
}

#' Get first direct child matching tag or local name
#' @noRd
xml_child <- function(node, tag = NULL, local = NULL) {
  if (is.null(node) || node$n_child == 0L) return(NULL)
  for (ch in node$children) {
    if (!identical(ch$type, "element")) next
    if (!is.null(tag) && !identical(ch$tag, tag)) next
    if (!is.null(local) && !identical(ch$local, local)) next
    return(ch)
  }
  NULL
}

#' Recursively find all descendant elements matching tag or local name
#' @noRd
xml_find_all <- function(node, tag = NULL, local = NULL) {
  if (is.null(node)) return(list())
  out <- list()
  k <- 0L
  stack <- list(node)
  sp <- 1L
  while (sp > 0L) {
    cur <- stack[[sp]]
    sp <- sp - 1L
    if (cur$n_child > 0L) {
      # Push in reverse order to maintain document order
      for (i in seq(cur$n_child, 1L, by = -1L)) {
        ch <- cur$children[[i]]
        if (!identical(ch$type, "element")) next
        match_ok <- TRUE
        if (!is.null(tag) && !identical(ch$tag, tag)) match_ok <- FALSE
        if (!is.null(local) && !identical(ch$local, local)) match_ok <- FALSE
        if (match_ok) {
          k <- k + 1L
          out[[k]] <- ch
        }
        sp <- sp + 1L
        stack[[sp]] <- ch
      }
    }
  }
  out
}

#' Recursively find first descendant element matching tag or local name
#' @noRd
xml_find_first <- function(node, tag = NULL, local = NULL) {
  if (is.null(node)) return(NULL)
  stack <- list(node)
  sp <- 1L
  while (sp > 0L) {
    cur <- stack[[sp]]
    sp <- sp - 1L
    if (cur$n_child > 0L) {
      for (i in seq(cur$n_child, 1L, by = -1L)) {
        ch <- cur$children[[i]]
        if (!identical(ch$type, "element")) next
        match_ok <- TRUE
        if (!is.null(tag) && !identical(ch$tag, tag)) match_ok <- FALSE
        if (!is.null(local) && !identical(ch$local, local)) match_ok <- FALSE
        if (match_ok) return(ch)
        sp <- sp + 1L
        stack[[sp]] <- ch
      }
    }
  }
  NULL
}

#' Get attribute value by exact name or local name fallback
#' @noRd
xml_attr <- function(node, name, default = NULL) {
  if (is.null(node) || length(node$attrs) == 0L) return(default)
  if (name %in% names(node$attrs)) {
    return(unname(node$attrs[[name]]))
  }
  # Fallback: match local attribute name (ignoring prefix)
  local_nms <- sub("^[^:]+:", "", names(node$attrs))
  idx <- match(sub("^[^:]+:", "", name), local_nms)
  if (!is.na(idx)) return(unname(node$attrs[[idx]]))
  default
}

#' Get concatenated text content of an XML node (recursive)
#' @noRd
xml_text <- function(node) {
  if (is.null(node)) return("")
  if (identical(node$type, "text")) return(node$text %||% "")
  if (node$n_child == 0L) return("")
  parts <- character(0L)
  stack <- list(node)
  sp <- 1L
  while (sp > 0L) {
    cur <- stack[[sp]]
    sp <- sp - 1L
    if (identical(cur$type, "text")) {
      parts <- c(parts, cur$text %||% "")
    } else if (cur$n_child > 0L) {
      for (i in seq(cur$n_child, 1L, by = -1L)) {
        sp <- sp + 1L
        stack[[sp]] <- cur$children[[i]]
      }
    }
  }
  paste0(parts, collapse = "")
}
