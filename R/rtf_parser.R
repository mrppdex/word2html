# =============================================================================
# word2html - Native Pure Base-R RTF 1.9 Parser & Word-Exact HTML Renderer
# Zero third-party dependencies: uses only base R + utils.R
# =============================================================================

# --- RTF Tokenizer & Group Tree Builder --------------------------------------

#' Strip \binN binary payloads at the raw-byte level so binary bytes (including
#' NUL, {, }, \) never corrupt group nesting or fail rawToChar()
#' @noRd
rtf_strip_bin_bytes <- function(raw_bytes) {
  n <- length(raw_bytes)
  if (n < 4L) return(raw_bytes)
  bytes <- as.integer(raw_bytes)
  idx_lim <- n - 3L
  s_idx <- seq_len(idx_lim)
  cand <- which(
    bytes[s_idx] == 92L &
    bytes[s_idx + 1L] == 98L &
    bytes[s_idx + 2L] == 105L &
    bytes[s_idx + 3L] == 110L
  )
  if (length(cand) == 0L) return(raw_bytes)

  keep_chunks <- list()
  k_n <- 0L
  cur <- 1L

  for (pos in cand) {
    if (pos < cur) next
    # Escaped backslash (odd run of preceding \) means literal "\bin", not control word
    bs_cnt <- 0L
    j <- pos - 1L
    while (j >= cur && bytes[j] == 92L) {
      bs_cnt <- bs_cnt + 1L
      j <- j - 1L
    }
    if ((bs_cnt %% 2L) == 1L) next

    # Must not be followed by an ASCII letter (e.g., \binary, \bind)
    p <- pos + 4L
    if (p <= n && ((bytes[p] >= 65L && bytes[p] <= 90L) || (bytes[p] >= 97L && bytes[p] <= 122L))) {
      next
    }

    # Optional numeric parameter (optional '-' + digits)
    num_start <- p
    if (p <= n && bytes[p] == 45L) p <- p + 1L
    dig_start <- p
    while (p <= n && bytes[p] >= 48L && bytes[p] <= 57L) p <- p + 1L

    bin_len <- 0L
    if (p > dig_start) {
      num_str <- rawToChar(raw_bytes[num_start:(p - 1L)])
      val <- suppressWarnings(as.numeric(num_str))
      if (!is.na(val) && is.finite(val) && val > 0) {
        bin_len <- as.integer(min(val, as.numeric(n)))
      }
    }

    # Consume optional single space delimiter after \binN
    if (p <= n && bytes[p] == 32L) p <- p + 1L

    # Skip exact bin_len bytes (clamped cleanly to EOF for truncated RTF)
    skip_end <- min(n, p + bin_len - 1L)

    if (pos > cur) {
      k_n <- k_n + 1L
      keep_chunks[[k_n]] <- raw_bytes[cur:(pos - 1L)]
    }
    cur <- skip_end + 1L
  }

  if (k_n == 0L && cur == 1L) return(raw_bytes)
  if (cur <= n) {
    k_n <- k_n + 1L
    keep_chunks[[k_n]] <- raw_bytes[cur:n]
  }
  if (k_n == 0L) return(raw(0L))
  do.call(c, keep_chunks)
}

#' Tokenize RTF string into raw lexical tokens using vectorized regex
#' @noRd
rtf_tokenize <- function(rtf_str) {
  if (is.null(rtf_str) || length(rtf_str) == 0L || is.na(rtf_str[1L]) || !nzchar(rtf_str[1L])) {
    return(character(0L))
  }
  rtf_str <- rtf_str[1L]

  # Strip \binN binary payloads BEFORE CRLF normalization so binary \r\n bytes
  # never shift offsets and binary {, }, \ bytes never corrupt group nesting
  if (grepl("\\bin", rtf_str, fixed = TRUE)) {
    raw_b <- charToRaw(rtf_str)
    raw_b <- rtf_strip_bin_bytes(raw_b)
    raw_b <- raw_b[raw_b != as.raw(0x00)]
    if (length(raw_b) == 0L) return(character(0L))
    rtf_str <- rawToChar(raw_b)
    Encoding(rtf_str) <- "latin1"
  }

  # Remove bare CR/LF (ignored in RTF except when escaped as \<CR>/<LF>)
  # Keep escaped newlines as distinct control symbols first
  rtf_str <- gsub("\r\n", "\n", rtf_str, fixed = TRUE)

  pat <- paste0(
    "\\\\'[0-9A-Fa-f]{2}|",             # hex byte escape \'hh
    "\\\\[a-zA-Z]+(?:-?[0-9]+)?[ ]?|",  # control word + optional numeric param + optional delimiter space
    "\\\\[^a-zA-Z]|",                   # control symbol (\\, \{, \}, \~, \_, \-, \*, \<LF>, etc.)
    "[{}]|",                            # group braces
    "\t|",                              # literal ASCII TAB (RTF 1.9 treats 0x09 as \tab)
    "[^\\\\{}\n\r\t]+|",                # plain text chunk
    "[\n\r]+"                           # bare newlines (ignored)
  )
  m <- gregexpr(pat, rtf_str, perl = TRUE)
  res <- regmatches(rtf_str, m)[[1L]]
  if (is.null(res)) character(0L) else res
}

#' Parse a single RTF token into structured representation
#' @noRd
rtf_classify_token <- function(tok) {
  if (is.null(tok) || !nzchar(tok)) return(list(type = "noop"))
  c1 <- substr(tok, 1L, 1L)
  if (c1 == "{") return(list(type = "open"))
  if (c1 == "}") return(list(type = "close"))
  if (c1 == "\t") return(list(type = "ctrl", word = "tab", param = NULL, has_param = FALSE))
  if (c1 == "\n" || c1 == "\r") return(list(type = "noop"))
  if (c1 != "\\") return(list(type = "text", text = tok))

  if (nchar(tok) < 2L) return(list(type = "noop"))
  c2 <- substr(tok, 2L, 2L)
  if (c2 == "'") {
    b <- suppressWarnings(strtoi(substr(tok, 3L, 4L), 16L))
    if (is.na(b)) return(list(type = "noop"))
    return(list(type = "hex", byte = b))
  }
  if (grepl("^[a-zA-Z]$", c2)) {
    # Control word: strip leading \ and trailing optional single space
    s <- sub(" $", "", substr(tok, 2L, nchar(tok)))
    m <- regexpr("-?[0-9]+$", s, perl = TRUE)
    if (m[1L] > 0L) {
      w <- substr(s, 1L, m[1L] - 1L)
      p <- suppressWarnings(as.integer(substr(s, m[1L], nchar(s))))
      if (is.na(p)) {
        return(list(type = "ctrl", word = w, param = NULL, has_param = FALSE))
      }
      return(list(type = "ctrl", word = w, param = p, has_param = TRUE))
    } else {
      return(list(type = "ctrl", word = s, param = NULL, has_param = FALSE))
    }
  }
  # Control symbol
  list(type = "sym", sym = c2)
}

#' Parse RTF token vector into nested group tree (iterative, O(N))
#' @noRd
rtf_build_tree <- function(tokens) {
  new_group <- function() {
    g <- new.env(parent = emptyenv())
    g$type     <- "group"
    g$children <- list()
    g$n        <- 0L
    g$ignorable <- FALSE
    g$dest     <- NULL
    g
  }
  append_g <- function(g, item) {
    idx <- g$n + 1L
    g$children[[idx]] <- item
    g$n <- idx
  }

  root <- new_group()
  if (length(tokens) == 0L) return(root)
  stack <- list(root)
  sp <- 1L

  for (tok in tokens) {
    if (!nzchar(tok)) next
    c1 <- substr(tok, 1L, 1L)
    if (c1 == "\n" || c1 == "\r") next
    if (c1 == "{") {
      ng <- new_group()
      append_g(stack[[sp]], ng)
      sp <- sp + 1L
      stack[[sp]] <- ng
      next
    }
    if (c1 == "}") {
      if (sp > 1L) sp <- sp - 1L
      next
    }
    item <- rtf_classify_token(tok)
    if (identical(item$type, "noop")) next
    cur <- stack[[sp]]
    # Detect ignorable \* marker & destination control word at start of group
    if (cur$n == 0L && identical(item$type, "sym") && identical(item$sym, "*")) {
      cur$ignorable <- TRUE
      next
    }
    if (is.null(cur$dest) && cur$n == 0L && identical(item$type, "ctrl")) {
      cur$dest <- item$word
    }
    append_g(cur, item)
  }

  if (root$n >= 1L && identical(root$children[[1L]]$type, "group")) {
    return(root$children[[1L]])
  }
  root
}

#' Extract raw plain text from an RTF group (decoding \uN surrogates, \'hh, symbols)
#' @noRd
rtf_group_plain_text <- function(grp, codepage = 1252L, depth = 0L) {
  if (is.null(grp) || !identical(grp$type, "group") || depth > 200L) return("")
  parts <- list()
  pn <- 0L
  add_part <- function(s) {
    if (nzchar(s)) {
      pn <<- pn + 1L
      parts[[pn]] <<- s
    }
  }

  hex_buf <- integer(0L)
  uc_cnt <- 1L
  skip_chars <- 0L
  pending_hi <- NULL

  flush_surrogate <- function() {
    if (!is.null(pending_hi)) {
      add_part(decode_utf16_codes(pending_hi))
      pending_hi <<- NULL
    }
  }
  flush_hex <- function() {
    if (length(hex_buf) > 0L) {
      flush_surrogate()
      add_part(decode_codepage_bytes(as.raw(hex_buf), codepage))
      hex_buf <<- integer(0L)
    }
  }

  for (ch in grp$children) {
    if (identical(ch$type, "hex")) {
      if (skip_chars > 0L) {
        skip_chars <- skip_chars - 1L
      } else {
        hex_buf <- c(hex_buf, ch$byte)
      }
      next
    }
    flush_hex()

    if (identical(ch$type, "text")) {
      txt <- ch$text
      if (skip_chars > 0L) {
        nc <- nchar(txt)
        if (nc <= skip_chars) {
          skip_chars <- skip_chars - nc
          next
        } else {
          txt <- substr(txt, skip_chars + 1L, nc)
          skip_chars <- 0L
        }
      }
      if (nzchar(txt)) {
        flush_surrogate()
        add_part(txt)
      }
    } else if (identical(ch$type, "sym")) {
      flush_surrogate()
      sym <- ch$sym
      if (sym == "~") add_part("\u00A0")
      else if (sym == "_") add_part("\u2011")
      else if (sym == "-") add_part("\u00AD")
      else if (sym %in% c("\\", "{", "}")) add_part(sym)
    } else if (identical(ch$type, "group") && !isTRUE(ch$ignorable)) {
      flush_surrogate()
      add_part(rtf_group_plain_text(ch, codepage, depth = depth + 1L))
    } else if (identical(ch$type, "ctrl")) {
      w <- ch$word
      hp <- isTRUE(ch$has_param)
      if (w == "uc" && hp) {
        uc_cnt <- max(0L, ch$param)
      } else if (w == "u" && hp) {
        cp <- ch$param
        if (cp < 0L) cp <- cp + 65536L
        if (cp >= 0xD800L && cp <= 0xDBFFL) {
          flush_surrogate()
          pending_hi <- cp
        } else if (cp >= 0xDC00L && cp <= 0xDFFFL) {
          if (!is.null(pending_hi)) {
            add_part(decode_utf16_codes(c(pending_hi, cp)))
            pending_hi <- NULL
          } else {
            add_part(decode_utf16_codes(cp))
          }
        } else if (cp > 0L) {
          flush_surrogate()
          add_part(decode_utf16_codes(cp))
        }
        skip_chars <- uc_cnt
      } else if (w == "emdash")    { flush_surrogate(); add_part("\u2014") }
      else if (w == "endash")      { flush_surrogate(); add_part("\u2013") }
      else if (w == "lquote")      { flush_surrogate(); add_part("\u2018") }
      else if (w == "rquote")      { flush_surrogate(); add_part("\u2019") }
      else if (w == "ldblquote")   { flush_surrogate(); add_part("\u201C") }
      else if (w == "rdblquote")   { flush_surrogate(); add_part("\u201D") }
      else if (w == "bullet")      { flush_surrogate(); add_part("\u2022") }
      else if (w == "tab")         { flush_surrogate(); add_part("\t") }
    }
  }
  flush_hex()
  flush_surrogate()
  if (pn == 0L) return("")
  paste0(unlist(parts, use.names = FALSE), collapse = "")
}

# --- Header Table Parsers (fonttbl, colortbl, stylesheet, listtable, info) ---

#' Parse {\fonttbl ...}
#' @noRd
rtf_parse_fonttbl <- function(grp, codepage = 1252L) {
  fonts <- list()
  mono_flags <- list()
  if (is.null(grp) || !identical(grp$type, "group")) return(fonts)

  parse_font_entry <- function(children) {
    fid <- NULL
    name_parts <- character(0L)
    falt_parts <- character(0L)
    is_mono <- FALSE
    for (ch in children) {
      if (identical(ch$type, "ctrl")) {
        if (ch$word == "f" && isTRUE(ch$has_param)) {
          fid <- as.character(ch$param)
        } else if (ch$word == "fmodern") {
          is_mono <- TRUE
        } else if (ch$word == "fprq" && isTRUE(ch$has_param) && identical(as.integer(ch$param), 1L)) {
          is_mono <- TRUE
        }
      } else if (identical(ch$type, "text")) {
        name_parts <- c(name_parts, ch$text)
      } else if (identical(ch$type, "group")) {
        # Skip \*\falt or \*\panose inside font entry, but inspect \*\falt for monospace hint
        if (identical(ch$dest, "falt")) {
          falt_parts <- c(falt_parts, rtf_group_plain_text(ch, codepage))
        } else if (!isTRUE(ch$ignorable) && !(ch$dest %in% c("panose", "fname"))) {
          name_parts <- c(name_parts, rtf_group_plain_text(ch, codepage))
        }
      }
    }
    if (!is.null(fid)) {
      nm <- trimws(sub(";.*$", "", paste0(name_parts, collapse = "")))
      falt_nm <- trimws(sub(";.*$", "", paste0(falt_parts, collapse = "")))
      if (nzchar(nm)) {
        fonts[[fid]] <<- nm
        mono_flags[[fid]] <<- is_mono || is_monospace_font(nm) || is_monospace_font(falt_nm)
      }
    }
  }

  # Subgroups {\f0 ...;} vs flat \f0 ...;\f1 ...; (flat entries may still contain {\*\panose ...} or {\*\falt ...})
  is_font_entry_group <- function(g) {
    if (!identical(g$type, "group") || isTRUE(g$ignorable)) return(FALSE)
    any(vapply(g$children, function(sc) {
      identical(sc$type, "ctrl") && sc$word == "f" && isTRUE(sc$has_param)
    }, logical(1L)))
  }
  has_subgroups <- any(vapply(grp$children, is_font_entry_group, logical(1L)))
  if (has_subgroups) {
    for (ch in grp$children) {
      if (is_font_entry_group(ch)) parse_font_entry(ch$children)
    }
  } else {
    cur <- list()
    for (ch in grp$children) {
      if (identical(ch$type, "ctrl") && ch$word == "fonttbl") next
      cur[[length(cur) + 1L]] <- ch
      if (identical(ch$type, "text") && grepl(";", ch$text, fixed = TRUE)) {
        parse_font_entry(cur)
        cur <- list()
      }
    }
    if (length(cur) > 0L) parse_font_entry(cur)
  }
  attr(fonts, "mono") <- mono_flags
  fonts
}

#' Parse {\colortbl ...} -> 0-indexed list of #RRGGBB (or NULL for auto)
#' @noRd
rtf_parse_colortbl <- function(grp) {
  colors <- list()
  if (is.null(grp) || !identical(grp$type, "group")) return(colors)
  idx <- 0L
  r <- NULL; g <- NULL; b <- NULL

  for (ch in grp$children) {
    if (identical(ch$type, "ctrl")) {
      if (ch$word == "red"   && isTRUE(ch$has_param)) r <- ch$param
      if (ch$word == "green" && isTRUE(ch$has_param)) g <- ch$param
      if (ch$word == "blue"  && isTRUE(ch$has_param)) b <- ch$param
    } else if (identical(ch$type, "text")) {
      # Count semicolons (each ends a color entry)
      n_semi <- nchar(gsub("[^;]", "", ch$text))
      if (n_semi > 0L) {
        for (k in seq_len(n_semi)) {
          if (!is.null(r) || !is.null(g) || !is.null(b)) {
            rr <- max(0L, min(255L, as.integer(r %||% 0L)))
            gg <- max(0L, min(255L, as.integer(g %||% 0L)))
            bb <- max(0L, min(255L, as.integer(b %||% 0L)))
            colors[[as.character(idx)]] <- sprintf("#%02X%02X%02X", rr, gg, bb)
          } else {
            colors[[as.character(idx)]] <- NULL
          }
          idx <- idx + 1L
          r <- NULL; g <- NULL; b <- NULL
        }
      }
    }
  }
  colors
}

#' Parse {\stylesheet ...} with full paragraph/character formatting & \sbasedonN resolution
#' @noRd
rtf_parse_stylesheet <- function(grp, codepage = 1252L) {
  raw_styles <- list()
  char_styles <- list()
  if (is.null(grp) || !identical(grp$type, "group")) return(raw_styles)

  for (ch in grp$children) {
    if (!identical(ch$type, "group")) next
    sid <- "0"
    cs_id <- NULL
    has_para_id <- FALSE
    is_non_para <- FALSE
    outline_lvl <- NULL
    based_on <- NULL
    raw_ppr <- list()
    raw_cpr <- list()
    nm_parts <- character(0L)

    for (sc in ch$children) {
      if (identical(sc$type, "ctrl")) {
        w <- sc$word
        p <- sc$param
        hp <- isTRUE(sc$has_param)

        if (w == "s" && hp) {
          sid <- as.character(p)
          has_para_id <- TRUE
        } else if (w == "cs" && hp) {
          is_non_para <- TRUE
          cs_id <- as.character(p)
        } else if (w %in% c("ds", "ts") && hp) {
          is_non_para <- TRUE
        } else if (w == "sbasedon" && hp) {
          based_on <- as.character(p)
        } else if (w == "outlinelevel" && hp) {
          outline_lvl <- p
        # Character formatting defaults
        } else if (w == "f" && hp)        { raw_cpr$f <- as.character(p)
        } else if (w == "fs" && hp && p > 0L) { raw_cpr$fs <- p
        } else if (w == "b")              { raw_cpr$b <- !(hp && p == 0L)
        } else if (w == "i")              { raw_cpr$i <- !(hp && p == 0L)
        } else if (w == "ul")             { raw_cpr$ul <- if (hp && p == 0L) "none" else "single"
        } else if (w == "ulnone")         { raw_cpr$ul <- "none"
        } else if (w == "uldb")           { raw_cpr$ul <- "double"
        } else if (w == "uld")            { raw_cpr$ul <- "dotted"
        } else if (w == "uldash")         { raw_cpr$ul <- "dash"
        } else if (w == "ulwave")         { raw_cpr$ul <- "wave"
        } else if (w == "strike")         { raw_cpr$strike <- !(hp && p == 0L)
        } else if (w == "striked")        { raw_cpr$striked <- !(hp && p == 0L)
        } else if (w == "caps")           { raw_cpr$caps <- !(hp && p == 0L)
        } else if (w == "scaps")          { raw_cpr$scaps <- !(hp && p == 0L)
        } else if (w == "cf" && hp)       { raw_cpr$cf <- p
        } else if (w == "cb" && hp)       { raw_cpr$cb <- p
        } else if (w == "highlight" && hp) { raw_cpr$highlight <- p
        } else if (w == "chcbpat" && hp)  { raw_cpr$chcbpat <- p
        } else if (w == "expndtw" && hp)  { raw_cpr$expndtw <- p
        } else if (w == "expnd" && hp)    { raw_cpr$expnd <- p
        } else if (w == "charscalex" && hp) { raw_cpr$charscalex <- p
        } else if (w == "v")              { raw_cpr$vanish <- !(hp && p == 0L)
        } else if (w == "rtlch")          { raw_cpr$rtl <- TRUE
        } else if (w == "ltrch")          { raw_cpr$rtl <- FALSE
        # Paragraph formatting defaults
        } else if (w == "ql")             { raw_ppr$align <- "left"
        } else if (w == "qc")             { raw_ppr$align <- "center"
        } else if (w == "qr")             { raw_ppr$align <- "right"
        } else if (w == "qj")             { raw_ppr$align <- "justify"
        } else if (w == "sb" && hp)       { raw_ppr$space_before_pt <- p / 20
        } else if (w == "sa" && hp)       { raw_ppr$space_after_pt  <- p / 20
        } else if (w == "sl" && hp)       { raw_ppr$line_val <- p
        } else if (w == "slmult" && hp)   { raw_ppr$line_mult <- p
        } else if (w == "contextualspace") { raw_ppr$contextual_spacing <- TRUE
        } else if (w == "li" && hp)       { raw_ppr$indent_left_pt  <- p / 20
        } else if (w == "ri" && hp)       { raw_ppr$indent_right_pt <- p / 20
        } else if (w == "fi" && hp)       { raw_ppr$indent_first_pt <- p / 20
        } else if (w == "keepn")          { raw_ppr$keep_next <- TRUE
        } else if (w == "keep")           { raw_ppr$keep_lines <- TRUE
        } else if (w == "pagebb")         { raw_ppr$page_break_before <- TRUE
        } else if (w == "cbpat" && hp)    { raw_ppr$bg <- p
        } else if (w == "rtlpar")         { raw_ppr$rtl <- TRUE
        } else if (w == "ltrpar")         { raw_ppr$rtl <- FALSE
        }
      } else if (identical(sc$type, "text")) {
        nm_parts <- c(nm_parts, sc$text)
      }
    }

    nm <- trimws(sub(";.*$", "", paste0(nm_parts, collapse = "")))
    # Store character styles (\*\csN) separately so they never clobber \s0
    if (is_non_para && !has_para_id) {
      if (!is.null(cs_id)) {
        char_styles[[cs_id]] <- list(id = cs_id, name = nm, cpr = raw_cpr)
      }
      next
    }
    # If style sets \sl without explicit \slmult, RTF 1.9 defaults \slmult to 0 (twips)
    if (!is.null(raw_ppr$line_val) && is.null(raw_ppr$line_mult)) {
      raw_ppr$line_mult <- 0L
    }

    raw_styles[[sid]] <- list(
      id          = sid,
      name        = nm,
      outline_lvl = outline_lvl,
      based_on    = based_on,
      raw_ppr     = raw_ppr,
      raw_cpr     = raw_cpr
    )
  }

  # Resolve \sbasedonN inheritance chains with cycle guard
  resolved_cache <- new.env(parent = emptyenv())
  resolve_style <- function(sid, visited = character(0L)) {
    if (exists(sid, envir = resolved_cache, inherits = FALSE)) {
      return(get(sid, envir = resolved_cache, inherits = FALSE))
    }
    if (sid %in% visited || !(sid %in% names(raw_styles))) {
      return(list(ppr = list(), cpr = list(), outline_lvl = NULL))
    }
    st <- raw_styles[[sid]]
    bo <- st$based_on
    # RTF sentinel 222 means "(no base style)"
    if (!is.null(bo) && bo != "222" && bo != sid && bo %in% names(raw_styles)) {
      parent <- resolve_style(bo, c(visited, sid))
      eff_ppr <- merge_props(parent$ppr, st$raw_ppr)
      eff_cpr <- merge_props(parent$cpr, st$raw_cpr)
      eff_ol  <- st$outline_lvl %||% parent$outline_lvl
    } else {
      eff_ppr <- st$raw_ppr
      eff_cpr <- st$raw_cpr
      eff_ol  <- st$outline_lvl
    }
    out <- list(
      id          = st$id,
      name        = st$name,
      based_on    = st$based_on,
      outline_lvl = eff_ol,
      ppr         = eff_ppr,
      cpr         = eff_cpr
    )
    assign(sid, out, envir = resolved_cache)
    out
  }

  styles <- list()
  for (sid in names(raw_styles)) {
    styles[[sid]] <- resolve_style(sid)
  }
  attr(styles, "char_styles") <- char_styles
  styles
}

#' Parse {\listtable ...} and {\listoverridetable ...}
#' @noRd
rtf_parse_listtable <- function(grp, codepage = 1252L) {
  lists <- list()
  if (is.null(grp) || !identical(grp$type, "group")) return(lists)

  # Map RTF levelnfc numeric codes to OOXML numFmt strings
  nfc_map <- function(code) {
    switch(
      as.character(code %||% 0L),
      "0"  = "decimal",
      "1"  = "upperRoman",
      "2"  = "lowerRoman",
      "3"  = "upperLetter",
      "4"  = "lowerLetter",
      "23" = "bullet",
      "255" = "none",
      "decimal"
    )
  }

  for (ch in grp$children) {
    if (!identical(ch$type, "group") || !identical(ch$dest, "list")) next
    lid <- NULL
    lvls <- list()
    ilvl_idx <- 0L
    for (lc in ch$children) {
      if (identical(lc$type, "ctrl") && lc$word == "listid" && isTRUE(lc$has_param)) {
        lid <- as.character(lc$param)
      } else if (identical(lc$type, "group") && identical(lc$dest, "listlevel")) {
        nfc <- 0L; start_at <- 1L; li_pt <- NULL; fi_pt <- NULL; lvl_txt <- NULL
        for (llc in lc$children) {
          if (identical(llc$type, "ctrl")) {
            if (llc$word == "levelnfc" && isTRUE(llc$has_param))     nfc <- llc$param
            if (llc$word == "levelstartat" && isTRUE(llc$has_param)) start_at <- llc$param
            if (llc$word == "li" && isTRUE(llc$has_param))           li_pt <- llc$param / 20
            if (llc$word == "fi" && isTRUE(llc$has_param))           fi_pt <- llc$param / 20
          } else if (identical(llc$type, "group") && identical(llc$dest, "leveltext")) {
            # Extract bullet glyph or pattern
            lvl_txt <- rtf_group_plain_text(llc, codepage)
          }
        }
        lvls[[as.character(ilvl_idx)]] <- list(
          ilvl    = ilvl_idx,
          numFmt  = nfc_map(nfc),
          start   = start_at,
          li_pt   = li_pt,
          fi_pt   = fi_pt,
          lvlText = lvl_txt
        )
        ilvl_idx <- ilvl_idx + 1L
      }
    }
    if (!is.null(lid)) lists[[lid]] <- lvls
  }
  lists
}

#' Parse {\listoverridetable ...} -> maps lsN to listid
#' @noRd
rtf_parse_listoverrides <- function(grp) {
  overrides <- list()
  if (is.null(grp) || !identical(grp$type, "group")) return(overrides)
  for (ch in grp$children) {
    if (!identical(ch$type, "group") || !identical(ch$dest, "listoverride")) next
    ls_id <- NULL; list_id <- NULL
    for (oc in ch$children) {
      if (identical(oc$type, "ctrl")) {
        if (oc$word == "ls" && isTRUE(oc$has_param))     ls_id   <- as.character(oc$param)
        if (oc$word == "listid" && isTRUE(oc$has_param)) list_id <- as.character(oc$param)
      }
    }
    if (!is.null(ls_id) && !is.null(list_id)) overrides[[ls_id]] <- list_id
  }
  overrides
}

#' Parse {\info ...} metadata
#' @noRd
rtf_parse_info <- function(grp, codepage = 1252L) {
  info <- list(title = NULL, author = NULL)
  if (is.null(grp) || !identical(grp$type, "group")) return(info)
  for (ch in grp$children) {
    if (!identical(ch$type, "group")) next
    if (identical(ch$dest, "title"))  info$title  <- trimws(rtf_group_plain_text(ch, codepage))
    if (identical(ch$dest, "author")) info$author <- trimws(rtf_group_plain_text(ch, codepage))
  }
  info
}

# --- RTF Embedded Image ({\pict ...}) & Shapes ({\shp ...}) ------------------

#' Parse an RTF {\pict ...} group into an HTML <img> tag (PNG / JPEG / BMP)
#' @noRd
rtf_parse_pict <- function(grp, ctx, fallback_w_pt = NULL, fallback_h_pt = NULL) {
  if (is.null(grp) || !identical(grp$type, "group")) return(NULL)
  mime <- NULL
  picwgoal <- NULL; pichgoal <- NULL
  picw <- NULL; pich <- NULL
  scalex <- 100; scaley <- 100
  hex_chunks <- list()
  hn <- 0L

  for (ch in grp$children) {
    if (identical(ch$type, "ctrl")) {
      w <- ch$word
      p <- ch$param
      if (w == "pngblip")  mime <- "image/png"
      if (w == "jpegblip") mime <- "image/jpeg"
      if (w == "emfblip")  mime <- "image/emf"
      if (w == "dibitmap" || w == "wbitmap") mime <- "image/bmp"
      if (w == "picwgoal" && isTRUE(ch$has_param)) picwgoal <- p
      if (w == "pichgoal" && isTRUE(ch$has_param)) pichgoal <- p
      if (w == "picw" && isTRUE(ch$has_param))     picw <- p
      if (w == "pich" && isTRUE(ch$has_param))     pich <- p
      if (w == "picscalex" && isTRUE(ch$has_param) && p > 0L) scalex <- p
      if (w == "picscaley" && isTRUE(ch$has_param) && p > 0L) scaley <- p
    } else if (identical(ch$type, "text")) {
      hn <- hn + 1L
      hex_chunks[[hn]] <- ch$text
    }
  }

  if (is.null(mime) || hn == 0L) return(NULL)
  hex_str <- gsub("[^0-9A-Fa-f]", "", paste0(unlist(hex_chunks, use.names = FALSE), collapse = ""))
  if (nchar(hex_str) < 4L || nchar(hex_str) %% 2L != 0L) return(NULL)

  # Convert hex string to raw bytes in pure base R
  starts <- seq(1L, nchar(hex_str), by = 2L)
  pairs  <- substring(hex_str, starts, starts + 1L)
  ints   <- suppressWarnings(strtoi(pairs, 16L))
  if (anyNA(ints)) return(NULL)
  raw_vec <- as.raw(ints)

  data_uri <- if (identical(mime, "image/emf")) {
    svg_uri <- tryCatch(emf_to_svg_data_uri(raw_vec), error = function(e) NULL)
    if (!is.null(svg_uri) && nzchar(svg_uri)) {
      if (startsWith(svg_uri, "data:image/svg+xml")) mime <- "image/svg+xml"
      else if (startsWith(svg_uri, "data:image/png")) mime <- "image/png"
      else if (startsWith(svg_uri, "data:image/jpeg")) mime <- "image/jpeg"
      svg_uri
    } else {
      paste0("data:", mime, ";base64,", base64_encode_raw(raw_vec))
    }
  } else {
    paste0("data:", mime, ";base64,", base64_encode_raw(raw_vec))
  }

  w_pt <- if (!is.null(picwgoal) && picwgoal > 0L) {
    (picwgoal / 20) * (scalex / 100)
  } else if (!is.null(picw) && picw > 0L) {
    (if (picw > 2000) picw * 72 / 2540 else picw * 0.75) * (scalex / 100)
  } else {
    fallback_w_pt
  }
  h_pt <- if (!is.null(pichgoal) && pichgoal > 0L) {
    (pichgoal / 20) * (scaley / 100)
  } else if (!is.null(pich) && pich > 0L) {
    (if (pich > 2000) pich * 72 / 2540 else pich * 0.75) * (scaley / 100)
  } else {
    fallback_h_pt
  }
  if (!is.null(w_pt) && (!is.finite(w_pt) || w_pt <= 0)) w_pt <- NULL
  if (!is.null(h_pt) && (!is.finite(h_pt) || h_pt <= 0)) h_pt <- NULL

  style_props <- list()
  if (!is.null(w_pt)) style_props[["width"]]  <- fmt_pt(w_pt)
  if (!is.null(h_pt)) style_props[["height"]] <- fmt_pt(h_pt)

  ctx$images_count <- ctx$images_count + 1L
  ctx$ast_images[[ctx$images_count]] <- list(
    mime      = mime,
    width_pt  = w_pt,
    height_pt = h_pt,
    bytes     = length(raw_vec)
  )

  paste0(
    "<img class=\"word2html-img-inline\" src=\"", data_uri, "\"",
    if (!is.null(w_pt)) paste0(" data-width-pt=\"", fmt_num(w_pt, 2L), "\"") else "",
    if (!is.null(h_pt)) paste0(" data-height-pt=\"", fmt_num(h_pt, 2L), "\"") else "",
    " style=\"", css_style_str(style_props), "\" />"
  )
}

#' Decode RTF Escher COLORREF integer (0x00BBGGRR) or hex color to #RRGGBB
#' @noRd
rtf_parse_colorref <- function(val_str) {
  if (is.null(val_str) || length(val_str) == 0L) return(NULL)
  s <- trimws(as.character(val_str[1L]))
  if (!nzchar(s)) return(NULL)
  if (grepl("^#", s)) return(normalize_hex_color(s))
  n <- suppressWarnings(as.numeric(s))
  if (is.na(n) || !is.finite(n) || n < 0 || n > 16777215) return(NULL)
  ni <- as.integer(n)
  r <- bitwAnd(ni, 255L)
  g <- bitwAnd(bitwShiftR(ni, 8L), 255L)
  b <- bitwAnd(bitwShiftR(ni, 16L), 255L)
  sprintf("#%02X%02X%02X", r, g, b)
}

#' Parse RTF {\shp {\*\shpinst ... {\shptxt ...}}} shape or textbox
#' Returns list(kind = "textbox", ...) or list(kind = "inline_html", html = ...) or NULL
#' @noRd
rtf_parse_shape <- function(grp, ctx, cs, eval_depth = 0L) {
  if (is.null(grp) || !identical(grp$type, "group") || eval_depth > 16L) return(NULL)

  shpinst <- NULL
  shprslt <- NULL
  direct_shptxt <- NULL

  for (ch in grp$children) {
    if (!identical(ch$type, "group")) next
    if (identical(ch$dest, "shpinst")) shpinst <- ch
    if (identical(ch$dest, "shprslt")) shprslt <- ch
    if (identical(ch$dest, "shptxt"))  direct_shptxt <- ch
  }

  target_grp <- shpinst %||% grp
  shpleft <- NULL; shpright <- NULL; shptop <- NULL; shpbottom <- NULL
  sp_props <- list()
  shptxt_grp <- direct_shptxt
  pib_pict_grp <- NULL

  for (ch in target_grp$children) {
    if (identical(ch$type, "ctrl") && isTRUE(ch$has_param)) {
      if (ch$word == "shpleft")   shpleft   <- ch$param
      if (ch$word == "shpright")  shpright  <- ch$param
      if (ch$word == "shptop")    shptop    <- ch$param
      if (ch$word == "shpbottom") shpbottom <- ch$param
    } else if (identical(ch$type, "group")) {
      if (identical(ch$dest, "shptxt")) {
        shptxt_grp <- ch
      } else if (identical(ch$dest, "sp")) {
        sn_name <- NULL
        sv_val  <- NULL
        sv_grp  <- NULL
        for (sc in ch$children) {
          if (identical(sc$type, "group")) {
            if (identical(sc$dest, "sn")) sn_name <- trimws(rtf_group_plain_text(sc, ctx$codepage))
            if (identical(sc$dest, "sv")) {
              sv_grp <- sc
              sv_val <- trimws(rtf_group_plain_text(sc, ctx$codepage))
            }
          }
        }
        if (!is.null(sn_name) && nzchar(sn_name)) {
          sp_props[[sn_name]] <- sv_val
          if (identical(sn_name, "pib") && !is.null(sv_grp)) {
            for (pc in sv_grp$children) {
              if (identical(pc$type, "group") && identical(pc$dest, "pict")) {
                pib_pict_grp <- pc
                break
              }
            }
          }
        }
      }
    }
  }

  w_pt <- if (!is.null(shpleft) && !is.null(shpright) && shpright > shpleft) (shpright - shpleft) / 20 else NULL
  h_pt <- if (!is.null(shptop)  && !is.null(shpbottom) && shpbottom > shptop) (shpbottom - shptop) / 20 else NULL

  # 1. Textbox / callout shape with {\shptxt ...}
  if (!is.null(shptxt_grp)) {
    inner_blocks <- rtf_eval_group_stream(shptxt_grp, ctx, initial_cstate = cs, eval_depth = eval_depth + 1L)
    return(list(
      kind   = "textbox",
      width_pt  = w_pt,
      height_pt = h_pt,
      props     = sp_props,
      blocks    = inner_blocks
    ))
  }

  # 2. Picture shape via {\sp{\sn pib}{\sv {\pict ...}}}
  if (!is.null(pib_pict_grp)) {
    img_html <- rtf_parse_pict(pib_pict_grp, ctx, fallback_w_pt = w_pt, fallback_h_pt = h_pt)
    if (!is.null(img_html)) {
      return(list(kind = "inline_html", html = img_html))
    }
  }

  # 3. Fallback: if shpinst had neither shptxt nor pib, look for a direct \pict inside shprslt
  if (!is.null(shprslt)) {
    find_pict <- function(g, d = 0L) {
      if (is.null(g) || !identical(g$type, "group") || d > 8L) return(NULL)
      if (identical(g$dest, "pict")) return(g)
      for (cc in g$children) {
        if (identical(cc$type, "group")) {
          p <- find_pict(cc, d + 1L)
          if (!is.null(p)) return(p)
        }
      }
      NULL
    }
    p_grp <- find_pict(shprslt)
    if (!is.null(p_grp)) {
      img_html <- rtf_parse_pict(p_grp, ctx, fallback_w_pt = w_pt, fallback_h_pt = h_pt)
      if (!is.null(img_html)) {
        return(list(kind = "inline_html", html = img_html))
      }
    }
  }

  NULL
}

# --- RTF State Helpers -------------------------------------------------------

#' Default RTF character formatting state
#' @noRd
rtf_default_char_state <- function(deff = "0") {
  list(
    f          = as.character(deff),
    fs         = 22L,       # half-points (11pt default)
    b          = FALSE,
    i          = FALSE,
    ul         = "none",    # none, single, double, dotted, dash, wave
    strike     = FALSE,
    striked    = FALSE,
    vertAlign  = NULL,      # superscript, subscript
    caps       = FALSE,
    scaps      = FALSE,
    cf         = NULL,      # color index
    cb         = NULL,
    highlight  = NULL,
    chcbpat    = NULL,
    expndtw    = 0,
    expnd      = 0,
    charscalex = 100,
    up_pt      = 0,
    vanish     = FALSE,
    rtl        = FALSE,
    deleted    = FALSE,
    uc         = 1L,
    explicit   = character(0L)
  )
}

#' Default RTF paragraph formatting state
#' @noRd
rtf_default_para_state <- function() {
  list(
    align               = "left",
    indent_left_pt      = 0,
    indent_right_pt     = 0,
    indent_first_pt     = 0,
    space_before_pt     = 0,
    space_after_pt      = 0,
    space_after_from_s0 = FALSE,
    contextual_spacing  = FALSE,
    line_val            = NULL,
    line_mult           = 0L,  # RTF 1.9 spec: omitted \slmult defaults to 0 (twips)
    intbl               = FALSE,
    itap                = 0L,
    style_id            = NULL,
    outline_lvl         = NULL,
    ls                  = NULL,
    ilvl                = 0L,
    keep_next           = FALSE,
    keep_lines          = FALSE,
    page_break_before   = FALSE,
    rtl                 = FALSE,
    bg                  = NULL,
    borders             = list(),
    active_bdr_side     = NULL,
    tabs                = list(),
    pending_tab_align   = "left",
    pending_tab_leader  = "none"
  )
}

#' Default RTF table row definition (\trowd)
#' @noRd
rtf_default_row_def <- function() {
  list(
    align         = "left",
    left_pt       = 0,
    gaph_pt       = 5.4,   # default half-space between cells (~108 twips = 5.4pt)
    height_pt     = NULL,
    is_header     = FALSE,
    cant_split    = FALSE,
    borders       = list(),
    active_bdr    = NULL,
    pad           = list(top = NULL, right = NULL, bottom = NULL, left = NULL),
    pad_unit      = list(),
    cells         = list(), # list of cell defs finalized at each \cellx
    cur_cell      = list(
      borders   = list(),
      active_bdr = NULL,
      bg        = NULL,
      shdng     = NULL,
      fg        = NULL,
      vAlign    = "top",
      pad       = list(),
      pad_unit  = list(),
      mgf       = FALSE,
      mrg       = FALSE,
      vmgf      = FALSE,
      vmrg      = FALSE
    )
  )
}

#' Finalize a border object from RTF control words
#' @noRd
rtf_border_css <- function(bdr, colortbl) {
  if (is.null(bdr) || is.null(bdr$val)) return(NULL)
  if (identical(bdr$val, "none")) return("none")
  col <- if (!is.null(bdr$cf)) colortbl[[as.character(bdr$cf)]] else "#000000"
  w_pt <- if (!is.null(bdr$w_twips)) max(0.25, bdr$w_twips / 20) else 0.5
  word_border_to_css(bdr$val, w_pt, col %||% "#000000")
}

#' Convert RTF character state to resolved rPr list (same schema as DOCX)
#' @noRd
rtf_char_to_rpr <- function(cs, ctx) {
  f_key <- as.character(cs$f)
  fid <- if (!is.null(ctx$fonttbl[[f_key]])) f_key else ctx$deff
  font_nm <- ctx$fonttbl[[fid]] %||% ctx$fonttbl[[ctx$deff]] %||% "Calibri"
  is_mono <- is_monospace_font(font_nm, isTRUE(ctx$fonttbl_mono[[fid]]))
  col_hex <- if (!is.null(cs$cf)) ctx$colortbl[[as.character(cs$cf)]] else "#000000"
  hl_hex  <- if (!is.null(cs$highlight) && cs$highlight > 0L) ctx$colortbl[[as.character(cs$highlight)]] else NULL
  bg_hex  <- if (!is.null(cs$chcbpat) && cs$chcbpat > 0L) ctx$colortbl[[as.character(cs$chcbpat)]] else if (!is.null(cs$cb) && cs$cb > 0L) ctx$colortbl[[as.character(cs$cb)]] else NULL
  ls_pt <- if (!is.null(cs$expndtw) && cs$expndtw != 0) {
    cs$expndtw / 20
  } else if (!is.null(cs$expnd) && cs$expnd != 0) {
    cs$expnd / 4
  } else {
    NULL
  }
  cscale <- if (!is.null(cs$charscalex) && cs$charscalex > 0 && cs$charscalex != 100) cs$charscalex else NULL

  list(
    font              = font_nm,
    is_mono           = is_mono,
    size_pt           = (cs$fs %||% 22L) / 2,
    bold              = isTRUE(cs$b),
    italic            = isTRUE(cs$i),
    underline         = if (!identical(cs$ul, "none")) cs$ul else NULL,
    strike            = isTRUE(cs$strike),
    dstrike           = isTRUE(cs$striked),
    vertAlign         = cs$vertAlign,
    caps              = isTRUE(cs$caps),
    smallCaps         = isTRUE(cs$scaps),
    color             = col_hex %||% "#000000",
    highlight         = hl_hex,
    bg                = bg_hex,
    letter_spacing_pt = ls_pt,
    char_scale_pct    = cscale,
    position_pt       = if (!is.null(cs$up_pt) && cs$up_pt != 0) cs$up_pt else NULL,
    vanish            = isTRUE(cs$vanish),
    rtl               = isTRUE(cs$rtl)
  )
}

#' Compute next list marker for RTF \lsN \ilvlM
#' @noRd
rtf_next_list_marker <- function(ctx, ls_id, ilvl) {
  if (is.null(ls_id) || identical(as.character(ls_id), "0")) return(NULL)
  ls_key <- as.character(ls_id)
  lvl_key <- as.character(ilvl %||% 0L)
  list_id <- ctx$listoverrides[[ls_key]]
  if (is.null(list_id)) return(NULL)
  lvls <- ctx$listtable[[list_id]]
  if (is.null(lvls)) return(NULL)
  lvl <- lvls[[lvl_key]] %||% lvls[["0"]]
  if (is.null(lvl)) return(NULL)

  if (is.null(ctx$list_counters[[ls_key]])) ctx$list_counters[[ls_key]] <- list()
  cur <- ctx$list_counters[[ls_key]][[lvl_key]]
  cur <- if (is.null(cur)) (lvl$start %||% 1L) else (cur + 1L)
  ctx$list_counters[[ls_key]][[lvl_key]] <- cur
  for (d in seq_len(8L)) {
    if (d > as.integer(lvl_key)) ctx$list_counters[[ls_key]][[as.character(d)]] <- NULL
  }

  txt <- if (identical(lvl$numFmt, "bullet")) {
    "\u2022"
  } else {
    paste0(format_list_number(cur, lvl$numFmt), ".")
  }
  list(text = txt, lvl = lvl)
}

# --- RTF Content Walker (Paragraphs, Tables, Textboxes, Fields, Pages) ------

#' Render a parsed RTF paragraph object into HTML + AST
#' @noRd
rtf_render_paragraph_obj <- function(pobj, ctx, in_table = FALSE, page_num = 1L, total_pages = 1L,
                                     suppress_before = FALSE, suppress_after = FALSE) {
  ps <- pobj$pstate
  runs <- pobj$runs

  # Resolve paragraph borders
  bdrs <- NULL
  if (length(ps$borders) > 0L) {
    bdrs <- list()
    for (s in names(ps$borders)) {
      b <- ps$borders[[s]]
      bdrs[[s]] <- list(
        val      = b$val,
        width_pt = if (!is.null(b$w_twips)) b$w_twips / 20 else 0.5,
        space_pt = if (!is.null(b$sp_twips)) b$sp_twips / 20 else 4,
        css      = rtf_border_css(b, ctx$colortbl)
      )
    }
  }

  # Resolve line spacing (RTF 1.9: \slN without \slmult1 is twips; \slN < 0 is exact)
  line_val  <- NULL
  line_rule <- "auto"
  if (!is.null(ps$line_val) && ps$line_val != 0) {
    if (ps$line_val < 0) {
      line_val  <- abs(ps$line_val)
      line_rule <- "exact"
    } else if (identical(ps$line_mult, 1L)) {
      line_val  <- ps$line_val
      line_rule <- "auto"
    } else {
      line_val  <- ps$line_val
      line_rule <- "atleast"
    }
  }

  eff_sb <- if (isTRUE(suppress_before)) 0 else (ps$space_before_pt %||% 0)
  eff_sa <- if ((isTRUE(in_table) && isTRUE(ps$space_after_from_s0)) || isTRUE(suppress_after)) {
    0
  } else {
    ps$space_after_pt %||% 0
  }

  eff_ppr <- list(
    align           = ps$align,
    indent_left_pt  = ps$indent_left_pt,
    indent_right_pt = ps$indent_right_pt,
    indent_first_pt = ps$indent_first_pt,
    space_before_pt = eff_sb,
    space_after_pt  = eff_sa,
    line_val        = line_val,
    line_rule       = line_rule,
    bg              = if (!is.null(ps$bg) && ps$bg > 0L) ctx$colortbl[[as.character(ps$bg)]] else NULL,
    borders         = bdrs,
    keep_next       = ps$keep_next,
    keep_lines      = ps$keep_lines,
    rtl             = isTRUE(ps$rtl)
  )

  # List marker (if \ls present and no inline \pntext already emitted)
  marker_html <- ""
  marker_text <- ""
  is_list <- FALSE
  if (!is.null(pobj$list_marker)) {
    is_list <- TRUE
    marker_text <- pobj$list_marker
    hang_pt <- max(12, abs(ps$indent_first_pt %||% -18))
    mk_rpr <- if (length(runs) > 0L && !is.null(runs[[1L]]$rpr)) runs[[1L]]$rpr else (pobj$default_rpr %||% rtf_char_to_rpr(rtf_default_char_state(ctx$deff), ctx))
    marker_html <- paste0(
      "<span class=\"word2html-list-marker\" style=\"", docx_rpr_to_css(mk_rpr, ctx),
      "; min-width: ", fmt_pt(hang_pt), ";\">", html_escape(marker_text), "</span>"
    )
  } else if (!is.null(ps$ls) && !identical(as.character(ps$ls), "0")) {
    mk <- rtf_next_list_marker(ctx, ps$ls, ps$ilvl)
    if (!is.null(mk)) {
      is_list <- TRUE
      marker_text <- mk$text
      if (eff_ppr$indent_left_pt == 0 && !is.null(mk$lvl$li_pt))  eff_ppr$indent_left_pt  <- mk$lvl$li_pt
      if (eff_ppr$indent_first_pt == 0 && !is.null(mk$lvl$fi_pt)) eff_ppr$indent_first_pt <- mk$lvl$fi_pt
      hang_pt <- max(12, abs(eff_ppr$indent_first_pt %||% -18))
      mk_rpr <- if (length(runs) > 0L && !is.null(runs[[1L]]$rpr)) runs[[1L]]$rpr else (pobj$default_rpr %||% rtf_char_to_rpr(rtf_default_char_state(ctx$deff), ctx))
      marker_html <- paste0(
        "<span class=\"word2html-list-marker\" style=\"", docx_rpr_to_css(mk_rpr, ctx),
        "; min-width: ", fmt_pt(hang_pt), ";\">", html_escape(marker_text), "</span>"
      )
    }
  }

  # Pre-clean runs for monospace / trailing \line edge cases:
  # 1) Strip trailing unstyled whitespace-only text run right after a trailing <br /> (\line)
  if (length(runs) >= 2L) {
    last_rn <- runs[[length(runs)]]
    prev_rn <- runs[[length(runs) - 1L]]
    if (identical(last_rn$kind, "text") && identical(prev_rn$kind, "br")) {
      lr <- last_rn$rpr
      has_box_dec <- !is.null(lr$underline) || isTRUE(lr$strike) || isTRUE(lr$dstrike) ||
                     !is.null(lr$highlight) || !is.null(lr$bg) || !is.null(lr$border)
      if (!has_box_dec && grepl("^[ \u00A0]+$", last_rn$text %||% "")) {
        runs <- runs[-length(runs)]
      }
    }
  }
  # 2) For left-aligned or justified non-empty monospace paragraphs, strip trailing unstyled spaces/\u00A0
  #    so 132-char padded lines never wrap invisible trailing spaces onto a blank line below.
  if (identical(eff_ppr$align, "left") || identical(eff_ppr$align, "justify")) {
    if (length(runs) > 0L) {
    vis_runs <- Filter(function(rn) {
      identical(rn$kind, "text") && !isTRUE(rn$rpr$vanish) && nzchar(rn$text %||% "")
    }, runs)
    if (length(vis_runs) > 0L) {
      all_vis_text <- paste0(vapply(vis_runs, function(x) x$text %||% "", character(1L)), collapse = "")
      if (nzchar(gsub("[ \u00A0]", "", all_vis_text))) {
        for (ri in rev(seq_along(runs))) {
          rn <- runs[[ri]]
          if (!identical(rn$kind, "text")) {
            if (identical(rn$kind, "br")) next else break
          }
          if (isTRUE(rn$rpr$vanish)) next
          rr <- rn$rpr
          if (!is_monospace_font(rr$font, isTRUE(rr$is_mono))) break
          has_box_dec <- !is.null(rr$underline) || isTRUE(rr$strike) || isTRUE(rr$dstrike) ||
                         !is.null(rr$highlight) || !is.null(rr$bg) || !is.null(rr$border)
          if (has_box_dec) break
          trimmed <- sub("[ \u00A0]+$", "", rn$text %||% "")
          runs[[ri]]$text <- trimmed
          if (nzchar(trimmed)) break
        }
      }
    }
    }
  }

  # Render runs
  run_htmls <- character(0L)
  run_texts <- character(0L)
  run_asts  <- list()
  first_rpr <- NULL
  min_run_size_pt <- NULL
  cursor_pt <- (eff_ppr$indent_left_pt %||% 0) + (if (is_list) 0 else (eff_ppr$indent_first_pt %||% 0))
  has_tabs  <- FALSE

  for (rn in runs) {
    if (identical(rn$kind, "raw_html")) {
      run_htmls <- c(run_htmls, rn$html)
      if (!is.null(rn$text)) run_texts <- c(run_texts, rn$text)
      next
    }
    if (identical(rn$kind, "field_page")) {
      rpr <- rn$rpr
      if (is.null(first_rpr)) first_rpr <- rpr
      if (!is.null(rpr$size_pt)) min_run_size_pt <- min(min_run_size_pt %||% rpr$size_pt, rpr$size_pt)
      val <- as.character(page_num)
      run_htmls <- c(run_htmls, paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(rpr, ctx), "\">", val, "</span>"))
      run_texts <- c(run_texts, val)
      next
    }
    if (identical(rn$kind, "field_numpages")) {
      rpr <- rn$rpr
      if (is.null(first_rpr)) first_rpr <- rpr
      if (!is.null(rpr$size_pt)) min_run_size_pt <- min(min_run_size_pt %||% rpr$size_pt, rpr$size_pt)
      val <- as.character(total_pages)
      run_htmls <- c(run_htmls, paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(rpr, ctx), "\">", val, "</span>"))
      run_texts <- c(run_texts, val)
      next
    }
    if (identical(rn$kind, "tab")) {
      def_tab <- ctx$default_tab_pt %||% 36
      matched <- NULL
      if (length(ps$tabs) > 0L) {
        ord <- order(vapply(ps$tabs, function(tb) as.numeric(tb$pos_pt %||% 0), numeric(1L)))
        for (tb in ps$tabs[ord]) {
          if (tb$pos_pt > cursor_pt + 0.5) { matched <- tb; break }
        }
      }
      if (!is.null(matched)) {
        target_pt <- matched$pos_pt
        leader_ch <- tolower(matched$leader %||% "none")
      } else {
        target_pt <- (floor((cursor_pt + 0.5) / def_tab) + 1) * def_tab
        leader_ch <- "none"
      }
      tab_w <- max(2, target_pt - cursor_pt)
      cursor_pt <- target_pt
      has_tabs <- TRUE
      if (leader_ch %in% c("dot", "hyphen", "underscore")) {
        run_htmls <- c(run_htmls, paste0(
          "<span class=\"word2html-tab-leader\" style=\"width: ", fmt_pt(tab_w), "; border-bottom: 1pt ",
          if (leader_ch == "dot") "dotted" else if (leader_ch == "hyphen") "dashed" else "solid",
          " currentColor; margin: 0 2pt;\"></span>"
        ))
      } else {
        run_htmls <- c(run_htmls, paste0("<span class=\"word2html-tab\" style=\"width: ", fmt_pt(tab_w), ";\"></span>"))
      }
      run_texts <- c(run_texts, "\t")
      next
    }
    if (identical(rn$kind, "br")) {
      run_htmls <- c(run_htmls, "<br />")
      run_texts <- c(run_texts, "\n")
      cursor_pt <- eff_ppr$indent_left_pt %||% 0
      next
    }
    # Normal text run
    rpr <- rn$rpr
    txt <- rn$text
    if (!nzchar(txt)) next
    if (isTRUE(rpr$vanish)) {
      css_s <- docx_rpr_to_css(rpr, ctx)
      run_htmls <- c(run_htmls, paste0("<span class=\"word2html-run\" style=\"", css_s, "\">", html_escape(txt), "</span>"))
      next
    }
    if (is.null(first_rpr)) first_rpr <- rpr
    if (!is.null(rpr$size_pt)) min_run_size_pt <- min(min_run_size_pt %||% rpr$size_pt, rpr$size_pt)
    cursor_pt <- cursor_pt + estimate_text_width_pt(txt, size_pt = rpr$size_pt %||% 11, font = rpr$font, bold = isTRUE(rpr$bold))
    if (!is.null(rpr$font) && grepl("symbol|wingdings", tolower(rpr$font))) {
      txt <- map_symbol_char(txt, rpr$font)
    }
    css_s <- docx_rpr_to_css(rpr, ctx)
    span_dir <- if (isTRUE(rpr$rtl)) " dir=\"rtl\"" else ""
    data_attrs <- paste0(
      if (!is.null(rpr$font)) paste0(" data-font=\"", html_attr_escape(rpr$font), "\"") else "",
      if (!is.null(rpr$size_pt)) paste0(" data-size-pt=\"", fmt_num(rpr$size_pt, 2L), "\"") else "",
      if (!is.null(rpr$color)) paste0(" data-color=\"", html_attr_escape(rpr$color), "\"") else ""
    )
    span <- paste0("<span class=\"word2html-run\"", span_dir, data_attrs, " style=\"", css_s, "\">", html_escape(txt), "</span>")
    safe_href <- sanitize_href(rn$href)
    if (!is.null(safe_href) && nzchar(safe_href)) {
      span <- paste0("<a class=\"word2html-link\" href=\"", html_attr_escape(safe_href), "\" target=\"_blank\" rel=\"noopener noreferrer\">", span, "</a>")
    }
    run_htmls <- c(run_htmls, span)
    run_texts <- c(run_texts, txt)
    run_asts[[length(run_asts) + 1L]] <- list(text = txt, rpr = rpr, href = safe_href)
  }

  content_html <- paste0(marker_html, paste0(run_htmls, collapse = ""))
  plain_text   <- paste0(run_texts, collapse = "")
  is_empty     <- !nzchar(plain_text) && length(run_htmls) == 0L && !nzchar(marker_html)
  base_rpr     <- first_rpr %||% pobj$default_rpr %||% rtf_char_to_rpr(rtf_default_char_state(ctx$deff), ctx)
  if (is_empty) {
    content_html <- paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(base_rpr, ctx), "\">&nbsp;</span>")
  }

  # Detect heading level from outlinelevel or stylesheet name
  heading_lvl <- NULL
  if (!in_table) {
    st_info <- if (!is.null(ps$style_id)) ctx$stylesheet[[as.character(ps$style_id)]] else NULL
    ol <- ps$outline_lvl %||% (if (!is.null(st_info)) st_info$outline_lvl else NULL)
    if (!is.null(ol) && ol >= 0L && ol <= 5L) {
      heading_lvl <- ol + 1L
    } else if (!is.null(st_info) && grepl("^heading\\s*[1-6]$", tolower(st_info$name %||% ""))) {
      heading_lvl <- as.integer(sub("^heading\\s*([1-6])$", "\\1", tolower(st_info$name)))
    }
  }

  anchor_attr <- ""
  if (!is.null(heading_lvl) && nzchar(trimws(plain_text))) {
    hid <- paste0("doc-h-", length(ctx$headings) + 1L)
    anchor_attr <- paste0(" id=\"", hid, "\" data-heading-level=\"", heading_lvl, "\"")
    ctx$headings[[length(ctx$headings) + 1L]] <- list(
      id    = hid,
      level = heading_lvl,
      text  = trimws(plain_text),
      page  = page_num
    )
  }

  # Apply Word's justification compression (-0.025em) on \qj paragraphs without tabs
  # and never on monospace paragraphs; never justify lines containing tab stops.
  para_is_mono <- is_monospace_font(base_rpr$font, isTRUE(base_rpr$is_mono))
  strut_size_pt <- min_run_size_pt %||% base_rpr$size_pt
  if (identical(eff_ppr$line_rule, "atleast") && !is.null(eff_ppr$line_val) && !is.null(strut_size_pt)) {
    min_atleast_twips <- strut_size_pt * 1.15 * 20
    if (eff_ppr$line_val < min_atleast_twips) {
      eff_ppr$line_val <- min_atleast_twips
    }
  }
  render_ppr <- eff_ppr
  if (isTRUE(has_tabs) && identical(render_ppr$align, "justify")) {
    render_ppr$align <- if (isTRUE(ps$rtl)) "right" else "left"
  }
  p_css <- docx_ppr_to_css(render_ppr, in_table = in_table, is_mono = para_is_mono)
  if (!is.null(base_rpr$font)) {
    p_css <- paste0(p_css, "; font-family: ", word_font_stack(base_rpr$font, is_mono = para_is_mono))
  }
  if (!is.null(strut_size_pt)) {
    p_css <- paste0(p_css, "; font-size: ", fmt_pt(strut_size_pt))
  }
  if (para_is_mono) {
    p_css <- paste0(p_css, "; font-kerning: none; font-variant-ligatures: none")
  }

  cls <- paste(c(
    "word2html-p",
    if (is_empty) "word2html-empty-p",
    if (is_list)  "word2html-list-p"
  ), collapse = " ")
  tag <- if (!is.null(heading_lvl)) paste0("h", min(6L, heading_lvl)) else "p"
  dir_attr  <- if (isTRUE(ps$rtl)) " dir=\"rtl\"" else ""
  list_attr <- if (is_list) paste0(" data-list-marker=\"", html_attr_escape(marker_text), "\"") else ""
  tab_attrs <- if (isTRUE(has_tabs)) {
    tabs_ser <- serialize_tabs_attr(ps$tabs)
    paste0(
      " data-has-tabs=\"1\" data-default-tab-pt=\"", fmt_num(ctx$default_tab_pt %||% 36, 2L),
      "\" data-indent-left-pt=\"", fmt_num(eff_ppr$indent_left_pt %||% 0, 2L), "\"",
      if (nzchar(tabs_ser)) paste0(" data-tabs=\"", html_attr_escape(tabs_ser), "\"") else ""
    )
  } else ""

  html <- paste0(
    "<", tag, " class=\"", cls, "\"", dir_attr, anchor_attr, list_attr, tab_attrs,
    " style=\"", p_css, "\">", content_html, "</", tag, ">"
  )
  if (!in_table) ctx$paragraphs_count <- ctx$paragraphs_count + 1L

  list(
    html = html,
    ast  = list(
      type        = "paragraph",
      heading_lvl = heading_lvl,
      text        = plain_text,
      list_marker = if (is_list) marker_text else NULL,
      ppr         = eff_ppr,
      runs        = run_asts
    )
  )
}

#' Render an RTF shape textbox ({\shp ... {\shptxt ...}}) into a styled HTML block
#' @noRd
rtf_render_textbox_obj <- function(tbobj, ctx, page_num = 1L, total_pages = 1L) {
  sp <- tbobj$props %||% list()
  box_props <- list()

  if (!is.null(tbobj$width_pt) && is.finite(tbobj$width_pt) && tbobj$width_pt > 10) {
    box_props[["width"]] <- fmt_pt(tbobj$width_pt)
  }
  if (!is.null(tbobj$height_pt) && is.finite(tbobj$height_pt) && tbobj$height_pt > 10) {
    box_props[["min-height"]] <- fmt_pt(tbobj$height_pt)
  }

  fill_hex <- rtf_parse_colorref(sp[["fillColor"]])
  if (identical(sp[["fFilled"]], "0")) {
    box_props[["background-color"]] <- "transparent"
  } else if (!is.null(fill_hex)) {
    box_props[["background-color"]] <- fill_hex
  }

  line_hex <- rtf_parse_colorref(sp[["lineColor"]])
  lw_num <- suppressWarnings(as.numeric(sp[["lineWidth"]] %||% NA_real_))
  line_w_pt <- if (!is.na(lw_num) && is.finite(lw_num) && lw_num > 0) {
    if (lw_num < 635) max(0.5, lw_num / 20) else max(0.5, lw_num / 12700)
  } else NULL

  if (identical(sp[["fLine"]], "0")) {
    box_props[["border"]] <- "none"
  } else if (!is.null(line_hex) || !is.null(line_w_pt)) {
    box_props[["border"]] <- paste0(fmt_pt(line_w_pt %||% 0.75), " solid ", line_hex %||% "#8C8C8C")
  }

  emu_or_twips_pt <- function(v) {
    if (is.null(v)) return(NULL)
    nv <- suppressWarnings(as.numeric(v))
    if (is.na(nv) || !is.finite(nv) || nv < 0) return(NULL)
    if (nv == 0) return(0)
    if (nv < 635) nv / 20 else nv / 12700
  }
  pad_t <- emu_or_twips_pt(sp[["dyTextTop"]])
  pad_r <- emu_or_twips_pt(sp[["dxTextRight"]])
  pad_b <- emu_or_twips_pt(sp[["dyTextBottom"]])
  pad_l <- emu_or_twips_pt(sp[["dxTextLeft"]])
  if (!is.null(pad_t)) box_props[["padding-top"]]    <- fmt_pt(pad_t)
  if (!is.null(pad_r)) box_props[["padding-right"]]  <- fmt_pt(pad_r)
  if (!is.null(pad_b)) box_props[["padding-bottom"]] <- fmt_pt(pad_b)
  if (!is.null(pad_l)) box_props[["padding-left"]]   <- fmt_pt(pad_l)

  inner_htmls <- character(0L)
  inner_texts <- character(0L)
  inner_asts  <- list()
  for (blk in (tbobj$blocks %||% list())) {
    if (identical(blk$kind, "para")) {
      pr <- rtf_render_paragraph_obj(blk$para, ctx, in_table = TRUE, page_num = page_num, total_pages = total_pages)
      inner_htmls <- c(inner_htmls, pr$html)
      inner_texts <- c(inner_texts, pr$ast$text)
      inner_asts[[length(inner_asts) + 1L]] <- pr$ast
    } else if (identical(blk$kind, "table")) {
      tr <- rtf_render_table_rows(blk$rows, ctx, page_num = page_num, total_pages = total_pages)
      inner_htmls <- c(inner_htmls, tr$html)
      inner_asts[[length(inner_asts) + 1L]] <- tr$ast
    } else if (identical(blk$kind, "textbox")) {
      sub_tb <- rtf_render_textbox_obj(blk$textbox, ctx, page_num = page_num, total_pages = total_pages)
      inner_htmls <- c(inner_htmls, sub_tb$html)
      inner_texts <- c(inner_texts, sub_tb$ast$text)
      inner_asts[[length(inner_asts) + 1L]] <- sub_tb$ast
    }
  }
  if (length(inner_htmls) == 0L) {
    inner_htmls <- "<p class=\"word2html-p word2html-empty-p\">&nbsp;</p>"
  }

  box_css <- css_style_str(box_props)
  html <- paste0(
    "<div class=\"word2html-textbox word2html-textbox-block\"",
    if (nzchar(box_css)) paste0(" style=\"", box_css, "\"") else "",
    ">", paste0(inner_htmls, collapse = ""), "</div>"
  )

  list(
    html = html,
    ast  = list(
      type      = "textbox",
      text      = paste(inner_texts, collapse = "\n"),
      width_pt  = tbobj$width_pt,
      height_pt = tbobj$height_pt,
      fill      = fill_hex,
      line      = line_hex,
      blocks    = inner_asts
    )
  )
}

#' Render a group of consecutive RTF table rows into an exact HTML <table>
#' Supports nested tables & textboxes inside table cells.
#' @noRd
rtf_render_table_rows <- function(rows, ctx, page_num = 1L, total_pages = 1L) {
  n_rows <- length(rows)
  if (n_rows == 0L) return(list(html = "", ast = NULL))

  # Collect unified column boundary grid from all rows' \cellx values (in pt)
  all_lefts <- vapply(rows, function(r) as.numeric(r$row_def$left_pt %||% 0), numeric(1L))
  min_left  <- min(all_lefts)
  raw_x <- c(min_left)
  for (lv in all_lefts) {
    if (is.finite(lv) && abs(lv - min_left) > 1.5) raw_x <- c(raw_x, lv)
  }
  for (r in seq_len(n_rows)) {
    for (cd in rows[[r]]$row_def$cells) {
      if (!is.null(cd$cellx_pt) && is.finite(cd$cellx_pt)) raw_x <- c(raw_x, cd$cellx_pt)
    }
  }
  # Cluster boundaries greedily within 1.5pt tolerance (30 twips) while preserving exact coordinates
  raw_x <- sort(raw_x)
  all_x <- numeric(0L)
  for (xv in raw_x) {
    if (length(all_x) == 0L || (xv - all_x[length(all_x)]) > 1.5) {
      all_x <- c(all_x, xv)
    }
  }
  has_explicit_grid <- length(all_x) >= 2L
  if (!has_explicit_grid) {
    # Fallback when nested/malformed table omits \cellx definitions
    n_fb <- max(1L, max(vapply(rows, function(r) length(r$cells), integer(1L))))
    all_x <- min_left + seq(0, n_fb) * 72
  }
  grid_cols_pt <- if (length(all_x) >= 2L) diff(all_x) else numeric(0L)
  max_cols <- max(1L, length(grid_cols_pt))

  # Map each cell to [col_start, col_end] and resolve horizontal (\clmgf/\clmrg) & vertical (\clvmgf/\clvmrg) merges
  norm_rows <- vector("list", n_rows)
  for (r in seq_len(n_rows)) {
    rd <- rows[[r]]$row_def
    raw_cells <- rows[[r]]$cells
    cdefs <- rd$cells
    n_c <- max(length(raw_cells), length(cdefs))
    prev_x <- rd$left_pt %||% min_left
    cells_list <- list()

    for (ci in seq_len(n_c)) {
      cd <- if (ci <= length(cdefs)) cdefs[[ci]] else list(cellx_pt = prev_x + 72, borders = list(), vAlign = "top", pad = list())
      cell_paras <- if (ci <= length(raw_cells)) raw_cells[[ci]] else list()
      x_end <- cd$cellx_pt %||% (prev_x + 72)

      # Find grid column indices matching [prev_x, x_end]
      cs_idx <- which.min(abs(all_x - prev_x))
      ce_idx <- which.min(abs(all_x - x_end)) - 1L
      if (ce_idx < cs_idx) ce_idx <- cs_idx
      if (cs_idx > max_cols) cs_idx <- max_cols
      if (ce_idx > max_cols) ce_idx <- max_cols
      cspan <- max(1L, ce_idx - cs_idx + 1L)
      prev_x <- x_end

      cells_list[[ci]] <- list(
        def       = cd,
        paras     = cell_paras,
        col_start = cs_idx,
        col_end   = ce_idx,
        colspan   = cspan,
        rowspan   = 1L,
        skip      = FALSE
      )
    }

    # Resolve explicit horizontal merges (\clmgf / \clmrg)
    last_mgf <- NULL
    for (ci in seq_along(cells_list)) {
      if (isTRUE(cells_list[[ci]]$def$mgf)) {
        last_mgf <- ci
      } else if (isTRUE(cells_list[[ci]]$def$mrg) && !is.null(last_mgf)) {
        cells_list[[last_mgf]]$colspan <- cells_list[[last_mgf]]$colspan + cells_list[[ci]]$colspan
        cells_list[[last_mgf]]$col_end <- cells_list[[ci]]$col_end
        cells_list[[ci]]$skip <- TRUE
      } else {
        last_mgf <- NULL
      }
    }

    norm_rows[[r]] <- list(row_def = rd, cells = cells_list)
  }

  # Resolve vertical merges (\clvmgf / \clvmrg)
  # Also handles RTF writers (e.g. SAS/reporting tools) that omit \clvmgf on the first row
  # and only emit \clvmrg on continuation rows, and propagates bottom border from last merged cell.
  row_in_thead <- logical(n_rows)
  in_th <- TRUE
  for (r in seq_len(n_rows)) {
    if (!isTRUE(norm_rows[[r]]$row_def$is_header)) in_th <- FALSE
    row_in_thead[r] <- in_th
  }

  active_vmerge <- vector("list", max_cols + 2L)
  prev_row_cell <- vector("list", max_cols + 2L)
  for (r in seq_len(n_rows)) {
    row_is_hdr <- row_in_thead[r]
    cur_row_map <- vector("list", max_cols + 2L)
    visited_cols <- logical(max_cols)
    for (ci in seq_along(norm_rows[[r]]$cells)) {
      cell <- norm_rows[[r]]$cells[[ci]]
      if (isTRUE(cell$skip)) next
      c_idx <- cell$col_start
      c_end <- min(max_cols, cell$col_end)
      if (is.na(c_idx) || c_idx < 1L || c_idx > max_cols) next
      visited_cols[seq.int(c_idx, c_end)] <- TRUE
      if (isTRUE(cell$def$vmgf)) {
        for (cc in seq.int(c_idx, c_end)) {
          active_vmerge[cc] <- list(NULL)
        }
        owner <- list(row = r, cell_idx = ci, col_end = c_end, is_header = row_is_hdr)
        active_vmerge[[c_idx]] <- owner
        for (cc in seq.int(c_idx, c_end)) {
          cur_row_map[[cc]] <- owner
        }
      } else if (isTRUE(cell$def$vmrg)) {
        owner <- active_vmerge[[c_idx]]
        if (is.null(owner)) {
          cand <- prev_row_cell[[c_idx]]
          if (!is.null(cand) && identical(cand$is_header, row_is_hdr)) {
            owner <- cand
            active_vmerge[[c_idx]] <- owner
          }
        }
        if (!is.null(owner) && identical(owner$is_header, row_is_hdr)) {
          norm_rows[[owner$row]]$cells[[owner$cell_idx]]$rowspan <-
            norm_rows[[owner$row]]$cells[[owner$cell_idx]]$rowspan + 1L
          norm_rows[[r]]$cells[[ci]]$skip <- TRUE
          if (!is.null(cell$def$borders$bottom)) {
            norm_rows[[owner$row]]$cells[[owner$cell_idx]]$def$borders$bottom <- cell$def$borders$bottom
          }
          owner_end <- min(max_cols, owner$col_end)
          visited_cols[seq.int(c_idx, max(c_end, owner_end))] <- TRUE
          for (cc in seq.int(c_idx, owner_end)) {
            cur_row_map[[cc]] <- owner
          }
        } else {
          cur_row_map[[c_idx]] <- list(row = r, cell_idx = ci, col_end = c_end, is_header = row_is_hdr)
        }
      } else {
        for (cc in seq.int(c_idx, c_end)) {
          active_vmerge[cc] <- list(NULL)
          cur_row_map[[cc]] <- list(row = r, cell_idx = ci, col_end = c_end, is_header = row_is_hdr)
        }
      }
    }
    for (k in seq_len(max_cols)) {
      if (!visited_cols[k]) active_vmerge[k] <- list(NULL)
    }
    prev_row_cell <- cur_row_map
  }

  # Table CSS & <colgroup>
  first_rd <- norm_rows[[1L]]$row_def
  colgroup_html <- ""
  if (has_explicit_grid && length(grid_cols_pt) > 0L && sum(grid_cols_pt) > 0) {
    colgroup_html <- paste0(
      "<colgroup>",
      paste0(vapply(grid_cols_pt, function(w) paste0("<col style=\"width: ", fmt_pt(w), ";\" />"), character(1L)), collapse = ""),
      "</colgroup>"
    )
  }

  tbl_props <- list(`table-layout` = "fixed")
  if (has_explicit_grid && length(grid_cols_pt) > 0L && sum(grid_cols_pt) > 0) {
    tbl_props[["width"]] <- fmt_pt(sum(grid_cols_pt))
  } else {
    tbl_props[["width"]] <- "100%"
  }
  if (identical(first_rd$align, "center")) {
    tbl_props[["margin-left"]]  <- "auto"
    tbl_props[["margin-right"]] <- "auto"
  } else if (identical(first_rd$align, "right")) {
    tbl_props[["margin-left"]]  <- "auto"
    tbl_props[["margin-right"]] <- "0"
  } else if (min_left != 0) {
    tbl_props[["margin-left"]] <- fmt_pt(min_left)
    if (min_left < 0) tbl_props[["max-width"]] <- "none"
  }

  thead_rows <- character(0L)
  tbody_rows <- character(0L)
  ast_rows   <- list()
  in_thead   <- TRUE

  for (r in seq_len(n_rows)) {
    rd <- norm_rows[[r]]$row_def
    if (!isTRUE(rd$is_header)) in_thead <- FALSE
    tr_props <- list()
    if (!is.null(rd$height_pt) && rd$height_pt > 0) tr_props[["height"]] <- fmt_pt(rd$height_pt)
    if (isTRUE(rd$cant_split)) tr_props[["break-inside"]] <- "avoid"

    cell_htmls <- character(0L)
    ast_cells  <- list()

    for (cell in norm_rows[[r]]$cells) {
      if (isTRUE(cell$skip)) next
      cd <- cell$def
      is_top    <- (r == 1L)
      is_bottom <- (r + cell$rowspan - 1L == n_rows)
      is_left   <- (cell$col_start == 1L)
      is_right  <- (cell$col_end == max_cols)

      resolve_side <- function(side, is_outer, inside_key) {
        if (!is.null(cd$borders[[side]])) {
          css_b <- rtf_border_css(cd$borders[[side]], ctx$colortbl)
          if (!is.null(css_b)) return(css_b)
        }
        if (is_outer && !is.null(rd$borders[[side]])) {
          return(rtf_border_css(rd$borders[[side]], ctx$colortbl))
        }
        if (!is_outer && !is.null(rd$borders[[inside_key]])) {
          return(rtf_border_css(rd$borders[[inside_key]], ctx$colortbl))
        }
        NULL
      }

      td_props <- list()
      bt <- resolve_side("top",    is_top,    "insideH")
      bb <- resolve_side("bottom", is_bottom, "insideH")
      bl <- resolve_side("left",   is_left,   "insideV")
      br <- resolve_side("right",  is_right,  "insideV")
      if (!is.null(bt)) td_props[["border-top"]]    <- bt
      if (!is.null(bb)) td_props[["border-bottom"]] <- bb
      if (!is.null(bl)) td_props[["border-left"]]   <- bl
      if (!is.null(br)) td_props[["border-right"]]  <- br
      if (!is.null(rd$height_pt) && rd$height_pt > 0 && cell$rowspan == 1L) {
        td_props[["height"]] <- fmt_pt(rd$height_pt)
      }

      # Cell shading (\clcbpatN or \clshdngN blend)
      bg <- if (!is.null(cd$bg) && cd$bg > 0L) ctx$colortbl[[as.character(cd$bg)]] else NULL
      if (!is.null(cd$shdng) && cd$shdng > 0L) {
        fg_c <- if (!is.null(cd$fg) && cd$fg > 0L) ctx$colortbl[[as.character(cd$fg)]] else "#000000"
        bg <- blend_colors(fg_c, bg %||% "#FFFFFF", cd$shdng / 10000)
      }
      if (!is.null(bg)) td_props[["background-color"]] <- bg

      td_props[["vertical-align"]] <- cd$vAlign %||% "top"

      # Cell padding (\clpad* > \trpadd* > \trgaph), honoring \clpadf*0 / \trpaddf*0 (unit=0 means null/omitted)
      resolve_pad <- function(cd_val, cd_unit, rd_val, rd_unit, default_val) {
        if (!is.null(cd_unit) && identical(as.integer(cd_unit), 0L)) {
          # \clpadf*0 means cell padding is ignored/not set; fall through to row/default
        } else if (!is.null(cd_val)) {
          return(cd_val)
        }
        if (!is.null(rd_unit) && identical(as.integer(rd_unit), 0L)) {
          return(default_val)
        }
        if (!is.null(rd_val)) return(rd_val)
        default_val
      }
      pad_t <- resolve_pad(cd$pad$top,    cd$pad_unit$top,    rd$pad$top,    rd$pad_unit$top,    0)
      pad_r <- resolve_pad(cd$pad$right,  cd$pad_unit$right,  rd$pad$right,  rd$pad_unit$right,  rd$gaph_pt %||% 5.4)
      pad_b <- resolve_pad(cd$pad$bottom, cd$pad_unit$bottom, rd$pad$bottom, rd$pad_unit$bottom, 0)
      pad_l <- resolve_pad(cd$pad$left,   cd$pad_unit$left,   rd$pad$left,   rd$pad_unit$left,   rd$gaph_pt %||% 5.4)
      td_props[["padding-top"]]    <- fmt_pt(pad_t)
      td_props[["padding-right"]]  <- fmt_pt(pad_r)
      td_props[["padding-bottom"]] <- fmt_pt(pad_b)
      td_props[["padding-left"]]   <- fmt_pt(pad_l)

      cell_inner <- character(0L)
      cell_texts <- character(0L)
      cell_nested_tables <- list()
      n_citems <- length(cell$paras)
      for (ii in seq_len(n_citems)) {
        item <- cell$paras[[ii]]
        if (is.list(item) && identical(item$kind, "table")) {
          ntr <- rtf_render_table_rows(item$rows, ctx, page_num = page_num, total_pages = total_pages)
          cell_inner <- c(cell_inner, ntr$html)
          if (!is.null(ntr$ast)) {
            cell_nested_tables[[length(cell_nested_tables) + 1L]] <- ntr$ast
            nt_txts <- unlist(lapply(ntr$ast$rows, function(rr) {
              vapply(rr$cells, function(cc) cc$text %||% "", character(1L))
            }), use.names = FALSE)
            if (length(nt_txts) > 0L) cell_texts <- c(cell_texts, paste(nt_txts, collapse = " "))
          }
        } else if (is.list(item) && identical(item$kind, "textbox")) {
          tb <- rtf_render_textbox_obj(item$textbox, ctx, page_num = page_num, total_pages = total_pages)
          cell_inner <- c(cell_inner, tb$html)
          if (nzchar(tb$ast$text %||% "")) cell_texts <- c(cell_texts, tb$ast$text)
        } else {
          cp <- if (is.list(item) && identical(item$kind, "para")) item$para else item
          ps_cur <- cp$pstate
          sup_before <- FALSE
          sup_after  <- FALSE
          if (isTRUE(ps_cur$contextual_spacing) && !is.null(ps_cur$style_id)) {
            if (ii > 1L) {
              prev_it <- cell$paras[[ii - 1L]]
              if (!is.list(prev_it) || !(prev_it$kind %in% c("table", "textbox"))) {
                prev_cp <- if (is.list(prev_it) && identical(prev_it$kind, "para")) prev_it$para else prev_it
                if (isTRUE(prev_cp$pstate$contextual_spacing) && identical(prev_cp$pstate$style_id, ps_cur$style_id)) {
                  sup_before <- TRUE
                }
              }
            }
            if (ii < n_citems) {
              next_it <- cell$paras[[ii + 1L]]
              if (!is.list(next_it) || !(next_it$kind %in% c("table", "textbox"))) {
                next_cp <- if (is.list(next_it) && identical(next_it$kind, "para")) next_it$para else next_it
                if (isTRUE(next_cp$pstate$contextual_spacing) && identical(next_cp$pstate$style_id, ps_cur$style_id)) {
                  sup_after <- TRUE
                }
              }
            }
          }
          pr <- rtf_render_paragraph_obj(
            cp, ctx, in_table = TRUE, page_num = page_num, total_pages = total_pages,
            suppress_before = sup_before, suppress_after = sup_after
          )
          cell_inner <- c(cell_inner, pr$html)
          cell_texts <- c(cell_texts, pr$ast$text)
        }
      }
      if (length(cell_inner) == 0L) cell_inner <- "<p class=\"word2html-p word2html-empty-p\">&nbsp;</p>"

      cell_tag <- if (in_thead && isTRUE(rd$is_header)) "th" else "td"
      span_attrs <- paste0(
        if (cell$colspan > 1L) paste0(" colspan=\"", cell$colspan, "\"") else "",
        if (cell$rowspan > 1L) paste0(" rowspan=\"", cell$rowspan, "\"") else "",
        if (!is.null(bg)) paste0(" data-bg=\"", html_attr_escape(bg), "\"") else ""
      )
      cell_htmls <- c(cell_htmls, paste0(
        "<", cell_tag, span_attrs, " style=\"", css_style_str(td_props), "\">",
        paste0(cell_inner, collapse = ""), "</", cell_tag, ">"
      ))
      cell_ast <- list(
        colspan = cell$colspan,
        rowspan = cell$rowspan,
        text    = paste(cell_texts, collapse = "\n"),
        bg      = bg,
        borders = list(top = bt, bottom = bb, left = bl, right = br),
        vAlign  = td_props[["vertical-align"]],
        padding = list(top = pad_t, right = pad_r, bottom = pad_b, left = pad_l)
      )
      if (length(cell_nested_tables) > 0L) {
        cell_ast$nested_tables <- cell_nested_tables
      }
      ast_cells[[length(ast_cells) + 1L]] <- cell_ast
    }

    tr_html <- paste0("<tr style=\"", css_style_str(tr_props), "\">", paste0(cell_htmls, collapse = ""), "</tr>")
    if (in_thead && isTRUE(rd$is_header)) {
      thead_rows <- c(thead_rows, tr_html)
    } else {
      tbody_rows <- c(tbody_rows, tr_html)
    }
    ast_rows[[r]] <- list(is_header = isTRUE(rd$is_header), height_pt = rd$height_pt, cells = ast_cells)
  }

  ctx$tables_count <- ctx$tables_count + 1L
  tbl_html <- paste0(
    "<div class=\"word2html-table-wrap\">",
    "<table class=\"word2html-table\" data-rows=\"", n_rows, "\" data-cols=\"", max_cols, "\" style=\"", css_style_str(tbl_props), "\">",
    colgroup_html,
    if (length(thead_rows) > 0L) paste0("<thead>", paste0(thead_rows, collapse = ""), "</thead>") else "",
    "<tbody>", paste0(tbody_rows, collapse = ""), "</tbody>",
    "</table></div>"
  )

  list(
    html = tbl_html,
    ast  = list(
      type          = "table",
      rows_count    = n_rows,
      cols_count    = max_cols,
      col_widths_pt = grid_cols_pt,
      rows          = ast_rows
    )
  )
}

# --- RTF Stream Evaluator ----------------------------------------------------

#' Evaluate an RTF group tree into structured pages, blocks, headers, footers, footnotes
#' @noRd
rtf_eval_group_stream <- function(root_grp, ctx, initial_cstate = NULL, eval_depth = 0L) {
  if (is.null(root_grp) || !identical(root_grp$type, "group") || eval_depth > 16L) {
    return(list())
  }

  # Ignorable header/metadata destinations already parsed or non-visual
  # Note: nonesttables is ignored because nested tables (\itapN/\nestcell/\nestrow) are natively supported.
  # Note: nonshppict is handled dynamically right after sibling shppict so valid shppict suppresses it.
  skip_dests <- c(
    "fonttbl", "colortbl", "stylesheet", "info", "listtable", "listoverridetable",
    "revtbl", "rsidtbl", "generator", "xmlnstbl", "mmathPr", "latentstyles",
    "datastore", "themedata", "colorschememapping", "pgdsctbl", "pnseclvl",
    "bkmkstart", "bkmkend", "nonesttables", "xe", "tc", "rxe", "fldinst",
    "header", "footer", "headerf", "footerf", "headerl", "headerr", "footerl", "footerr",
    "ftnsep", "ftnsepc", "ftncn", "aftnsep", "aftnsepc", "aftncn",
    "annotation", "atnid", "atnauthor", "atnref", "chatn",
    "objdata", "objclass", "datafield"
  )

  new_tbl_frame <- function() {
    list(
      row_def        = rtf_default_row_def(),
      cur_cell_items = list(),
      cur_row_cells  = list(),
      rows           = list()
    )
  }

  state <- new.env(parent = emptyenv())
  state$pstate                <- rtf_default_para_state()
  state$pstate_explicit       <- character(0L)
  state$style_cpr             <- NULL
  state$tbl_frames            <- list(new_tbl_frame())
  state$active_rowdef_depth   <- 1L
  state$cur_runs              <- list()
  state$cur_list_marker       <- NULL
  state$blocks                <- list() # items: list(kind="para"|"table"|"textbox"|"pagebreak", ...)
  state$href                  <- NULL
  state$skip_chars            <- 0L
  state$pending_hi_surrogate  <- NULL
  state$pending_hi_cs         <- NULL
  state$just_emitted_block    <- FALSE
  state$just_emitted_row      <- FALSE
  state$just_emitted_pagebreak <- FALSE

  ensure_frame <- function(d) {
    d <- max(1L, as.integer(d))
    while (length(state$tbl_frames) < d) {
      state$tbl_frames[[length(state$tbl_frames) + 1L]] <- new_tbl_frame()
    }
    invisible(NULL)
  }

  effective_depth <- function() {
    if (isTRUE(state$pstate$intbl) || (state$pstate$itap %||% 0L) >= 1L) {
      max(1L, as.integer(state$pstate$itap %||% 1L))
    } else {
      0L
    }
  }

  find_active_nested_depth <- function() {
    if ((state$pstate$itap %||% 0L) >= 2L) return(as.integer(state$pstate$itap))
    if (length(state$tbl_frames) >= 2L) {
      for (k in seq.int(length(state$tbl_frames), 2L, by = -1L)) {
        fr <- state$tbl_frames[[k]]
        if (length(fr$cur_cell_items) > 0L || length(fr$cur_row_cells) > 0L || length(fr$rows) > 0L) {
          return(k)
        }
      }
    }
    2L
  }

  effective_cs <- function(cs) {
    if (is.null(state$style_cpr) || length(state$style_cpr) == 0L) return(cs)
    eff <- cs
    exp_set <- cs$explicit %||% character(0L)
    for (nm in names(state$style_cpr)) {
      if (!(nm %in% exp_set)) {
        eff[[nm]] <- state$style_cpr[[nm]]
      }
    }
    eff
  }

  # Flush open tables from deepest level down to (target_depth + 1)
  flush_tables_down_to <- function(target_depth = 0L) {
    td <- max(0L, as.integer(target_depth))
    n_fr <- length(state$tbl_frames)
    if (n_fr <= td) return(invisible(NULL))
    for (k in seq.int(n_fr, td + 1L, by = -1L)) {
      fr <- state$tbl_frames[[k]]
      if (length(fr$cur_cell_items) > 0L) {
        fr$cur_row_cells[[length(fr$cur_row_cells) + 1L]] <- fr$cur_cell_items
        fr$cur_cell_items <- list()
      }
      if (length(fr$cur_row_cells) > 0L) {
        fr$rows[[length(fr$rows) + 1L]] <- list(
          row_def = fr$row_def,
          cells   = fr$cur_row_cells
        )
        fr$cur_row_cells <- list()
      }
      if (length(fr$rows) > 0L) {
        tbl_item <- list(kind = "table", rows = fr$rows)
        if (k == 1L) {
          state$blocks[[length(state$blocks) + 1L]] <- tbl_item
        } else {
          ensure_frame(k - 1L)
          parent_fr <- state$tbl_frames[[k - 1L]]
          parent_fr$cur_cell_items[[length(parent_fr$cur_cell_items) + 1L]] <- tbl_item
          state$tbl_frames[[k - 1L]] <- parent_fr
        }
        fr$rows <- list()
        fr$row_def <- rtf_default_row_def()
      }
      state$tbl_frames[[k]] <- fr
    }
    invisible(NULL)
  }

  append_text_run <- function(txt, cs) {
    if (isTRUE(cs$deleted) || !nzchar(txt)) return(invisible(NULL))
    state$just_emitted_block <- FALSE
    state$just_emitted_row <- FALSE
    state$just_emitted_pagebreak <- FALSE
    rpr <- rtf_char_to_rpr(effective_cs(cs), ctx)
    n_runs <- length(state$cur_runs)
    if (n_runs > 0L) {
      prev <- state$cur_runs[[n_runs]]
      if (identical(prev$kind, "text") &&
          identical(prev$href, state$href) &&
          identical(prev$rpr, rpr)) {
        state$cur_runs[[n_runs]]$text <- paste0(prev$text, txt)
        return(invisible(NULL))
      }
    }
    state$cur_runs[[n_runs + 1L]] <- list(
      kind = "text",
      text = txt,
      rpr  = rpr,
      href = state$href
    )
  }

  flush_pending_surrogate <- function() {
    if (!is.null(state$pending_hi_surrogate)) {
      hi_cp <- state$pending_hi_surrogate
      hi_cs <- state$pending_hi_cs
      state$pending_hi_surrogate <- NULL
      state$pending_hi_cs <- NULL
      if (!is.null(hi_cs) && !isTRUE(hi_cs$deleted)) {
        append_text_run(decode_utf16_codes(hi_cp), hi_cs)
      }
    }
  }

  # Helper: push current paragraph into cell (at active nesting depth) or body blocks
  flush_paragraph <- function(force = FALSE, cur_cs = NULL) {
    flush_pending_surrogate()
    if ((isTRUE(state$just_emitted_block) || isTRUE(state$just_emitted_row) || isTRUE(state$just_emitted_pagebreak)) &&
        length(state$cur_runs) == 0L && is.null(state$cur_list_marker)) {
      state$just_emitted_block <- FALSE
      state$just_emitted_row <- FALSE
      state$just_emitted_pagebreak <- FALSE
      return(invisible(NULL))
    }
    state$just_emitted_block <- FALSE
    state$just_emitted_row <- FALSE
    state$just_emitted_pagebreak <- FALSE

    has_content <- length(state$cur_runs) > 0L || !is.null(state$cur_list_marker)
    if (!has_content && !force) return(invisible(NULL))

    d <- effective_depth()
    # Hidden (\v) anchor/TOC paragraphs between table rows must not split an open table
    if (d == 0L && length(state$tbl_frames[[1L]]$rows) > 0L &&
        is.null(state$cur_list_marker) && length(state$cur_runs) > 0L) {
      all_vanish <- all(vapply(state$cur_runs, function(rn) {
        identical(rn$kind, "text") && isTRUE(rn$rpr$vanish)
      }, logical(1L)))
      if (isTRUE(all_vanish)) {
        state$cur_runs <- list()
        return(invisible(NULL))
      }
    }
    flush_tables_down_to(d)

    pobj <- list(
      pstate      = state$pstate,
      runs        = state$cur_runs,
      list_marker = state$cur_list_marker,
      default_rpr = if (!is.null(cur_cs)) rtf_char_to_rpr(effective_cs(cur_cs), ctx) else NULL
    )
    if (d >= 1L) {
      ensure_frame(d)
      fr <- state$tbl_frames[[d]]
      fr$cur_cell_items[[length(fr$cur_cell_items) + 1L]] <- list(kind = "para", para = pobj)
      state$tbl_frames[[d]] <- fr
    } else {
      if (isTRUE(state$pstate$page_break_before) && length(state$blocks) > 0L) {
        state$blocks[[length(state$blocks) + 1L]] <- list(kind = "pagebreak")
      }
      state$blocks[[length(state$blocks) + 1L]] <- list(kind = "para", para = pobj)
    }
    state$cur_runs <- list()
    state$cur_list_marker <- NULL
  }

  # Border helper for active border target (para / row / cell)
  set_border_prop <- function(target, prop, val) {
    if (target == "para") {
      sides <- state$pstate$active_bdr_side
      if (!is.null(sides)) {
        for (side in sides) {
          if (is.null(state$pstate$borders[[side]])) state$pstate$borders[[side]] <- list()
          state$pstate$borders[[side]][[prop]] <- val
        }
      }
    } else if (target == "row") {
      d <- state$active_rowdef_depth
      ensure_frame(d)
      side <- state$tbl_frames[[d]]$row_def$active_bdr
      if (!is.null(side)) {
        if (is.null(state$tbl_frames[[d]]$row_def$borders[[side]])) {
          state$tbl_frames[[d]]$row_def$borders[[side]] <- list()
        }
        state$tbl_frames[[d]]$row_def$borders[[side]][[prop]] <- val
      }
    } else if (target == "cell") {
      d <- state$active_rowdef_depth
      ensure_frame(d)
      side <- state$tbl_frames[[d]]$row_def$cur_cell$active_bdr
      if (!is.null(side)) {
        if (is.null(state$tbl_frames[[d]]$row_def$cur_cell$borders[[side]])) {
          state$tbl_frames[[d]]$row_def$cur_cell$borders[[side]] <- list()
        }
        state$tbl_frames[[d]]$row_def$cur_cell$borders[[side]][[prop]] <- val
      }
    }
  }
  active_bdr_target <- "para"

  mark_pstate <- function(field) {
    state$pstate_explicit <- unique(c(state$pstate_explicit, field))
  }

  walk_group <- function(grp, cs, depth = 0L) {
    if (is.null(grp) || !identical(grp$type, "group") || depth > 200L) return(invisible(NULL))

    hex_buf <- integer(0L)
    flush_hex <- function() {
      if (length(hex_buf) > 0L) {
        flush_pending_surrogate()
        decoded <- decode_codepage_bytes(as.raw(hex_buf), ctx$codepage)
        append_text_run(decoded, cs)
        hex_buf <<- integer(0L)
      }
    }

    prev_shppict_rendered <- FALSE

    for (ch in grp$children) {
      if (identical(ch$type, "hex")) {
        if (state$skip_chars > 0L) {
          state$skip_chars <- state$skip_chars - 1L
        } else {
          hex_buf <- c(hex_buf, ch$byte)
        }
        next
      }
      flush_hex()

      if (identical(ch$type, "group")) {
        d <- ch$dest
        if (!is.null(d) && d %in% skip_dests) next

        # Suppress sibling {\nonshppict ...} if preceding {\shppict ...} rendered a valid image
        if (identical(d, "nonshppict")) {
          if (isTRUE(prev_shppict_rendered) || isTRUE(cs$deleted)) {
            prev_shppict_rendered <- FALSE
            next
          }
          walk_group(ch, cs, depth = depth + 1L)
          next
        }

        if (isTRUE(ch$ignorable) && !(d %in% c("shppict", "listtext", "pntext", "nesttableprops", "shp"))) {
          next
        }

        if (identical(d, "nesttableprops")) {
          nd <- find_active_nested_depth()
          ensure_frame(nd)
          old_rd_depth <- state$active_rowdef_depth
          old_bdr_tgt  <- active_bdr_target
          state$active_rowdef_depth <- nd
          walk_group(ch, cs, depth = depth + 1L)
          state$active_rowdef_depth <- old_rd_depth
          active_bdr_target <- old_bdr_tgt
          next
        }

        if (identical(d, "pict")) {
          flush_pending_surrogate()
          if (!isTRUE(cs$deleted)) {
            img_html <- rtf_parse_pict(ch, ctx)
            if (!is.null(img_html)) {
              state$just_emitted_block <- FALSE
              state$cur_runs[[length(state$cur_runs) + 1L]] <- list(kind = "raw_html", html = img_html, text = "")
            }
          }
          next
        }
        if (identical(d, "shppict")) {
          flush_pending_surrogate()
          if (isTRUE(cs$deleted)) {
            prev_shppict_rendered <- TRUE
            next
          }
          before_imgs <- ctx$images_count
          walk_group(ch, cs, depth = depth + 1L)
          prev_shppict_rendered <- (ctx$images_count > before_imgs)
          next
        }
        if (identical(d, "shp")) {
          flush_pending_surrogate()
          prev_shppict_rendered <- FALSE
          if (!isTRUE(cs$deleted)) {
            shp_res <- rtf_parse_shape(ch, ctx, effective_cs(cs), eval_depth = eval_depth)
            if (!is.null(shp_res)) {
              if (identical(shp_res$kind, "inline_html")) {
                state$just_emitted_block <- FALSE
                state$cur_runs[[length(state$cur_runs) + 1L]] <- list(kind = "raw_html", html = shp_res$html, text = "")
              } else if (identical(shp_res$kind, "textbox")) {
                flush_paragraph(force = FALSE, cur_cs = cs)
                d_cur <- effective_depth()
                flush_tables_down_to(d_cur)
                tb_blk <- list(kind = "textbox", textbox = shp_res)
                if (d_cur >= 1L) {
                  ensure_frame(d_cur)
                  fr <- state$tbl_frames[[d_cur]]
                  fr$cur_cell_items[[length(fr$cur_cell_items) + 1L]] <- tb_blk
                  state$tbl_frames[[d_cur]] <- fr
                } else {
                  state$blocks[[length(state$blocks) + 1L]] <- tb_blk
                }
                state$just_emitted_block <- TRUE
              }
            }
          }
          next
        }

        prev_shppict_rendered <- FALSE

        if (identical(d, "listtext") || identical(d, "pntext")) {
          if (!isTRUE(cs$deleted)) {
            mk_txt <- trimws(rtf_group_plain_text(ch, ctx$codepage))
            if (nzchar(mk_txt)) {
              state$cur_list_marker <- map_symbol_char(mk_txt, font = "Symbol")
            }
          }
          next
        }
        if (identical(d, "footnote")) {
          flush_pending_surrogate()
          if (!isTRUE(cs$deleted)) {
            fn_idx <- length(ctx$footnotes) + 1L
            fn_id  <- as.character(fn_idx)
            fn_blocks <- rtf_eval_group_stream(ch, ctx, initial_cstate = effective_cs(cs), eval_depth = eval_depth + 1L)
            ctx$footnotes[[fn_id]] <- fn_blocks
            state$just_emitted_block <- FALSE
            state$cur_runs[[length(state$cur_runs) + 1L]] <- list(
              kind = "raw_html",
              html = paste0("<a class=\"word2html-fn-ref\" href=\"#fn-", fn_id, "\">", fn_idx, "</a>"),
              text = paste0("[", fn_idx, "]")
            )
          }
          next
        }
        if (identical(d, "field")) {
          flush_pending_surrogate()
          if (isTRUE(cs$deleted)) next
          # Parse {\field{\*\fldinst ...}{\fldrslt ...}}
          fld_inst <- ""
          fld_rslt <- NULL
          for (fc in ch$children) {
            if (identical(fc$type, "group")) {
              if (identical(fc$dest, "fldinst")) fld_inst <- trimws(rtf_group_plain_text(fc, ctx$codepage))
              if (identical(fc$dest, "fldrslt")) fld_rslt <- fc
            }
          }
          if (grepl("^HYPERLINK\\s+", fld_inst, ignore.case = TRUE)) {
            rest <- trimws(sub("^HYPERLINK\\s+", "", fld_inst, ignore.case = TRUE))
            is_local <- FALSE
            if (grepl("^\\\\l\\s+", rest, ignore.case = TRUE)) {
              is_local <- TRUE
              rest <- trimws(sub("^\\\\l\\s+", "", rest, ignore.case = TRUE))
            }
            url <- if (substr(rest, 1L, 1L) == "\"") {
              sub("^\"([^\"]*)\".*$", "\\1", rest)
            } else {
              sub("\\s.*$", "", rest)
            }
            if (is_local && nzchar(url) && substr(url, 1L, 1L) != "#") {
              url <- paste0("#", url)
            }
            safe_url <- sanitize_href(url)
            old_href <- state$href
            state$href <- safe_url
            if (!is.null(fld_rslt)) walk_group(fld_rslt, cs, depth = depth + 1L)
            state$href <- old_href
          } else if (grepl("^PAGE\\b", toupper(fld_inst))) {
            state$just_emitted_block <- FALSE
            state$cur_runs[[length(state$cur_runs) + 1L]] <- list(
              kind = "field_page", rpr = rtf_char_to_rpr(effective_cs(cs), ctx)
            )
          } else if (grepl("^NUMPAGES\\b", toupper(fld_inst))) {
            state$just_emitted_block <- FALSE
            state$cur_runs[[length(state$cur_runs) + 1L]] <- list(
              kind = "field_numpages", rpr = rtf_char_to_rpr(effective_cs(cs), ctx)
            )
          } else if (!is.null(fld_rslt)) {
            walk_group(fld_rslt, cs, depth = depth + 1L)
          }
          next
        }

        # Regular scoped group -> pass copy of character state
        flush_pending_surrogate()
        walk_group(ch, cs, depth = depth + 1L)
        next
      }

      if (identical(ch$type, "text")) {
        txt <- ch$text
        if (state$skip_chars > 0L) {
          nc <- nchar(txt)
          if (nc <= state$skip_chars) {
            state$skip_chars <- state$skip_chars - nc
            next
          } else {
            txt <- substr(txt, state$skip_chars + 1L, nc)
            state$skip_chars <- 0L
          }
        }
        if (nzchar(txt)) {
          prev_shppict_rendered <- FALSE
          flush_pending_surrogate()
          append_text_run(txt, cs)
        }
        next
      }

      if (identical(ch$type, "sym")) {
        prev_shppict_rendered <- FALSE
        flush_pending_surrogate()
        sym <- ch$sym
        if (sym == "~") append_text_run("\u00A0", cs)
        else if (sym == "_") append_text_run("\u2011", cs)
        else if (sym == "-") append_text_run("\u00AD", cs)
        else if (sym %in% c("\\", "{", "}")) append_text_run(sym, cs)
        else if (sym == "\n" || sym == "\r") flush_paragraph(force = !isTRUE(cs$deleted), cur_cs = cs)
        next
      }

      if (identical(ch$type, "ctrl")) {
        w <- ch$word
        p <- ch$param
        hp <- isTRUE(ch$has_param)

        # --- Document/Page geometry ---
        if (w == "paperw" && hp && p > 0L)  { ctx$doc_page$width_pt  <- p / 20; ctx$page$width_pt  <- p / 20; next }
        if (w == "paperh" && hp && p > 0L)  { ctx$doc_page$height_pt <- p / 20; ctx$page$height_pt <- p / 20; next }
        if (w == "margl"  && hp && p >= 0L) { ctx$doc_page$margin_left_pt   <- p / 20; ctx$page$margin_left_pt   <- p / 20; next }
        if (w == "margr"  && hp && p >= 0L) { ctx$doc_page$margin_right_pt  <- p / 20; ctx$page$margin_right_pt  <- p / 20; next }
        if (w == "margt"  && hp && p >= 0L) { ctx$doc_page$margin_top_pt    <- p / 20; ctx$page$margin_top_pt    <- p / 20; next }
        if (w == "margb"  && hp && p >= 0L) { ctx$doc_page$margin_bottom_pt <- p / 20; ctx$page$margin_bottom_pt <- p / 20; next }
        if (w == "headery" && hp && p >= 0L) { ctx$doc_page$header_pt <- p / 20; ctx$page$header_pt <- p / 20; next }
        if (w == "footery" && hp && p >= 0L) { ctx$doc_page$footer_pt <- p / 20; ctx$page$footer_pt <- p / 20; next }
        if (w == "sectd") {
          ctx$page$width_pt         <- ctx$doc_page$width_pt
          ctx$page$height_pt        <- ctx$doc_page$height_pt
          ctx$page$orientation      <- ctx$doc_page$orientation
          ctx$page$margin_top_pt    <- ctx$doc_page$margin_top_pt
          ctx$page$margin_right_pt  <- ctx$doc_page$margin_right_pt
          ctx$page$margin_bottom_pt <- ctx$doc_page$margin_bottom_pt
          ctx$page$margin_left_pt   <- ctx$doc_page$margin_left_pt
          ctx$page$header_pt        <- ctx$doc_page$header_pt
          ctx$page$footer_pt        <- ctx$doc_page$footer_pt
          ctx$page$sxn_size_set     <- FALSE
          ctx$page$sxn_lndscp       <- FALSE
          ctx$page$cols             <- 1L
          ctx$page$col_space_pt     <- 36
          ctx$page$col_sep          <- FALSE
          ctx$page$title_pg         <- FALSE
          next
        }
        if (w == "landscape") {
          ctx$doc_page$orientation <- "landscape"
          ctx$page$orientation     <- "landscape"
          next
        }
        if (w == "lndscpsxn") {
          ctx$page$orientation <- "landscape"
          ctx$page$sxn_lndscp  <- TRUE
          next
        }
        if (w == "pgwsxn" && hp && p > 0L)   { ctx$page$width_pt  <- p / 20; ctx$page$sxn_size_set <- TRUE; next }
        if (w == "pghsxn" && hp && p > 0L)   { ctx$page$height_pt <- p / 20; ctx$page$sxn_size_set <- TRUE; next }
        if (w == "sbknone") {
          nb <- length(state$blocks)
          if (nb > 0L && identical(state$blocks[[nb]]$kind, "pagebreak") &&
              identical(state$blocks[[nb]]$source, "sect") &&
              length(state$cur_runs) == 0L && length(state$tbl_frames[[1L]]$rows) == 0L) {
            state$blocks <- if (nb > 1L) state$blocks[seq_len(nb - 1L)] else list()
            state$just_emitted_pagebreak <- FALSE
          }
          next
        }
        if (w == "marglsxn" && hp && p >= 0L) { ctx$page$margin_left_pt   <- p / 20; next }
        if (w == "margrsxn" && hp && p >= 0L) { ctx$page$margin_right_pt  <- p / 20; next }
        if (w == "margtsxn" && hp && p >= 0L) { ctx$page$margin_top_pt    <- p / 20; next }
        if (w == "margbsxn" && hp && p >= 0L) { ctx$page$margin_bottom_pt <- p / 20; next }
        if (w == "cols" && hp)     { ctx$page$cols <- max(1L, p); next }
        if (w == "colsx" && hp && p >= 0L) { ctx$page$col_space_pt <- p / 20; next }
        if (w == "linebetcol")     { ctx$page$col_sep <- TRUE; next }
        if (w == "titlepg")        { ctx$page$title_pg <- TRUE; next }
        if (w == "deftab" && hp && p > 0L) { ctx$default_tab_pt <- p / 20; next }

        # --- Special character escapes (with UTF-16 surrogate pair decoding) ---
        if (w == "u" && hp) {
          prev_shppict_rendered <- FALSE
          cp <- as.integer(p)
          if (cp < 0L) cp <- cp + 65536L
          if (isTRUE(cs$deleted)) {
            state$skip_chars <- cs$uc
            next
          }
          if (cp >= 0xD800L && cp <= 0xDBFFL) {
            flush_pending_surrogate()
            state$pending_hi_surrogate <- cp
            state$pending_hi_cs <- cs
          } else if (cp >= 0xDC00L && cp <= 0xDFFFL) {
            if (!is.null(state$pending_hi_surrogate)) {
              hi_cp <- state$pending_hi_surrogate
              state$pending_hi_surrogate <- NULL
              state$pending_hi_cs <- NULL
              append_text_run(decode_utf16_codes(c(hi_cp, cp)), cs)
            } else {
              append_text_run(decode_utf16_codes(cp), cs)
            }
          } else if (cp > 0L) {
            flush_pending_surrogate()
            append_text_run(decode_utf16_codes(cp), cs)
          }
          state$skip_chars <- cs$uc
          next
        }
        if (w == "uc" && hp)     { cs$uc <- max(0L, p); next }
        if (w == "emdash")       { flush_pending_surrogate(); append_text_run("\u2014", cs); next }
        if (w == "endash")       { flush_pending_surrogate(); append_text_run("\u2013", cs); next }
        if (w == "lquote")       { flush_pending_surrogate(); append_text_run("\u2018", cs); next }
        if (w == "rquote")       { flush_pending_surrogate(); append_text_run("\u2019", cs); next }
        if (w == "ldblquote")    { flush_pending_surrogate(); append_text_run("\u201C", cs); next }
        if (w == "rdblquote")    { flush_pending_surrogate(); append_text_run("\u201D", cs); next }
        if (w == "bullet")       { flush_pending_surrogate(); append_text_run("\u2022", cs); next }
        if (w == "enspace")      { flush_pending_surrogate(); append_text_run("\u2002", cs); next }
        if (w == "emspace")      { flush_pending_surrogate(); append_text_run("\u2003", cs); next }
        if (w == "qmspace")      { flush_pending_surrogate(); append_text_run("\u2005", cs); next }
        if (w == "zwj")          { flush_pending_surrogate(); append_text_run("\u200D", cs); next }
        if (w == "zwnj")         { flush_pending_surrogate(); append_text_run("\u200C", cs); next }
        if (w == "tab") {
          flush_pending_surrogate()
          if (!isTRUE(cs$deleted)) {
            state$just_emitted_block <- FALSE
            state$just_emitted_row <- FALSE
            state$just_emitted_pagebreak <- FALSE
            state$cur_runs[[length(state$cur_runs) + 1L]] <- list(kind = "tab")
          }
          next
        }
        if (w == "line") {
          flush_pending_surrogate()
          if (!isTRUE(cs$deleted)) {
            state$just_emitted_block <- FALSE
            state$just_emitted_row <- FALSE
            state$just_emitted_pagebreak <- FALSE
            state$cur_runs[[length(state$cur_runs) + 1L]] <- list(kind = "br")
          }
          next
        }

        # --- Paragraph / Page / Section breaks ---
        if (w == "par") {
          prev_shppict_rendered <- FALSE
          flush_paragraph(force = !isTRUE(cs$deleted), cur_cs = cs)
          next
        }
        if (w == "page" || w == "sect") {
          prev_shppict_rendered <- FALSE
          flush_paragraph(force = FALSE, cur_cs = cs)
          flush_tables_down_to(0L)
          state$blocks[[length(state$blocks) + 1L]] <- list(
            kind   = "pagebreak",
            source = w,
            page   = ctx$page
          )
          state$just_emitted_pagebreak <- TRUE
          next
        }

        # --- Character formatting ---
        if (w == "plain") {
          uc_keep <- cs$uc
          cs <- rtf_default_char_state(ctx$deff)
          cs$uc <- uc_keep
          state$style_cpr <- NULL
          next
        }
        if (w == "deleted")        { cs$deleted <- !(hp && p == 0L); next }
        if (w == "f" && hp)        { cs$f <- as.character(p); cs$explicit <- unique(c(cs$explicit, "f")); next }
        if (w == "fs" && hp && p > 0L) { cs$fs <- p; cs$explicit <- unique(c(cs$explicit, "fs")); next }
        if (w == "b")              { cs$b <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "b")); next }
        if (w == "i")              { cs$i <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "i")); next }
        if (w == "ul")             { cs$ul <- if (hp && p == 0L) "none" else "single"; cs$explicit <- unique(c(cs$explicit, "ul")); next }
        if (w == "ulnone")         { cs$ul <- "none"; cs$explicit <- unique(c(cs$explicit, "ul")); next }
        if (w == "uldb")           { cs$ul <- "double"; cs$explicit <- unique(c(cs$explicit, "ul")); next }
        if (w == "uld")            { cs$ul <- "dotted"; cs$explicit <- unique(c(cs$explicit, "ul")); next }
        if (w == "uldash")         { cs$ul <- "dash"; cs$explicit <- unique(c(cs$explicit, "ul")); next }
        if (w == "ulwave")         { cs$ul <- "wave"; cs$explicit <- unique(c(cs$explicit, "ul")); next }
        if (w == "strike")         { cs$strike <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "strike")); next }
        if (w == "striked")        { cs$striked <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "striked")); next }
        if (w == "super")          { cs$vertAlign <- "superscript"; next }
        if (w == "sub")            { cs$vertAlign <- "subscript"; next }
        if (w == "nosupersub")     { cs$vertAlign <- NULL; next }
        if (w == "caps")           { cs$caps <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "caps")); next }
        if (w == "scaps")          { cs$scaps <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "scaps")); next }
        if (w == "cf" && hp)       { cs$cf <- p; cs$explicit <- unique(c(cs$explicit, "cf")); next }
        if (w == "cb" && hp)       { cs$cb <- p; cs$explicit <- unique(c(cs$explicit, "cb")); next }
        if (w == "highlight" && hp) { cs$highlight <- p; cs$explicit <- unique(c(cs$explicit, "highlight")); next }
        if (w == "chcbpat" && hp)  { cs$chcbpat <- p; cs$explicit <- unique(c(cs$explicit, "chcbpat")); next }
        if (w == "expndtw" && hp)  { cs$expndtw <- p; cs$explicit <- unique(c(cs$explicit, "expndtw")); next }
        if (w == "expnd" && hp)    { cs$expnd <- p; cs$explicit <- unique(c(cs$explicit, "expnd")); next }
        if (w == "charscalex" && hp) { cs$charscalex <- p; cs$explicit <- unique(c(cs$explicit, "charscalex")); next }
        if (w == "up" && hp)       { cs$up_pt <- p / 2; next }
        if (w == "dn" && hp)       { cs$up_pt <- -(p / 2); next }
        if (w == "v")              { cs$vanish <- !(hp && p == 0L); cs$explicit <- unique(c(cs$explicit, "vanish")); next }
        if (w == "rtlch")          { cs$rtl <- TRUE; cs$explicit <- unique(c(cs$explicit, "rtl")); next }
        if (w == "ltrch")          { cs$rtl <- FALSE; cs$explicit <- unique(c(cs$explicit, "rtl")); next }

        # --- Paragraph formatting ---
        if (w == "pard") {
          state$pstate <- rtf_default_para_state()
          state$pstate_explicit <- character(0L)
          state$style_cpr <- NULL
          cs$explicit <- character(0L)
          state$just_emitted_block <- FALSE
          active_bdr_target <- "para"
          next
        }
        if (w == "ql") { state$pstate$align <- "left";    mark_pstate("align"); next }
        if (w == "qr") { state$pstate$align <- "right";   mark_pstate("align"); next }
        if (w == "qc") { state$pstate$align <- "center";  mark_pstate("align"); next }
        if (w == "qj") { state$pstate$align <- "justify"; mark_pstate("align"); next }
        if (w == "li" && hp) { state$pstate$indent_left_pt  <- p / 20; mark_pstate("indent_left_pt"); next }
        if (w == "ri" && hp) { state$pstate$indent_right_pt <- p / 20; mark_pstate("indent_right_pt"); next }
        if (w == "fi" && hp) { state$pstate$indent_first_pt <- p / 20; mark_pstate("indent_first_pt"); next }
        if (w == "sb" && hp) { state$pstate$space_before_pt <- p / 20; mark_pstate("space_before_pt"); next }
        if (w == "sa" && hp) { state$pstate$space_after_pt  <- p / 20; state$pstate$space_after_from_s0 <- FALSE; mark_pstate("space_after_pt"); next }
        if (w == "sl" && hp) { state$pstate$line_val <- p; mark_pstate("line_val"); next }
        if (w == "slmult" && hp) { state$pstate$line_mult <- p; mark_pstate("line_mult"); next }
        if (w == "contextualspace") { state$pstate$contextual_spacing <- TRUE; mark_pstate("contextual_spacing"); next }
        if (w == "rtlpar") { state$pstate$rtl <- TRUE;  mark_pstate("rtl"); next }
        if (w == "ltrpar") { state$pstate$rtl <- FALSE; mark_pstate("rtl"); next }
        if (w == "s" && hp) {
          sid <- as.character(p)
          state$pstate$style_id <- sid
          st <- ctx$stylesheet[[sid]]
          if (!is.null(st)) {
            if (!is.null(st$ppr) && length(st$ppr) > 0L) {
              for (nm in names(st$ppr)) {
                if (!(nm %in% state$pstate_explicit)) {
                  state$pstate[[nm]] <- st$ppr[[nm]]
                  if (identical(sid, "0") && identical(nm, "space_after_pt")) {
                    state$pstate$space_after_from_s0 <- TRUE
                  }
                }
              }
            }
            if (is.null(state$pstate$outline_lvl) && !is.null(st$outline_lvl)) {
              state$pstate$outline_lvl <- st$outline_lvl
            }
            state$style_cpr <- st$cpr
          }
          next
        }
        if (w == "cs" && hp) {
          cst <- ctx$char_styles[[as.character(p)]]
          if (!is.null(cst) && length(cst$cpr) > 0L) {
            for (nm in names(cst$cpr)) {
              cs[[nm]] <- cst$cpr[[nm]]
              cs$explicit <- unique(c(cs$explicit, nm))
            }
          }
          next
        }
        if (w == "outlinelevel" && hp) { state$pstate$outline_lvl <- p; next }
        if (w == "ls" && hp)   { state$pstate$ls <- as.character(p); next }
        if (w == "ilvl" && hp) { state$pstate$ilvl <- p; next }
        if (w == "keepn")      { state$pstate$keep_next <- TRUE; mark_pstate("keep_next"); next }
        if (w == "keep")       { state$pstate$keep_lines <- TRUE; mark_pstate("keep_lines"); next }
        if (w == "pagebb")     { state$pstate$page_break_before <- TRUE; mark_pstate("page_break_before"); next }
        if (w == "cbpat" && hp) { state$pstate$bg <- p; mark_pstate("bg"); next }
        if (w == "tqr")        { state$pstate$pending_tab_align <- "right"; next }
        if (w == "tqc")        { state$pstate$pending_tab_align <- "center"; next }
        if (w == "tqdec")      { state$pstate$pending_tab_align <- "decimal"; next }
        if (w == "tldot")      { state$pstate$pending_tab_leader <- "dot"; next }
        if (w == "tlhyph")     { state$pstate$pending_tab_leader <- "hyphen"; next }
        if (w == "tlul")       { state$pstate$pending_tab_leader <- "underscore"; next }
        if (w == "tx" && hp) {
          state$pstate$tabs[[length(state$pstate$tabs) + 1L]] <- list(
            pos_pt = p / 20,
            align  = state$pstate$pending_tab_align,
            leader = state$pstate$pending_tab_leader
          )
          state$pstate$pending_tab_align  <- "left"
          state$pstate$pending_tab_leader <- "none"
          next
        }

        # Paragraph borders (\brdrt/\brdrb/\brdrl/\brdrr and 4-sided \box)
        if (w == "box") {
          all_sides <- c("top", "bottom", "left", "right")
          for (sd in all_sides) {
            if (is.null(state$pstate$borders[[sd]])) {
              state$pstate$borders[[sd]] <- list(val = "single")
            }
          }
          state$pstate$active_bdr_side <- all_sides
          active_bdr_target <- "para"
          next
        }
        if (w %in% c("brdrt", "brdrb", "brdrl", "brdrr")) {
          side <- switch(w, brdrt = "top", brdrb = "bottom", brdrl = "left", brdrr = "right")
          state$pstate$active_bdr_side <- side
          active_bdr_target <- "para"
          next
        }

        # --- Table Row & Cell Definitions (depth-aware for nested tables) ---
        if (w == "intbl") {
          state$pstate$intbl <- TRUE
          if ((state$pstate$itap %||% 0L) < 1L) state$pstate$itap <- 1L
          next
        }
        if (w == "itap" && hp) {
          state$pstate$itap <- max(0L, as.integer(p))
          state$pstate$intbl <- (state$pstate$itap >= 1L)
          next
        }
        if (w == "trowd") {
          d_rd <- state$active_rowdef_depth
          ensure_frame(d_rd)
          state$tbl_frames[[d_rd]]$row_def <- rtf_default_row_def()
          active_bdr_target <- "row"
          next
        }
        if (w == "trql") { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$align <- "left"; next }
        if (w == "trqc") { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$align <- "center"; next }
        if (w == "trqr") { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$align <- "right"; next }
        if (w == "trleft" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$left_pt <- p / 20; next }
        if (w == "trgaph" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$gaph_pt <- max(0, p / 20); next }
        if (w == "trrh" && hp)   { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$height_pt <- abs(p) / 20; next }
        if (w == "trhdr")        { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$is_header <- TRUE; next }
        if (w == "trkeep")       { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cant_split <- TRUE; next }
        if (w == "trpaddt" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad$top    <- p / 20; next }
        if (w == "trpaddb" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad$bottom <- p / 20; next }
        if (w == "trpaddl" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad$left   <- p / 20; next }
        if (w == "trpaddr" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad$right  <- p / 20; next }
        if (w == "trpaddft" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad_unit$top    <- p; next }
        if (w == "trpaddfb" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad_unit$bottom <- p; next }
        if (w == "trpaddfl" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad_unit$left   <- p; next }
        if (w == "trpaddfr" && hp) { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$pad_unit$right  <- p; next }

        # Row borders
        if (w %in% c("trbrdrt", "trbrdrb", "trbrdrl", "trbrdrr", "trbrdrh", "trbrdrv")) {
          side <- switch(w, trbrdrt = "top", trbrdrb = "bottom", trbrdrl = "left",
                         trbrdrr = "right", trbrdrh = "insideH", trbrdrv = "insideV")
          d_rd <- state$active_rowdef_depth
          ensure_frame(d_rd)
          state$tbl_frames[[d_rd]]$row_def$active_bdr <- side
          active_bdr_target <- "row"
          next
        }

        # Cell borders & properties (accumulated into row_def$cur_cell until \cellx)
        if (w %in% c("clbrdrt", "clbrdrb", "clbrdrl", "clbrdrr")) {
          side <- switch(w, clbrdrt = "top", clbrdrb = "bottom", clbrdrl = "left", clbrdrr = "right")
          d_rd <- state$active_rowdef_depth
          ensure_frame(d_rd)
          state$tbl_frames[[d_rd]]$row_def$cur_cell$active_bdr <- side
          active_bdr_target <- "cell"
          next
        }
        if (w == "clcbpat" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$bg <- p; next }
        if (w == "clcfpat" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$fg <- p; next }
        if (w == "clshdng" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$shdng <- p; next }
        if (w == "clvertalt")      { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$vAlign <- "top"; next }
        if (w == "clvertalc")      { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$vAlign <- "middle"; next }
        if (w == "clvertalb")      { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$vAlign <- "bottom"; next }
        # Microsoft Word & SAS ODS RTF write \clpadt (top) and \clpadl (left) swapped
        # (matching LibreOffice writerfilter tdf#123109: "Top and left is swapped, that's what Word does").
        if (w == "clpadt" && hp)   { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad$left   <- p / 20; next }
        if (w == "clpadb" && hp)   { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad$bottom <- p / 20; next }
        if (w == "clpadl" && hp)   { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad$top    <- p / 20; next }
        if (w == "clpadr" && hp)   { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad$right  <- p / 20; next }
        if (w == "clpadft" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad_unit$left   <- p; next }
        if (w == "clpadfb" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad_unit$bottom <- p; next }
        if (w == "clpadfl" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad_unit$top    <- p; next }
        if (w == "clpadfr" && hp)  { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$pad_unit$right  <- p; next }
        if (w == "clmgf")          { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$mgf <- TRUE; next }
        if (w == "clmrg")          { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$mrg <- TRUE; next }
        if (w == "clvmgf")         { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$vmgf <- TRUE; next }
        if (w == "clvmrg")         { d_rd <- state$active_rowdef_depth; ensure_frame(d_rd); state$tbl_frames[[d_rd]]$row_def$cur_cell$vmrg <- TRUE; next }

        if (w == "cellx" && hp) {
          d_rd <- state$active_rowdef_depth
          ensure_frame(d_rd)
          cdef <- state$tbl_frames[[d_rd]]$row_def$cur_cell
          cdef$cellx_pt <- p / 20
          n_cdefs <- length(state$tbl_frames[[d_rd]]$row_def$cells)
          state$tbl_frames[[d_rd]]$row_def$cells[[n_cdefs + 1L]] <- cdef
          state$tbl_frames[[d_rd]]$row_def$cur_cell <- list(
            borders = list(), active_bdr = NULL, bg = NULL, shdng = NULL, fg = NULL,
            vAlign = "top", pad = list(), pad_unit = list(),
            mgf = FALSE, mrg = FALSE, vmgf = FALSE, vmrg = FALSE
          )
          next
        }

        # Border style / width / color modifiers (apply to active_bdr_target)
        if (w == "brdrs")     { set_border_prop(active_bdr_target, "val", "single"); next }
        if (w == "brdrth")    { set_border_prop(active_bdr_target, "val", "thick"); next }
        if (w == "brdrdb")    { set_border_prop(active_bdr_target, "val", "double"); next }
        if (w == "brdrdot")   { set_border_prop(active_bdr_target, "val", "dotted"); next }
        if (w == "brdrdash")  { set_border_prop(active_bdr_target, "val", "dashed"); next }
        if (w == "brdrnone")  { set_border_prop(active_bdr_target, "val", "none"); next }
        if (w == "brdrw" && hp)  { set_border_prop(active_bdr_target, "w_twips", p); next }
        if (w == "brdrcf" && hp) { set_border_prop(active_bdr_target, "cf", p); next }
        if (w == "brsp" && hp)   { set_border_prop(active_bdr_target, "sp_twips", p); next }

        # Nested Cell & Row terminators (\nestcell, \nestrow)
        if (w == "nestcell") {
          prev_shppict_rendered <- FALSE
          nd <- find_active_nested_depth()
          ensure_frame(nd)
          flush_tables_down_to(nd)
          state$pstate$intbl <- TRUE
          state$pstate$itap  <- nd
          flush_paragraph(force = length(state$tbl_frames[[nd]]$cur_cell_items) == 0L, cur_cs = cs)
          fr <- state$tbl_frames[[nd]]
          fr$cur_row_cells[[length(fr$cur_row_cells) + 1L]] <- fr$cur_cell_items
          fr$cur_cell_items <- list()
          state$tbl_frames[[nd]] <- fr
          next
        }
        if (w == "nestrow") {
          prev_shppict_rendered <- FALSE
          nd <- if (state$active_rowdef_depth >= 2L) state$active_rowdef_depth else find_active_nested_depth()
          ensure_frame(nd)
          flush_tables_down_to(nd)
          if (length(state$cur_runs) > 0L) {
            state$pstate$intbl <- TRUE
            state$pstate$itap  <- nd
            flush_paragraph(force = FALSE, cur_cs = cs)
          }
          fr <- state$tbl_frames[[nd]]
          if (length(fr$cur_cell_items) > 0L) {
            fr$cur_row_cells[[length(fr$cur_row_cells) + 1L]] <- fr$cur_cell_items
            fr$cur_cell_items <- list()
          }
          fr$rows[[length(fr$rows) + 1L]] <- list(
            row_def = fr$row_def,
            cells   = fr$cur_row_cells
          )
          fr$cur_row_cells <- list()
          fr$cur_cell_items <- list()
          for (ci_r in seq_along(fr$row_def$cells)) {
            fr$row_def$cells[[ci_r]]$vmgf <- FALSE
          }
          state$tbl_frames[[nd]] <- fr
          state$just_emitted_row <- TRUE
          next
        }

        # Outer Cell & Row terminators (\cell, \row)
        if (w == "cell") {
          prev_shppict_rendered <- FALSE
          ensure_frame(1L)
          flush_tables_down_to(1L)
          state$pstate$intbl <- TRUE
          state$pstate$itap  <- 1L
          flush_paragraph(force = length(state$tbl_frames[[1L]]$cur_cell_items) == 0L, cur_cs = cs)
          fr <- state$tbl_frames[[1L]]
          fr$cur_row_cells[[length(fr$cur_row_cells) + 1L]] <- fr$cur_cell_items
          fr$cur_cell_items <- list()
          state$tbl_frames[[1L]] <- fr
          next
        }
        if (w == "row") {
          prev_shppict_rendered <- FALSE
          ensure_frame(1L)
          flush_tables_down_to(1L)
          if (length(state$cur_runs) > 0L) {
            state$pstate$intbl <- TRUE
            state$pstate$itap  <- 1L
            flush_paragraph(force = FALSE, cur_cs = cs)
          }
          fr <- state$tbl_frames[[1L]]
          if (length(fr$cur_cell_items) > 0L) {
            fr$cur_row_cells[[length(fr$cur_row_cells) + 1L]] <- fr$cur_cell_items
            fr$cur_cell_items <- list()
          }
          fr$rows[[length(fr$rows) + 1L]] <- list(
            row_def = fr$row_def,
            cells   = fr$cur_row_cells
          )
          fr$cur_row_cells <- list()
          fr$cur_cell_items <- list()
          for (ci_r in seq_along(fr$row_def$cells)) {
            fr$row_def$cells[[ci_r]]$vmgf <- FALSE
          }
          state$tbl_frames[[1L]] <- fr
          state$just_emitted_row <- TRUE
          next
        }
      }
    }
    flush_hex()
  }

  init_cs <- initial_cstate %||% rtf_default_char_state(ctx$deff)
  walk_group(root_grp, init_cs, depth = 0L)
  flush_paragraph(force = FALSE, cur_cs = init_cs)
  flush_tables_down_to(0L)
  state$blocks
}

# --- Main RTF Entry Point ----------------------------------------------------

#' Parse and render a native Rich Text Format (.rtf) document to exact HTML
#'
#' Pure base-R RTF 1.9 parser and HTML/CSS renderer. Does not depend on pandoc,
#' striprtf, textutil, or any third-party package.
#'
#' @param path Path to an `.rtf` file.
#' @param standalone Logical; if `TRUE` returns a complete HTML5 document, else fragment.
#' @param embed_css Logical; include `<style>` block with scoped Word CSS.
#' @param page_view Logical; render realistic Word pages with exact dimensions and margins.
#' @param title Optional HTML `<title>` override.
#' @return A list of class `"word2html_result"` containing `html`, `body_html`, `css`, `meta`, `ast`.
#' @export
rtf_to_html <- function(path, standalone = TRUE, embed_css = TRUE,
                        page_view = TRUE, title = NULL,
                        font_url_prefix = NULL, embed_fonts = FALSE) {
  if (!file.exists(path)) stop("RTF file not found: ", path, call. = FALSE)
  path <- normalizePath(path, mustWork = TRUE)

  sz <- file.info(path)$size
  raw_bytes <- if (!is.na(sz) && sz > 0L) readBin(path, what = "raw", n = sz) else raw(0L)
  # Strip \binN binary payloads and any stray NUL bytes before Latin-1 string conversion
  raw_bytes <- rtf_strip_bin_bytes(raw_bytes)
  if (length(raw_bytes) > 0L) {
    raw_bytes <- raw_bytes[raw_bytes != as.raw(0x00)]
  }
  rtf_str <- if (length(raw_bytes) > 0L) rawToChar(raw_bytes) else ""
  Encoding(rtf_str) <- "latin1"

  tokens <- rtf_tokenize(rtf_str)
  root   <- rtf_build_tree(tokens)

  # Initialize shared RTF document context
  ctx <- new.env(parent = emptyenv())
  ctx$codepage       <- 1252L
  ctx$deff           <- "0"
  ctx$default_tab_pt <- 36
  ctx$fonttbl        <- list()
  ctx$fonttbl_mono   <- list()
  ctx$colortbl       <- list()
  ctx$stylesheet     <- list()
  ctx$char_styles    <- list()
  ctx$listtable      <- list()
  ctx$listoverrides  <- list()
  ctx$list_counters  <- list()
  ctx$info           <- list(title = NULL, author = NULL)
  ctx$footnotes      <- list()
  ctx$fonts_used     <- list()
  ctx$headings       <- list()
  ctx$paragraphs_count <- 0L
  ctx$tables_count     <- 0L
  ctx$images_count     <- 0L
  ctx$ast_images       <- list()
  ctx$doc_page <- list(
    width_pt         = 612,
    height_pt        = 792,
    orientation      = "portrait",
    margin_top_pt    = 72,
    margin_right_pt  = 72,
    margin_bottom_pt = 72,
    margin_left_pt   = 72,
    header_pt        = 36,
    footer_pt        = 36,
    sxn_size_set     = FALSE,
    sxn_lndscp       = FALSE,
    cols             = 1L,
    col_space_pt     = 36,
    col_sep          = FALSE,
    title_pg         = FALSE
  )
  ctx$page <- ctx$doc_page

  # First pass over top-level header tokens/groups: codepage, deff, tables, headers/footers
  hdr_groups <- list()
  ftr_groups <- list()
  for (ch in root$children) {
    if (identical(ch$type, "ctrl")) {
      if (ch$word == "ansicpg" && isTRUE(ch$has_param)) ctx$codepage <- ch$param
      if (ch$word == "deff" && isTRUE(ch$has_param))    ctx$deff     <- as.character(ch$param)
    } else if (identical(ch$type, "group")) {
      d <- ch$dest
      if (identical(d, "fonttbl")) {
        ctx$fonttbl      <- rtf_parse_fonttbl(ch, ctx$codepage)
        ctx$fonttbl_mono <- attr(ctx$fonttbl, "mono") %||% list()
      }
      if (identical(d, "colortbl"))          ctx$colortbl      <- rtf_parse_colortbl(ch)
      if (identical(d, "stylesheet")) {
        ctx$stylesheet  <- rtf_parse_stylesheet(ch, ctx$codepage)
        ctx$char_styles <- attr(ctx$stylesheet, "char_styles") %||% list()
      }
      if (identical(d, "listtable"))         ctx$listtable     <- rtf_parse_listtable(ch, ctx$codepage)
      if (identical(d, "listoverridetable")) ctx$listoverrides <- rtf_parse_listoverrides(ch)
      if (identical(d, "info"))              ctx$info          <- rtf_parse_info(ch, ctx$codepage)
      if (identical(d, "header"))            hdr_groups[["default"]] <- ch
      if (identical(d, "headerr"))           hdr_groups[["right"]]   <- ch
      if (identical(d, "headerf"))           hdr_groups[["first"]]   <- ch
      if (identical(d, "footer"))            ftr_groups[["default"]] <- ch
      if (identical(d, "footerr"))           ftr_groups[["right"]]   <- ch
      if (identical(d, "footerf"))           ftr_groups[["first"]]   <- ch
    }
  }
  if (length(ctx$fonttbl) > 0L && !(ctx$deff %in% names(ctx$fonttbl))) {
    ctx$deff <- names(ctx$fonttbl)[1L]
  }
  if (is.null(hdr_groups[["default"]]) && !is.null(hdr_groups[["right"]])) {
    hdr_groups[["default"]] <- hdr_groups[["right"]]
  }
  if (is.null(ftr_groups[["default"]]) && !is.null(ftr_groups[["right"]])) {
    ftr_groups[["default"]] <- ftr_groups[["right"]]
  }

  # Evaluate body stream into ordered blocks
  blocks <- rtf_eval_group_stream(root, ctx)

  # Partition blocks into explicit pages on pagebreak (preserving per-page geometry)
  pages_blocks <- list()
  pages_geom   <- list()
  cur <- list()
  for (blk in blocks) {
    if (identical(blk$kind, "pagebreak")) {
      pages_blocks[[length(pages_blocks) + 1L]] <- cur
      pages_geom[[length(pages_geom) + 1L]]     <- blk$page %||% ctx$page
      cur <- list()
    } else {
      cur[[length(cur) + 1L]] <- blk
    }
  }
  if (length(cur) > 0L || length(pages_blocks) == 0L) {
    pages_blocks[[length(pages_blocks) + 1L]] <- cur
    pages_geom[[length(pages_geom) + 1L]]     <- ctx$page
  }
  total_pages <- length(pages_blocks)

  # Helper to render header/footer RTF group (isolate ctx$page so H/F never mutates body geometry)
  render_hf <- function(grp, pi) {
    if (is.null(grp)) return("")
    saved_page <- ctx$page
    on.exit({ ctx$page <- saved_page }, add = TRUE)
    hf_blocks <- rtf_eval_group_stream(grp, ctx)
    out <- character(0L)
    for (hb in hf_blocks) {
      if (identical(hb$kind, "para")) {
        out <- c(out, rtf_render_paragraph_obj(hb$para, ctx, in_table = TRUE, page_num = pi, total_pages = total_pages)$html)
      } else if (identical(hb$kind, "table")) {
        out <- c(out, rtf_render_table_rows(hb$rows, ctx, page_num = pi, total_pages = total_pages)$html)
      } else if (identical(hb$kind, "textbox")) {
        out <- c(out, rtf_render_textbox_obj(hb$textbox, ctx, page_num = pi, total_pages = total_pages)$html)
      }
    }
    paste0(out, collapse = "")
  }

  # Render every page
  normalize_page_geom <- function(pg) {
    if (isTRUE(pg$sxn_lndscp) || (!isTRUE(pg$sxn_size_set) && identical(pg$orientation, "landscape"))) {
      if (pg$width_pt < pg$height_pt) {
        tmp <- pg$width_pt; pg$width_pt <- pg$height_pt; pg$height_pt <- tmp
      }
      pg$orientation <- "landscape"
    } else if (pg$width_pt > pg$height_pt) {
      pg$orientation <- "landscape"
    } else {
      pg$orientation <- "portrait"
    }
    pg
  }
  sp <- normalize_page_geom(pages_geom[[1L]] %||% ctx$page)
  page_htmls <- character(total_pages)
  ast_pages  <- vector("list", total_pages)
  page_css_sizes <- character(0L)

  for (pi in seq_len(total_pages)) {
    pg_sp <- normalize_page_geom(pages_geom[[pi]] %||% sp)
    pblks <- pages_blocks[[pi]]
    b_htmls <- character(0L)
    ast_blks <- list()

    n_pblks <- length(pblks)
    for (bi in seq_len(n_pblks)) {
      blk <- pblks[[bi]]
      if (identical(blk$kind, "para")) {
        ps_cur <- blk$para$pstate
        sup_before <- FALSE
        sup_after  <- FALSE
        if (isTRUE(ps_cur$contextual_spacing) && !is.null(ps_cur$style_id)) {
          if (bi > 1L && identical(pblks[[bi - 1L]]$kind, "para")) {
            ps_prev <- pblks[[bi - 1L]]$para$pstate
            if (isTRUE(ps_prev$contextual_spacing) && identical(ps_prev$style_id, ps_cur$style_id)) {
              sup_before <- TRUE
            }
          }
          if (bi < n_pblks && identical(pblks[[bi + 1L]]$kind, "para")) {
            ps_next <- pblks[[bi + 1L]]$para$pstate
            if (isTRUE(ps_next$contextual_spacing) && identical(ps_next$style_id, ps_cur$style_id)) {
              sup_after <- TRUE
            }
          }
        }
        pr <- rtf_render_paragraph_obj(
          blk$para, ctx, in_table = FALSE, page_num = pi, total_pages = total_pages,
          suppress_before = sup_before, suppress_after = sup_after
        )
        b_htmls <- c(b_htmls, pr$html)
        ast_blks[[length(ast_blks) + 1L]] <- pr$ast
      } else if (identical(blk$kind, "table")) {
        tr <- rtf_render_table_rows(blk$rows, ctx, page_num = pi, total_pages = total_pages)
        b_htmls <- c(b_htmls, tr$html)
        ast_blks[[length(ast_blks) + 1L]] <- tr$ast
      } else if (identical(blk$kind, "textbox")) {
        tb <- rtf_render_textbox_obj(blk$textbox, ctx, page_num = pi, total_pages = total_pages)
        b_htmls <- c(b_htmls, tb$html)
        ast_blks[[length(ast_blks) + 1L]] <- tb$ast
      }
    }

    # Footnotes on last page (if any)
    fn_html <- ""
    if (pi == total_pages && length(ctx$footnotes) > 0L) {
      fn_items <- vapply(names(ctx$footnotes), function(fn_id) {
        fblks <- ctx$footnotes[[fn_id]]
        f_inner <- vapply(fblks, function(fb) {
          if (identical(fb$kind, "para")) {
            rtf_render_paragraph_obj(fb$para, ctx, in_table = TRUE, page_num = pi, total_pages = total_pages)$html
          } else if (identical(fb$kind, "textbox")) {
            rtf_render_textbox_obj(fb$textbox, ctx, page_num = pi, total_pages = total_pages)$html
          } else ""
        }, character(1L))
        paste0(
          "<div class=\"word2html-footnote-item\" id=\"fn-", fn_id, "\">",
          "<span class=\"word2html-fn-ref\">", fn_id, "</span> ",
          paste0(f_inner, collapse = ""), "</div>"
        )
      }, character(1L))
      fn_html <- paste0("<div class=\"word2html-footnotes\">", paste0(fn_items, collapse = ""), "</div>")
    }

    hdr_grp <- if (isTRUE(pg_sp$title_pg) && pi == 1L && !is.null(hdr_groups[["first"]])) hdr_groups[["first"]] else hdr_groups[["default"]]
    ftr_grp <- if (isTRUE(pg_sp$title_pg) && pi == 1L && !is.null(ftr_groups[["first"]])) ftr_groups[["first"]] else ftr_groups[["default"]]
    hdr_html <- render_hf(hdr_grp, pi)
    ftr_html <- render_hf(ftr_grp, pi)

    page_props <- list(
      width            = fmt_pt(pg_sp$width_pt),
      `min-height`     = fmt_pt(pg_sp$height_pt),
      `padding-top`    = fmt_pt(pg_sp$margin_top_pt),
      `padding-right`  = fmt_pt(pg_sp$margin_right_pt),
      `padding-bottom` = fmt_pt(pg_sp$margin_bottom_pt),
      `padding-left`   = fmt_pt(pg_sp$margin_left_pt)
    )
    body_props <- list()
    if (pg_sp$cols > 1L) {
      body_props[["column-count"]] <- as.character(pg_sp$cols)
      body_props[["column-gap"]]   <- fmt_pt(pg_sp$col_space_pt)
      if (isTRUE(pg_sp$col_sep)) body_props[["column-rule"]] <- "0.5pt solid #BFBFBF"
    }

    hdr_div <- if (nzchar(hdr_html)) {
      paste0(
        "<header class=\"word2html-page-header\" style=\"padding-top: ", fmt_pt(pg_sp$header_pt),
        "; padding-left: ", fmt_pt(pg_sp$margin_left_pt),
        "; padding-right: ", fmt_pt(pg_sp$margin_right_pt), ";\">",
        hdr_html, "</header>"
      )
    } else ""

    ftr_div <- if (nzchar(ftr_html)) {
      paste0(
        "<footer class=\"word2html-page-footer\" style=\"padding-bottom: ", fmt_pt(pg_sp$footer_pt),
        "; padding-left: ", fmt_pt(pg_sp$margin_left_pt),
        "; padding-right: ", fmt_pt(pg_sp$margin_right_pt), ";\">",
        ftr_html, "</footer>"
      )
    } else ""

    page_htmls[pi] <- paste0(
      "<section class=\"word2html-page word2html-clearfix\" data-page=\"", pi,
      "\" data-section=\"1\" data-width-pt=\"", fmt_num(pg_sp$width_pt, 2L),
      "\" data-height-pt=\"", fmt_num(pg_sp$height_pt, 2L),
      "\" data-orientation=\"", pg_sp$orientation,
      "\" style=\"", css_style_str(page_props), "\">",
      hdr_div,
      "<div class=\"word2html-page-body\" style=\"", css_style_str(body_props), "\">",
      paste0(b_htmls, collapse = "\n"),
      fn_html,
      "</div>",
      ftr_div,
      "</section>"
    )

    ast_pages[[pi]] <- list(
      page        = pi,
      section     = 1L,
      page_size   = list(width_pt = pg_sp$width_pt, height_pt = pg_sp$height_pt, orientation = pg_sp$orientation),
      margins_pt  = list(top = pg_sp$margin_top_pt, right = pg_sp$margin_right_pt,
                         bottom = pg_sp$margin_bottom_pt, left = pg_sp$margin_left_pt),
      has_header  = nzchar(hdr_html),
      has_footer  = nzchar(ftr_html),
      blocks      = ast_blks
    )
  }

  doc_title <- title %||% (if (!is.null(ctx$info$title) && nzchar(ctx$info$title)) ctx$info$title else basename(path))

  print_page_css <- paste0(
    "@page { size: ", fmt_pt(sp$width_pt), " ", fmt_pt(sp$height_pt), "; margin: 0; }\n"
  )
  fonts_used_vec <- sort(names(ctx$fonts_used) %||% character(0L))
  font_face_css <- word_font_face_css(
    fonts_used      = fonts_used_vec,
    font_url_prefix = font_url_prefix,
    embed_fonts     = embed_fonts
  )
  css <- paste0(font_face_css, "\n", word2html_base_css(page_view = page_view, page_bg = "#FFFFFF"), "\n", print_page_css)

  body_html <- paste0(
    "<div class=\"word2html-root\" data-format=\"rtf\" data-filename=\"",
    html_attr_escape(basename(path)), "\">\n",
    paste0(page_htmls, collapse = "\n"),
    "\n</div>"
  )

  full_html <- if (isTRUE(standalone)) {
    paste0(
      "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"UTF-8\" />\n",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\" />\n",
      "<title>", html_escape(doc_title), "</title>\n",
      if (isTRUE(embed_css)) paste0("<style>\n", css, "\n</style>\n") else "",
      "</head>\n<body style=\"margin:0; padding:0;\">\n",
      body_html,
      "\n", word2html_tab_layout_script(),
      "\n</body>\n</html>\n"
    )
  } else {
    if (isTRUE(embed_css)) paste0("<style>\n", css, "\n</style>\n", body_html) else body_html
  }

  meta <- list(
    format           = "rtf",
    filename         = basename(path),
    path             = path,
    title            = doc_title,
    author           = ctx$info$author,
    page_count       = total_pages,
    page_size_pt     = list(width = sp$width_pt, height = sp$height_pt, orientation = sp$orientation),
    margins_pt       = list(top = sp$margin_top_pt, right = sp$margin_right_pt,
                            bottom = sp$margin_bottom_pt, left = sp$margin_left_pt),
    fonts_used       = fonts_used_vec,
    paragraphs_count = ctx$paragraphs_count,
    tables_count     = ctx$tables_count,
    images_count     = ctx$images_count,
    headings         = ctx$headings
  )

  structure(
    list(
      html      = full_html,
      body_html = body_html,
      css       = css,
      meta      = meta,
      ast       = list(pages = ast_pages, images = ctx$ast_images)
    ),
    class = "word2html_result"
  )
}
