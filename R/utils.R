# =============================================================================
# word2html - Pure Base-R Utilities
# Zero external package dependencies (base, utils, tools, grDevices only)
# =============================================================================

#' Null-coalescing operator (internal)
#' @noRd
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0L) b else a
}

#' Escape HTML text content
#' @noRd
html_escape <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

#' Escape HTML attribute values
#' @noRd
html_attr_escape <- function(x) {
  x <- html_escape(x)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}

#' Sanitize hyperlink href against XSS protocols (javascript:, vbscript:, data:text/html)
#' Allows http(s), mailto, tel, ftp, fragment (#...), and safe relative URLs.
#' @noRd
sanitize_href <- function(url) {
  if (is.null(url) || length(url) == 0L || is.na(url[1L])) return(NULL)
  u <- trimws(as.character(url[1L]))
  if (!nzchar(u)) return(NULL)
  # Strip ASCII control chars and whitespace when checking scheme
  scheme_check <- tolower(gsub("[\\x00-\\x20]+", "", u, perl = TRUE))
  if (grepl("^(javascript|vbscript|file):", scheme_check)) return(NULL)
  if (grepl("^data:", scheme_check)) {
    # Disallow executable/HTML/SVG data URIs in clickable links
    return(NULL)
  }
  if (grepl("^#", u)) return(u)
  if (grepl("^(https?|mailto|tel|ftp)://", scheme_check) ||
      grepl("^(mailto|tel):", scheme_check)) {
    return(u)
  }
  # Allow relative links that do not declare an unknown scheme before / ? #
  if (!grepl("^[a-z][a-z0-9+.-]*:", scheme_check)) {
    return(u)
  }
  NULL
}

#' Convert a vector of integer UTF-16 code units (including surrogate pairs) to UTF-8
#' @noRd
decode_utf16_codes <- function(codes) {
  if (length(codes) == 0L) return("")
  out <- integer(0L)
  n <- length(codes)
  i <- 1L
  while (i <= n) {
    c1 <- as.integer(codes[i])
    if (is.na(c1) || c1 < 0L) {
      i <- i + 1L
      next
    }
    if (c1 >= 0xD800L && c1 <= 0xDBFFL && i < n) {
      c2 <- as.integer(codes[i + 1L])
      if (!is.na(c2) && c2 >= 0xDC00L && c2 <= 0xDFFFL) {
        cp <- 0x10000L + (c1 - 0xD800L) * 1024L + (c2 - 0xDC00L)
        out <- c(out, cp)
        i <- i + 2L
        next
      }
    }
    if (c1 >= 0xD800L && c1 <= 0xDFFFL) {
      # Lone surrogate -> Unicode replacement char
      out <- c(out, 0xFFFDL)
    } else if (c1 > 0L && c1 <= 0x10FFFFL) {
      out <- c(out, c1)
    }
    i <- i + 1L
  }
  if (length(out) == 0L) return("")
  intToUtf8(out)
}

#' Pure Base-R Base64 encoder for raw vectors
#' @noRd
base64_encode_raw <- function(raw_vec) {
  if (length(raw_vec) == 0L) return("")
  alphabet <- c(LETTERS, letters, as.character(0:9), "+", "/")
  bytes <- as.integer(raw_vec)
  n <- length(bytes)
  rem <- n %% 3L
  pad <- if (rem == 0L) 0L else 3L - rem
  if (pad > 0L) bytes <- c(bytes, integer(pad))
  m <- matrix(bytes, nrow = 3L)
  b1 <- m[1L, ]
  b2 <- m[2L, ]
  b3 <- m[3L, ]
  c1 <- bitwShiftR(b1, 2L)
  c2 <- bitwOr(bitwShiftL(bitwAnd(b1, 3L), 4L), bitwShiftR(b2, 4L))
  c3 <- bitwOr(bitwShiftL(bitwAnd(b2, 15L), 2L), bitwShiftR(b3, 6L))
  c4 <- bitwAnd(b3, 63L)
  idx <- as.vector(rbind(c1, c2, c3, c4)) + 1L
  chars <- alphabet[idx]
  if (pad > 0L) {
    chars[(length(chars) - pad + 1L):length(chars)] <- "="
  }
  paste0(chars, collapse = "")
}

#' Encode a file as Base64 data URI
#' @noRd
file_to_data_uri <- function(path, mime = NULL) {
  if (!file.exists(path)) return("")
  if (is.null(mime)) {
    ext <- tolower(tools::file_ext(path))
    mime <- switch(
      ext,
      png = "image/png",
      jpg = "image/jpeg",
      jpeg = "image/jpeg",
      gif = "image/gif",
      bmp = "image/bmp",
      svg = "image/svg+xml",
      webp = "image/webp",
      tif = "image/tiff",
      tiff = "image/tiff",
      emf = "image/emf",
      wmf = "image/wmf",
      "application/octet-stream"
    )
  }
  sz <- file.info(path)$size
  if (is.na(sz) || sz == 0L) return("")
  raw_bytes <- readBin(path, what = "raw", n = sz)
  paste0("data:", mime, ";base64,", base64_encode_raw(raw_bytes))
}

#' Format numeric pt value cleanly
#' @noRd
fmt_pt <- function(x, digits = 2L) {
  if (is.null(x) || is.na(x)) return(NULL)
  val <- round(as.numeric(x), digits)
  s <- formatC(val, format = "f", digits = digits)
  s <- sub("\\.?0+$", "", s)
  if (s == "-0") s <- "0"
  paste0(s, "pt")
}

#' Format plain numeric cleanly
#' @noRd
fmt_num <- function(x, digits = 3L) {
  if (is.null(x) || is.na(x)) return(NULL)
  val <- round(as.numeric(x), digits)
  s <- formatC(val, format = "f", digits = digits)
  s <- sub("\\.?0+$", "", s)
  if (s == "-0") s <- "0"
  s
}

#' Convert twips (1/20 pt) to pt
#' @noRd
twips_to_pt <- function(val) {
  v <- suppressWarnings(as.numeric(val))
  if (length(v) == 0L || is.na(v)) return(NULL)
  v / 20
}

#' Convert EMUs (1/12700 pt) to pt
#' @noRd
emu_to_pt <- function(val) {
  v <- suppressWarnings(as.numeric(val))
  if (length(v) == 0L || is.na(v)) return(NULL)
  v / 12700
}

#' Convert half-points to pt
#' @noRd
halfpt_to_pt <- function(val) {
  v <- suppressWarnings(as.numeric(val))
  if (length(v) == 0L || is.na(v)) return(NULL)
  v / 2
}

#' Convert OOXML eighth-points (borders) to pt
#' @noRd
eighthpt_to_pt <- function(val) {
  v <- suppressWarnings(as.numeric(val))
  if (length(v) == 0L || is.na(v)) return(NULL)
  max(0.25, v / 8)
}

#' Normalize hex color string to #RRGGBB (or NULL for auto/none)
#' @noRd
normalize_hex_color <- function(col) {
  if (is.null(col) || length(col) == 0L || is.na(col)) return(NULL)
  col <- trimws(as.character(col[1L]))
  if (!nzchar(col)) return(NULL)
  low <- tolower(col)
  if (low %in% c("auto", "none", "nil", "transparent")) return(NULL)
  col_clean <- sub("^#", "", col)
  if (grepl("^[0-9A-Fa-f]{6}$", col_clean)) {
    return(paste0("#", toupper(col_clean)))
  }
  if (grepl("^[0-9A-Fa-f]{3}$", col_clean)) {
    chars <- strsplit(toupper(col_clean), "")[[1L]]
    return(paste0("#", chars[1L], chars[1L], chars[2L], chars[2L], chars[3L], chars[3L]))
  }
  word_highlight_color(low)
}

#' Word highlight color name map (OOXML ST_HighlightColor)
#' @noRd
word_highlight_color <- function(name) {
  if (is.null(name) || !nzchar(name)) return(NULL)
  map <- c(
    yellow      = "#FFFF00",
    green       = "#00FF00",
    cyan        = "#00FFFF",
    magenta     = "#FF00FF",
    blue        = "#0000FF",
    red         = "#FF0000",
    darkblue    = "#000080",
    darkcyan    = "#008080",
    darkgreen   = "#008000",
    darkmagenta = "#800080",
    darkred     = "#800000",
    darkyellow  = "#808000",
    darkgray    = "#808080",
    lightgray   = "#C0C0C0",
    black       = "#000000",
    white       = "#FFFFFF"
  )
  key <- tolower(trimws(name))
  if (key %in% names(map)) unname(map[[key]]) else NULL
}

#' Apply OOXML themeTint or themeShade (hex 00..FF) to an #RRGGBB color
#' Matches WordprocessingML luminance tint/shade blending formula
#' @noRd
apply_theme_tint_shade <- function(hex, tint = NULL, shade = NULL) {
  hex <- normalize_hex_color(hex)
  if (is.null(hex)) return(NULL)
  r <- strtoi(substr(hex, 2L, 3L), 16L)
  g <- strtoi(substr(hex, 4L, 5L), 16L)
  b <- strtoi(substr(hex, 6L, 7L), 16L)

  if (!is.null(tint) && nzchar(tint)) {
    t_val <- suppressWarnings(strtoi(tint, 16L))
    if (!is.na(t_val)) {
      f <- t_val / 255
      r <- round(r * f + 255 * (1 - f))
      g <- round(g * f + 255 * (1 - f))
      b <- round(b * f + 255 * (1 - f))
    }
  }
  if (!is.null(shade) && nzchar(shade)) {
    s_val <- suppressWarnings(strtoi(shade, 16L))
    if (!is.na(s_val)) {
      f <- s_val / 255
      r <- round(r * f)
      g <- round(g * f)
      b <- round(b * f)
    }
  }
  r <- max(0L, min(255L, as.integer(r)))
  g <- max(0L, min(255L, as.integer(g)))
  b <- max(0L, min(255L, as.integer(b)))
  sprintf("#%02X%02X%02X", r, g, b)
}

#' Blend foreground and background color by percentage (for RTF/OOXML shading patterns)
#' @noRd
blend_colors <- function(fg_hex, bg_hex, fg_ratio) {
  fg <- normalize_hex_color(fg_hex) %||% "#000000"
  bg <- normalize_hex_color(bg_hex) %||% "#FFFFFF"
  r1 <- strtoi(substr(fg, 2L, 3L), 16L)
  g1 <- strtoi(substr(fg, 4L, 5L), 16L)
  b1 <- strtoi(substr(fg, 6L, 7L), 16L)
  r2 <- strtoi(substr(bg, 2L, 3L), 16L)
  g2 <- strtoi(substr(bg, 4L, 5L), 16L)
  b2 <- strtoi(substr(bg, 6L, 7L), 16L)
  f <- max(0, min(1, as.numeric(fg_ratio)))
  r <- round(r1 * f + r2 * (1 - f))
  g <- round(g1 * f + g2 * (1 - f))
  b <- round(b1 * f + b2 * (1 - f))
  sprintf("#%02X%02X%02X", as.integer(r), as.integer(g), as.integer(b))
}

#' Check whether a font name (or RTF \fmodern/\fprq1 flag) represents a monospace font
#' @noRd
is_monospace_font <- function(font_name, is_mono = FALSE) {
  if (isTRUE(is_mono)) return(TRUE)
  if (is.null(font_name) || !nzchar(trimws(font_name))) return(FALSE)
  low <- tolower(trimws(font_name))
  grepl(
    "mono|courier|consola|code|menlo|monaco|lucida console|fixedsys|terminal|letter gothic|lineprinter|prestige|cumberland|andale|inconsolata|ocr-|sasfont",
    low
  )
}

#' Build metric-compatible CSS font-family stack preserving exact Word font first
#' @noRd
word_font_stack <- function(font_name, is_mono = FALSE) {
  if (is.null(font_name) || !nzchar(trimws(font_name))) return(NULL)
  f <- trimws(font_name)
  q <- paste0("'", gsub("'", "\\\\'", f), "'")
  low <- tolower(f)

  fallback <- switch(
    low,
    "calibri"         = "'CalibriMetricFallback', 'Carlito', 'Segoe UI', -apple-system, BlinkMacSystemFont, sans-serif",
    "calibri light"   = "'CalibriLightMetricFallback', 'Calibri', 'CalibriMetricFallback', 'Carlito', sans-serif",
    "aptos"           = "'AptosMetricFallback', 'Calibri', 'CalibriMetricFallback', 'Segoe UI', sans-serif",
    "aptos display"   = "'AptosMetricFallback', 'Aptos', 'Calibri', sans-serif",
    "cambria"         = "'CambriaMetricFallback', 'Caladea', 'Georgia', 'Times New Roman', serif",
    "times new roman" = "'Liberation Serif', 'Times', serif",
    "arial"           = "'Liberation Sans', 'Helvetica Neue', 'Helvetica', sans-serif",
    "arial narrow"    = "'Liberation Sans Narrow', 'Arial', sans-serif",
    "georgia"         = "'Times New Roman', serif",
    "garamond"        = "'EB Garamond', 'Georgia', serif",
    "verdana"         = "'DejaVu Sans', 'Geneva', sans-serif",
    "tahoma"          = "'Geneva', 'Verdana', sans-serif",
    "trebuchet ms"    = "'Gill Sans', 'Helvetica', sans-serif",
    "segoe ui"        = "'CalibriMetricFallback', -apple-system, BlinkMacSystemFont, 'Helvetica Neue', sans-serif",
    "courier"         = "'Courier New', 'Liberation Mono', monospace",
    "courier new"     = "'Liberation Mono', 'Courier', monospace",
    "consolas"        = "'ConsolasMetricFallback', 'SF Mono', 'Menlo', 'Monaco', 'Courier New', monospace",
    "lucida console"  = "'Courier New', 'Liberation Mono', monospace",
    "sas monospace"   = "'Courier New', 'Liberation Mono', 'Courier', monospace",
    "helvetica"       = "'Arial', sans-serif",
    "helvetica neue"  = "'Helvetica', 'Arial', sans-serif",
    "symbol"          = "'Apple Symbols', 'Segoe UI Symbol', serif",
    "wingdings"       = "'Segoe UI Symbol', 'Apple Symbols', sans-serif",
    NULL
  )
  if (is.null(fallback)) {
    if (is_monospace_font(f, is_mono = is_mono)) {
      fallback <- "'Courier New', 'Liberation Mono', 'Courier', monospace"
    } else if (grepl("serif|times|cambria|georgia|garamond|palatino|baskerville", low)) {
      fallback <- "'Times New Roman', serif"
    } else {
      fallback <- "sans-serif"
    }
  }
  paste0(q, ", ", fallback)
}

#' Locate installed Microsoft Word / Office font directory (macOS/Windows/Linux)
#' @noRd
find_word_fonts_dir <- function() {
  candidates <- c(
    "/Applications/Microsoft Word.app/Contents/Resources/DFonts",
    "/Applications/Microsoft Excel.app/Contents/Resources/DFonts",
    "/Applications/Microsoft PowerPoint.app/Contents/Resources/DFonts",
    "C:/Windows/Fonts",
    "/usr/share/fonts/truetype/msttcorefonts"
  )
  for (d in candidates) {
    if (dir.exists(d)) return(d)
  }
  NULL
}

#' Build @font-face CSS rules for Word fonts used in a document
#' Uses exact local Word .ttf files (via URL prefix or Base64) plus metric-adjusted
#' CSS fallbacks so line breaks match Microsoft Word across platforms.
#' @noRd
word_font_face_css <- function(fonts_used = character(0L), font_url_prefix = NULL,
                               embed_fonts = FALSE) {
  # Metric-adjusted universal fallbacks (calibrated to Word's Calibri/Aptos/Cambria advance widths)
  rules <- c(
    "@font-face { font-family: 'CalibriMetricFallback'; src: local('Carlito'), local('Arial'), local('Helvetica Neue'), local('Helvetica'); size-adjust: 91%; ascent-override: 95%; descent-override: 25%; }",
    "@font-face { font-family: 'CalibriLightMetricFallback'; src: local('Carlito'), local('Helvetica Neue Light'), local('Arial'); font-weight: 300 400; size-adjust: 91%; }",
    "@font-face { font-family: 'AptosMetricFallback'; src: local('Helvetica Neue'), local('Arial'); size-adjust: 93%; }",
    "@font-face { font-family: 'CambriaMetricFallback'; src: local('Caladea'), local('Georgia'), local('Times New Roman'); size-adjust: 97%; }",
    "@font-face { font-family: 'ConsolasMetricFallback'; src: local('Menlo'), local('Courier New'); size-adjust: 92%; }"
  )

  if (length(fonts_used) == 0L) return(paste0(rules, collapse = "\n"))

  fonts_dir <- find_word_fonts_dir()
  if (is.null(fonts_dir) || (is.null(font_url_prefix) && !isTRUE(embed_fonts))) {
    return(paste0(rules, collapse = "\n"))
  }

  # Catalog of Microsoft Word DFonts filenames per family & weight/style
  catalog <- list(
    "calibri" = list(
      list(file = "Calibri.ttf",  weight = "400", style = "normal"),
      list(file = "Calibrib.ttf", weight = "700", style = "normal"),
      list(file = "Calibrii.ttf", weight = "400", style = "italic"),
      list(file = "Calibriz.ttf", weight = "700", style = "italic")
    ),
    "calibri light" = list(
      list(file = "calibril.ttf",  weight = "300 400", style = "normal"),
      list(file = "calibrili.ttf", weight = "300 400", style = "italic")
    ),
    "aptos" = list(
      list(file = "Aptos.ttf",             weight = "400", style = "normal"),
      list(file = "Aptos-Bold.ttf",        weight = "700", style = "normal"),
      list(file = "Aptos-Italic.ttf",      weight = "400", style = "italic"),
      list(file = "Aptos-Bold-Italic.ttf", weight = "700", style = "italic")
    ),
    "aptos display" = list(
      list(file = "Aptos-SemiBold.ttf", weight = "400 600", style = "normal"),
      list(file = "Aptos-Bold.ttf",     weight = "700",     style = "normal")
    ),
    "cambria" = list(
      list(file = "Cambria.ttc",  weight = "400", style = "normal"),
      list(file = "Cambriab.ttf", weight = "700", style = "normal"),
      list(file = "Cambriai.ttf", weight = "400", style = "italic"),
      list(file = "Cambriaz.ttf", weight = "700", style = "italic")
    ),
    "consolas" = list(
      list(file = "Consola.ttf",  weight = "400", style = "normal"),
      list(file = "Consolab.ttf", weight = "700", style = "normal"),
      list(file = "Consolai.ttf", weight = "400", style = "italic"),
      list(file = "Consolaz.ttf", weight = "700", style = "italic")
    ),
    "lucida console" = list(
      list(file = "Lucida Console.ttf", weight = "400", style = "normal")
    ),
    "candara" = list(
      list(file = "Candara.ttf",  weight = "400", style = "normal"),
      list(file = "Candarab.ttf", weight = "700", style = "normal"),
      list(file = "Candarai.ttf", weight = "400", style = "italic"),
      list(file = "Candaraz.ttf", weight = "700", style = "italic")
    ),
    "corbel" = list(
      list(file = "Corbel.ttf",  weight = "400", style = "normal"),
      list(file = "Corbelb.ttf", weight = "700", style = "normal"),
      list(file = "Corbeli.ttf", weight = "400", style = "italic"),
      list(file = "Corbelz.ttf", weight = "700", style = "italic")
    )
  )

  for (fn in unique(fonts_used)) {
    key <- tolower(trimws(fn))
    entries <- catalog[[key]]
    if (is.null(entries)) next
    for (ent in entries) {
      fpath <- file.path(fonts_dir, ent$file)
      if (!file.exists(fpath)) next
      src_css <- if (!is.null(font_url_prefix) && nzchar(font_url_prefix)) {
        paste0("url('", sub("/$", "", font_url_prefix), "/", utils::URLencode(ent$file), "') format('truetype')")
      } else if (isTRUE(embed_fonts)) {
        uri <- file_to_data_uri(fpath, mime = "font/ttf")
        if (!nzchar(uri)) next
        paste0("url('", uri, "') format('truetype')")
      } else {
        next
      }
      rules <- c(rules, sprintf(
        "@font-face { font-family: '%s'; src: %s; font-weight: %s; font-style: %s; font-display: swap; }",
        gsub("'", "\\\\'", fn), src_css, ent$weight, ent$style
      ))
    }
  }
  paste0(rules, collapse = "\n")
}

#' Convert Word border spec (val, sz_pt, color) into CSS border shorthand
#' @noRd
word_border_to_css <- function(val = NULL, width_pt = NULL, color = NULL) {
  if (is.null(val) || !nzchar(val)) return(NULL)
  v <- tolower(trimws(val))
  if (v %in% c("none", "nil")) return("none")

  w <- if (is.null(width_pt) || is.na(width_pt)) 0.5 else as.numeric(width_pt)
  col <- normalize_hex_color(color) %||% "#000000"

  css_style <- switch(
    v,
    single                = "solid",
    thick                 = "solid",
    double                = "double",
    triple                = "double",
    dotted                = "dotted",
    dashed                = "dashed",
    dashsmallgap          = "dashed",
    dotdash               = "dashed",
    dotdotdash            = "dashed",
    inset                 = "inset",
    outset                = "outset",
    threedemboss          = "ridge",
    threedengrave         = "groove",
    thinThickSmallGap     = "double",
    thinthicksmallgap     = "double",
    thickthinsmallgap     = "double",
    thinthickmediumgap    = "double",
    thickthinmediumgap    = "double",
    wave                  = "solid",
    "solid"
  )

  # CSS double border requires >= 3px (~2.25pt) to render both lines cleanly
  if (css_style == "double" && w < 2.25) {
    w <- max(w * 3, 2.25)
  }
  if (v == "thick") {
    w <- max(w, 1.5)
  }
  paste0(fmt_pt(w), " ", css_style, " ", col)
}

#' Map Symbol / Wingdings private-use or ASCII bullet glyphs to standard Unicode
#' @noRd
map_symbol_char <- function(ch, font = NULL) {
  if (is.null(ch) || !nzchar(ch)) return("")
  f <- tolower(font %||% "")
  cp <- utf8ToInt(ch)
  if (length(cp) == 0L) return(ch)

  # Map common Symbol / Wingdings / Courier New bullet codes
  out <- vapply(cp, function(code) {
    # Private-use area F000..F0FF used by Word Symbol/Wingdings
    low_byte <- if (code >= 0xF000L && code <= 0xF0FFL) code - 0xF000L else code
    if (grepl("symbol", f)) {
      sym <- switch(
        as.character(low_byte),
        "183" = "\u2022", # bullet
        "176" = "\u00B0", # degree
        "177" = "\u00B1", # plus-minus
        "163" = "\u2264", # <=
        "179" = "\u2265", # >=
        "185" = "\u2260", # !=
        "180" = "\u00D7", # times
        "184" = "\u00F7", # divide
        "165" = "\u221E", # infinity
        "97"  = "\u03B1", # alpha
        "98"  = "\u03B2", # beta
        "103" = "\u03B3", # gamma
        "100" = "\u03B4", # delta
        "109" = "\u03BC", # mu
        "112" = "\u03C0", # pi
        "115" = "\u03C3", # sigma
        "83"  = "\u03A3", # Sigma
        "68"  = "\u0394", # Delta
        "87"  = "\u03A9", # Omega
        NULL
      )
      if (!is.null(sym)) return(sym)
    }
    if (grepl("wingdings", f)) {
      wd <- switch(
        as.character(low_byte),
        "167" = "\u25AA", # filled small square
        "110" = "\u25A0", # filled square
        "111" = "\u25A1", # hollow square
        "108" = "\u2022", # bullet
        "118" = "\u2756", # diamond ornament
        "216" = "\u27A2", # right arrow
        "252" = "\u2713", # checkmark
        "251" = "\u2717", # cross
        "117" = "\u25C6", # diamond
        NULL
      )
      if (!is.null(wd)) return(wd)
    }
    if (code == 0xF0B7L) return("\u2022")
    if (code == 0xF0A7L) return("\u25AA")
    if (code == 0xF076L) return("\u2756")
    if (code == 0xF0D8L) return("\u27A2")
    if (code == 0xF0FCL) return("\u2713")
    if (code == 0x006FL && grepl("courier", f)) return("\u25E6")
    intToUtf8(code)
  }, character(1L))
  paste0(out, collapse = "")
}

#' Format integer according to OOXML ST_NumberFormat
#' @noRd
format_list_number <- function(n, num_fmt = "decimal") {
  n <- as.integer(n)
  if (is.na(n) || n <= 0L) return(as.character(n))
  fmt <- tolower(num_fmt %||% "decimal")
  if (fmt == "none") return("")
  if (fmt == "bullet") return("\u2022")
  if (fmt == "decimalzero") return(sprintf("%02d", n))
  if (fmt == "lowerletter") return(int_to_alpha(n, upper = FALSE))
  if (fmt == "upperletter") return(int_to_alpha(n, upper = TRUE))
  if (fmt == "lowerroman") return(tolower(int_to_roman(n)))
  if (fmt == "upperroman") return(int_to_roman(n))
  as.character(n)
}

#' Integer to Excel/Word alphabetic list index (a, b, ..., z, aa, ...)
#' @noRd
int_to_alpha <- function(n, upper = FALSE) {
  chars <- if (upper) LETTERS else letters
  res <- character(0L)
  k <- as.integer(n)
  while (k > 0L) {
    rem <- (k - 1L) %% 26L
    res <- c(chars[rem + 1L], res)
    k <- (k - 1L) %/% 26L
  }
  paste0(res, collapse = "")
}

#' Integer to Roman numeral
#' @noRd
int_to_roman <- function(n) {
  vals <- c(1000L, 900L, 500L, 400L, 100L, 90L, 50L, 40L, 10L, 9L, 5L, 4L, 1L)
  syms <- c("M", "CM", "D", "CD", "C", "XC", "L", "XL", "X", "IX", "V", "IV", "I")
  k <- as.integer(n)
  if (k <= 0L || k > 3999L) return(as.character(k))
  out <- character(0L)
  for (i in seq_along(vals)) {
    while (k >= vals[i]) {
      out <- c(out, syms[i])
      k <- k - vals[i]
    }
  }
  paste0(out, collapse = "")
}

#' Assemble a named list/vector of CSS properties into an inline style string
#' @noRd
css_style_str <- function(props) {
  if (length(props) == 0L) return("")
  keep <- !vapply(props, function(v) is.null(v) || length(v) == 0L || !nzchar(as.character(v[1L])), logical(1L))
  props <- props[keep]
  if (length(props) == 0L) return("")
  paste0(names(props), ": ", vapply(props, function(v) as.character(v[1L]), character(1L)), collapse = "; ")
}

#' Merge two named lists (override wins for non-NULL entries)
#' @noRd
merge_props <- function(base_list, override_list) {
  if (is.null(base_list)) base_list <- list()
  if (is.null(override_list) || length(override_list) == 0L) return(base_list)
  for (nm in names(override_list)) {
    val <- override_list[[nm]]
    if (!is.null(val)) {
      if (is.list(val) && is.list(base_list[[nm]]) && !is.null(names(val))) {
        base_list[[nm]] <- merge_props(base_list[[nm]], val)
      } else {
        base_list[[nm]] <- val
      }
    }
  }
  base_list
}

#' Decode Windows-1252 single byte (0..255) to UTF-8 string
#' @noRd
cp1252_byte_to_utf8 <- function(b) {
  b <- as.integer(b)
  if (is.na(b) || b < 0L || b > 255L) return("")
  if (b < 0x80L || b >= 0xA0L) return(intToUtf8(b))
  # Windows-1252 0x80..0x9F extension table
  cp1252_ext <- c(
    "128" = 0x20ACL, "129" = 0x0081L, "130" = 0x201AL, "131" = 0x0192L,
    "132" = 0x201EL, "133" = 0x2026L, "134" = 0x2020L, "135" = 0x2021L,
    "136" = 0x02C6L, "137" = 0x2030L, "138" = 0x0160L, "139" = 0x2039L,
    "140" = 0x0152L, "141" = 0x008DL, "142" = 0x017DL, "143" = 0x008FL,
    "144" = 0x0090L, "145" = 0x2018L, "146" = 0x2019L, "147" = 0x201CL,
    "148" = 0x201DL, "149" = 0x2022L, "150" = 0x2013L, "151" = 0x2014L,
    "152" = 0x02DCL, "153" = 0x2122L, "154" = 0x0161L, "155" = 0x203AL,
    "156" = 0x0153L, "157" = 0x009DL, "158" = 0x017EL, "159" = 0x0178L
  )
  key <- as.character(b)
  if (key %in% names(cp1252_ext)) {
    intToUtf8(unname(cp1252_ext[[key]]))
  } else {
    intToUtf8(b)
  }
}

#' Decode raw bytes using a Windows codepage (falls back cleanly to CP1252/iconv)
#' @noRd
decode_codepage_bytes <- function(raw_bytes, codepage = 1252L) {
  if (length(raw_bytes) == 0L) return("")
  if (identical(as.integer(codepage), 1252L)) {
    return(paste0(vapply(as.integer(raw_bytes), cp1252_byte_to_utf8, character(1L)), collapse = ""))
  }
  enc_name <- switch(
    as.character(codepage),
    "65001" = "UTF-8",
    "1250"  = "CP1250",
    "1251"  = "CP1251",
    "1253"  = "CP1253",
    "1254"  = "CP1254",
    "1255"  = "CP1255",
    "1256"  = "CP1256",
    "1257"  = "CP1257",
    "1258"  = "CP1258",
    "10000" = "MACROMAN",
    "932"   = "CP932",
    "936"   = "CP936",
    "949"   = "CP949",
    "950"   = "CP950",
    "CP1252"
  )
  res <- tryCatch(
    iconv(rawToChar(raw_bytes), from = enc_name, to = "UTF-8", sub = "?"),
    error = function(e) NULL
  )
  if (is.null(res) || is.na(res)) {
    paste0(vapply(as.integer(raw_bytes), cp1252_byte_to_utf8, character(1L)), collapse = "")
  } else {
    res
  }
}

#' Base scoped CSS shared by both DOCX and RTF rendered HTML documents
#' Guarantees Word-accurate box model, table collapse, page framing, and print output
#' @noRd
word2html_base_css <- function(page_view = TRUE, page_bg = "#FFFFFF") {
  page_bg_css <- normalize_hex_color(page_bg) %||% "#FFFFFF"
  canvas_css <- if (isTRUE(page_view)) {
    "
.word2html-root {
  background: #E8EAED;
  min-height: 100%;
  padding: 24px 16px 40px 16px;
  display: flex;
  flex-direction: column;
  align-items: center;
  gap: 20px;
  font-kerning: normal;
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
  color: #000000;
}
.word2html-page {
  background: __PAGE_BG__;
  box-shadow: 0 1px 4px rgba(0, 0, 0, 0.16), 0 6px 20px rgba(0, 0, 0, 0.10);
  position: relative;
  box-sizing: border-box;
  overflow: visible;
  flex-shrink: 0;
}
"
  } else {
    "
.word2html-root {
  background: __PAGE_BG__;
  min-height: 100%;
  padding: 16px 24px;
  font-kerning: normal;
  -webkit-font-smoothing: antialiased;
  color: #000000;
}
.word2html-page {
  background: __PAGE_BG__;
  position: relative;
  box-sizing: border-box;
  margin: 0 auto;
}
"
  }
  canvas_css <- gsub("__PAGE_BG__", page_bg_css, canvas_css, fixed = TRUE)

  paste0(
    "/* word2html Word-Fidelity Stylesheet */\n",
    ".word2html-root, .word2html-root * { box-sizing: border-box; }\n",
    canvas_css,
    "
.word2html-page-header {
  position: absolute;
  top: 0;
  left: 0;
  right: 0;
  overflow: visible;
}
.word2html-page-footer {
  position: absolute;
  bottom: 0;
  left: 0;
  right: 0;
  overflow: visible;
}
.word2html-page-body {
  position: relative;
  width: 100%;
}
.word2html-section-flow {
  position: relative;
  width: 100%;
  clear: both;
}
.word2html-col-break {
  display: block;
  height: 0;
  font-size: 0;
  line-height: 0;
  margin: 0;
  padding: 0;
  break-after: column;
  -webkit-column-break-after: always;
}
.word2html-p {
  margin: 0;
  padding: 0;
  overflow-wrap: break-word;
  word-wrap: break-word;
  white-space: pre-wrap;
}
h1.word2html-p,
h2.word2html-p,
h3.word2html-p {
  clear: both;
}
.word2html-p.word2html-empty-p {
  min-height: 0;
}
.word2html-p.word2html-hr-p {
  height: 0;
  line-height: 0;
  font-size: 0;
  overflow: visible;
}
.word2html-p.word2html-list-p {
  position: relative;
}
.word2html-list-marker {
  display: inline-block;
  text-indent: 0;
  white-space: pre;
  user-select: text;
}
.word2html-run {
  white-space: pre-wrap;
}
.word2html-tab {
  display: inline-block;
  vertical-align: baseline;
  height: 1px;
  overflow: hidden;
  user-select: none;
}
.word2html-tab-leader {
  display: inline-block;
  overflow: hidden;
  vertical-align: baseline;
  height: 0.7em;
}
.word2html-link {
  color: #0563C1;
  text-decoration: underline;
}
.word2html-table-wrap {
  width: 100%;
  display: block;
  clear: both;
}
.word2html-table {
  border-collapse: collapse;
  border-spacing: 0;
  mso-table-lspace: 0pt;
  mso-table-rspace: 0pt;
  max-width: 100%;
}
.word2html-table th,
.word2html-table td {
  vertical-align: top;
  padding: 0pt 5.4pt;
  font-weight: normal;
  text-align: inherit;
}
.word2html-table.word2html-tbl-fixed th,
.word2html-table.word2html-tbl-fixed td {
  overflow-wrap: break-word;
  word-wrap: break-word;
}
.word2html-table.word2html-tbl-autofit th,
.word2html-table.word2html-tbl-autofit td,
.word2html-table.word2html-tbl-autofit .word2html-p {
  overflow-wrap: normal;
  word-wrap: normal;
  word-break: normal;
}
.word2html-img-inline {
  display: inline-block;
  vertical-align: baseline;
  max-width: 100%;
}
.word2html-img-float-left {
  float: left;
  margin: 0 9pt 6pt 0;
}
.word2html-img-float-right {
  float: right;
  margin: 0 0 6pt 9pt;
}
.word2html-img-block {
  display: block;
  margin-top: 4pt;
  margin-bottom: 4pt;
}
.word2html-textbox {
  display: inline-block;
  vertical-align: top;
  max-width: 100%;
  border: 0.75pt solid #8C8C8C;
  background: #FFFFFF;
  padding: 4pt 7pt;
  margin: 4pt 0;
  overflow-wrap: break-word;
  word-wrap: break-word;
}
.word2html-textbox-block {
  display: block;
}
.word2html-textbox > .word2html-p:last-child {
  margin-bottom: 0;
}
.word2html-table .word2html-table-wrap {
  width: 100%;
  margin: 2pt 0;
}
.word2html-table .word2html-table {
  max-width: 100%;
}
.word2html-vtext-tbrl {
  writing-mode: vertical-rl;
  text-orientation: mixed;
}
.word2html-vtext-btlr {
  writing-mode: vertical-rl;
  transform: rotate(180deg);
  text-orientation: mixed;
}
.word2html-math-para {
  display: block;
  text-align: center;
  margin: 6pt 0;
}
.word2html-math {
  font-family: 'Cambria Math', 'Cambria', 'STIX Two Math', 'Times New Roman', serif;
  display: inline-flex;
  align-items: center;
  vertical-align: middle;
  gap: 1.5pt;
  white-space: nowrap;
}
.word2html-math-var {
  font-style: italic;
}
.word2html-math-frac {
  display: inline-flex;
  flex-direction: column;
  align-items: center;
  vertical-align: middle;
  margin: 0 2pt;
  line-height: 1.1;
  font-size: 0.92em;
}
.word2html-math-num {
  border-bottom: 0.75pt solid currentColor;
  padding: 0 2.5pt 1pt 2.5pt;
  text-align: center;
}
.word2html-math-den {
  padding: 1pt 2.5pt 0 2.5pt;
  text-align: center;
}
.word2html-math-rad {
  display: inline-flex;
  align-items: stretch;
  vertical-align: middle;
}
.word2html-math-rad-deg {
  font-size: 0.65em;
  vertical-align: super;
  margin-right: -2pt;
}
.word2html-math-rad-sign {
  font-size: 1.15em;
  line-height: 1;
}
.word2html-math-rad-body {
  border-top: 0.75pt solid currentColor;
  padding: 0.5pt 2pt 0 1.5pt;
}
.word2html-math-nary {
  display: inline-flex;
  align-items: center;
  gap: 2pt;
}
.word2html-math-nary-op {
  display: inline-flex;
  flex-direction: column;
  align-items: center;
  line-height: 1;
}
.word2html-math-nary-sym {
  font-size: 1.35em;
  line-height: 1;
}
.word2html-math-lim {
  font-size: 0.68em;
  line-height: 1.05;
}
.word2html-math-supsub {
  display: inline-flex;
  flex-direction: column;
  font-size: 0.72em;
  line-height: 1;
  vertical-align: middle;
  margin-left: 0.5pt;
}
.word2html-math-acc {
  position: relative;
  display: inline-block;
}
.word2html-math-acc-mark {
  position: absolute;
  top: -0.55em;
  left: 50%;
  transform: translateX(-50%);
  font-size: 0.8em;
  line-height: 1;
}
.word2html-footnotes {
  margin-top: 14pt;
  padding-top: 6pt;
  border-top: 0.75pt solid #404040;
  font-size: 9pt;
  line-height: 1.15;
}
.word2html-footnote-item {
  margin: 0 0 3pt 0;
}
.word2html-footnote-item .word2html-p {
  display: inline;
  margin: 0;
}
.word2html-fn-ref {
  font-size: 0.7em;
  vertical-align: super;
  line-height: 0;
  text-decoration: none;
  color: inherit;
}
.word2html-clearfix::after {
  content: '';
  display: table;
  clear: both;
}
.word2html-search-hit {
  background: #FFE564 !important;
  color: #000000 !important;
  border-radius: 2px;
}
.word2html-search-hit-active {
  background: #FF9632 !important;
  color: #000000 !important;
  outline: 1.5px solid #D95300;
}
@media print {
  body { margin: 0 !important; padding: 0 !important; background: #FFFFFF !important; }
  .word2html-root {
    background: #FFFFFF !important;
    padding: 0 !important;
    gap: 0 !important;
    display: block !important;
  }
  .word2html-page {
    box-shadow: none !important;
    margin: 0 !important;
    page-break-after: always;
    break-after: page;
  }
  .word2html-page:last-child {
    page-break-after: auto;
    break-after: auto;
  }
}
"
  )
}

#' Estimate proportional text width in points for R-side initial tab-stop layout
#' (Refined to sub-pixel accuracy client-side by word2html_tab_layout_script)
#' @noRd
estimate_text_width_pt <- function(txt, size_pt = 11, font = NULL, bold = FALSE) {
  if (is.null(txt) || !nzchar(txt)) return(0)
  sz <- as.numeric(size_pt %||% 11)
  f <- tolower(font %||% "calibri")
  if (grepl("courier|consola|mono|menlo", f)) {
    return(nchar(txt) * sz * 0.60)
  }
  # Character-class proportional width factors calibrated to Calibri/Arial/Times
  chars <- strsplit(txt, "")[[1L]]
  base_scale <- if (grepl("times|georgia|cambria|garamond", f)) 1.00 else 1.00
  bold_scale <- if (isTRUE(bold)) 1.05 else 1.0
  w <- sum(vapply(chars, function(ch) {
    if (ch == " ") return(0.226)
    if (ch %in% c("i", "l", "I", "j", "t", "f", "r", ".", ",", ":", ";", "!", "|", "'", "(", ")", "[", "]")) return(0.29)
    if (ch %in% c("m", "w", "M", "W", "G", "O", "Q", "D", "H", "N", "U", "&", "@", "%")) return(0.73)
    if (grepl("^[A-Z]$", ch)) return(0.60)
    if (grepl("^[0-9]$", ch)) return(0.51)
    0.49
  }, numeric(1L)))
  w * sz * base_scale * bold_scale
}

#' Serialize paragraph tab stops list into compact data attribute string
#' Format: "pos:align:leader,pos:align:leader"
#' @noRd
serialize_tabs_attr <- function(tabs) {
  if (is.null(tabs) || length(tabs) == 0L) return("")
  # Sort ascending by pos_pt
  ord <- order(vapply(tabs, function(tb) as.numeric(tb$pos_pt %||% 0), numeric(1L)))
  tabs <- tabs[ord]
  paste(vapply(tabs, function(tb) {
    paste0(fmt_num(tb$pos_pt, 2L), ":", tolower(tb$align %||% "left"), ":", tolower(tb$leader %||% "none"))
  }, character(1L)), collapse = ",")
}

#' Compact zero-dependency client-side Word tab-stop layout solver
#' Snaps every .word2html-tab to Word's exact defaultTabStop grid & explicit w:tabs stops
#' @noRd
word2html_tab_layout_script <- function() {
  "<script>
(function(){
  function measurePxPerPt(container) {
    if (!container) return 96 / 72;
    var probe = document.createElement('span');
    probe.style.cssText = 'display:inline-block;width:100pt;height:0;visibility:hidden;position:absolute;pointer-events:none;';
    container.appendChild(probe);
    var w = probe.getBoundingClientRect().width;
    container.removeChild(probe);
    return (w > 10) ? (w / 100) : (96 / 72);
  }
  function layoutTabs(root) {
    if (!root) return;
    var paras = root.querySelectorAll('[data-has-tabs=\"1\"]');
    if (!paras.length) return;
    for (var pi = 0; pi < paras.length; pi++) {
      var p = paras[pi];
      var tabs = p.querySelectorAll('.word2html-tab, .word2html-tab-leader');
      if (!tabs.length) continue;
      var page = p.closest('.word2html-page') || p;
      var pxPerPt = measurePxPerPt(page);
      var defTab = parseFloat(p.dataset.defaultTabPt || '36') || 36;
      var indLeft = parseFloat(p.dataset.indentLeftPt || '0') || 0;
      var explicit = [];
      if (p.dataset.tabs) {
        p.dataset.tabs.split(',').forEach(function(item) {
          var parts = item.split(':');
          var pos = parseFloat(parts[0]);
          if (isFinite(pos) && pos > 0) {
            explicit.push({ pos: pos, align: parts[1] || 'left', leader: parts[2] || 'none' });
          }
        });
        explicit.sort(function(a, b) { return a.pos - b.pos; });
      }
      var origAlign = p.style.textAlign;
      if (origAlign === 'justify') p.style.textAlign = 'left';
      var pRect = p.getBoundingClientRect();
      var originX = pRect.left - indLeft * pxPerPt;
      for (var ti = 0; ti < tabs.length; ti++) {
        tabs[ti].style.width = '0px';
        tabs[ti].style.margin = '0';
      }
      for (var ti = 0; ti < tabs.length; ti++) {
        var tb = tabs[ti];
        var tRect = tb.getBoundingClientRect();
        var xPt = (tRect.left - originX) / pxPerPt;
        var stop = null;
        for (var ei = 0; ei < explicit.length; ei++) {
          if (explicit[ei].pos > xPt + 0.5) { stop = explicit[ei]; break; }
        }
        if (!stop) {
          var nextPos = (Math.floor((xPt + 0.5) / defTab) + 1) * defTab;
          stop = { pos: nextPos, align: 'left', leader: 'none' };
        }
        var wPt = stop.pos - xPt;
        if (stop.align === 'right' || stop.align === 'decimal' || stop.align === 'center') {
          var segW = 0;
          try {
            var rng = document.createRange();
            rng.setStartAfter(tb);
            var endNode = null;
            var nextTab = (ti + 1 < tabs.length) ? tabs[ti + 1] : null;
            var brs = p.querySelectorAll('br');
            for (var bi = 0; bi < brs.length; bi++) {
              if ((tb.compareDocumentPosition(brs[bi]) & Node.DOCUMENT_POSITION_FOLLOWING) &&
                  (!nextTab || (brs[bi].compareDocumentPosition(nextTab) & Node.DOCUMENT_POSITION_FOLLOWING))) {
                endNode = brs[bi];
                break;
              }
            }
            if (endNode) rng.setEndBefore(endNode);
            else if (nextTab) rng.setEndBefore(nextTab);
            else rng.setEndAfter(p.lastChild);
            segW = rng.getBoundingClientRect().width / pxPerPt;
            if (stop.align === 'decimal') {
              var walker = document.createTreeWalker(rng.commonAncestorContainer, NodeFilter.SHOW_TEXT, null, false);
              var tn;
              while ((tn = walker.nextNode())) {
                if (!rng.intersectsNode(tn)) continue;
                var val = tn.nodeValue || '';
                var dotIdx = val.indexOf('.');
                if (dotIdx !== -1) {
                  var decRng = document.createRange();
                  decRng.setStartAfter(tb);
                  decRng.setEnd(tn, dotIdx);
                  segW = decRng.getBoundingClientRect().width / pxPerPt;
                  break;
                }
              }
            }
          } catch (e) { segW = 0; }
          if (stop.align === 'right' || stop.align === 'decimal') wPt = stop.pos - xPt - segW - 0.5;
          else if (stop.align === 'center') wPt = stop.pos - xPt - segW / 2;
        }
        var hasLeader = stop.leader && stop.leader !== 'none';
        if (hasLeader) wPt -= 4;
        if (wPt < 2) wPt = 2;
        tb.style.width = wPt.toFixed(2) + 'pt';
        if (hasLeader) {
          var bStyle = stop.leader === 'dot' ? 'dotted' : (stop.leader === 'hyphen' ? 'dashed' : 'solid');
          tb.style.borderBottom = '1pt ' + bStyle + ' currentColor';
          tb.style.margin = '0 2pt';
        }
      }
      if (origAlign === 'justify') p.style.textAlign = 'left';
    }
  }
  function getFlowContainer(page) {
    var body = page.querySelector(':scope > .word2html-page-body');
    if (!body) return null;
    if (body.children.length === 1 && body.children[0].classList.contains('word2html-section-flow')) {
      var cols = parseInt(body.children[0].getAttribute('data-cols') || '1', 10);
      if (cols > 1) return null;
      return body.children[0];
    }
    return body;
  }
  function clonePageShell(page) {
    var shell = page.cloneNode(false);
    var hdr = page.querySelector(':scope > .word2html-page-header');
    if (hdr) shell.appendChild(hdr.cloneNode(true));
    var newBody = document.createElement('div');
    newBody.className = 'word2html-page-body';
    var oldBody = page.querySelector(':scope > .word2html-page-body');
    if (oldBody && oldBody.getAttribute('style')) newBody.setAttribute('style', oldBody.getAttribute('style'));
    var target = newBody;
    if (oldBody && oldBody.children.length === 1 && oldBody.children[0].classList.contains('word2html-section-flow')) {
      var flowClone = oldBody.children[0].cloneNode(false);
      newBody.appendChild(flowClone);
      target = flowClone;
    }
    shell.appendChild(newBody);
    var ftr = page.querySelector(':scope > .word2html-page-footer');
    if (ftr) shell.appendChild(ftr.cloneNode(true));
    return { shell: shell, container: target };
  }
  function computeRowspanGroupEnds(trs) {
    var n = trs.length, activeEnds = [], groupEnd = new Array(n);
    for (var r = 0; r < n; r++) {
      var col = 0, maxEnd = r, cells = trs[r].children;
      for (var ci = 0; ci < cells.length; ci++) {
        while (activeEnds[col] !== undefined && activeEnds[col] >= r) col++;
        var cs = Math.max(1, parseInt(cells[ci].getAttribute('colspan') || '1', 10));
        var rs = Math.max(1, parseInt(cells[ci].getAttribute('rowspan') || '1', 10));
        var endR = Math.min(n - 1, r + rs - 1);
        if (endR > maxEnd) maxEnd = endR;
        for (var k = 0; k < cs; k++) activeEnds[col + k] = endR;
        col += cs;
      }
      for (var c = 0; c < activeEnds.length; c++) {
        if (activeEnds[c] !== undefined && activeEnds[c] >= r && activeEnds[c] > maxEnd) maxEnd = activeEnds[c];
      }
      groupEnd[r] = maxEnd;
    }
    for (var r2 = 0; r2 < n; r2++) {
      var ge = groupEnd[r2];
      for (var scan = r2 + 1; scan <= ge; scan++) { if (groupEnd[scan] > ge) ge = groupEnd[scan]; }
      groupEnd[r2] = ge;
    }
    return groupEnd;
  }
  function relTop(el, ancestor) {
    var top = 0, cur = el;
    while (cur && cur !== ancestor) { top += cur.offsetTop; cur = cur.offsetParent; }
    return top;
  }
  function splitTableWrapAtHeight(wrapEl, container, maxBodyH) {
    var tbl = wrapEl.querySelector(':scope > table');
    if (!tbl) return null;
    var tbody = tbl.querySelector(':scope > tbody');
    if (!tbody) return null;
    var trs = Array.prototype.slice.call(tbody.children);
    if (trs.length <= 1) return null;
    var groupEnd = computeRowspanGroupEnds(trs), splitIdx = -1, r = 0;
    while (r < trs.length) {
      var gEnd = groupEnd[r], lastTr = trs[gEnd];
      var bottom = relTop(lastTr, container) + lastTr.offsetHeight;
      if (bottom > maxBodyH && r > 0) { splitIdx = r; break; }
      r = gEnd + 1;
    }
    if (splitIdx <= 0) return null;
    var newWrap = wrapEl.cloneNode(false), newTbl = tbl.cloneNode(false);
    var colgroup = tbl.querySelector(':scope > colgroup'); if (colgroup) newTbl.appendChild(colgroup.cloneNode(true));
    var thead = tbl.querySelector(':scope > thead'); if (thead) newTbl.appendChild(thead.cloneNode(true));
    var newTbody = tbody.cloneNode(false);
    for (var ri = splitIdx; ri < trs.length; ri++) newTbody.appendChild(trs[ri]);
    newTbl.appendChild(newTbody); newWrap.appendChild(newTbl);
    return newWrap;
  }
  function paginateOverflowingPages(root) {
    if (!root) return;
    var rootEl = root.querySelector('.word2html-root');
    var docFmt = rootEl ? (rootEl.getAttribute('data-format') || '').toLowerCase() : '';
    var srcPages = Array.prototype.slice.call(root.querySelectorAll('.word2html-page[data-height-pt]'));
    if (!srcPages.length) return;
    var addedPages = 0;
    for (var pi = 0; pi < srcPages.length; pi++) {
      var curPage = srcPages[pi];
      if (curPage.getAttribute('data-w2h-paginated') === '1') continue;
      curPage.setAttribute('data-w2h-paginated', '1');
      var cs = window.getComputedStyle(curPage);
      if (cs.minHeight === 'auto') continue;
      var pageHPt = parseFloat(curPage.getAttribute('data-height-pt') || '0');
      if (!isFinite(pageHPt) || pageHPt <= 0) continue;
      var pxPerPt = measurePxPerPt(curPage);
      var pageHPx = pageHPt * pxPerPt;
      var hasImg = !!curPage.querySelector('img');
      if (docFmt === 'rtf') {
        if (curPage.scrollHeight <= pageHPx * (hasImg ? 2.0 : 1.5)) continue;
      } else {
        if (curPage.scrollHeight <= pageHPx + 24 * pxPerPt) continue;
      }
      var padTop = parseFloat(cs.paddingTop) || 0, padBot = parseFloat(cs.paddingBottom) || 0;
      var maxBodyH = Math.max(120, pageHPx - padTop - padBot + 4);
      var iter = 0;
      while (iter < 500) {
        iter++;
        var container = getFlowContainer(curPage);
        if (!container || container.children.length === 0) break;
        var children = Array.prototype.slice.call(container.children), overIdx = -1;
        for (var ci = 0; ci < children.length; ci++) {
          var ch = children[ci];
          if (relTop(ch, container) + ch.offsetHeight > maxBodyH) { overIdx = ci; break; }
        }
        if (overIdx === -1) break;
        var overEl = children[overIdx];
        if (docFmt !== 'rtf' && overIdx > 0 && overEl.querySelector && overEl.querySelector('img') &&
            curPage.scrollHeight <= pageHPx * 1.45) break;
        var nextWrap = null;
        if (overEl.classList.contains('word2html-table-wrap')) {
          var remH = maxBodyH - relTop(overEl, container);
          if (overIdx === 0 || remH > 72) nextWrap = splitTableWrapAtHeight(overEl, container, maxBodyH);
        }
        if (!nextWrap && overIdx === 0 && children.length <= 1) break;
        var nextObj = clonePageShell(curPage);
        nextObj.shell.setAttribute('data-w2h-paginated', '1');
        if (nextWrap) {
          nextObj.container.appendChild(nextWrap);
          for (var mi = overIdx + 1; mi < children.length; mi++) nextObj.container.appendChild(children[mi]);
        } else {
          var moveStart = overIdx > 0 ? overIdx : 1;
          for (var mi2 = moveStart; mi2 < children.length; mi2++) nextObj.container.appendChild(children[mi2]);
        }
        curPage.parentNode.insertBefore(nextObj.shell, curPage.nextSibling);
        addedPages++;
        curPage = nextObj.shell;
      }
    }
    if (addedPages > 0) {
      var allPages = root.querySelectorAll('.word2html-page');
      for (var k = 0; k < allPages.length; k++) allPages[k].setAttribute('data-page', String(k + 1));
    }
  }
  function run() {
    layoutTabs(document);
    paginateOverflowingPages(document);
    if (document.fonts && document.fonts.ready) {
      document.fonts.ready.then(function() {
        layoutTabs(document);
        paginateOverflowingPages(document);
      });
    }
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', run);
  else run();
})();
</script>"
}
