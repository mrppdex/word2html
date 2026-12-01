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

#' Wrap a Windows DIB (BITMAPINFO + pixel bits) in a 14-byte BITMAPFILEHEADER -> data:image/bmp URI
#' @noRd
dib_to_bmp_data_uri <- function(bmi_raw, bits_raw) {
  if (length(bmi_raw) < 12L || length(bits_raw) == 0L) return(NULL)
  write_u32_le <- function(val) {
    v <- as.numeric(val)
    as.raw(c(
      bitwAnd(as.integer(v %% 256), 255L),
      bitwAnd(as.integer(floor(v / 256) %% 256), 255L),
      bitwAnd(as.integer(floor(v / 65536) %% 256), 255L),
      bitwAnd(as.integer(floor(v / 16777216) %% 256), 255L)
    ))
  }
  off_bits <- 14 + length(bmi_raw)
  file_sz  <- off_bits + length(bits_raw)
  hdr <- c(
    as.raw(c(0x42L, 0x4DL)), # "BM"
    write_u32_le(file_sz),
    as.raw(c(0L, 0L, 0L, 0L)),
    write_u32_le(off_bits)
  )
  paste0("data:image/bmp;base64,", base64_encode_raw(c(hdr, bmi_raw, bits_raw)))
}

#' Extract embedded PNG or JPEG stream from EMF+ comment payloads (pure base R)
#' @noRd
emf_extract_embedded_raster <- function(raw_vec) {
  n <- length(raw_vec)
  if (n < 16L) return(NULL)
  # Check for PNG signature: 89 50 4E 47 0D 0A 1A 0A ... IEND AE 42 60 82
  png_sig <- as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A))
  iend_sig <- as.raw(c(0x49, 0x45, 0x4E, 0x44, 0xAE, 0x42, 0x60, 0x82))
  hits <- which(raw_vec == as.raw(0x89))
  for (h in hits) {
    if (h + 15L <= n && identical(raw_vec[h:(h + 7L)], png_sig)) {
      tail_hits <- which(raw_vec[h:n] == as.raw(0x49))
      for (th in tail_hits) {
        pos <- h + th - 1L
        if (pos + 7L <= n && identical(raw_vec[pos:(pos + 7L)], iend_sig)) {
          return(paste0("data:image/png;base64,", base64_encode_raw(raw_vec[h:(pos + 7L)])))
        }
      }
    }
  }
  # Check for JPEG signature: FF D8 FF ... FF D9
  j_hits <- which(raw_vec == as.raw(0xFF))
  for (h in j_hits) {
    if (h + 3L <= n && raw_vec[h + 1L] == as.raw(0xD8) && raw_vec[h + 2L] == as.raw(0xFF)) {
      end_hits <- which(raw_vec[h:n] == as.raw(0xD9))
      for (eh in rev(end_hits)) {
        pos <- h + eh - 1L
        if (pos > h + 2L && raw_vec[pos - 1L] == as.raw(0xFF)) {
          return(paste0("data:image/jpeg;base64,", base64_encode_raw(raw_vec[h:pos])))
        }
      }
    }
  }
  NULL
}

#' Pure Base-R Windows Enhanced Metafile (EMF) -> SVG data URI converter
#' @noRd
emf_to_svg_data_uri <- function(raw_vec) {
  if (!is.raw(raw_vec)) return(NULL)
  n_bytes <- length(raw_vec)
  if (n_bytes < 88L) return(NULL)

  rd_i32 <- function(buf, off0) {
    if (off0 + 4L > length(buf)) return(0L)
    readBin(buf[(off0 + 1L):(off0 + 4L)], what = "integer", n = 1L, size = 4L, endian = "little")
  }
  rd_u32 <- function(buf, off0) {
    v <- as.numeric(rd_i32(buf, off0))
    if (v < 0) v + 4294967296 else v
  }
  rd_i16 <- function(buf, off0) {
    if (off0 + 2L > length(buf)) return(0L)
    readBin(buf[(off0 + 1L):(off0 + 2L)], what = "integer", n = 1L, size = 2L, endian = "little", signed = TRUE)
  }
  rd_u16 <- function(buf, off0) {
    if (off0 + 2L > length(buf)) return(0L)
    readBin(buf[(off0 + 1L):(off0 + 2L)], what = "integer", n = 1L, size = 2L, endian = "little", signed = FALSE)
  }
  rd_f32 <- function(buf, off0) {
    if (off0 + 4L > length(buf)) return(0)
    readBin(buf[(off0 + 1L):(off0 + 4L)], what = "numeric", n = 1L, size = 4L, endian = "little")
  }

  hdr_type <- rd_u32(raw_vec, 0L)
  hdr_size <- rd_u32(raw_vec, 4L)
  sig      <- rd_u32(raw_vec, 40L)
  # iType == 1 (EMR_HEADER), sig == 0x464D4520 (" EMF")
  if (hdr_type != 1 || hdr_size < 88 || sig != 1179469088) return(NULL)

  bnd_l <- rd_i32(raw_vec, 8L)
  bnd_t <- rd_i32(raw_vec, 12L)
  bnd_r <- rd_i32(raw_vec, 16L)
  bnd_b <- rd_i32(raw_vec, 20L)

  frm_l <- rd_i32(raw_vec, 24L)
  frm_t <- rd_i32(raw_vec, 28L)
  frm_r <- rd_i32(raw_vec, 32L)
  frm_b <- rd_i32(raw_vec, 36L)

  dev_cx <- rd_i32(raw_vec, 72L)
  dev_cy <- rd_i32(raw_vec, 76L)
  mm_cx  <- rd_i32(raw_vec, 80L)
  mm_cy  <- rd_i32(raw_vec, 84L)

  px_per_mm_x <- if (dev_cx > 0L && mm_cx > 0L) dev_cx / mm_cx else 96 / 25.4
  px_per_mm_y <- if (dev_cy > 0L && mm_cy > 0L) dev_cy / mm_cy else 96 / 25.4

  colorref_hex <- function(col_u32) {
    c_int <- as.integer(col_u32 %% 16777216)
    r <- bitwAnd(c_int, 255L)
    g <- bitwAnd(bitwShiftR(c_int, 8L), 255L)
    b <- bitwAnd(bitwShiftR(c_int, 16L), 255L)
    sprintf("#%02X%02X%02X", r, g, b)
  }

  fmt_c <- function(v) {
    s <- formatC(round(v, 2), format = "f", digits = 2L)
    s <- sub("\\.?0+$", "", s)
    s[s == "-0"] <- "0"
    s
  }

  # GDI stock objects (0x80000000 + idx)
  stock_base <- 2147483648
  get_stock_obj <- function(idx) {
    switch(
      as.character(idx),
      "0"  = list(kind = "brush", style = 0L, color = "#FFFFFF"), # WHITE_BRUSH
      "1"  = list(kind = "brush", style = 0L, color = "#C0C0C0"), # LTGRAY_BRUSH
      "2"  = list(kind = "brush", style = 0L, color = "#808080"), # GRAY_BRUSH
      "3"  = list(kind = "brush", style = 0L, color = "#404040"), # DKGRAY_BRUSH
      "4"  = list(kind = "brush", style = 0L, color = "#000000"), # BLACK_BRUSH
      "5"  = list(kind = "brush", style = 1L, color = "none"),    # NULL_BRUSH
      "6"  = list(kind = "pen",   style = 0L, width = 1, color = "#FFFFFF"), # WHITE_PEN
      "7"  = list(kind = "pen",   style = 0L, width = 1, color = "#000000"), # BLACK_PEN
      "8"  = list(kind = "pen",   style = 5L, width = 0, color = "none"),    # NULL_PEN
      "10" = , "11" = , "12" = , "13" = , "14" = , "17" =
        list(kind = "font", family = "sans-serif", height = 12, bold = FALSE, italic = FALSE,
             underline = FALSE, strike = FALSE, escapement = 0),
      NULL
    )
  }

  dc <- list(
    pen            = list(kind = "pen", style = 0L, width = 1, color = "#000000"),
    brush          = list(kind = "brush", style = 0L, color = "#FFFFFF"),
    font           = list(kind = "font", family = "sans-serif", height = 12, bold = FALSE,
                          italic = FALSE, underline = FALSE, strike = FALSE, escapement = 0),
    text_color     = "#000000",
    bk_color       = "#FFFFFF",
    bk_mode        = 2L, # 1=TRANSPARENT, 2=OPAQUE
    text_align     = 0L,
    poly_fill_mode = 1L, # 1=ALTERNATE(evenodd), 2=WINDING(nonzero)
    cur_x          = 0,
    cur_y          = 0,
    map_mode       = 1L, # MM_TEXT
    w_org          = c(0, 0),
    w_ext          = c(1, 1),
    v_org          = c(0, 0),
    v_ext          = c(1, 1),
    has_wv         = FALSE,
    xform          = c(1, 0, 0, 1, 0, 0), # eM11, eM12, eM21, eM22, eDx, eDy
    clip_id        = NULL
  )
  dc_stack <- list()
  gdi_objs <- list()

  in_path <- FALSE
  path_cmds <- character(0L)

  svg_defs  <- character(0L)
  svg_elems <- character(0L)
  comment_chunks <- list()
  clip_counter <- 0L
  min_x <- Inf; min_y <- Inf; max_x <- -Inf; max_y <- -Inf

  track_pt <- function(x, y) {
    if (is.finite(x) && is.finite(y)) {
      if (x < min_x) min_x <<- x
      if (x > max_x) max_x <<- x
      if (y < min_y) min_y <<- y
      if (y > max_y) max_y <<- y
    }
  }

  xform_pt <- function(lx, ly) {
    xf <- dc$xform
    wx <- xf[1L] * lx + xf[3L] * ly + xf[5L]
    wy <- xf[2L] * lx + xf[4L] * ly + xf[6L]
    if (isTRUE(dc$has_wv) && dc$w_ext[1L] != 0 && dc$w_ext[2L] != 0) {
      dx <- (wx - dc$w_org[1L]) * (dc$v_ext[1L] / dc$w_ext[1L]) + dc$v_org[1L]
      dy <- (wy - dc$w_org[2L]) * (dc$v_ext[2L] / dc$w_ext[2L]) + dc$v_org[2L]
    } else if (dc$map_mode %in% c(2L, 3L, 4L, 5L, 6L)) {
      # MM_LOMETRIC(0.1mm), MM_HIMETRIC(0.01mm), MM_LOENGLISH(0.01in), MM_HIENGLISH(0.001in), MM_TWIPS
      sx <- switch(as.character(dc$map_mode),
        "2" = 0.1 * px_per_mm_x, "3" = 0.01 * px_per_mm_x,
        "4" = 0.96, "5" = 0.096, "6" = 96 / 1440, 1)
      sy <- switch(as.character(dc$map_mode),
        "2" = -0.1 * px_per_mm_y, "3" = -0.01 * px_per_mm_y,
        "4" = -0.96, "5" = -0.096, "6" = -96 / 1440, 1)
      dx <- wx * sx
      dy <- wy * sy
    } else {
      dx <- wx
      dy <- wy
    }
    track_pt(dx, dy)
    c(dx, dy)
  }

  scale_y_mag <- function(val) {
    sy <- abs(dc$xform[4L])
    if (sy == 0) sy <- 1
    if (isTRUE(dc$has_wv) && dc$w_ext[2L] != 0) {
      sy <- sy * abs(dc$v_ext[2L] / dc$w_ext[2L])
    } else if (dc$map_mode %in% c(2L, 3L, 4L, 5L, 6L)) {
      sy <- sy * switch(as.character(dc$map_mode),
        "2" = 0.1 * px_per_mm_y, "3" = 0.01 * px_per_mm_y,
        "4" = 0.96, "5" = 0.096, "6" = 96 / 1440, 1)
    }
    abs(val) * sy
  }

  scale_x_mag <- function(val) {
    sx <- abs(dc$xform[1L])
    if (sx == 0) sx <- 1
    if (isTRUE(dc$has_wv) && dc$w_ext[1L] != 0) {
      sx <- sx * abs(dc$v_ext[1L] / dc$w_ext[1L])
    } else if (dc$map_mode %in% c(2L, 3L, 4L, 5L, 6L)) {
      sx <- sx * switch(as.character(dc$map_mode),
        "2" = 0.1 * px_per_mm_x, "3" = 0.01 * px_per_mm_x,
        "4" = 0.96, "5" = 0.096, "6" = 96 / 1440, 1)
    }
    abs(val) * sx
  }

  stroke_attrs <- function() {
    p <- dc$pen
    if (is.null(p) || p$style == 5L || identical(p$color, "none")) {
      return('stroke="none"')
    }
    sw <- max(0.5, scale_x_mag(max(1, p$width)))
    dash <- switch(
      as.character(p$style %% 7L),
      "1" = ' stroke-dasharray="6,3"',
      "2" = ' stroke-dasharray="2,2"',
      "3" = ' stroke-dasharray="6,2,2,2"',
      "4" = ' stroke-dasharray="6,2,2,2,2,2"',
      ""
    )
    paste0('stroke="', p$color, '" stroke-width="', fmt_c(sw), '" stroke-linecap="round" stroke-linejoin="round"', dash)
  }

  fill_attrs <- function(with_rule = FALSE) {
    b <- dc$brush
    if (is.null(b) || b$style == 1L || identical(b$color, "none")) {
      return('fill="none"')
    }
    rule <- if (with_rule && dc$poly_fill_mode == 1L) ' fill-rule="evenodd"' else if (with_rule) ' fill-rule="nonzero"' else ""
    paste0('fill="', b$color, '"', rule)
  }

  clip_attr <- function() {
    if (!is.null(dc$clip_id)) paste0(' clip-path="url(#', dc$clip_id, ')"') else ""
  }

  emit_svg <- function(el_str) {
    svg_elems[length(svg_elems) + 1L] <<- el_str
  }

  # --- Inline [MS-EMFPLUS] decoder state & helpers ---
  ep_dpi_x <- if (bnd_r > bnd_l && frm_r > frm_l) (bnd_r - bnd_l) / ((frm_r - frm_l) / 2540) else px_per_mm_x * 25.4
  ep_dpi_y <- if (bnd_b > bnd_t && frm_b > frm_t) (bnd_b - bnd_t) / ((frm_b - frm_t) / 2540) else px_per_mm_y * 25.4
  if (!is.finite(ep_dpi_x) || ep_dpi_x <= 0) ep_dpi_x <- 96
  if (!is.finite(ep_dpi_y) || ep_dpi_y <= 0) ep_dpi_y <- 96

  ep_objs <- list()
  ep_cont <- list()
  ep_xform <- c(1, 0, 0, 1, 0, 0)
  ep_stack <- list()
  ep_page_unit <- 2L # UnitPixel
  ep_page_scale <- 1
  ep_clip_id <- NULL

  ep_unit_scale <- function(unit, is_y = FALSE) {
    dpi <- if (is_y) ep_dpi_y else ep_dpi_x
    switch(as.character(as.integer(unit)),
      "0" = 1, "1" = 1, "2" = 1,
      "3" = dpi / 72,
      "4" = dpi,
      "5" = dpi / 300,
      "6" = dpi / 25.4,
      1
    )
  }

  ep_xform_pt <- function(lx, ly) {
    xf <- ep_xform
    wx <- xf[1L] * lx + xf[3L] * ly + xf[5L]
    wy <- xf[2L] * lx + xf[4L] * ly + xf[6L]
    dx <- wx * ep_unit_scale(ep_page_unit, FALSE) * ep_page_scale
    dy <- wy * ep_unit_scale(ep_page_unit, TRUE) * ep_page_scale
    track_pt(dx, dy)
    c(dx, dy)
  }

  ep_xform_pts <- function(xs, ys) {
    xf <- ep_xform
    sx <- ep_unit_scale(ep_page_unit, FALSE) * ep_page_scale
    sy <- ep_unit_scale(ep_page_unit, TRUE) * ep_page_scale
    dx <- (xf[1L] * xs + xf[3L] * ys + xf[5L]) * sx
    dy <- (xf[2L] * xs + xf[4L] * ys + xf[6L]) * sy
    if (length(dx) > 0L) {
      fin <- is.finite(dx) & is.finite(dy)
      if (any(fin)) {
        mnx <- min(dx[fin]); mxx <- max(dx[fin])
        mny <- min(dy[fin]); mxy <- max(dy[fin])
        if (mnx < min_x) min_x <<- mnx
        if (mxx > max_x) max_x <<- mxx
        if (mny < min_y) min_y <<- mny
        if (mxy > max_y) max_y <<- mxy
      }
    }
    list(x = dx, y = dy)
  }

  ep_argb <- function(argb_u32) {
    a <- floor(argb_u32 / 16777216) %% 256
    r <- floor(argb_u32 / 65536) %% 256
    g <- floor(argb_u32 / 256) %% 256
    b <- argb_u32 %% 256
    list(
      color = sprintf("#%02X%02X%02X", as.integer(r), as.integer(g), as.integer(b)),
      opacity = a / 255
    )
  }

  ep_mul_xform <- function(a, b) {
    c(
      a[1L] * b[1L] + a[2L] * b[3L],
      a[1L] * b[2L] + a[2L] * b[4L],
      a[3L] * b[1L] + a[4L] * b[3L],
      a[3L] * b[2L] + a[4L] * b[4L],
      a[5L] * b[1L] + a[6L] * b[3L] + b[5L],
      a[5L] * b[2L] + a[6L] * b[4L] + b[6L]
    )
  }

  ep_clip_attr <- function() {
    if (!is.null(ep_clip_id)) paste0(' clip-path="url(#', ep_clip_id, ')"') else ""
  }

  ep_fill_attrs <- function(brush_id, flags) {
    if (bitwAnd(as.integer(flags), 0x8000L) != 0L) {
      col <- ep_argb(brush_id)
    } else {
      b <- ep_objs[[as.character(as.integer(brush_id))]]
      if (is.null(b) || !identical(b$kind, "brush")) return('fill="none"')
      col <- b
    }
    if (col$opacity <= 0) return('fill="none"')
    op <- if (col$opacity < 0.995) paste0(' fill-opacity="', fmt_c(col$opacity), '"') else ""
    paste0('fill="', col$color, '"', op)
  }

  ep_stroke_attrs <- function(pen_id) {
    p <- ep_objs[[as.character(as.integer(pen_id))]]
    if (is.null(p) || !identical(p$kind, "pen") || p$opacity <= 0) return('stroke="none"')
    u_sc <- if (p$unit == 0L) {
      abs(ep_xform[1L]) * ep_unit_scale(ep_page_unit, FALSE) * ep_page_scale
    } else {
      ep_unit_scale(p$unit, FALSE)
    }
    if (!is.finite(u_sc) || u_sc <= 0) u_sc <- 1
    sw <- max(0.5, p$width * u_sc)
    op <- if (p$opacity < 0.995) paste0(' stroke-opacity="', fmt_c(p$opacity), '"') else ""
    dash <- ""
    if (!is.null(p$custom_dashes) && length(p$custom_dashes) > 0L) {
      dash <- paste0(' stroke-dasharray="', paste0(fmt_c(p$custom_dashes * sw), collapse = ","), '"')
    } else if (!is.null(p$dash_style) && p$dash_style > 0L && p$dash_style <= 4L) {
      dash <- switch(as.character(p$dash_style),
        "1" = paste0(' stroke-dasharray="', fmt_c(3 * sw), ',', fmt_c(sw), '"'),
        "2" = paste0(' stroke-dasharray="', fmt_c(sw), ',', fmt_c(sw), '"'),
        "3" = paste0(' stroke-dasharray="', fmt_c(3 * sw), ',', fmt_c(sw), ',', fmt_c(sw), ',', fmt_c(sw), '"'),
        "4" = paste0(' stroke-dasharray="', fmt_c(3 * sw), ',', fmt_c(sw), ',', fmt_c(sw), ',', fmt_c(sw), ',', fmt_c(sw), ',', fmt_c(sw), '"'),
        ""
      )
    }
    paste0('stroke="', p$color, '"', op, ' stroke-width="', fmt_c(sw), '" stroke-linecap="round" stroke-linejoin="round"', dash)
  }

  ep_read_rect <- function(buf, off0, compressed) {
    if (compressed) {
      if (off0 + 8L > length(buf)) return(NULL)
      c(rd_i16(buf, off0), rd_i16(buf, off0 + 2L), rd_i16(buf, off0 + 4L), rd_i16(buf, off0 + 6L))
    } else {
      if (off0 + 16L > length(buf)) return(NULL)
      c(rd_f32(buf, off0), rd_f32(buf, off0 + 4L), rd_f32(buf, off0 + 8L), rd_f32(buf, off0 + 12L))
    }
  }

  ep_read_pts <- function(buf, off0, cnt, flags) {
    if (cnt <= 0L) return(NULL)
    compressed <- bitwAnd(as.integer(flags), 0x4000L) != 0L
    if (compressed) {
      if (off0 + cnt * 4L > length(buf)) return(NULL)
      vals <- readBin(buf[(off0 + 1L):(off0 + cnt * 4L)], what = "integer", n = cnt * 2L, size = 2L, endian = "little", signed = TRUE)
    } else {
      if (off0 + cnt * 8L > length(buf)) return(NULL)
      vals <- readBin(buf[(off0 + 1L):(off0 + cnt * 8L)], what = "numeric", n = cnt * 2L, size = 4L, endian = "little")
    }
    idx <- seq.int(1L, cnt * 2L, by = 2L)
    ep_xform_pts(as.numeric(vals[idx]), as.numeric(vals[idx + 1L]))
  }

  ep_parse_brush <- function(buf, off0) {
    if (off0 + 12L > length(buf)) return(list(kind = "brush", color = "none", opacity = 0))
    btype <- rd_u32(buf, off0 + 4L)
    if (btype == 0) { # SolidFill
      c_info <- ep_argb(rd_u32(buf, off0 + 8L))
      return(list(kind = "brush", color = c_info$color, opacity = c_info$opacity))
    }
    if (btype == 1 && off0 + 16L <= length(buf)) { # HatchFill
      c_info <- ep_argb(rd_u32(buf, off0 + 12L))
      return(list(kind = "brush", color = c_info$color, opacity = c_info$opacity))
    }
    if (btype %in% c(3, 4) && off0 + 36L <= length(buf)) { # Path/LinearGradient
      c_info <- ep_argb(rd_u32(buf, off0 + 32L))
      return(list(kind = "brush", color = c_info$color, opacity = c_info$opacity))
    }
    list(kind = "brush", color = "none", opacity = 0)
  }

  ep_parse_object <- function(obj_type, buf, flags) {
    if (obj_type == 1L) return(ep_parse_brush(buf, 0L))
    if (obj_type == 2L && length(buf) >= 24L) { # Pen
      pflags <- rd_u32(buf, 8L)
      punit <- rd_u32(buf, 12L)
      pwidth <- rd_f32(buf, 16L)
      off <- 20L
      if ((pflags %% 2) >= 1) off <- off + 24L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0002L) != 0L) off <- off + 4L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0004L) != 0L) off <- off + 4L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0008L) != 0L) off <- off + 4L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0010L) != 0L) off <- off + 4L
      dash_style <- 0L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0020L) != 0L) {
        dash_style <- as.integer(rd_u32(buf, off))
        off <- off + 4L
      }
      if (bitwAnd(as.integer(pflags %% 65536), 0x0040L) != 0L) off <- off + 4L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0080L) != 0L) off <- off + 4L
      custom_dashes <- NULL
      if (bitwAnd(as.integer(pflags %% 65536), 0x0100L) != 0L && off + 4L <= length(buf)) {
        dcnt <- as.integer(rd_u32(buf, off))
        off <- off + 4L
        if (dcnt > 0L && off + dcnt * 4L <= length(buf)) {
          custom_dashes <- readBin(buf[(off + 1L):(off + dcnt * 4L)], what = "numeric", n = dcnt, size = 4L, endian = "little")
          off <- off + dcnt * 4L
        }
      }
      if (bitwAnd(as.integer(pflags %% 65536), 0x0200L) != 0L) off <- off + 4L
      if (bitwAnd(as.integer(pflags %% 65536), 0x0400L) != 0L && off + 4L <= length(buf)) {
        ccnt <- as.integer(rd_u32(buf, off))
        off <- off + 4L + max(0L, ccnt) * 4L
      }
      if (bitwAnd(as.integer(pflags %% 65536), 0x0800L) != 0L && off + 4L <= length(buf)) {
        csz <- as.integer(rd_u32(buf, off))
        off <- off + 4L + max(0L, csz)
      }
      if (bitwAnd(as.integer(pflags %% 65536), 0x1000L) != 0L && off + 4L <= length(buf)) {
        csz <- as.integer(rd_u32(buf, off))
        off <- off + 4L + max(0L, csz)
      }
      b_info <- ep_parse_brush(buf, off)
      return(list(
        kind = "pen",
        unit = as.integer(punit),
        width = pwidth,
        color = b_info$color,
        opacity = b_info$opacity,
        dash_style = dash_style,
        custom_dashes = custom_dashes
      ))
    }
    if (obj_type == 3L && length(buf) >= 12L) { # Path
      cnt <- as.integer(rd_u32(buf, 4L))
      pflags <- rd_u16(buf, 8L)
      pt_sz <- if (bitwAnd(pflags, 0x4000L) != 0L) 4L else 8L
      pts_off <- 12L
      types_off <- pts_off + cnt * pt_sz
      if (cnt > 0L && types_off + cnt <= length(buf)) {
        if (pt_sz == 4L) {
          vals <- readBin(buf[(pts_off + 1L):(pts_off + cnt * 4L)], what = "integer", n = cnt * 2L, size = 2L, endian = "little", signed = TRUE)
        } else {
          vals <- readBin(buf[(pts_off + 1L):(pts_off + cnt * 8L)], what = "numeric", n = cnt * 2L, size = 4L, endian = "little")
        }
        idx <- seq.int(1L, cnt * 2L, by = 2L)
        ptypes <- as.integer(buf[(types_off + 1L):(types_off + cnt)])
        return(list(kind = "path", x = as.numeric(vals[idx]), y = as.numeric(vals[idx + 1L]), types = ptypes))
      }
    }
    if (obj_type == 5L && length(buf) >= 28L) { # Image
      itype_img <- rd_u32(buf, 4L)
      if (itype_img == 1) { # Bitmap
        bmp_type <- rd_u32(buf, 24L)
        if (bmp_type == 2 && length(buf) > 28L) {
          img_raw <- buf[29L:length(buf)]
          mime <- NULL
          if (length(img_raw) >= 4L && img_raw[1L] == as.raw(0x89) && img_raw[2L] == as.raw(0x50)) mime <- "image/png"
          else if (length(img_raw) >= 3L && img_raw[1L] == as.raw(0xFF) && img_raw[2L] == as.raw(0xD8)) mime <- "image/jpeg"
          else if (length(img_raw) >= 2L && img_raw[1L] == as.raw(0x42) && img_raw[2L] == as.raw(0x4D)) mime <- "image/bmp"
          if (!is.null(mime)) {
            return(list(kind = "image", data_uri = paste0("data:", mime, ";base64,", base64_encode_raw(img_raw))))
          }
        }
      }
    }
    NULL
  }

  ep_path_to_d <- function(p_obj) {
    if (is.null(p_obj) || length(p_obj$x) == 0L) return("")
    pts <- ep_xform_pts(p_obj$x, p_obj$y)
    xs <- pts$x; ys <- pts$y; tp <- p_obj$types
    n <- length(xs)
    cmds <- character(0L)
    i <- 1L
    while (i <= n) {
      t_base <- bitwAnd(tp[i], 0x07L)
      closed <- bitwAnd(tp[i], 0x80L) != 0L
      if (t_base == 0L) {
        cmds <- c(cmds, paste0("M ", fmt_c(xs[i]), " ", fmt_c(ys[i])))
        if (closed) cmds <- c(cmds, "Z")
        i <- i + 1L
      } else if (t_base == 1L) {
        cmds <- c(cmds, paste0("L ", fmt_c(xs[i]), " ", fmt_c(ys[i])))
        if (closed) cmds <- c(cmds, "Z")
        i <- i + 1L
      } else if (t_base == 3L && i + 2L <= n) {
        cmds <- c(cmds, paste0("C ", fmt_c(xs[i]), " ", fmt_c(ys[i]), " ",
                               fmt_c(xs[i + 1L]), " ", fmt_c(ys[i + 1L]), " ",
                               fmt_c(xs[i + 2L]), " ", fmt_c(ys[i + 2L])))
        if (bitwAnd(tp[i + 2L], 0x80L) != 0L) cmds <- c(cmds, "Z")
        i <- i + 3L
      } else {
        i <- i + 1L
      }
    }
    paste(cmds, collapse = " ")
  }

  ep_process_record <- function(rtype, rflags, rdata) {
    if (rtype == 16385L && length(rdata) >= 20L) { # Header
      dx <- rd_f32(rdata, 12L); dy <- rd_f32(rdata, 16L)
      if (is.finite(dx) && dx > 0) ep_dpi_x <<- dx
      if (is.finite(dy) && dy > 0) ep_dpi_y <<- dy
      return(invisible(NULL))
    }
    if (rtype == 16392L) { # Object
      oid <- as.character(bitwAnd(rflags, 0xFFL))
      is_cont <- bitwAnd(rflags, 0x8000L) != 0L
      otype <- bitwShiftR(bitwAnd(rflags, 0x7F00L), 8L)
      if (is_cont && length(rdata) >= 4L) {
        tot <- rd_u32(rdata, 0L)
        chunk <- if (length(rdata) > 4L) rdata[5L:length(rdata)] else raw(0L)
        prev <- ep_cont[[oid]]
        if (is.null(prev) || prev$type != otype || prev$total != tot) {
          prev <- list(type = otype, total = tot, bytes = chunk)
        } else {
          prev$bytes <- c(prev$bytes, chunk)
        }
        if (length(prev$bytes) >= tot) {
          ep_cont[[oid]] <<- NULL
          obj <- ep_parse_object(otype, prev$bytes, rflags)
          if (!is.null(obj)) ep_objs[[oid]] <<- obj
        } else {
          ep_cont[[oid]] <<- prev
        }
      } else {
        ep_cont[[oid]] <<- NULL
        obj <- ep_parse_object(otype, rdata, rflags)
        if (!is.null(obj)) ep_objs[[oid]] <<- obj
      }
      return(invisible(NULL))
    }
    if (rtype == 16394L && length(rdata) >= 8L) { # FillRects
      bid <- rd_u32(rdata, 0L)
      cnt <- as.integer(rd_u32(rdata, 4L))
      fa <- ep_fill_attrs(bid, rflags)
      if (!identical(fa, 'fill="none"') && cnt > 0L) {
        comp <- bitwAnd(rflags, 0x4000L) != 0L
        rsz <- if (comp) 8L else 16L
        off <- 8L
        for (ri in seq_len(cnt)) {
          rc <- ep_read_rect(rdata, off, comp); off <- off + rsz
          if (is.null(rc)) break
          p1 <- ep_xform_pt(rc[1L], rc[2L])
          p2 <- ep_xform_pt(rc[1L] + rc[3L], rc[2L] + rc[4L])
          x <- min(p1[1L], p2[1L]); y <- min(p1[2L], p2[2L])
          w <- abs(p2[1L] - p1[1L]); h <- abs(p2[2L] - p1[2L])
          emit_svg(paste0('<rect x="', fmt_c(x), '" y="', fmt_c(y), '" width="', fmt_c(w), '" height="', fmt_c(h), '" ', fa, ' stroke="none"', ep_clip_attr(), ' />'))
        }
      }
      return(invisible(NULL))
    }
    if (rtype == 16395L && length(rdata) >= 4L) { # DrawRects
      pid <- bitwAnd(rflags, 0xFFL)
      cnt <- as.integer(rd_u32(rdata, 0L))
      sa <- ep_stroke_attrs(pid)
      if (!identical(sa, 'stroke="none"') && cnt > 0L) {
        comp <- bitwAnd(rflags, 0x4000L) != 0L
        rsz <- if (comp) 8L else 16L
        off <- 4L
        for (ri in seq_len(cnt)) {
          rc <- ep_read_rect(rdata, off, comp); off <- off + rsz
          if (is.null(rc)) break
          p1 <- ep_xform_pt(rc[1L], rc[2L])
          p2 <- ep_xform_pt(rc[1L] + rc[3L], rc[2L] + rc[4L])
          x <- min(p1[1L], p2[1L]); y <- min(p1[2L], p2[2L])
          w <- abs(p2[1L] - p1[1L]); h <- abs(p2[2L] - p1[2L])
          emit_svg(paste0('<rect x="', fmt_c(x), '" y="', fmt_c(y), '" width="', fmt_c(w), '" height="', fmt_c(h), '" fill="none" ', sa, ep_clip_attr(), ' />'))
        }
      }
      return(invisible(NULL))
    }
    if (rtype == 16396L && length(rdata) >= 8L) { # FillPolygon
      bid <- rd_u32(rdata, 0L)
      cnt <- as.integer(rd_u32(rdata, 4L))
      fa <- ep_fill_attrs(bid, rflags)
      pts <- ep_read_pts(rdata, 8L, cnt, rflags)
      if (!is.null(pts) && !identical(fa, 'fill="none"')) {
        p_str <- paste0(fmt_c(pts$x), ",", fmt_c(pts$y), collapse = " ")
        emit_svg(paste0('<polygon points="', p_str, '" ', fa, ' stroke="none"', ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16397L && length(rdata) >= 4L) { # DrawLines
      pid <- bitwAnd(rflags, 0xFFL)
      cnt <- as.integer(rd_u32(rdata, 0L))
      sa <- ep_stroke_attrs(pid)
      pts <- ep_read_pts(rdata, 4L, cnt, rflags)
      if (!is.null(pts) && !identical(sa, 'stroke="none"')) {
        p_str <- paste0(fmt_c(pts$x), ",", fmt_c(pts$y), collapse = " ")
        tag <- if (bitwAnd(rflags, 0x2000L) != 0L) "polygon" else "polyline"
        emit_svg(paste0('<', tag, ' points="', p_str, '" fill="none" ', sa, ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16398L && length(rdata) >= 12L) { # FillEllipse
      bid <- rd_u32(rdata, 0L)
      rc <- ep_read_rect(rdata, 4L, bitwAnd(rflags, 0x4000L) != 0L)
      fa <- ep_fill_attrs(bid, rflags)
      if (!is.null(rc) && !identical(fa, 'fill="none"')) {
        p1 <- ep_xform_pt(rc[1L], rc[2L])
        p2 <- ep_xform_pt(rc[1L] + rc[3L], rc[2L] + rc[4L])
        cx <- (p1[1L] + p2[1L]) / 2; cy <- (p1[2L] + p2[2L]) / 2
        rx <- abs(p2[1L] - p1[1L]) / 2; ry <- abs(p2[2L] - p1[2L]) / 2
        emit_svg(paste0('<ellipse cx="', fmt_c(cx), '" cy="', fmt_c(cy), '" rx="', fmt_c(rx), '" ry="', fmt_c(ry), '" ', fa, ' stroke="none"', ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16399L && length(rdata) >= 8L) { # DrawEllipse
      pid <- bitwAnd(rflags, 0xFFL)
      rc <- ep_read_rect(rdata, 0L, bitwAnd(rflags, 0x4000L) != 0L)
      sa <- ep_stroke_attrs(pid)
      if (!is.null(rc) && !identical(sa, 'stroke="none"')) {
        p1 <- ep_xform_pt(rc[1L], rc[2L])
        p2 <- ep_xform_pt(rc[1L] + rc[3L], rc[2L] + rc[4L])
        cx <- (p1[1L] + p2[1L]) / 2; cy <- (p1[2L] + p2[2L]) / 2
        rx <- abs(p2[1L] - p1[1L]) / 2; ry <- abs(p2[2L] - p1[2L]) / 2
        emit_svg(paste0('<ellipse cx="', fmt_c(cx), '" cy="', fmt_c(cy), '" rx="', fmt_c(rx), '" ry="', fmt_c(ry), '" fill="none" ', sa, ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16404L && length(rdata) >= 4L) { # FillPath
      path_id <- as.character(bitwAnd(rflags, 0xFFL))
      bid <- rd_u32(rdata, 0L)
      fa <- ep_fill_attrs(bid, rflags)
      d <- ep_path_to_d(ep_objs[[path_id]])
      if (nzchar(d) && !identical(fa, 'fill="none"')) {
        emit_svg(paste0('<path d="', d, '" ', fa, ' stroke="none"', ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16405L && length(rdata) >= 4L) { # DrawPath
      path_id <- as.character(bitwAnd(rflags, 0xFFL))
      pid <- rd_u32(rdata, 0L)
      sa <- ep_stroke_attrs(pid)
      d <- ep_path_to_d(ep_objs[[path_id]])
      if (nzchar(d) && !identical(sa, 'stroke="none"')) {
        emit_svg(paste0('<path d="', d, '" fill="none" ', sa, ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16409L && length(rdata) >= 4L) { # DrawBeziers
      pid <- bitwAnd(rflags, 0xFFL)
      cnt <- as.integer(rd_u32(rdata, 0L))
      sa <- ep_stroke_attrs(pid)
      pts <- ep_read_pts(rdata, 4L, cnt, rflags)
      if (!is.null(pts) && cnt >= 4L && !identical(sa, 'stroke="none"')) {
        cmds <- paste0("M ", fmt_c(pts$x[1L]), " ", fmt_c(pts$y[1L]))
        idx <- 2L
        while (idx + 2L <= cnt) {
          cmds <- c(cmds, paste0("C ", fmt_c(pts$x[idx]), " ", fmt_c(pts$y[idx]), " ",
                                 fmt_c(pts$x[idx + 1L]), " ", fmt_c(pts$y[idx + 1L]), " ",
                                 fmt_c(pts$x[idx + 2L]), " ", fmt_c(pts$y[idx + 2L])))
          idx <- idx + 3L
        }
        emit_svg(paste0('<path d="', paste(cmds, collapse = " "), '" fill="none" ', sa, ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16410L && length(rdata) >= 32L) { # DrawImage
      img_id <- as.character(bitwAnd(rflags, 0xFFL))
      img_obj <- ep_objs[[img_id]]
      rc <- ep_read_rect(rdata, 24L, bitwAnd(rflags, 0x4000L) != 0L)
      if (!is.null(img_obj) && identical(img_obj$kind, "image") && !is.null(rc)) {
        p1 <- ep_xform_pt(rc[1L], rc[2L])
        p2 <- ep_xform_pt(rc[1L] + rc[3L], rc[2L] + rc[4L])
        x <- min(p1[1L], p2[1L]); y <- min(p1[2L], p2[2L])
        w <- abs(p2[1L] - p1[1L]); h <- abs(p2[2L] - p1[2L])
        emit_svg(paste0('<image x="', fmt_c(x), '" y="', fmt_c(y), '" width="', fmt_c(w), '" height="', fmt_c(h),
                        '" preserveAspectRatio="none" href="', img_obj$data_uri, '"', ep_clip_attr(), ' />'))
      }
      return(invisible(NULL))
    }
    if (rtype == 16417L && length(rdata) >= 4L) { # Save
      sid <- as.character(rd_u32(rdata, 0L))
      ep_stack[[sid]] <<- list(xform = ep_xform, page_unit = ep_page_unit, page_scale = ep_page_scale, clip_id = ep_clip_id)
      return(invisible(NULL))
    }
    if (rtype == 16418L && length(rdata) >= 4L) { # Restore
      sid <- as.character(rd_u32(rdata, 0L))
      st <- ep_stack[[sid]]
      if (!is.null(st)) {
        ep_xform <<- st$xform; ep_page_unit <<- st$page_unit; ep_page_scale <<- st$page_scale; ep_clip_id <<- st$clip_id
      }
      return(invisible(NULL))
    }
    if (rtype == 16420L) { ep_xform <<- c(1, 0, 0, 1, 0, 0); return(invisible(NULL)) }
    if (rtype == 16421L && length(rdata) >= 24L) { # SetWorldTransform
      ep_xform <<- readBin(rdata[1L:24L], what = "numeric", n = 6L, size = 4L, endian = "little")
      return(invisible(NULL))
    }
    if (rtype == 16422L && length(rdata) >= 24L) { # MultiplyWorldTransform
      m <- readBin(rdata[1L:24L], what = "numeric", n = 6L, size = 4L, endian = "little")
      if (bitwAnd(rflags, 0x2000L) != 0L) ep_xform <<- ep_mul_xform(ep_xform, m) else ep_xform <<- ep_mul_xform(m, ep_xform)
      return(invisible(NULL))
    }
    if (rtype == 16423L && length(rdata) >= 8L) { # TranslateWorldTransform
      m <- c(1, 0, 0, 1, rd_f32(rdata, 0L), rd_f32(rdata, 4L))
      if (bitwAnd(rflags, 0x2000L) != 0L) ep_xform <<- ep_mul_xform(ep_xform, m) else ep_xform <<- ep_mul_xform(m, ep_xform)
      return(invisible(NULL))
    }
    if (rtype == 16424L && length(rdata) >= 8L) { # ScaleWorldTransform
      m <- c(rd_f32(rdata, 0L), 0, 0, rd_f32(rdata, 4L), 0, 0)
      if (bitwAnd(rflags, 0x2000L) != 0L) ep_xform <<- ep_mul_xform(ep_xform, m) else ep_xform <<- ep_mul_xform(m, ep_xform)
      return(invisible(NULL))
    }
    if (rtype == 16425L && length(rdata) >= 4L) { # RotateWorldTransform
      rad <- rd_f32(rdata, 0L) * pi / 180
      co <- cos(rad); si <- sin(rad)
      m <- c(co, si, -si, co, 0, 0)
      if (bitwAnd(rflags, 0x2000L) != 0L) ep_xform <<- ep_mul_xform(ep_xform, m) else ep_xform <<- ep_mul_xform(m, ep_xform)
      return(invisible(NULL))
    }
    if (rtype == 16426L && length(rdata) >= 4L) { # SetPageTransform
      ep_page_unit <<- bitwAnd(rflags, 0xFFL)
      sc <- rd_f32(rdata, 0L)
      if (is.finite(sc) && sc > 0) ep_page_scale <<- sc
      return(invisible(NULL))
    }
    if (rtype == 16427L) { ep_clip_id <<- NULL; return(invisible(NULL)) }
    if (rtype == 16428L && length(rdata) >= 16L) { # SetClipRect
      cmode <- bitwShiftR(bitwAnd(rflags, 0x0F00L), 8L)
      if (cmode == 0L || is.null(ep_clip_id)) { # Replace
        rc <- ep_read_rect(rdata, 0L, FALSE)
        p1 <- ep_xform_pt(rc[1L], rc[2L]); p2 <- ep_xform_pt(rc[1L] + rc[3L], rc[2L] + rc[4L])
        x <- min(p1[1L], p2[1L]); y <- min(p1[2L], p2[2L])
        w <- abs(p2[1L] - p1[1L]); h <- abs(p2[2L] - p1[2L])
        if (bnd_r > bnd_l && bnd_b > bnd_t && x <= bnd_l + 1 && y <= bnd_t + 1 && x + w >= bnd_r - 1 && y + h >= bnd_b - 1) {
          ep_clip_id <<- NULL
        } else {
          clip_counter <<- clip_counter + 1L
          cid <- paste0("emfclip", clip_counter)
          svg_defs <<- c(svg_defs, paste0('<clipPath id="', cid, '"><rect x="', fmt_c(x), '" y="', fmt_c(y),
                                          '" width="', fmt_c(w), '" height="', fmt_c(h), '" /></clipPath>'))
          ep_clip_id <<- cid
        }
      }
      return(invisible(NULL))
    }
    if (rtype == 16429L) { # SetClipPath
      cmode <- bitwShiftR(bitwAnd(rflags, 0x0F00L), 8L)
      if (cmode == 0L || is.null(ep_clip_id)) {
        pid <- as.character(bitwAnd(rflags, 0xFFL))
        d <- ep_path_to_d(ep_objs[[pid]])
        if (nzchar(d)) {
          clip_counter <<- clip_counter + 1L
          cid <- paste0("emfclip", clip_counter)
          svg_defs <<- c(svg_defs, paste0('<clipPath id="', cid, '"><path d="', d, '" /></clipPath>'))
          ep_clip_id <<- cid
        }
      }
      return(invisible(NULL))
    }
    invisible(NULL)
  }

  # Walk records sequentially
  pos <- hdr_size
  while (pos + 8 <= n_bytes) {
    itype <- rd_u32(raw_vec, pos)
    nsize <- rd_u32(raw_vec, pos + 4)
    if (nsize < 8 || pos + nsize > n_bytes) break
    rec <- raw_vec[(pos + 1L):(pos + nsize)]
    pos <- pos + nsize

    if (itype == 14) break # EMR_EOF

    if (itype == 70) { # EMR_COMMENT
      if (nsize > 16) comment_chunks[[length(comment_chunks) + 1L]] <- rec
      if (nsize >= 28 && rd_u32(rec, 12L) == 726027589) { # "EMF+" (0x2B464D45)
        ep_end <- min(nsize, 12L + rd_u32(rec, 8L))
        ep_pos <- 16L
        while (ep_pos + 12L <= ep_end) {
          ep_type  <- rd_u16(rec, ep_pos)
          ep_flags <- rd_u16(rec, ep_pos + 2L)
          ep_size  <- rd_u32(rec, ep_pos + 4L)
          ep_dsz   <- rd_u32(rec, ep_pos + 8L)
          if (ep_size < 12 || ep_pos + ep_size > ep_end) break
          d_len <- min(as.integer(ep_dsz), as.integer(ep_size - 12))
          ep_data <- if (d_len > 0L) rec[(ep_pos + 13L):(ep_pos + 12L + d_len)] else raw(0L)
          ep_process_record(ep_type, ep_flags, ep_data)
          ep_pos <- ep_pos + ep_size
        }
      }
      next
    }

    if (itype == 9) { # EMR_SETWINDOWEXTEX
      dc$w_ext <- c(rd_i32(rec, 8L), rd_i32(rec, 12L)); dc$has_wv <- TRUE; next
    }
    if (itype == 10) { # EMR_SETWINDOWORGEX
      dc$w_org <- c(rd_i32(rec, 8L), rd_i32(rec, 12L)); dc$has_wv <- TRUE; next
    }
    if (itype == 11) { # EMR_SETVIEWPORTEXTEX
      dc$v_ext <- c(rd_i32(rec, 8L), rd_i32(rec, 12L)); dc$has_wv <- TRUE; next
    }
    if (itype == 12) { # EMR_SETVIEWPORTORGEX
      dc$v_org <- c(rd_i32(rec, 8L), rd_i32(rec, 12L)); dc$has_wv <- TRUE; next
    }
    if (itype == 17) { dc$map_mode <- rd_u32(rec, 8L); next }
    if (itype == 18) { dc$bk_mode <- rd_u32(rec, 8L); next }
    if (itype == 19) { dc$poly_fill_mode <- rd_u32(rec, 8L); next }
    if (itype == 22) { dc$text_align <- rd_u32(rec, 8L); next }
    if (itype == 24) { dc$text_color <- colorref_hex(rd_u32(rec, 8L)); next }
    if (itype == 25) { dc$bk_color <- colorref_hex(rd_u32(rec, 8L)); next }

    if (itype == 27) { # EMR_MOVETOEX
      dc$cur_x <- rd_i32(rec, 8L)
      dc$cur_y <- rd_i32(rec, 12L)
      if (in_path) {
        pt <- xform_pt(dc$cur_x, dc$cur_y)
        path_cmds <- c(path_cmds, paste0("M ", fmt_c(pt[1L]), " ", fmt_c(pt[2L])))
      }
      next
    }
    if (itype == 54) { # EMR_LINETO
      nx <- rd_i32(rec, 8L)
      ny <- rd_i32(rec, 12L)
      p1 <- xform_pt(dc$cur_x, dc$cur_y)
      p2 <- xform_pt(nx, ny)
      dc$cur_x <- nx; dc$cur_y <- ny
      if (in_path) {
        path_cmds <- c(path_cmds, paste0("L ", fmt_c(p2[1L]), " ", fmt_c(p2[2L])))
      } else {
        emit_svg(paste0(
          '<line x1="', fmt_c(p1[1L]), '" y1="', fmt_c(p1[2L]),
          '" x2="', fmt_c(p2[1L]), '" y2="', fmt_c(p2[2L]), '" ',
          stroke_attrs(), clip_attr(), ' />'
        ))
      }
      next
    }

    if (itype == 33) { # EMR_SAVEDC
      dc_stack[[length(dc_stack) + 1L]] <- dc
      next
    }
    if (itype == 34) { # EMR_RESTOREDC
      rel <- rd_i32(rec, 8L)
      if (length(dc_stack) > 0L) {
        idx <- if (rel < 0L) length(dc_stack) + rel + 1L else rel
        idx <- max(1L, min(length(dc_stack), idx))
        dc <- dc_stack[[idx]]
        dc_stack <- if (idx > 1L) dc_stack[seq_len(idx - 1L)] else list()
      }
      next
    }
    if (itype == 35 && nsize >= 32) { # EMR_SETWORLDTRANSFORM
      dc$xform <- vapply(0:5, function(k) rd_f32(rec, 8L + k * 4L), numeric(1L))
      next
    }
    if (itype == 36 && nsize >= 36) { # EMR_MODIFYWORLDTRANSFORM
      m <- vapply(0:5, function(k) rd_f32(rec, 8L + k * 4L), numeric(1L))
      mode <- rd_u32(rec, 32L)
      if (mode == 1) {
        dc$xform <- c(1, 0, 0, 1, 0, 0)
      } else if (mode == 2) { # left multiply m * dc$xform
        a <- dc$xform
        dc$xform <- c(
          m[1L] * a[1L] + m[2L] * a[3L], m[1L] * a[2L] + m[2L] * a[4L],
          m[3L] * a[1L] + m[4L] * a[3L], m[3L] * a[2L] + m[4L] * a[4L],
          m[5L] * a[1L] + m[6L] * a[3L] + a[5L], m[5L] * a[2L] + m[6L] * a[4L] + a[6L]
        )
      } else if (mode == 3) { # right multiply dc$xform * m
        a <- dc$xform
        dc$xform <- c(
          a[1L] * m[1L] + a[2L] * m[3L], a[1L] * m[2L] + a[2L] * m[4L],
          a[3L] * m[1L] + a[4L] * m[3L], a[3L] * m[2L] + a[4L] * m[4L],
          a[5L] * m[1L] + a[6L] * m[3L] + m[5L], a[5L] * m[2L] + a[6L] * m[4L] + m[6L]
        )
      } else if (mode == 4) {
        dc$xform <- m
      }
      next
    }

    if (itype == 30 && nsize >= 24) { # EMR_INTERSECTCLIPRECT
      p1 <- xform_pt(rd_i32(rec, 8L), rd_i32(rec, 12L))
      p2 <- xform_pt(rd_i32(rec, 16L), rd_i32(rec, 20L))
      clip_counter <- clip_counter + 1L
      cid <- paste0("emfclip", clip_counter)
      x0 <- min(p1[1L], p2[1L]); y0 <- min(p1[2L], p2[2L])
      cw <- abs(p2[1L] - p1[1L]); ch <- abs(p2[2L] - p1[2L])
      svg_defs <- c(svg_defs, paste0(
        '<clipPath id="', cid, '"><rect x="', fmt_c(x0), '" y="', fmt_c(y0),
        '" width="', fmt_c(cw), '" height="', fmt_c(ch), '" /></clipPath>'
      ))
      dc$clip_id <- cid
      next
    }
    if (itype == 75) { # EMR_EXTSELECTCLIPRGN -> reset or apply RGN_COPY clip
      if (nsize >= 16) {
        cb_rgn <- rd_u32(rec, 8L)
        imode  <- rd_u32(rec, 12L)
        if (imode == 5) { # RGN_COPY
          if (cb_rgn == 0) {
            dc$clip_id <- NULL
          } else if (cb_rgn >= 48 && nsize >= 64) {
            # RGNDATAHEADER(32 bytes) at +16; rcBound(16 bytes) at +32..+47
            n_rects <- rd_u32(rec, 24L)
            cl <- rd_i32(rec, 32L); ct <- rd_i32(rec, 36L)
            cr <- rd_i32(rec, 40L); cb <- rd_i32(rec, 44L)
            if (n_rects == 0) {
              dc$clip_id <- NULL
            } else if (bnd_r > bnd_l && bnd_b > bnd_t && cl <= bnd_l + 1 && ct <= bnd_t + 1 && cr >= bnd_r - 1 && cb >= bnd_b - 1) {
              dc$clip_id <- NULL
            } else {
              clip_counter <- clip_counter + 1L
              cid <- paste0("emfclip", clip_counter)
              svg_defs <- c(svg_defs, paste0('<clipPath id="', cid, '"><rect x="', fmt_c(min(cl, cr)), '" y="', fmt_c(min(ct, cb)),
                                             '" width="', fmt_c(abs(cr - cl)), '" height="', fmt_c(abs(cb - ct)), '" /></clipPath>'))
              dc$clip_id <- cid
            }
          }
        }
      }
      next
    }

    # GDI Objects
    if (itype == 38 && nsize >= 28) { # EMR_CREATEPEN
      ih <- as.character(rd_u32(rec, 8L))
      gdi_objs[[ih]] <- list(
        kind  = "pen",
        style = as.integer(rd_u32(rec, 12L)),
        width = max(1L, rd_i32(rec, 16L)),
        color = colorref_hex(rd_u32(rec, 24L))
      )
      next
    }
    if (itype == 95 && nsize >= 44) { # EMR_EXTCREATEPEN
      ih <- as.character(rd_u32(rec, 8L))
      pstyle <- as.integer(rd_u32(rec, 28L) %% 16)
      gdi_objs[[ih]] <- list(
        kind  = "pen",
        style = pstyle,
        width = max(1L, as.integer(rd_u32(rec, 32L))),
        color = colorref_hex(rd_u32(rec, 40L))
      )
      next
    }
    if (itype == 39 && nsize >= 24) { # EMR_CREATEBRUSHINDIRECT
      ih <- as.character(rd_u32(rec, 8L))
      bst <- as.integer(rd_u32(rec, 12L))
      gdi_objs[[ih]] <- list(
        kind  = "brush",
        style = bst,
        color = if (bst == 1L) "none" else colorref_hex(rd_u32(rec, 16L))
      )
      next
    }
    if (itype == 82 && nsize >= 104) { # EMR_EXTCREATEFONTINDIRECTW
      ih <- as.character(rd_u32(rec, 8L))
      lf_h <- rd_i32(rec, 12L)
      lf_esc <- rd_i32(rec, 20L)
      lf_w <- rd_i32(rec, 28L)
      lf_it <- as.integer(rec[33L]) != 0L
      lf_un <- as.integer(rec[34L]) != 0L
      lf_st <- as.integer(rec[35L]) != 0L
      face_codes <- vapply(0:31, function(k) rd_u16(rec, 40L + k * 2L), integer(1L))
      nul_i <- which(face_codes == 0L)
      if (length(nul_i) > 0L) face_codes <- face_codes[seq_len(nul_i[1L] - 1L)]
      fam <- if (length(face_codes) > 0L) decode_utf16_codes(face_codes) else "sans-serif"
      if (!nzchar(trimws(fam))) fam <- "sans-serif"
      gdi_objs[[ih]] <- list(
        kind       = "font",
        family     = fam,
        height     = abs(if (lf_h == 0L) 12L else lf_h),
        bold       = lf_w >= 600L,
        italic     = lf_it,
        underline  = lf_un,
        strike     = lf_st,
        escapement = lf_esc / 10
      )
      next
    }
    if (itype == 37 && nsize >= 12) { # EMR_SELECTOBJECT
      ih <- rd_u32(rec, 8L)
      obj <- if (ih >= stock_base) get_stock_obj(ih - stock_base) else gdi_objs[[as.character(ih)]]
      if (!is.null(obj)) {
        if (obj$kind == "pen")   dc$pen   <- obj
        if (obj$kind == "brush") dc$brush <- obj
        if (obj$kind == "font")  dc$font  <- obj
      }
      next
    }
    if (itype == 40 && nsize >= 12) { # EMR_DELETEOBJECT
      ih <- as.character(rd_u32(rec, 8L))
      if (ih %in% names(gdi_objs)) gdi_objs[[ih]] <- NULL
      next
    }

    # Paths
    if (itype == 59) { in_path <- TRUE; path_cmds <- character(0L); next } # BEGINPATH
    if (itype == 60) { in_path <- FALSE; next } # ENDPATH
    if (itype == 61) { if (in_path) path_cmds <- c(path_cmds, "Z"); next } # CLOSEFIGURE
    if (itype %in% c(62, 63, 64)) { # FILLPATH / STROKEANDFILLPATH / STROKEPATH
      if (length(path_cmds) > 0L) {
        d_str <- paste(path_cmds, collapse = " ")
        fa <- if (itype %in% c(62, 63)) fill_attrs(TRUE) else 'fill="none"'
        sa <- if (itype %in% c(63, 64)) stroke_attrs() else 'stroke="none"'
        emit_svg(paste0('<path d="', d_str, '" ', fa, ' ', sa, clip_attr(), ' />'))
        path_cmds <- character(0L)
      }
      next
    }
    if (itype == 67 && length(path_cmds) > 0L) { # SELECTCLIPPATH
      clip_counter <- clip_counter + 1L
      cid <- paste0("emfclip", clip_counter)
      svg_defs <- c(svg_defs, paste0('<clipPath id="', cid, '"><path d="', paste(path_cmds, collapse = " "), '" /></clipPath>'))
      dc$clip_id <- cid
      path_cmds <- character(0L)
      next
    }

    # Shapes
    if (itype %in% c(42, 43, 44) && nsize >= 24) {
      p1 <- xform_pt(rd_i32(rec, 8L), rd_i32(rec, 12L))
      p2 <- xform_pt(rd_i32(rec, 16L), rd_i32(rec, 20L))
      x0 <- min(p1[1L], p2[1L]); y0 <- min(p1[2L], p2[2L])
      w  <- abs(p2[1L] - p1[1L]); h  <- abs(p2[2L] - p1[2L])
      if (in_path) {
        path_cmds <- c(path_cmds, paste0(
          "M ", fmt_c(x0), " ", fmt_c(y0),
          " H ", fmt_c(x0 + w), " V ", fmt_c(y0 + h),
          " H ", fmt_c(x0), " Z"
        ))
      } else if (itype == 43) { # RECTANGLE
        emit_svg(paste0(
          '<rect x="', fmt_c(x0), '" y="', fmt_c(y0),
          '" width="', fmt_c(w), '" height="', fmt_c(h), '" ',
          fill_attrs(), ' ', stroke_attrs(), clip_attr(), ' />'
        ))
      } else if (itype == 42) { # ELLIPSE
        emit_svg(paste0(
          '<ellipse cx="', fmt_c(x0 + w / 2), '" cy="', fmt_c(y0 + h / 2),
          '" rx="', fmt_c(w / 2), '" ry="', fmt_c(h / 2), '" ',
          fill_attrs(), ' ', stroke_attrs(), clip_attr(), ' />'
        ))
      } else if (itype == 44 && nsize >= 32) { # ROUNDRECT
        rx <- scale_x_mag(rd_i32(rec, 24L)) / 2
        ry <- scale_y_mag(rd_i32(rec, 28L)) / 2
        emit_svg(paste0(
          '<rect x="', fmt_c(x0), '" y="', fmt_c(y0),
          '" width="', fmt_c(w), '" height="', fmt_c(h),
          '" rx="', fmt_c(rx), '" ry="', fmt_c(ry), '" ',
          fill_attrs(), ' ', stroke_attrs(), clip_attr(), ' />'
        ))
      }
      next
    }

    # Helper to read N points (32-bit or 16-bit) from rec
    read_pts <- function(rec, off0, count, is16) {
      step <- if (is16) 4L else 8L
      if (count <= 0L || off0 + count * step > length(rec)) return(NULL)
      xs <- numeric(count)
      ys <- numeric(count)
      for (k in seq_len(count)) {
        o <- off0 + (k - 1L) * step
        lx <- if (is16) rd_i16(rec, o) else rd_i32(rec, o)
        ly <- if (is16) rd_i16(rec, o + (if (is16) 2L else 4L)) else rd_i32(rec, o + 4L)
        pt <- xform_pt(lx, ly)
        xs[k] <- pt[1L]; ys[k] <- pt[2L]
        if (k == count) { dc$cur_x <<- lx; dc$cur_y <<- ly }
      }
      list(x = xs, y = ys)
    }

    # Single-poly records: 2..6 (32-bit), 85..89 (16-bit)
    if (itype %in% c(2, 3, 4, 5, 6, 85, 86, 87, 88, 89) && nsize >= 28) {
      is16 <- itype >= 85
      base_t <- if (is16) itype - 83 else itype # 2=polybezier, 3=polygon, 4=polyline, 5=bezierto, 6=lineto
      cnt <- as.integer(rd_u32(rec, 24L))
      prev_pt <- if (base_t %in% c(5, 6)) xform_pt(dc$cur_x, dc$cur_y) else NULL
      pts <- read_pts(rec, 28L, cnt, is16)
      if (!is.null(pts) && cnt >= 1L) {
        if (base_t %in% c(2, 5)) { # PolyBezier / PolyBezierTo
          cmds <- character(0L)
          idx <- 1L
          if (base_t == 2 && cnt >= 4L) {
            cmds <- c(cmds, paste0("M ", fmt_c(pts$x[1L]), " ", fmt_c(pts$y[1L])))
            idx <- 2L
          } else if (base_t == 5 && !in_path) {
            cmds <- c(cmds, paste0("M ", fmt_c(prev_pt[1L]), " ", fmt_c(prev_pt[2L])))
          }
          while (idx + 2L <= cnt) {
            cmds <- c(cmds, paste0(
              "C ", fmt_c(pts$x[idx]), " ", fmt_c(pts$y[idx]), ", ",
              fmt_c(pts$x[idx + 1L]), " ", fmt_c(pts$y[idx + 1L]), ", ",
              fmt_c(pts$x[idx + 2L]), " ", fmt_c(pts$y[idx + 2L])
            ))
            idx <- idx + 3L
          }
          if (in_path) path_cmds <- c(path_cmds, cmds)
          else if (length(cmds) > 0L) emit_svg(paste0('<path d="', paste(cmds, collapse = " "), '" fill="none" ', stroke_attrs(), clip_attr(), ' />'))
        } else if (base_t == 3) { # Polygon
          p_str <- paste0(fmt_c(pts$x), ",", fmt_c(pts$y), collapse = " ")
          if (in_path) {
            path_cmds <- c(path_cmds, paste0("M ", fmt_c(pts$x[1L]), " ", fmt_c(pts$y[1L])),
                           paste0("L ", fmt_c(pts$x[-1L]), " ", fmt_c(pts$y[-1L])), "Z")
          } else {
            emit_svg(paste0('<polygon points="', p_str, '" ', fill_attrs(TRUE), ' ', stroke_attrs(), clip_attr(), ' />'))
          }
        } else { # Polyline (4) or PolylineTo (6)
          if (in_path) {
            if (base_t == 4) {
              path_cmds <- c(path_cmds, paste0("M ", fmt_c(pts$x[1L]), " ", fmt_c(pts$y[1L])),
                             if (cnt > 1L) paste0("L ", fmt_c(pts$x[-1L]), " ", fmt_c(pts$y[-1L])) else character(0L))
            } else {
              path_cmds <- c(path_cmds, paste0("L ", fmt_c(pts$x), " ", fmt_c(pts$y)))
            }
          } else {
            xs <- if (base_t == 6 && !is.null(prev_pt)) c(prev_pt[1L], pts$x) else pts$x
            ys <- if (base_t == 6 && !is.null(prev_pt)) c(prev_pt[2L], pts$y) else pts$y
            p_str <- paste0(fmt_c(xs), ",", fmt_c(ys), collapse = " ")
            emit_svg(paste0('<polyline points="', p_str, '" fill="none" ', stroke_attrs(), clip_attr(), ' />'))
          }
        }
      }
      next
    }

    # Multi-poly records: 7, 8 (32-bit), 90, 91 (16-bit)
    if (itype %in% c(7, 8, 90, 91) && nsize >= 32) {
      is16 <- itype >= 90
      is_poly <- itype %in% c(8, 91)
      n_polys <- as.integer(rd_u32(rec, 24L))
      tot_pts <- as.integer(rd_u32(rec, 28L))
      counts_off <- 32L
      pts_off <- counts_off + n_polys * 4L
      if (n_polys > 0L && pts_off <= nsize) {
        poly_cnts <- vapply(seq_len(n_polys), function(k) as.integer(rd_u32(rec, counts_off + (k - 1L) * 4L)), integer(1L))
        pts <- read_pts(rec, pts_off, tot_pts, is16)
        if (!is.null(pts)) {
          cmds <- character(0L)
          cur <- 1L
          for (pc in poly_cnts) {
            if (pc > 0L && cur + pc - 1L <= tot_pts) {
              sub_i <- cur:(cur + pc - 1L)
              cmds <- c(cmds, paste0("M ", fmt_c(pts$x[sub_i[1L]]), " ", fmt_c(pts$y[sub_i[1L]])))
              if (pc > 1L) cmds <- c(cmds, paste0("L ", fmt_c(pts$x[sub_i[-1L]]), " ", fmt_c(pts$y[sub_i[-1L]])))
              if (is_poly) cmds <- c(cmds, "Z")
            }
            cur <- cur + pc
          }
          if (in_path) path_cmds <- c(path_cmds, cmds)
          else if (length(cmds) > 0L) {
            fa <- if (is_poly) fill_attrs(TRUE) else 'fill="none"'
            emit_svg(paste0('<path d="', paste(cmds, collapse = " "), '" ', fa, ' ', stroke_attrs(), clip_attr(), ' />'))
          }
        }
      }
      next
    }

    # Text: EMR_EXTTEXTOUTA (83) / EMR_EXTTEXTOUTW (84) (EmrText starts at offset 36)
    if (itype %in% c(83, 84) && nsize >= 76) {
      ref_x <- rd_i32(rec, 36L)
      ref_y <- rd_i32(rec, 40L)
      nchars <- as.integer(rd_u32(rec, 44L))
      off_str <- as.integer(rd_u32(rec, 48L))
      fopts <- rd_u32(rec, 52L)
      is_wide <- (itype == 84)
      char_bytes <- if (is_wide) 2L else 1L
      if (nchars > 0L && off_str >= 72L && off_str + nchars * char_bytes <= nsize) {
        txt <- if (is_wide) {
          codes <- vapply(seq_len(nchars), function(k) rd_u16(rec, off_str + (k - 1L) * 2L), integer(1L))
          decode_utf16_codes(codes)
        } else {
          rawToChar(rec[(off_str + 1L):(off_str + nchars)])
        }
        if (nzchar(txt)) {
          pt <- xform_pt(ref_x, ref_y)
          fnt <- dc$font
          fs_px <- max(4, scale_y_mag(fnt$height))
          # ETO_OPAQUE (0x0002) background rect
          if (bitwAnd(as.integer(fopts %% 65536), 2L) != 0L) {
            r1 <- xform_pt(rd_i32(rec, 56L), rd_i32(rec, 60L))
            r2 <- xform_pt(rd_i32(rec, 64L), rd_i32(rec, 68L))
            emit_svg(paste0(
              '<rect x="', fmt_c(min(r1[1L], r2[1L])), '" y="', fmt_c(min(r1[2L], r2[2L])),
              '" width="', fmt_c(abs(r2[1L] - r1[1L])), '" height="', fmt_c(abs(r2[2L] - r1[2L])),
              '" fill="', dc$bk_color, '" stroke="none"', clip_attr(), ' />'
            ))
          }
          ta <- as.integer(dc$text_align %% 65536)
          h_bits <- bitwAnd(ta, 6L) # TA_LEFT=0, TA_RIGHT=2, TA_CENTER=6
          anchor <- if (h_bits == 6L) "middle" else if (h_bits == 2L) "end" else "start"
          v_bits <- bitwAnd(ta, 24L) # TA_TOP=0, TA_BOTTOM=8, TA_BASELINE=24
          baseline <- if (v_bits == 24L) "alphabetic" else if (v_bits == 8L) "text-after-edge" else "text-before-edge"
          rot_attr <- if (is.finite(fnt$escapement) && abs(fnt$escapement) > 0.1) {
            paste0(' transform="rotate(', fmt_c(-fnt$escapement), ' ', fmt_c(pt[1L]), ' ', fmt_c(pt[2L]), ')"')
          } else ""
          fw <- if (isTRUE(fnt$bold)) ' font-weight="700"' else ""
          fs_st <- if (isTRUE(fnt$italic)) ' font-style="italic"' else ""
          td <- if (isTRUE(fnt$underline) && isTRUE(fnt$strike)) {
            ' text-decoration="underline line-through"'
          } else if (isTRUE(fnt$underline)) {
            ' text-decoration="underline"'
          } else if (isTRUE(fnt$strike)) {
            ' text-decoration="line-through"'
          } else ""
          emit_svg(paste0(
            '<text x="', fmt_c(pt[1L]), '" y="', fmt_c(pt[2L]),
            '" font-family="', html_attr_escape(fnt$family), ', sans-serif" font-size="', fmt_c(fs_px),
            '" fill="', dc$text_color, '" text-anchor="', anchor, '" dominant-baseline="', baseline, '"',
            fw, fs_st, td, rot_attr, clip_attr(), ' xml:space="preserve">',
            html_escape(txt), '</text>'
          ))
        }
      }
      next
    }

    # Embedded Bitmaps: BITBLT (76), STRETCHBLT (77), SETDIBITSTODEVICE (80), STRETCHDIBITS (81), ALPHABLEND (114)
    if (itype %in% c(76, 77, 80, 81, 114) && nsize >= 64) {
      xd <- rd_i32(rec, 24L); yd <- rd_i32(rec, 28L)
      if (itype %in% c(76, 77, 114) && nsize >= 100) {
        cxd <- rd_i32(rec, 32L); cyd <- rd_i32(rec, 36L)
        rop <- if (itype == 114) 0 else rd_u32(rec, 40L)
        off_bmi <- as.integer(rd_u32(rec, 84L)); cb_bmi <- as.integer(rd_u32(rec, 88L))
        off_bts <- as.integer(rd_u32(rec, 92L)); cb_bts <- as.integer(rd_u32(rec, 96L))
      } else if (itype == 80 && nsize >= 64) {
        cxd <- rd_i32(rec, 40L); cyd <- rd_i32(rec, 44L); rop <- 0
        off_bmi <- as.integer(rd_u32(rec, 48L)); cb_bmi <- as.integer(rd_u32(rec, 52L))
        off_bts <- as.integer(rd_u32(rec, 56L)); cb_bts <- as.integer(rd_u32(rec, 60L))
      } else if (itype == 81 && nsize >= 80) {
        cxd <- rd_i32(rec, 72L); cyd <- rd_i32(rec, 76L); rop <- rd_u32(rec, 68L)
        off_bmi <- as.integer(rd_u32(rec, 48L)); cb_bmi <- as.integer(rd_u32(rec, 52L))
        off_bts <- as.integer(rd_u32(rec, 56L)); cb_bts <- as.integer(rd_u32(rec, 60L))
      } else {
        cb_bmi <- 0L; cb_bts <- 0L; cxd <- 0L; cyd <- 0L; rop <- 0
      }

      p1 <- xform_pt(xd, yd)
      p2 <- xform_pt(xd + cxd, yd + cyd)
      rx <- min(p1[1L], p2[1L]); ry <- min(p1[2L], p2[2L])
      rw <- abs(p2[1L] - p1[1L]); rh <- abs(p2[2L] - p1[2L])

      if (cb_bmi > 0L && cb_bts > 0L && off_bmi + cb_bmi <= nsize && off_bts + cb_bts <= nsize) {
        bmp_uri <- dib_to_bmp_data_uri(
          rec[(off_bmi + 1L):(off_bmi + cb_bmi)],
          rec[(off_bts + 1L):(off_bts + cb_bts)]
        )
        if (!is.null(bmp_uri) && rw > 0 && rh > 0) {
          emit_svg(paste0(
            '<image x="', fmt_c(rx), '" y="', fmt_c(ry),
            '" width="', fmt_c(rw), '" height="', fmt_c(rh),
            '" preserveAspectRatio="none" href="', bmp_uri, '"', clip_attr(), ' />'
          ))
        }
      } else if (rw > 0 && rh > 0) {
        # Solid ROP fill (PATCOPY = 0xF00021, BLACKNESS = 0x000042, WHITENESS = 0xFF0062)
        rop_col <- if (rop == 66) "#000000" else if (rop == 16711778) "#FFFFFF" else if (rop == 15728673) dc$brush$color else NULL
        if (!is.null(rop_col) && !identical(rop_col, "none")) {
          emit_svg(paste0(
            '<rect x="', fmt_c(rx), '" y="', fmt_c(ry),
            '" width="', fmt_c(rw), '" height="', fmt_c(rh),
            '" fill="', rop_col, '" stroke="none"', clip_attr(), ' />'
          ))
        }
      }
      next
    }
  }

  # Fallback for EMF+ documents with no GDI drawing records
  if (length(svg_elems) == 0L && length(comment_chunks) > 0L) {
    for (ck in comment_chunks) {
      emb <- emf_extract_embedded_raster(ck)
      if (!is.null(emb)) return(emb)
    }
    return(NULL)
  }
  if (length(svg_elems) == 0L) return(NULL)

  # Determine viewBox from rclBounds (or fallback to tracked geometry / rclFrame)
  vb_x <- bnd_l; vb_y <- bnd_t
  vb_w <- bnd_r - bnd_l; vb_h <- bnd_b - bnd_t
  if (vb_w <= 0 || vb_h <= 0) {
    if (is.finite(min_x) && is.finite(max_x) && max_x > min_x && max_y > min_y) {
      vb_x <- min_x; vb_y <- min_y
      vb_w <- max_x - min_x; vb_h <- max_y - min_y
    } else if (frm_r > frm_l && frm_b > frm_t) {
      vb_x <- 0; vb_y <- 0
      vb_w <- (frm_r - frm_l) * 0.01 * px_per_mm_x
      vb_h <- (frm_b - frm_t) * 0.01 * px_per_mm_y
    } else {
      vb_x <- 0; vb_y <- 0; vb_w <- 600; vb_h <- 400
    }
  }

  defs_str <- if (length(svg_defs) > 0L) paste0("<defs>", paste(svg_defs, collapse = ""), "</defs>") else ""
  svg_str <- paste0(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="',
    fmt_c(vb_x), ' ', fmt_c(vb_y), ' ', fmt_c(vb_w), ' ', fmt_c(vb_h),
    '" preserveAspectRatio="xMidYMid meet">',
    defs_str,
    paste(svg_elems, collapse = ""),
    '</svg>'
  )
  paste0("data:image/svg+xml;base64,", base64_encode_raw(charToRaw(enc2utf8(svg_str))))
}

#' Encode a file as Base64 data URI
#' @noRd
file_to_data_uri <- function(path, mime = NULL) {
  if (!file.exists(path)) return("")
  ext <- tolower(tools::file_ext(path))
  if (is.null(mime)) {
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
  is_emf <- identical(mime, "image/emf") || ext == "emf" ||
    (length(raw_bytes) >= 44L &&
     identical(raw_bytes[1L:4L], as.raw(c(0x01, 0x00, 0x00, 0x00))) &&
     identical(raw_bytes[41L:44L], as.raw(c(0x20, 0x45, 0x4D, 0x46))))
  if (is_emf) {
    svg_uri <- tryCatch(emf_to_svg_data_uri(raw_bytes), error = function(e) NULL)
    if (!is.null(svg_uri) && nzchar(svg_uri)) return(svg_uri)
  }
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
      if (curPage.scrollHeight <= pageHPx + 24 * pxPerPt) continue;
      var padTop = parseFloat(cs.paddingTop) || 0, padBot = parseFloat(cs.paddingBottom) || 0;
      var maxBodyH = Math.max(120, pageHPx - padTop - padBot + 12 * pxPerPt);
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
        if (overIdx > 0 && overEl.querySelector && overEl.querySelector('img') &&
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
