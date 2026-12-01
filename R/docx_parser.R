# =============================================================================
# word2html - Native Pure Base-R OOXML (.docx) Parser & Word-Exact HTML Renderer
# Zero third-party dependencies: uses only base R + utils::unzip + xml_parser.R
# =============================================================================

# --- Theme & Color Resolution ------------------------------------------------

#' Parse word/theme/theme1.xml for exact theme colors and major/minor fonts
#' @noRd
docx_parse_theme <- function(theme_path) {
  theme <- list(
    colors = list(
      dk1 = "#000000", lt1 = "#FFFFFF",
      dk2 = "#44546A", lt2 = "#E7E6E6",
      accent1 = "#4472C4", accent2 = "#ED7D31",
      accent3 = "#A5A5A5", accent4 = "#FFC000",
      accent5 = "#5B9BD5", accent6 = "#70AD47",
      hlink = "#0563C1", folHlink = "#954F72"
    ),
    fonts = list(
      majorLatin = "Calibri Light",
      minorLatin = "Calibri",
      majorEA    = "Calibri Light",
      minorEA    = "Calibri",
      majorCS    = "Calibri Light",
      minorCS    = "Calibri"
    )
  )
  root <- parse_xml_file(theme_path)
  if (is.null(root)) return(theme)

  clr_scheme <- xml_find_first(root, local = "clrScheme")
  if (!is.null(clr_scheme)) {
    for (ch in xml_children(clr_scheme)) {
      cname <- ch$local
      srgb <- xml_child(ch, local = "srgbClr")
      sys  <- xml_child(ch, local = "sysClr")
      val <- if (!is.null(srgb)) {
        xml_attr(srgb, "val")
      } else if (!is.null(sys)) {
        xml_attr(sys, "lastClr") %||% xml_attr(sys, "val")
      } else {
        NULL
      }
      hex <- normalize_hex_color(val)
      if (!is.null(hex)) theme$colors[[cname]] <- hex
    }
  }

  font_scheme <- xml_find_first(root, local = "fontScheme")
  if (!is.null(font_scheme)) {
    maj <- xml_child(font_scheme, local = "majorFont")
    min <- xml_child(font_scheme, local = "minorFont")
    if (!is.null(maj)) {
      lat <- xml_child(maj, local = "latin")
      ea  <- xml_child(maj, local = "ea")
      cs  <- xml_child(maj, local = "cs")
      if (!is.null(lat) && nzchar(xml_attr(lat, "typeface", ""))) theme$fonts$majorLatin <- xml_attr(lat, "typeface")
      if (!is.null(ea)  && nzchar(xml_attr(ea,  "typeface", ""))) theme$fonts$majorEA    <- xml_attr(ea, "typeface")
      if (!is.null(cs)  && nzchar(xml_attr(cs,  "typeface", ""))) theme$fonts$majorCS    <- xml_attr(cs, "typeface")
    }
    if (!is.null(min)) {
      lat <- xml_child(min, local = "latin")
      ea  <- xml_child(min, local = "ea")
      cs  <- xml_child(min, local = "cs")
      if (!is.null(lat) && nzchar(xml_attr(lat, "typeface", ""))) theme$fonts$minorLatin <- xml_attr(lat, "typeface")
      if (!is.null(ea)  && nzchar(xml_attr(ea,  "typeface", ""))) theme$fonts$minorEA    <- xml_attr(ea, "typeface")
      if (!is.null(cs)  && nzchar(xml_attr(cs,  "typeface", ""))) theme$fonts$minorCS    <- xml_attr(cs, "typeface")
    }
  }
  theme
}

#' Resolve OOXML color (explicit val or themeColor + themeTint/themeShade)
#' @noRd
docx_resolve_color <- function(val = NULL, theme_color = NULL, theme_tint = NULL,
                               theme_shade = NULL, theme = NULL) {
  # Direct hex takes precedence if present and not auto
  hex <- normalize_hex_color(val)
  if (!is.null(hex)) return(hex)

  if (!is.null(theme_color) && nzchar(theme_color) && !is.null(theme)) {
    alias_map <- c(
      text1 = "dk1", background1 = "lt1",
      text2 = "dk2", background2 = "lt2",
      dark1 = "dk1", light1 = "lt1",
      dark2 = "dk2", light2 = "lt2",
      hyperlink = "hlink", followedHyperlink = "folHlink"
    )
    key <- if (theme_color %in% names(alias_map)) alias_map[[theme_color]] else theme_color
    base_hex <- theme$colors[[key]]
    if (!is.null(base_hex)) {
      return(apply_theme_tint_shade(base_hex, tint = theme_tint, shade = theme_shade))
    }
  }
  NULL
}

#' Resolve OOXML shading (<w:shd>) to CSS background hex color
#' @noRd
docx_resolve_shd <- function(shd_node, theme) {
  if (is.null(shd_node)) return(NULL)
  val <- tolower(xml_attr(shd_node, "w:val", "clear"))
  if (val == "nil") return("transparent")

  fill <- docx_resolve_color(
    val         = xml_attr(shd_node, "w:fill"),
    theme_color = xml_attr(shd_node, "w:themeFill"),
    theme_tint  = xml_attr(shd_node, "w:themeFillTint"),
    theme_shade = xml_attr(shd_node, "w:themeFillShade"),
    theme       = theme
  )
  fg <- docx_resolve_color(
    val         = xml_attr(shd_node, "w:color"),
    theme_color = xml_attr(shd_node, "w:themeColor"),
    theme_tint  = xml_attr(shd_node, "w:themeTint"),
    theme_shade = xml_attr(shd_node, "w:themeShade"),
    theme       = theme
  )

  if (val %in% c("clear", "nil")) return(fill)
  if (val == "solid") return(fg %||% fill)
  if (grepl("^pct[0-9]+$", val)) {
    pct <- suppressWarnings(as.numeric(sub("^pct", "", val))) / 100
    if (!is.na(pct)) {
      return(blend_colors(fg %||% "#000000", fill %||% "#FFFFFF", pct))
    }
  }
  fill %||% fg
}

#' Resolve OOXML theme font token (majorHAnsi, minorHAnsi, etc.)
#' @noRd
docx_resolve_theme_font <- function(token, theme) {
  if (is.null(token) || !nzchar(token)) return(NULL)
  switch(
    token,
    majorHAnsi = theme$fonts$majorLatin,
    majorAscii = theme$fonts$majorLatin,
    majorBidi  = theme$fonts$majorCS,
    majorEastAsia = theme$fonts$majorEA,
    minorHAnsi = theme$fonts$minorLatin,
    minorAscii = theme$fonts$minorLatin,
    minorBidi  = theme$fonts$minorCS,
    minorEastAsia = theme$fonts$minorEA,
    NULL
  )
}

# --- Relationships -----------------------------------------------------------

#' Parse an OOXML .rels file into named list keyed by rId
#' @noRd
docx_parse_rels <- function(rels_path) {
  rels <- list()
  root <- parse_xml_file(rels_path)
  if (is.null(root)) return(rels)
  for (ch in xml_children(root, local = "Relationship")) {
    id <- xml_attr(ch, "Id")
    if (!is.null(id) && nzchar(id)) {
      rels[[id]] <- list(
        id          = id,
        type        = xml_attr(ch, "Type", ""),
        target      = xml_attr(ch, "Target", ""),
        target_mode = xml_attr(ch, "TargetMode", "")
      )
    }
  }
  rels
}

# --- Markup Compatibility, Revisions & Recursive Wrapper Unwrapping ----------

#' Check if an mc:Choice (or XML subtree) contains supported renderable content
#' @noRd
docx_mc_has_renderable <- function(node) {
  if (is.null(node)) return(FALSE)
  if (!is.null(xml_find_first(node, local = "blip"))) return(TRUE)
  if (!is.null(xml_find_first(node, local = "txbxContent"))) return(TRUE)
  if (!is.null(xml_find_first(node, local = "imagedata"))) return(TRUE)
  if (!is.null(xml_find_first(node, local = "oMath"))) return(TRUE)
  if (!is.null(xml_find_first(node, local = "oMathPara"))) return(TRUE)
  if (!is.null(xml_find_first(node, local = "tbl"))) return(TRUE)
  t_nodes <- xml_find_all(node, local = "t")
  if (length(t_nodes) > 0L) {
    for (tn in t_nodes) {
      if (nzchar(xml_text(tn))) return(TRUE)
    }
  }
  FALSE
}

#' Resolve <mc:AlternateContent> by selecting either a supported <mc:Choice> OR <mc:Fallback>
#' Never returns both branches (prevents double-rendering of textboxes/shapes/equations).
#' @noRd
docx_resolve_mc <- function(mc_node) {
  if (is.null(mc_node)) return(list())
  choices <- xml_children(mc_node, local = "Choice")
  for (ch in choices) {
    if (docx_mc_has_renderable(ch)) {
      return(xml_children(ch))
    }
  }
  fb <- xml_child(mc_node, local = "Fallback")
  if (!is.null(fb)) {
    return(xml_children(fb))
  }
  if (length(choices) > 0L) return(xml_children(choices[[1L]]))
  list()
}

#' Recursively unwrap structural wrappers and Final-View tracked revisions
#' Transparently unwraps: mc:AlternateContent, w:sdt/w:sdtContent, w:ins, w:moveTo,
#' w:smartTag, w:customXml (and optionally w:fldSimple).
#' Suppresses deleted revision nodes: w:del, w:moveFrom, w:delText, w:delInstrText,
#' w:moveFromRangeStart, w:moveFromRangeEnd.
#' @noRd
docx_unwrap_nodes <- function(nodes, unwrap_fld_simple = FALSE) {
  if (is.null(nodes) || length(nodes) == 0L) return(list())
  out <- list()
  k <- 0L
  skip_tags <- c("del", "moveFrom", "delText", "delInstrText",
                 "moveFromRangeStart", "moveFromRangeEnd")
  for (ch in nodes) {
    if (is.null(ch) || !identical(ch$type, "element")) next
    loc <- ch$local
    if (loc %in% skip_tags) next
    if (loc == "AlternateContent") {
      sub_nodes <- docx_unwrap_nodes(docx_resolve_mc(ch), unwrap_fld_simple = unwrap_fld_simple)
      for (sn in sub_nodes) {
        k <- k + 1L
        out[[k]] <- sn
      }
    } else if (loc == "sdt") {
      sdtc <- xml_child(ch, local = "sdtContent")
      if (!is.null(sdtc)) {
        sub_nodes <- docx_unwrap_nodes(sdtc$children, unwrap_fld_simple = unwrap_fld_simple)
        for (sn in sub_nodes) {
          k <- k + 1L
          out[[k]] <- sn
        }
      }
    } else if (loc %in% c("ins", "moveTo", "smartTag", "customXml")) {
      sub_nodes <- docx_unwrap_nodes(ch$children, unwrap_fld_simple = unwrap_fld_simple)
      for (sn in sub_nodes) {
        k <- k + 1L
        out[[k]] <- sn
      }
    } else if (isTRUE(unwrap_fld_simple) && loc == "fldSimple") {
      sub_nodes <- docx_unwrap_nodes(ch$children, unwrap_fld_simple = unwrap_fld_simple)
      for (sn in sub_nodes) {
        k <- k + 1L
        out[[k]] <- sn
      }
    } else {
      k <- k + 1L
      out[[k]] <- ch
    }
  }
  out
}

#' Check if a table row (<w:tr>) is marked deleted in Track Changes (<w:trPr><w:del/>)
#' @noRd
docx_row_is_deleted <- function(tr_node) {
  if (is.null(tr_node)) return(FALSE)
  trpr <- xml_child(tr_node, local = "trPr")
  if (is.null(trpr)) return(FALSE)
  !is.null(xml_child(trpr, local = "del")) || !is.null(xml_child(trpr, local = "moveFrom"))
}

#' Check if a paragraph (<w:p>) is completely deleted in Final View
#' (paragraph mark <w:pPr><w:rPr><w:del/> and no remaining visible inline content)
#' @noRd
docx_para_is_deleted <- function(p_node) {
  if (is.null(p_node) || !identical(p_node$local, "p")) return(FALSE)
  ppr <- xml_child(p_node, local = "pPr")
  if (is.null(ppr)) return(FALSE)
  rpr <- xml_child(ppr, local = "rPr")
  if (is.null(rpr)) return(FALSE)
  if (is.null(xml_child(rpr, local = "del")) && is.null(xml_child(rpr, local = "moveFrom"))) {
    return(FALSE)
  }
  # If there is still non-deleted visible inline content, keep the paragraph
  inlines <- docx_unwrap_nodes(p_node$children)
  for (ch in inlines) {
    loc <- ch$local
    if (loc %in% c("pPr", "bookmarkStart", "bookmarkEnd", "proofErr", "commentRangeStart",
                   "commentRangeEnd", "permStart", "permEnd")) next
    if (loc %in% c("hyperlink", "fldSimple", "oMath", "oMathPara", "drawing", "pict", "object")) {
      return(FALSE)
    }
    if (loc == "r") {
      r_kids <- docx_unwrap_nodes(ch$children)
      for (rk in r_kids) {
        if (rk$local %in% c("t", "drawing", "pict", "object", "tab", "sym", "br", "cr",
                            "footnoteReference", "endnoteReference", "pgNum",
                            "noBreakHyphen", "oMath", "oMathPara")) {
          if (rk$local != "t" || nzchar(xml_text(rk))) return(FALSE)
        }
      }
    }
  }
  TRUE
}

# --- Property Parsers (rPr, pPr, Borders, Table Props, Section Props) --------

#' Parse an OOXML boolean toggle element (<w:b/>, <w:b w:val="0"/>, etc.)
#' @noRd
docx_parse_bool <- function(node) {
  if (is.null(node)) return(NULL)
  v <- xml_attr(node, "w:val")
  if (is.null(v) || !nzchar(v)) return(TRUE)
  !(tolower(v) %in% c("0", "false", "off", "none"))
}

#' Parse a single border element (<w:top>, <w:bottom>, <w:left>, etc.)
#' @noRd
docx_parse_border_el <- function(node, theme) {
  if (is.null(node)) return(NULL)
  val <- xml_attr(node, "w:val")
  if (is.null(val)) return(NULL)
  sz  <- eighthpt_to_pt(xml_attr(node, "w:sz"))
  col <- docx_resolve_color(
    val         = xml_attr(node, "w:color"),
    theme_color = xml_attr(node, "w:themeColor"),
    theme_tint  = xml_attr(node, "w:themeTint"),
    theme_shade = xml_attr(node, "w:themeShade"),
    theme       = theme
  )
  sp <- suppressWarnings(as.numeric(xml_attr(node, "w:space")))
  list(
    val      = val,
    width_pt = sz,
    color    = col,
    space_pt = if (length(sp) == 1L && !is.na(sp)) sp else NULL,
    css      = word_border_to_css(val, sz, col)
  )
}

#' Parse a border group (<w:pBdr>, <w:tblBorders>, <w:tcBorders>, <w:pgBorders>)
#' @noRd
docx_parse_borders <- function(bdr_node, theme) {
  if (is.null(bdr_node)) return(NULL)
  sides <- c("top", "bottom", "left", "right", "start", "end",
             "insideH", "insideV", "between", "tl2br", "tr2bl")
  out <- list()
  for (s in sides) {
    ch <- xml_child(bdr_node, local = s)
    if (!is.null(ch)) {
      key <- if (s == "start") "left" else if (s == "end") "right" else s
      out[[key]] <- docx_parse_border_el(ch, theme)
    }
  }
  if (length(out) == 0L) NULL else out
}

#' Parse OOXML run properties (<w:rPr>)
#' @noRd
docx_parse_rpr <- function(rpr_node, theme) {
  if (is.null(rpr_node)) return(list())
  res <- list()

  rstyle <- xml_child(rpr_node, local = "rStyle")
  if (!is.null(rstyle)) res$rStyle <- xml_attr(rstyle, "w:val")

  rfonts <- xml_child(rpr_node, local = "rFonts")
  if (!is.null(rfonts)) {
    f <- xml_attr(rfonts, "w:ascii") %||%
      xml_attr(rfonts, "w:hAnsi") %||%
      docx_resolve_theme_font(xml_attr(rfonts, "w:asciiTheme"), theme) %||%
      docx_resolve_theme_font(xml_attr(rfonts, "w:hAnsiTheme"), theme) %||%
      xml_attr(rfonts, "w:cs") %||%
      xml_attr(rfonts, "w:eastAsia")
    if (!is.null(f) && nzchar(f)) res$font <- f
  }

  sz <- xml_child(rpr_node, local = "sz")
  if (!is.null(sz)) {
    pt <- halfpt_to_pt(xml_attr(sz, "w:val"))
    if (!is.null(pt)) res$size_pt <- pt
  }

  b <- xml_child(rpr_node, local = "b")
  if (!is.null(b)) res$bold <- docx_parse_bool(b)

  it <- xml_child(rpr_node, local = "i")
  if (!is.null(it)) res$italic <- docx_parse_bool(it)

  u <- xml_child(rpr_node, local = "u")
  if (!is.null(u)) {
    uval <- xml_attr(u, "w:val", "single")
    res$underline <- uval
    ucol <- docx_resolve_color(
      val         = xml_attr(u, "w:color"),
      theme_color = xml_attr(u, "w:themeColor"),
      theme_tint  = xml_attr(u, "w:themeTint"),
      theme_shade = xml_attr(u, "w:themeShade"),
      theme       = theme
    )
    if (!is.null(ucol)) res$underline_color <- ucol
  }

  st <- xml_child(rpr_node, local = "strike")
  if (!is.null(st)) res$strike <- docx_parse_bool(st)

  dst <- xml_child(rpr_node, local = "dstrike")
  if (!is.null(dst)) res$dstrike <- docx_parse_bool(dst)

  va <- xml_child(rpr_node, local = "vertAlign")
  if (!is.null(va)) res$vertAlign <- xml_attr(va, "w:val")

  caps <- xml_child(rpr_node, local = "caps")
  if (!is.null(caps)) res$caps <- docx_parse_bool(caps)

  scaps <- xml_child(rpr_node, local = "smallCaps")
  if (!is.null(scaps)) res$smallCaps <- docx_parse_bool(scaps)

  van <- xml_child(rpr_node, local = "vanish")
  if (!is.null(van)) res$vanish <- docx_parse_bool(van)

  col_node <- xml_child(rpr_node, local = "color")
  if (!is.null(col_node)) {
    col <- docx_resolve_color(
      val         = xml_attr(col_node, "w:val"),
      theme_color = xml_attr(col_node, "w:themeColor"),
      theme_tint  = xml_attr(col_node, "w:themeTint"),
      theme_shade = xml_attr(col_node, "w:themeShade"),
      theme       = theme
    )
    if (!is.null(col)) res$color <- col
  }

  hl <- xml_child(rpr_node, local = "highlight")
  if (!is.null(hl)) {
    hval <- xml_attr(hl, "w:val")
    if (identical(tolower(hval %||% ""), "none")) {
      res$highlight <- "transparent"
    } else {
      hcol <- word_highlight_color(hval)
      if (!is.null(hcol)) res$highlight <- hcol
    }
  }

  shd <- xml_child(rpr_node, local = "shd")
  if (!is.null(shd)) {
    bg <- docx_resolve_shd(shd, theme)
    if (!is.null(bg)) res$bg <- bg
  }

  bdr <- xml_child(rpr_node, local = "bdr")
  if (!is.null(bdr)) {
    res$border <- docx_parse_border_el(bdr, theme)
  }

  sp <- xml_child(rpr_node, local = "spacing")
  if (!is.null(sp)) {
    pt <- twips_to_pt(xml_attr(sp, "w:val"))
    if (!is.null(pt)) res$letter_spacing_pt <- pt
  }

  pos <- xml_child(rpr_node, local = "position")
  if (!is.null(pos)) {
    pt <- halfpt_to_pt(xml_attr(pos, "w:val"))
    if (!is.null(pt)) res$position_pt <- pt
  }

  rtl <- xml_child(rpr_node, local = "rtl")
  if (!is.null(rtl)) res$rtl <- docx_parse_bool(rtl)

  w_scale <- xml_child(rpr_node, local = "w")
  if (!is.null(w_scale)) {
    wv <- suppressWarnings(as.numeric(xml_attr(w_scale, "w:val")))
    if (length(wv) == 1L && !is.na(wv) && wv > 0) {
      res$char_scale_pct <- wv
    }
  }

  res
}

#' Parse OOXML paragraph properties (<w:pPr>)
#' @noRd
docx_parse_ppr <- function(ppr_node, theme) {
  if (is.null(ppr_node)) return(list())
  res <- list()

  ps <- xml_child(ppr_node, local = "pStyle")
  if (!is.null(ps)) res$pStyle <- xml_attr(ps, "w:val")

  jc <- xml_child(ppr_node, local = "jc")
  if (!is.null(jc)) {
    v <- tolower(xml_attr(jc, "w:val", ""))
    res$align <- switch(
      v,
      left = "left", start = "left",
      center = "center",
      right = "right", end = "right",
      both = "justify", distribute = "justify",
      NULL
    )
  }

  ind <- xml_child(ppr_node, local = "ind")
  if (!is.null(ind)) {
    lf <- twips_to_pt(xml_attr(ind, "w:left") %||% xml_attr(ind, "w:start"))
    rt <- twips_to_pt(xml_attr(ind, "w:right") %||% xml_attr(ind, "w:end"))
    fl <- twips_to_pt(xml_attr(ind, "w:firstLine"))
    hg <- twips_to_pt(xml_attr(ind, "w:hanging"))
    if (!is.null(lf)) res$indent_left_pt <- lf
    if (!is.null(rt)) res$indent_right_pt <- rt
    if (!is.null(fl)) {
      res$indent_first_pt <- fl
      res$indent_hanging_pt <- 0
    }
    if (!is.null(hg)) {
      res$indent_hanging_pt <- hg
      res$indent_first_pt <- -hg
    }
  }

  sp <- xml_child(ppr_node, local = "spacing")
  if (!is.null(sp)) {
    bef <- twips_to_pt(xml_attr(sp, "w:before"))
    aft <- twips_to_pt(xml_attr(sp, "w:after"))
    ln  <- suppressWarnings(as.numeric(xml_attr(sp, "w:line")))
    lr  <- tolower(xml_attr(sp, "w:lineRule", "auto"))
    if (!is.null(bef)) res$space_before_pt <- bef
    if (!is.null(aft)) res$space_after_pt  <- aft
    if (length(ln) == 1L && !is.na(ln)) {
      res$line_val  <- ln
      res$line_rule <- lr
    }
  }

  pbdr <- xml_child(ppr_node, local = "pBdr")
  if (!is.null(pbdr)) res$borders <- docx_parse_borders(pbdr, theme)

  shd <- xml_child(ppr_node, local = "shd")
  if (!is.null(shd)) {
    bg <- docx_resolve_shd(shd, theme)
    if (!is.null(bg)) res$bg <- bg
  }

  numpr <- xml_child(ppr_node, local = "numPr")
  if (!is.null(numpr)) {
    nid  <- xml_child(numpr, local = "numId")
    ilvl <- xml_child(numpr, local = "ilvl")
    if (!is.null(nid))  res$numId <- xml_attr(nid, "w:val")
    if (!is.null(ilvl)) res$ilvl  <- as.integer(xml_attr(ilvl, "w:val", "0"))
  }

  tabs_node <- xml_child(ppr_node, local = "tabs")
  if (!is.null(tabs_node)) {
    tabs <- list()
    cleared_tabs <- numeric(0L)
    for (tb in xml_children(tabs_node, local = "tab")) {
      pos <- twips_to_pt(xml_attr(tb, "w:pos"))
      val <- xml_attr(tb, "w:val", "left")
      ldr <- xml_attr(tb, "w:leader", "none")
      if (!is.null(pos)) {
        if (identical(tolower(val), "clear")) {
          cleared_tabs <- c(cleared_tabs, pos)
        } else {
          tabs[[length(tabs) + 1L]] <- list(pos_pt = pos, align = val, leader = ldr)
        }
      }
    }
    if (length(tabs) > 0L) res$tabs <- tabs
    if (length(cleared_tabs) > 0L) res$cleared_tabs <- cleared_tabs
  }

  bidi <- xml_child(ppr_node, local = "bidi")
  if (!is.null(bidi)) res$bidi <- docx_parse_bool(bidi)

  pbb <- xml_child(ppr_node, local = "pageBreakBefore")
  if (!is.null(pbb)) res$page_break_before <- docx_parse_bool(pbb)

  kn <- xml_child(ppr_node, local = "keepNext")
  if (!is.null(kn)) res$keep_next <- docx_parse_bool(kn)

  kl <- xml_child(ppr_node, local = "keepLines")
  if (!is.null(kl)) res$keep_lines <- docx_parse_bool(kl)

  cs <- xml_child(ppr_node, local = "contextualSpacing")
  if (!is.null(cs)) res$contextual_spacing <- docx_parse_bool(cs)

  ol <- xml_child(ppr_node, local = "outlineLvl")
  if (!is.null(ol)) res$outline_lvl <- suppressWarnings(as.integer(xml_attr(ol, "w:val")))

  # Paragraph-level rPr (default run properties for paragraph mark)
  rpr <- xml_child(ppr_node, local = "rPr")
  if (!is.null(rpr)) res$rPr <- docx_parse_rpr(rpr, theme)

  res
}

#' Parse cell/table margin element (<w:tblCellMar> or <w:tcMar>)
#' @noRd
docx_parse_margins_el <- function(mar_node) {
  if (is.null(mar_node)) return(NULL)
  out <- list()
  for (s in c("top", "bottom", "left", "right", "start", "end")) {
    ch <- xml_child(mar_node, local = s)
    if (!is.null(ch)) {
      w <- twips_to_pt(xml_attr(ch, "w:w"))
      if (!is.null(w)) {
        key <- if (s == "start") "left" else if (s == "end") "right" else s
        out[[key]] <- w
      }
    }
  }
  if (length(out) == 0L) NULL else out
}

#' Parse width element (<w:tblW>, <w:tcW>, <w:tblInd>)
#' @noRd
docx_parse_width <- function(w_node) {
  if (is.null(w_node)) return(NULL)
  val <- suppressWarnings(as.numeric(xml_attr(w_node, "w:w")))
  typ <- tolower(xml_attr(w_node, "w:type", "dxa"))
  if (typ == "auto") return(list(value = NULL, unit = "auto", css = "auto"))
  if (length(val) == 0L || is.na(val)) return(NULL)
  if (typ == "dxa") {
    if (val <= 0) return(list(value = NULL, unit = "auto", css = "auto"))
    return(list(value = val / 20, unit = "pt", css = fmt_pt(val / 20)))
  }
  if (typ == "pct") {
    if (val <= 0) return(list(value = NULL, unit = "auto", css = "auto"))
    return(list(value = val / 50, unit = "%",  css = paste0(fmt_num(val / 50, 2L), "%")))
  }
  NULL
}

#' Parse table properties (<w:tblPr>)
#' @noRd
docx_parse_tblpr <- function(tblpr_node, theme) {
  if (is.null(tblpr_node)) return(list())
  res <- list()

  ts <- xml_child(tblpr_node, local = "tblStyle")
  if (!is.null(ts)) res$tblStyle <- xml_attr(ts, "w:val")

  tw <- xml_child(tblpr_node, local = "tblW")
  if (!is.null(tw)) res$width <- docx_parse_width(tw)

  jc <- xml_child(tblpr_node, local = "jc")
  if (!is.null(jc)) {
    v <- tolower(xml_attr(jc, "w:val", "left"))
    res$align <- if (v %in% c("left", "start")) "left" else if (v %in% c("right", "end")) "right" else if (v == "center") "center" else "left"
  }

  ind <- xml_child(tblpr_node, local = "tblInd")
  if (!is.null(ind)) {
    typ <- tolower(xml_attr(ind, "w:type", "dxa"))
    if (typ %in% c("dxa", "")) {
      pt <- twips_to_pt(xml_attr(ind, "w:w"))
      if (!is.null(pt)) res$indent_pt <- pt
    }
  }

  lay <- xml_child(tblpr_node, local = "tblLayout")
  if (!is.null(lay)) res$layout <- tolower(xml_attr(lay, "w:type", "autofit"))

  bdr <- xml_child(tblpr_node, local = "tblBorders")
  if (!is.null(bdr)) res$borders <- docx_parse_borders(bdr, theme)

  cm <- xml_child(tblpr_node, local = "tblCellMar")
  if (!is.null(cm)) res$cell_margins <- docx_parse_margins_el(cm)

  cs <- xml_child(tblpr_node, local = "tblCellSpacing")
  if (!is.null(cs)) {
    w <- docx_parse_width(cs)
    if (!is.null(w) && identical(w$unit, "pt")) res$cell_spacing_pt <- w$value
  }

  shd <- xml_child(tblpr_node, local = "shd")
  if (!is.null(shd)) res$bg <- docx_resolve_shd(shd, theme)

  lk <- xml_child(tblpr_node, local = "tblLook")
  if (!is.null(lk)) {
    # Support both explicit OOXML attributes and legacy hex bitmask w:val
    bitmask <- suppressWarnings(strtoi(xml_attr(lk, "w:val", "0"), 16L))
    if (is.na(bitmask)) bitmask <- 0L
    parse_flag <- function(attr_nm, mask) {
      a <- xml_attr(lk, attr_nm)
      if (!is.null(a)) return(a %in% c("1", "true"))
      bitwAnd(bitmask, mask) != 0L
    }
    res$look <- list(
      firstRow    = parse_flag("w:firstRow",    0x0020L),
      lastRow     = parse_flag("w:lastRow",     0x0040L),
      firstColumn = parse_flag("w:firstColumn", 0x0080L),
      lastColumn  = parse_flag("w:lastColumn",  0x0100L),
      noHBand     = parse_flag("w:noHBand",     0x0200L),
      noVBand     = parse_flag("w:noVBand",     0x0400L)
    )
  }
  res
}

#' Parse table cell properties (<w:tcPr>)
#' @noRd
docx_parse_tcpr <- function(tcpr_node, theme) {
  if (is.null(tcpr_node)) return(list())
  res <- list()

  w <- xml_child(tcpr_node, local = "tcW")
  if (!is.null(w)) res$width <- docx_parse_width(w)

  gs <- xml_child(tcpr_node, local = "gridSpan")
  if (!is.null(gs)) res$gridSpan <- max(1L, as.integer(xml_attr(gs, "w:val", "1")))

  vm <- xml_child(tcpr_node, local = "vMerge")
  if (!is.null(vm)) {
    v <- tolower(xml_attr(vm, "w:val", "continue"))
    res$vMerge <- if (v == "restart") "restart" else "continue"
  }

  bdr <- xml_child(tcpr_node, local = "tcBorders")
  if (!is.null(bdr)) res$borders <- docx_parse_borders(bdr, theme)

  shd <- xml_child(tcpr_node, local = "shd")
  if (!is.null(shd)) res$bg <- docx_resolve_shd(shd, theme)

  mar <- xml_child(tcpr_node, local = "tcMar")
  if (!is.null(mar)) res$margins <- docx_parse_margins_el(mar)

  va <- xml_child(tcpr_node, local = "vAlign")
  if (!is.null(va)) {
    v <- tolower(xml_attr(va, "w:val", "top"))
    res$vAlign <- switch(v, top = "top", center = "middle", bottom = "bottom", "top")
  }

  nw <- xml_child(tcpr_node, local = "noWrap")
  if (!is.null(nw)) res$noWrap <- docx_parse_bool(nw)

  td <- xml_child(tcpr_node, local = "textDirection")
  if (!is.null(td)) res$textDirection <- xml_attr(td, "w:val")

  res
}

#' Parse section properties (<w:sectPr>) -> exact Word page size, margins, headers/footers
#' @noRd
docx_parse_sectpr <- function(sect_node, theme) {
  # Word defaults: US Letter (8.5in x 11in = 612pt x 792pt), 1in (72pt) margins
  sec <- list(
    break_type      = "nextPage",
    width_pt        = 612,
    height_pt       = 792,
    orientation     = "portrait",
    has_explicit_pgsz = FALSE,
    margin_top_pt   = 72,
    margin_right_pt = 72,
    margin_bottom_pt = 72,
    margin_left_pt  = 72,
    header_pt       = 36,
    footer_pt       = 36,
    gutter_pt       = 0,
    cols            = 1L,
    col_space_pt    = 36,
    col_sep         = FALSE,
    title_pg        = FALSE,
    headers         = list(),
    footers         = list(),
    page_borders    = NULL
  )
  if (is.null(sect_node)) return(sec)

  st_type <- xml_child(sect_node, local = "type")
  if (!is.null(st_type)) {
    tv <- xml_attr(st_type, "w:val")
    if (!is.null(tv) && nzchar(tv)) sec$break_type <- tv
  }

  pgsz <- xml_child(sect_node, local = "pgSz")
  if (!is.null(pgsz)) {
    sec$has_explicit_pgsz <- TRUE
    w <- twips_to_pt(xml_attr(pgsz, "w:w"))
    h <- twips_to_pt(xml_attr(pgsz, "w:h"))
    orient_attr <- xml_attr(pgsz, "w:orient")
    if (!is.null(w)) sec$width_pt <- w
    if (!is.null(h)) sec$height_pt <- h
    if (!is.null(orient_attr) && nzchar(orient_attr)) {
      sec$orientation <- tolower(orient_attr)
      if (sec$orientation == "landscape" && sec$width_pt < sec$height_pt) {
        tmp <- sec$width_pt
        sec$width_pt <- sec$height_pt
        sec$height_pt <- tmp
      }
    } else {
      sec$orientation <- if (sec$width_pt > sec$height_pt) "landscape" else "portrait"
    }
  }

  pgmar <- xml_child(sect_node, local = "pgMar")
  if (!is.null(pgmar)) {
    sec$margin_top_pt    <- twips_to_pt(xml_attr(pgmar, "w:top"))    %||% sec$margin_top_pt
    sec$margin_right_pt  <- twips_to_pt(xml_attr(pgmar, "w:right"))  %||% sec$margin_right_pt
    sec$margin_bottom_pt <- twips_to_pt(xml_attr(pgmar, "w:bottom")) %||% sec$margin_bottom_pt
    sec$margin_left_pt   <- twips_to_pt(xml_attr(pgmar, "w:left"))   %||% sec$margin_left_pt
    sec$header_pt        <- twips_to_pt(xml_attr(pgmar, "w:header")) %||% sec$header_pt
    sec$footer_pt        <- twips_to_pt(xml_attr(pgmar, "w:footer")) %||% sec$footer_pt
    sec$gutter_pt        <- twips_to_pt(xml_attr(pgmar, "w:gutter")) %||% 0
  }

  cols <- xml_child(sect_node, local = "cols")
  if (!is.null(cols)) {
    num <- suppressWarnings(as.integer(xml_attr(cols, "w:num", "1")))
    if (!is.na(num) && num >= 1L) sec$cols <- num
    sp <- twips_to_pt(xml_attr(cols, "w:space"))
    if (!is.null(sp)) sec$col_space_pt <- sp
    sep <- xml_attr(cols, "w:sep")
    if (!is.null(sep) && sep %in% c("1", "true")) sec$col_sep <- TRUE
  }

  tp <- xml_child(sect_node, local = "titlePg")
  if (!is.null(tp)) sec$title_pg <- docx_parse_bool(tp)

  pb <- xml_child(sect_node, local = "pgBorders")
  if (!is.null(pb)) sec$page_borders <- docx_parse_borders(pb, theme)

  for (hr in xml_children(sect_node, local = "headerReference")) {
    typ <- xml_attr(hr, "w:type", "default")
    rid <- xml_attr(hr, "r:id")
    if (!is.null(rid)) sec$headers[[typ]] <- rid
  }
  for (fr in xml_children(sect_node, local = "footerReference")) {
    typ <- xml_attr(fr, "w:type", "default")
    rid <- xml_attr(fr, "r:id")
    if (!is.null(rid)) sec$footers[[typ]] <- rid
  }
  sec
}

# --- Styles & Inheritance Resolution -----------------------------------------

#' Parse word/styles.xml with docDefaults and full basedOn inheritance
#' @noRd
docx_parse_styles <- function(styles_path, theme) {
  store <- list(
    doc_rPr = list(
      font    = theme$fonts$minorLatin %||% "Calibri",
      size_pt = 11,
      color   = "#000000"
    ),
    doc_pPr = list(
      align           = "left",
      space_before_pt = 0,
      space_after_pt  = 0,
      line_val        = 240,  # OOXML spec default: single spacing (1.0x), 0pt after unless declared in docDefaults
      line_rule       = "auto"
    ),
    raw     = list(),
    default_p_id = NULL,
    default_r_id = NULL,
    default_tbl_id = NULL
  )

  root <- parse_xml_file(styles_path)
  if (is.null(root)) return(store)

  dd <- xml_child(root, local = "docDefaults")
  if (!is.null(dd)) {
    rdef <- xml_child(dd, local = "rPrDefault")
    if (!is.null(rdef)) {
      rpr <- xml_child(rdef, local = "rPr")
      if (!is.null(rpr)) store$doc_rPr <- merge_props(store$doc_rPr, docx_parse_rpr(rpr, theme))
    }
    pdef <- xml_child(dd, local = "pPrDefault")
    if (!is.null(pdef)) {
      ppr <- xml_child(pdef, local = "pPr")
      if (!is.null(ppr)) store$doc_pPr <- merge_props(store$doc_pPr, docx_parse_ppr(ppr, theme))
    }
  }

  for (st in xml_children(root, local = "style")) {
    sid  <- xml_attr(st, "w:styleId")
    typ  <- tolower(xml_attr(st, "w:type", "paragraph"))
    dflt <- xml_attr(st, "w:default", "0") %in% c("1", "true")
    if (is.null(sid) || !nzchar(sid)) next

    nm_node <- xml_child(st, local = "name")
    bo_node <- xml_child(st, local = "basedOn")

    cond_styles <- list()
    for (tsp in xml_children(st, local = "tblStylePr")) {
      ctyp <- xml_attr(tsp, "w:type")
      if (!is.null(ctyp)) {
        cond_styles[[ctyp]] <- list(
          pPr   = docx_parse_ppr(xml_child(tsp, local = "pPr"), theme),
          rPr   = docx_parse_rpr(xml_child(tsp, local = "rPr"), theme),
          tblPr = docx_parse_tblpr(xml_child(tsp, local = "tblPr"), theme),
          tcPr  = docx_parse_tcpr(xml_child(tsp, local = "tcPr"), theme)
        )
      }
    }

    store$raw[[sid]] <- list(
      id          = sid,
      type        = typ,
      name        = if (!is.null(nm_node)) xml_attr(nm_node, "w:val", sid) else sid,
      basedOn     = if (!is.null(bo_node)) xml_attr(bo_node, "w:val") else NULL,
      pPr         = docx_parse_ppr(xml_child(st, local = "pPr"), theme),
      rPr         = docx_parse_rpr(xml_child(st, local = "rPr"), theme),
      tblPr       = docx_parse_tblpr(xml_child(st, local = "tblPr"), theme),
      tcPr        = docx_parse_tcpr(xml_child(st, local = "tcPr"), theme),
      tblStylePr  = cond_styles
    )
    if (dflt) {
      if (typ == "paragraph") store$default_p_id   <- sid
      if (typ == "character") store$default_r_id   <- sid
      if (typ == "table")     store$default_tbl_id <- sid
    }
  }
  store
}

#' Merge OOXML tab stops across style inheritance & direct paragraph overrides
#' Removes any inherited tab stop within 1pt of a <w:tab w:val="clear"/> position.
#' @noRd
docx_merge_tabs <- function(base_tabs, override_tabs = NULL, cleared_pos = NULL) {
  res <- if (is.null(base_tabs)) list() else base_tabs
  if (!is.null(cleared_pos) && length(cleared_pos) > 0L && length(res) > 0L) {
    keep <- vapply(res, function(tb) {
      p <- suppressWarnings(as.numeric(tb$pos_pt %||% NA_real_))
      if (is.na(p)) return(FALSE)
      all(abs(p - cleared_pos) > 1.0)
    }, logical(1L))
    res <- res[keep]
  }
  if (!is.null(override_tabs) && length(override_tabs) > 0L) {
    for (nt in override_tabs) {
      np <- suppressWarnings(as.numeric(nt$pos_pt %||% NA_real_))
      if (is.na(np)) next
      if (length(res) > 0L) {
        keep <- vapply(res, function(tb) {
          p <- suppressWarnings(as.numeric(tb$pos_pt %||% -9999))
          is.na(p) || abs(p - np) > 1.0
        }, logical(1L))
        res <- res[keep]
      }
      res[[length(res) + 1L]] <- nt
    }
  }
  if (length(res) == 0L) NULL else res
}

#' Compare two resolved paragraph border sets for <w:pBdr><w:between> merging
#' @noRd
docx_borders_equal <- function(b1, b2) {
  if (is.null(b1) || is.null(b2)) return(FALSE)
  if (is.null(b1$between) || is.null(b2$between)) return(FALSE)
  get_css <- function(b, s) {
    el <- b[[s]]
    if (is.null(el) || is.null(el$css)) "" else el$css
  }
  has_vis <- FALSE
  for (s in c("top", "bottom", "left", "right")) {
    c1 <- get_css(b1, s)
    c2 <- get_css(b2, s)
    if (!identical(c1, c2)) return(FALSE)
    if (nzchar(c1) && !identical(c1, "none")) has_vis <- TRUE
  }
  if (!identical(get_css(b1, "between"), get_css(b2, "between"))) return(FALSE)
  has_vis
}

#' Compute effective resolved paragraph borders for a <w:p> node (for pBdr/between lookahead)
#' @noRd
docx_para_eff_borders <- function(p_node, ctx, table_ppr = list()) {
  if (is.null(p_node) || !identical(p_node$local, "p")) return(NULL)
  ppr_node <- xml_child(p_node, local = "pPr")
  direct_ps <- if (!is.null(ppr_node)) {
    ps <- xml_child(ppr_node, local = "pStyle")
    if (!is.null(ps)) xml_attr(ps, "w:val") else NULL
  } else NULL
  direct_bdr <- if (!is.null(ppr_node)) {
    pbdr <- xml_child(ppr_node, local = "pBdr")
    if (!is.null(pbdr)) docx_parse_borders(pbdr, ctx$theme) else NULL
  } else NULL
  style_id <- direct_ps %||% ctx$styles$default_p_id
  st_bdr <- docx_resolve_style(ctx$styles, style_id)$pPr$borders
  bdr <- merge_props(ctx$styles$doc_pPr$borders, st_bdr)
  if (length(table_ppr) > 0L && !is.null(table_ppr$borders)) {
    bdr <- merge_props(bdr, table_ppr$borders)
  }
  if (!is.null(direct_bdr)) bdr <- merge_props(bdr, direct_bdr)
  if (length(bdr) == 0L) NULL else bdr
}

#' Resolve style inheritance chain (base -> child)
#' @noRd
docx_resolve_style <- function(styles, style_id, visited = character(0L)) {
  if (is.null(style_id) || !nzchar(style_id) || !(style_id %in% names(styles$raw))) {
    return(list(pPr = list(), rPr = list(), tblPr = list(), tcPr = list(), tblStylePr = list(), name = NULL))
  }
  if (style_id %in% visited) {
    return(list(pPr = list(), rPr = list(), tblPr = list(), tcPr = list(), tblStylePr = list(), name = NULL))
  }
  st <- styles$raw[[style_id]]
  parent <- if (!is.null(st$basedOn)) {
    docx_resolve_style(styles, st$basedOn, c(visited, style_id))
  } else {
    list(pPr = list(), rPr = list(), tblPr = list(), tcPr = list(), tblStylePr = list())
  }
  merged_pPr <- merge_props(parent$pPr, st$pPr)
  merged_pPr$tabs <- docx_merge_tabs(parent$pPr$tabs, st$pPr$tabs, st$pPr$cleared_tabs)
  # Track cleared positions not subsequently re-added by child style
  cl <- unique(c(parent$pPr$cleared_tabs, st$pPr$cleared_tabs))
  if (length(cl) > 0L && !is.null(st$pPr$tabs) && length(st$pPr$tabs) > 0L) {
    added_pos <- vapply(st$pPr$tabs, function(tb) as.numeric(tb$pos_pt %||% NA_real_), numeric(1L))
    added_pos <- added_pos[!is.na(added_pos)]
    if (length(added_pos) > 0L) {
      cl <- cl[vapply(cl, function(p) all(abs(p - added_pos) > 1.0), logical(1L))]
    }
  }
  merged_pPr$cleared_tabs <- if (length(cl) > 0L) cl else NULL

  list(
    id         = st$id,
    name       = st$name,
    type       = st$type,
    pPr        = merged_pPr,
    rPr        = merge_props(parent$rPr, st$rPr),
    tblPr      = merge_props(parent$tblPr, st$tblPr),
    tcPr       = merge_props(parent$tcPr, st$tcPr),
    tblStylePr = merge_props(parent$tblStylePr, st$tblStylePr)
  )
}

# --- Numbering & Multi-level Lists -------------------------------------------

#' Parse word/numbering.xml
#' @noRd
docx_parse_numbering <- function(num_path, theme) {
  res <- list(abstract = list(), nums = list())
  root <- parse_xml_file(num_path)
  if (is.null(root)) return(res)

  parse_lvl <- function(lvl_node) {
    ilvl <- xml_attr(lvl_node, "w:ilvl", "0")
    st   <- xml_child(lvl_node, local = "start")
    nf   <- xml_child(lvl_node, local = "numFmt")
    lt   <- xml_child(lvl_node, local = "lvlText")
    sf   <- xml_child(lvl_node, local = "suff")
    jc   <- xml_child(lvl_node, local = "lvlJc")
    list(
      ilvl    = as.integer(ilvl),
      start   = if (!is.null(st)) as.integer(xml_attr(st, "w:val", "1")) else 1L,
      numFmt  = if (!is.null(nf)) xml_attr(nf, "w:val", "decimal") else "decimal",
      lvlText = if (!is.null(lt)) xml_attr(lt, "w:val", "%1.") else "%1.",
      suff    = if (!is.null(sf)) xml_attr(sf, "w:val", "tab") else "tab",
      jc      = if (!is.null(jc)) xml_attr(jc, "w:val", "left") else "left",
      pPr     = docx_parse_ppr(xml_child(lvl_node, local = "pPr"), theme),
      rPr     = docx_parse_rpr(xml_child(lvl_node, local = "rPr"), theme)
    )
  }

  for (an in xml_children(root, local = "abstractNum")) {
    aid <- xml_attr(an, "w:abstractNumId")
    if (is.null(aid)) next
    lvls <- list()
    for (lv in xml_children(an, local = "lvl")) {
      parsed <- parse_lvl(lv)
      lvls[[as.character(parsed$ilvl)]] <- parsed
    }
    res$abstract[[aid]] <- lvls
  }

  for (nm in xml_children(root, local = "num")) {
    nid <- xml_attr(nm, "w:numId")
    aid_node <- xml_child(nm, local = "abstractNumId")
    if (is.null(nid) || is.null(aid_node)) next
    aid <- xml_attr(aid_node, "w:val")
    overrides <- list()
    for (ov in xml_children(nm, local = "lvlOverride")) {
      oilvl <- xml_attr(ov, "w:ilvl", "0")
      so <- xml_child(ov, local = "startOverride")
      lv <- xml_child(ov, local = "lvl")
      overrides[[oilvl]] <- list(
        start = if (!is.null(so)) as.integer(xml_attr(so, "w:val")) else NULL,
        lvl   = if (!is.null(lv)) parse_lvl(lv) else NULL
      )
    }
    res$nums[[nid]] <- list(abstractNumId = aid, overrides = overrides)
  }
  res
}

#' Compute next list marker text & level formatting for (numId, ilvl)
#' @noRd
docx_next_list_marker <- function(ctx, num_id, ilvl) {
  if (is.null(num_id) || identical(as.character(num_id), "0")) return(NULL)
  nid <- as.character(num_id)
  lvl_key <- as.character(ilvl %||% 0L)
  num_def <- ctx$numbering$nums[[nid]]
  if (is.null(num_def)) return(NULL)
  abs_lvls <- ctx$numbering$abstract[[num_def$abstractNumId]]
  if (is.null(abs_lvls)) return(NULL)

  lvl <- abs_lvls[[lvl_key]]
  ov  <- num_def$overrides[[lvl_key]]
  if (!is.null(ov) && !is.null(ov$lvl)) lvl <- ov$lvl
  if (is.null(lvl)) return(NULL)

  start_val <- if (!is.null(ov) && !is.null(ov$start)) ov$start else lvl$start

  # Initialize counter array for this numId
  if (is.null(ctx$list_counters[[nid]])) {
    ctx$list_counters[[nid]] <- list()
  }
  cur <- ctx$list_counters[[nid]][[lvl_key]]
  if (is.null(cur)) {
    cur <- start_val
  } else {
    cur <- cur + 1L
  }
  ctx$list_counters[[nid]][[lvl_key]] <- cur
  # Reset deeper levels when shallower level increments
  for (d in seq_len(8L)) {
    if (d > as.integer(lvl_key)) {
      ctx$list_counters[[nid]][[as.character(d)]] <- NULL
    }
  }

  # Build display string from lvlText (substituting %1..%9)
  txt <- lvl$lvlText %||% ""
  if (tolower(lvl$numFmt) == "bullet") {
    txt <- map_symbol_char(txt, font = lvl$rPr$font)
    if (!nzchar(txt)) txt <- "\u2022"
  } else {
    for (k in 1L:9L) {
      placeholder <- paste0("%", k)
      if (grepl(placeholder, txt, fixed = TRUE)) {
        k_key <- as.character(k - 1L)
        k_lvl <- abs_lvls[[k_key]]
        k_val <- ctx$list_counters[[nid]][[k_key]] %||% (if (!is.null(k_lvl)) k_lvl$start else 1L)
        k_fmt <- if (!is.null(k_lvl)) k_lvl$numFmt else "decimal"
        txt <- gsub(placeholder, format_list_number(k_val, k_fmt), txt, fixed = TRUE)
      }
    }
  }
  list(text = txt, lvl = lvl)
}

# --- CSS Property Builders ---------------------------------------------------

#' Build inline CSS string for a resolved run property list
#' @noRd
docx_rpr_to_css <- function(rpr, ctx = NULL) {
  props <- list()
  if (!is.null(rpr$font)) {
    props[["font-family"]] <- word_font_stack(rpr$font, is_mono = isTRUE(rpr$is_mono))
    if (!is.null(ctx)) ctx$fonts_used[[rpr$font]] <- TRUE
    if (is_monospace_font(rpr$font, is_mono = isTRUE(rpr$is_mono))) {
      props[["font-kerning"]] <- "none"
      props[["font-variant-ligatures"]] <- "none"
    }
  }
  if (!is.null(rpr$size_pt)) {
    props[["font-size"]] <- fmt_pt(rpr$size_pt)
  }
  if (isTRUE(rpr$bold)) {
    props[["font-weight"]] <- "700"
  } else if (identical(rpr$bold, FALSE)) {
    props[["font-weight"]] <- "400"
  }
  if (isTRUE(rpr$italic)) {
    props[["font-style"]] <- "italic"
  } else if (identical(rpr$italic, FALSE)) {
    props[["font-style"]] <- "normal"
  }

  dec_lines <- character(0L)
  dec_style <- NULL
  if (!is.null(rpr$underline) && !(tolower(rpr$underline) %in% c("none", "0", "false"))) {
    dec_lines <- c(dec_lines, "underline")
    ul <- tolower(rpr$underline)
    dec_style <- switch(
      ul,
      double = "double",
      dotted = "dotted", dottedheavy = "dotted",
      dash = "dashed", dashedheavy = "dashed", dashlong = "dashed",
      wave = "wavy", wavyheavy = "wavy", wavydouble = "wavy",
      "solid"
    )
  }
  if (isTRUE(rpr$strike) || isTRUE(rpr$dstrike)) {
    dec_lines <- c(dec_lines, "line-through")
    if (isTRUE(rpr$dstrike) && is.null(dec_style)) dec_style <- "double"
  }
  if (length(dec_lines) > 0L) {
    props[["text-decoration-line"]] <- paste(unique(dec_lines), collapse = " ")
    if (!is.null(dec_style)) props[["text-decoration-style"]] <- dec_style
    if (!is.null(rpr$underline_color)) props[["text-decoration-color"]] <- rpr$underline_color
  }

  if (!is.null(rpr$color)) {
    props[["color"]] <- rpr$color
  }
  # Highlight takes precedence over run shading in Word
  bg <- rpr$highlight %||% rpr$bg
  if (!is.null(bg) && !identical(bg, "transparent")) {
    props[["background-color"]] <- bg
  }
  if (!is.null(rpr$border) && !is.null(rpr$border$css) && !identical(rpr$border$css, "none")) {
    props[["border"]] <- rpr$border$css
    props[["padding"]] <- "0 1pt"
  }
  if (isTRUE(rpr$caps))      props[["text-transform"]] <- "uppercase"
  if (isTRUE(rpr$smallCaps)) props[["font-variant"]]   <- "small-caps"
  if (!is.null(rpr$letter_spacing_pt) && rpr$letter_spacing_pt != 0) {
    props[["letter-spacing"]] <- fmt_pt(rpr$letter_spacing_pt)
  }
  if (!is.null(rpr$vertAlign)) {
    va <- tolower(rpr$vertAlign)
    if (va == "superscript") {
      props[["vertical-align"]] <- "super"
      props[["font-size"]]      <- fmt_pt((rpr$size_pt %||% 11) * 0.65)
      props[["line-height"]]    <- "0"
    } else if (va == "subscript") {
      props[["vertical-align"]] <- "sub"
      props[["font-size"]]      <- fmt_pt((rpr$size_pt %||% 11) * 0.65)
      props[["line-height"]]    <- "0"
    }
  }
  if (!is.null(rpr$position_pt) && rpr$position_pt != 0) {
    props[["position"]] <- "relative"
    props[["bottom"]]   <- fmt_pt(rpr$position_pt)
  }
  if (!is.null(rpr$char_scale_pct) && abs(rpr$char_scale_pct - 100) > 0.01) {
    props[["display"]]          <- "inline-block"
    props[["transform"]]        <- paste0("scaleX(", fmt_num(rpr$char_scale_pct / 100, 3L), ")")
    props[["transform-origin"]] <- "left"
  }
  if (isTRUE(rpr$vanish)) {
    props[["display"]] <- "none"
  }
  css_style_str(props)
}

#' Build inline CSS string for a resolved paragraph property list
#' @noRd
docx_ppr_to_css <- function(ppr, in_table = FALSE, is_mono = FALSE) {
  props <- list()
  if (!is.null(ppr$align)) {
    props[["text-align"]] <- ppr$align
    # Match Microsoft Word's justification engine, which compresses inter-word
    # spaces slightly (~2-3%) to avoid premature wraps on tightly filled justified lines.
    if (identical(ppr$align, "justify") && !isTRUE(is_mono)) {
      props[["word-spacing"]] <- "-0.025em"
    }
  }
  mt <- ppr$space_before_pt %||% 0
  mb <- ppr$space_after_pt %||% 0
  props[["margin-top"]]    <- fmt_pt(mt)
  props[["margin-bottom"]] <- fmt_pt(mb)

  ml <- ppr$indent_left_pt %||% 0
  mr <- ppr$indent_right_pt %||% 0
  if (ml != 0) props[["margin-left"]]  <- fmt_pt(ml)
  if (mr != 0) props[["margin-right"]] <- fmt_pt(mr)

  if (!is.null(ppr$indent_first_pt) && ppr$indent_first_pt != 0) {
    props[["text-indent"]] <- fmt_pt(ppr$indent_first_pt)
  }

  # Line spacing
  if (!is.null(ppr$line_val)) {
    lr <- ppr$line_rule %||% "auto"
    if (lr == "exact") {
      props[["line-height"]] <- fmt_pt(ppr$line_val / 20)
    } else if (lr == "atleast") {
      props[["line-height"]] <- fmt_pt(ppr$line_val / 20)
    } else {
      # OOXML auto: 240 = single line (~1.15 CSS line-height equivalence in Word)
      mult <- (ppr$line_val / 240) * 1.15
      props[["line-height"]] <- fmt_num(mult, 3L)
    }
  } else {
    props[["line-height"]] <- "1.15"
  }

  if (!is.null(ppr$bg) && !identical(ppr$bg, "transparent")) {
    props[["background-color"]] <- ppr$bg
  }

  if (!is.null(ppr$borders)) {
    has_bdr <- FALSE
    for (s in c("top", "bottom", "left", "right")) {
      b <- ppr$borders[[s]]
      if (!is.null(b) && !is.null(b$css)) {
        props[[paste0("border-", s)]] <- b$css
        if (!identical(b$css, "none")) {
          has_bdr <- TRUE
          pad <- if (!is.null(b$space_pt)) b$space_pt else 1
          props[[paste0("padding-", s)]] <- fmt_pt(pad)
        }
      }
    }
    if (has_bdr && is.null(props[["padding-left"]]) && !is.null(ppr$bg)) {
      props[["padding-left"]]  <- "6pt"
      props[["padding-right"]] <- "6pt"
    }
  } else if (!is.null(ppr$bg) && !identical(ppr$bg, "transparent")) {
    props[["padding"]] <- "2pt 4pt"
  }

  if (isTRUE(ppr$keep_next))  props[["break-after"]]  <- "avoid"
  if (isTRUE(ppr$keep_lines)) props[["break-inside"]] <- "avoid"

  css_style_str(props)
}

# --- Hyperlink / XSS & OMML Math Helpers -------------------------------------

#' Parse a Word HYPERLINK field instruction string into a raw URL or #bookmark
#' Handles: HYPERLINK "url", HYPERLINK \l "bookmark", HYPERLINK "url" \l "bm", switches
#' @noRd
docx_parse_hyperlink_instr <- function(instr) {
  if (is.null(instr) || !nzchar(trimws(instr))) return(NULL)
  s <- trimws(instr)
  if (!grepl("^HYPERLINK\\b", s, ignore.case = TRUE, perl = TRUE)) return(NULL)
  rest <- trimws(sub("^HYPERLINK\\b", "", s, ignore.case = TRUE, perl = TRUE))
  if (!nzchar(rest)) return(NULL)

  # Extract \l bookmark switch if present
  loc_anchor <- NULL
  m_loc <- regexec("\\\\l\\s+(?:\"([^\"]+)\"|([^\\s\\\\]+))", rest, ignore.case = TRUE, perl = TRUE)
  rm_loc <- regmatches(rest, m_loc)[[1L]]
  if (length(rm_loc) >= 2L) {
    if (nzchar(rm_loc[2L])) {
      loc_anchor <- rm_loc[2L]
    } else if (length(rm_loc) >= 3L && nzchar(rm_loc[3L])) {
      loc_anchor <- rm_loc[3L]
    }
  }

  # Extract primary URL argument (if first token is not a switch \x)
  url <- NULL
  if (!startsWith(rest, "\\")) {
    if (startsWith(rest, "\"")) {
      m_q <- regexec("^\"([^\"]+)\"", rest, perl = TRUE)
      rm_q <- regmatches(rest, m_q)[[1L]]
      if (length(rm_q) >= 2L) url <- rm_q[2L]
    } else {
      m_u <- regexec("^([^\\s]+)", rest, perl = TRUE)
      rm_u <- regmatches(rest, m_u)[[1L]]
      if (length(rm_u) >= 2L) url <- rm_u[2L]
    }
  }

  if (!is.null(url) && nzchar(url)) {
    if (!is.null(loc_anchor) && nzchar(loc_anchor) && !grepl("#", url, fixed = TRUE)) {
      return(paste0(url, "#", loc_anchor))
    }
    return(url)
  }
  if (!is.null(loc_anchor) && nzchar(loc_anchor)) {
    return(paste0("#", loc_anchor))
  }
  NULL
}

#' Safely wrap rendered HTML in an <a> link after XSS sanitization via sanitize_href()
#' If sanitize_href() returns NULL (dangerous/invalid scheme), returns inner_html unlinked.
#' @noRd
docx_wrap_link <- function(inner_html, raw_href) {
  if (!nzchar(inner_html)) return("")
  safe_href <- sanitize_href(raw_href)
  if (is.null(safe_href)) {
    return(inner_html)
  }
  target_attr <- if (startsWith(safe_href, "#")) "" else " target=\"_blank\" rel=\"noopener noreferrer\""
  paste0(
    "<a class=\"word2html-link\" href=\"", html_attr_escape(safe_href), "\"", target_attr, ">",
    inner_html, "</a>"
  )
}

#' Extract plain text from an OMML math subtree (for AST & search)
#' @noRd
docx_omml_plain_text <- function(node) {
  if (is.null(node)) return("")
  t_nodes <- xml_find_all(node, local = "t")
  if (length(t_nodes) == 0L) return("")
  paste0(vapply(t_nodes, xml_text, character(1L)), collapse = "")
}

#' Render an OOXML OMML math node (<m:oMath>, <m:oMathPara>, etc.) to semantic HTML/CSS
#' Pure base-R renderer matching .word2html-math* CSS classes in R/utils.R
#' @noRd
docx_render_omml <- function(node, ctx = NULL, is_para = FALSE) {
  if (is.null(node)) return("")

  render_kids <- function(n) {
    kids <- docx_unwrap_nodes(n$children)
    if (length(kids) == 0L) return("")
    parts <- character(length(kids))
    for (i in seq_along(kids)) {
      parts[i] <- render_node(kids[[i]])
    }
    paste0(parts, collapse = "")
  }

  render_node <- function(n) {
    if (is.null(n) || !identical(n$type, "element")) return("")
    loc <- n$local

    # Skip OMML property containers
    if (endsWith(loc, "Pr") || loc %in% c("argPr", "ctrlPr", "pPr")) return("")

    if (loc == "oMathPara") {
      inner <- render_kids(n)
      if (!nzchar(inner)) return("")
      return(paste0("<div class=\"word2html-math-para\">", inner, "</div>"))
    }

    if (loc == "oMath") {
      inner <- render_kids(n)
      if (!nzchar(inner)) return("")
      out <- paste0("<span class=\"word2html-math\">", inner, "</span>")
      if (isTRUE(is_para)) {
        return(paste0("<div class=\"word2html-math-para\">", out, "</div>"))
      }
      return(out)
    }

    if (loc == "r") {
      # Collect text from <m:t> (or <w:t>)
      txt_parts <- character(0L)
      for (ch in docx_unwrap_nodes(n$children)) {
        if (ch$local == "t") txt_parts <- c(txt_parts, xml_text(ch))
      }
      txt <- paste0(txt_parts, collapse = "")
      if (!nzchar(txt)) return("")

      mrpr <- xml_child(n, local = "rPr")
      sty <- NULL
      is_nor <- FALSE
      if (!is.null(mrpr)) {
        nor_n <- xml_child(mrpr, local = "nor")
        if (!is.null(nor_n) && isTRUE(docx_parse_bool(nor_n))) is_nor <- TRUE
        sty_n <- xml_child(mrpr, local = "sty")
        if (!is.null(sty_n)) sty <- tolower(xml_attr(sty_n, "m:val", ""))
      }

      # Check optional w:rPr for color
      wrpr_node <- NULL
      for (ch in xml_children(n, local = "rPr")) {
        if (identical(ch$tag, "w:rPr")) {
          wrpr_node <- ch
          break
        }
      }
      style_props <- list()
      if (!is.null(wrpr_node) && !is.null(ctx)) {
        wr <- docx_parse_rpr(wrpr_node, ctx$theme)
        if (!is.null(wr$color)) style_props[["color"]] <- wr$color
      }

      cls <- ""
      if (is_nor || identical(sty, "p")) {
        # Plain upright math text
      } else if (identical(sty, "b")) {
        style_props[["font-weight"]] <- "700"
      } else if (identical(sty, "bi")) {
        cls <- "word2html-math-var"
        style_props[["font-weight"]] <- "700"
      } else {
        # Default / italic: italicize Latin/Greek variable letters, keep digits/operators upright
        if (grepl("[A-Za-z]", txt)) cls <- "word2html-math-var"
      }

      st_str <- css_style_str(style_props)
      cls_attr <- if (nzchar(cls)) paste0(" class=\"", cls, "\"") else ""
      st_attr  <- if (nzchar(st_str)) paste0(" style=\"", st_str, "\"") else ""
      if (!nzchar(cls_attr) && !nzchar(st_attr)) {
        return(paste0("<span>", html_escape(txt), "</span>"))
      }
      return(paste0("<span", cls_attr, st_attr, ">", html_escape(txt), "</span>"))
    }

    if (loc == "t") {
      return(html_escape(xml_text(n)))
    }

    if (loc == "f") {
      fpr <- xml_child(n, local = "fPr")
      ftype <- if (!is.null(fpr)) {
        tn <- xml_child(fpr, local = "type")
        if (!is.null(tn)) tolower(xml_attr(tn, "m:val", "bar")) else "bar"
      } else "bar"
      num_html <- render_node(xml_child(n, local = "num"))
      den_html <- render_node(xml_child(n, local = "den"))
      if (ftype == "lin") {
        return(paste0("<span>", num_html, "/", den_html, "</span>"))
      }
      num_style <- if (ftype == "nobar") " style=\"border-bottom: none;\"" else ""
      return(paste0(
        "<span class=\"word2html-math-frac\">",
        "<span class=\"word2html-math-num\"", num_style, ">", num_html, "</span>",
        "<span class=\"word2html-math-den\">", den_html, "</span>",
        "</span>"
      ))
    }

    if (loc == "sSup") {
      e_html <- render_node(xml_child(n, local = "e"))
      sup_html <- render_node(xml_child(n, local = "sup"))
      return(paste0("<span>", e_html, "<sup>", sup_html, "</sup></span>"))
    }

    if (loc == "sSub") {
      e_html <- render_node(xml_child(n, local = "e"))
      sub_html <- render_node(xml_child(n, local = "sub"))
      return(paste0("<span>", e_html, "<sub>", sub_html, "</sub></span>"))
    }

    if (loc == "sSubSup") {
      e_html   <- render_node(xml_child(n, local = "e"))
      sup_html <- render_node(xml_child(n, local = "sup"))
      sub_html <- render_node(xml_child(n, local = "sub"))
      return(paste0(
        "<span>", e_html,
        "<span class=\"word2html-math-supsub\"><span>", sup_html, "</span><span>", sub_html, "</span></span>",
        "</span>"
      ))
    }

    if (loc == "sPre") {
      e_html   <- render_node(xml_child(n, local = "e"))
      sup_html <- render_node(xml_child(n, local = "sup"))
      sub_html <- render_node(xml_child(n, local = "sub"))
      return(paste0(
        "<span><span class=\"word2html-math-supsub\"><span>", sup_html, "</span><span>", sub_html, "</span></span>",
        e_html, "</span>"
      ))
    }

    if (loc == "rad") {
      radpr <- xml_child(n, local = "radPr")
      deg_hide <- !is.null(radpr) && isTRUE(docx_parse_bool(xml_child(radpr, local = "degHide")))
      deg_node <- xml_child(n, local = "deg")
      deg_html <- if (!deg_hide && !is.null(deg_node)) render_node(deg_node) else ""
      e_html <- render_node(xml_child(n, local = "e"))
      return(paste0(
        "<span class=\"word2html-math-rad\">",
        if (nzchar(deg_html)) paste0("<span class=\"word2html-math-rad-deg\">", deg_html, "</span>") else "",
        "<span class=\"word2html-math-rad-sign\">&radic;</span>",
        "<span class=\"word2html-math-rad-body\">", e_html, "</span>",
        "</span>"
      ))
    }

    if (loc == "nary") {
      npr <- xml_child(n, local = "naryPr")
      chr_val <- "\u222B" # default integral per OOXML §22.1.2.70
      sub_hide <- FALSE
      sup_hide <- FALSE
      if (!is.null(npr)) {
        cn <- xml_child(npr, local = "chr")
        if (!is.null(cn)) {
          cv <- xml_attr(cn, "m:val")
          if (!is.null(cv) && nzchar(cv)) chr_val <- cv
        }
        sub_hide <- isTRUE(docx_parse_bool(xml_child(npr, local = "subHide")))
        sup_hide <- isTRUE(docx_parse_bool(xml_child(npr, local = "supHide")))
      }
      sup_html <- if (!sup_hide) render_node(xml_child(n, local = "sup")) else ""
      sub_html <- if (!sub_hide) render_node(xml_child(n, local = "sub")) else ""
      e_html   <- render_node(xml_child(n, local = "e"))
      return(paste0(
        "<span class=\"word2html-math-nary\">",
        "<span class=\"word2html-math-nary-op\">",
        if (nzchar(sup_html)) paste0("<span class=\"word2html-math-lim\">", sup_html, "</span>") else "",
        "<span class=\"word2html-math-nary-sym\">", html_escape(chr_val), "</span>",
        if (nzchar(sub_html)) paste0("<span class=\"word2html-math-lim\">", sub_html, "</span>") else "",
        "</span>",
        "<span>", e_html, "</span>",
        "</span>"
      ))
    }

    if (loc == "d") {
      dpr <- xml_child(n, local = "dPr")
      beg_chr <- "("
      end_chr <- ")"
      sep_chr <- "|"
      if (!is.null(dpr)) {
        bn <- xml_child(dpr, local = "begChr")
        if (!is.null(bn)) beg_chr <- xml_attr(bn, "m:val", "(")
        en <- xml_child(dpr, local = "endChr")
        if (!is.null(en)) end_chr <- xml_attr(en, "m:val", ")")
        sn <- xml_child(dpr, local = "sepChr")
        if (!is.null(sn)) sep_chr <- xml_attr(sn, "m:val", "|")
      }
      e_nodes <- xml_children(n, local = "e")
      e_htmls <- vapply(e_nodes, render_node, character(1L))
      return(paste0(
        "<span>", html_escape(beg_chr),
        paste(e_htmls, collapse = html_escape(sep_chr)),
        html_escape(end_chr), "</span>"
      ))
    }

    if (loc == "acc") {
      accpr <- xml_child(n, local = "accPr")
      chr_val <- "\u0302"
      if (!is.null(accpr)) {
        cn <- xml_child(accpr, local = "chr")
        if (!is.null(cn)) {
          cv <- xml_attr(cn, "m:val")
          if (!is.null(cv) && nzchar(cv)) chr_val <- cv
        }
      }
      mark <- switch(
        chr_val,
        "\u0302" = "^",
        "\u0303" = "~",
        "\u0304" = "\u00AF",
        "\u0305" = "\u00AF",
        "\u0307" = "\u02D9",
        "\u0308" = "\u00A8",
        "\u20D7" = "\u2192",
        "\u20D6" = "\u2190",
        chr_val
      )
      e_html <- render_node(xml_child(n, local = "e"))
      return(paste0(
        "<span class=\"word2html-math-acc\">",
        "<span class=\"word2html-math-acc-mark\">", html_escape(mark), "</span>",
        e_html, "</span>"
      ))
    }

    if (loc == "bar") {
      barpr <- xml_child(n, local = "barPr")
      bpos <- if (!is.null(barpr)) {
        pn <- xml_child(barpr, local = "pos")
        if (!is.null(pn)) tolower(xml_attr(pn, "m:val", "top")) else "top"
      } else "top"
      dec <- if (bpos == "bot") "underline" else "overline"
      e_html <- render_node(xml_child(n, local = "e"))
      return(paste0("<span style=\"text-decoration: ", dec, ";\">", e_html, "</span>"))
    }

    if (loc == "func") {
      fn_html <- render_node(xml_child(n, local = "fName"))
      e_html  <- render_node(xml_child(n, local = "e"))
      return(paste0("<span>", fn_html, "&thinsp;", e_html, "</span>"))
    }

    if (loc == "limLow") {
      e_html   <- render_node(xml_child(n, local = "e"))
      lim_html <- render_node(xml_child(n, local = "lim"))
      return(paste0(
        "<span class=\"word2html-math-nary-op\"><span>", e_html, "</span>",
        "<span class=\"word2html-math-lim\">", lim_html, "</span></span>"
      ))
    }

    if (loc == "limUpp") {
      e_html   <- render_node(xml_child(n, local = "e"))
      lim_html <- render_node(xml_child(n, local = "lim"))
      return(paste0(
        "<span class=\"word2html-math-nary-op\">",
        "<span class=\"word2html-math-lim\">", lim_html, "</span>",
        "<span>", e_html, "</span></span>"
      ))
    }

    if (loc == "m") {
      mr_nodes <- xml_children(n, local = "mr")
      if (length(mr_nodes) == 0L) return("")
      rows_html <- vapply(mr_nodes, function(mr) {
        cells <- xml_children(mr, local = "e")
        c_htmls <- vapply(cells, function(ce) {
          paste0("<td style=\"padding: 1pt 4pt; text-align: center; border: none;\">", render_node(ce), "</td>")
        }, character(1L))
        paste0("<tr>", paste0(c_htmls, collapse = ""), "</tr>")
      }, character(1L))
      return(paste0(
        "<table style=\"display: inline-table; vertical-align: middle; border-collapse: collapse; margin: 0 2pt;\"><tbody>",
        paste0(rows_html, collapse = ""),
        "</tbody></table>"
      ))
    }

    if (loc == "eqArr") {
      e_nodes <- xml_children(n, local = "e")
      if (length(e_nodes) == 0L) return("")
      rows_html <- vapply(e_nodes, function(ce) {
        paste0("<span>", render_node(ce), "</span>")
      }, character(1L))
      return(paste0(
        "<span style=\"display: inline-flex; flex-direction: column; align-items: flex-start;\">",
        paste0(rows_html, collapse = ""), "</span>"
      ))
    }

    # Graceful fallback for m:e, m:num, m:den, m:sub, m:sup, m:deg, m:fName, m:box, etc.
    render_kids(n)
  }

  render_node(node)
}

# --- Inline / Drawing / VML / Textbox / Run Rendering ------------------------

#' Safely resolve a media relationship target to a Base64 data URI
#' @noRd
docx_resolve_media_data_uri <- function(target, target_mode = "", ctx) {
  if (is.null(target) || !nzchar(target)) return("")
  if (identical(tolower(target_mode %||% ""), "external")) return("")
  tryCatch({
    clean_t <- sub("^/+", "", gsub("\\\\", "/", target))
    decoded_t <- tryCatch(utils::URLdecode(clean_t), error = function(e) clean_t)
    t_variants <- unique(c(clean_t, decoded_t))
    candidates <- character(0L)
    for (tv in t_variants) {
      candidates <- c(
        candidates,
        file.path(ctx$word_dir, sub("^word/", "", tv)),
        file.path(ctx$word_dir, sub("^\\.\\./", "", tv)),
        file.path(ctx$unzip_dir, tv)
      )
    }
    img_path <- NULL
    for (cand in candidates) {
      p <- normalizePath(cand, mustWork = FALSE)
      if (file.exists(p) && !isTRUE(file.info(p)$isdir)) {
        img_path <- p
        break
      }
    }
    if (is.null(img_path)) return("")
    file_to_data_uri(img_path)
  }, error = function(e) "")
}

#' Extract inner HTML of each .word2html-page-body from a rendered word2html_result
#' @noRd
docx_extract_page_bodies <- function(body_html) {
  if (is.null(body_html) || !nzchar(body_html)) return(character(0L))
  parts <- strsplit(body_html, '<div class="word2html-page-body"', fixed = TRUE)[[1L]]
  if (length(parts) <= 1L) return(body_html)
  out <- character(0L)
  for (i in 2:length(parts)) {
    gt <- regexpr(">", parts[i], fixed = TRUE)[1L]
    if (gt == -1L) next
    rest <- substr(parts[i], gt + 1L, nchar(parts[i]))
    # Strip trailing </div><footer...></section> or </div></section>
    end_pos <- regexpr('</div>\\s*(?:<footer class="word2html-page-footer"|</section>)', rest, perl = TRUE)[1L]
    if (end_pos > 0L) {
      out <- c(out, substr(rest, 1L, end_pos - 1L))
    } else {
      out <- c(out, rest)
    }
  }
  if (length(out) == 0L) body_html else out
}

#' Resolve and render an OOXML <w:altChunk r:id="..."/> (embedded RTF, DOCX, or HTML)
#' @noRd
docx_render_altchunk <- function(alt_node, ctx, rels) {
  empty <- list(pages_html = character(0L), inline_html = "", page_size_pt = NULL, margins_pt = NULL)
  if (is.null(alt_node) || is.null(rels)) return(empty)
  depth <- getOption("word2html.altchunk_depth", 0L)
  if (depth >= 4L) return(empty)
  options(word2html.altchunk_depth = depth + 1L)
  on.exit(options(word2html.altchunk_depth = depth), add = TRUE)

  rid <- xml_attr(alt_node, "r:id")
  if (is.null(rid) || is.null(rels[[rid]])) return(empty)
  target <- rels[[rid]]$target
  if (is.null(target) || !nzchar(target)) return(empty)
  if (identical(tolower(rels[[rid]]$target_mode %||% ""), "external")) return(empty)

  clean_t <- sub("^/+", "", gsub("\\\\", "/", target))
  decoded_t <- tryCatch(utils::URLdecode(clean_t), error = function(e) clean_t)
  cands <- character(0L)
  for (tv in unique(c(clean_t, decoded_t))) {
    cands <- c(
      cands,
      file.path(ctx$word_dir, sub("^word/", "", tv)),
      file.path(ctx$word_dir, sub("^\\.\\./", "", tv)),
      file.path(ctx$unzip_dir, tv)
    )
  }
  chunk_path <- NULL
  for (cand in cands) {
    p <- normalizePath(cand, mustWork = FALSE)
    if (file.exists(p) && !isTRUE(file.info(p)$isdir)) {
      chunk_path <- p
      break
    }
  }
  if (is.null(chunk_path)) return(empty)

  hdr <- readBin(chunk_path, what = "raw", n = 32L)
  ext <- tolower(tools::file_ext(chunk_path))
  is_zip <- length(hdr) >= 4L &&
    (identical(hdr[1L:4L], as.raw(c(0x50, 0x4B, 0x03, 0x04))) ||
     identical(hdr[1L:4L], as.raw(c(0x50, 0x4B, 0x05, 0x06))))
  is_rtf <- !is_zip && (ext == "rtf" || (length(hdr) >= 5L && grepl("\\{\\\\rtf", rawToChar(hdr[hdr != as.raw(0L)]), useBytes = TRUE)))

  if (is_rtf || is_zip || ext == "docx") {
    res <- tryCatch({
      if (is_rtf) {
        rtf_to_html(chunk_path, standalone = FALSE, embed_css = FALSE, page_view = TRUE)
      } else {
        docx_to_html(chunk_path, standalone = FALSE, embed_css = FALSE, page_view = TRUE)
      }
    }, error = function(e) NULL)
    if (is.null(res)) return(empty)

    for (fn in (res$meta$fonts_used %||% character(0L))) {
      ctx$fonts_used[[fn]] <- TRUE
    }
    ctx$paragraphs_count <- ctx$paragraphs_count + as.integer(res$meta$paragraphs_count %||% 0L)
    ctx$tables_count     <- ctx$tables_count + as.integer(res$meta$tables_count %||% 0L)
    if (length(res$ast$images) > 0L) {
      for (im in res$ast$images) {
        ctx$images_count <- ctx$images_count + 1L
        ctx$ast_images[[ctx$images_count]] <- im
      }
    } else {
      ctx$images_count <- ctx$images_count + as.integer(res$meta$images_count %||% 0L)
    }
    pgs <- docx_extract_page_bodies(res$body_html)
    return(list(
      pages_html   = pgs,
      inline_html  = paste0(pgs, collapse = "\n"),
      page_size_pt = res$meta$page_size_pt,
      margins_pt   = res$meta$margins_pt
    ))
  }

  # HTML/MHT/text altChunk fallback
  if (ext %in% c("html", "htm", "xhtml", "txt")) {
    raw_txt <- tryCatch(paste(readLines(chunk_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), error = function(e) "")
    if (!nzchar(raw_txt)) return(empty)
    raw_txt <- gsub("(?is)<script[^>]*>.*?</script>", "", raw_txt, perl = TRUE)
    raw_txt <- gsub("(?is)<style[^>]*>.*?</style>", "", raw_txt, perl = TRUE)
    bm <- regexec("(?is)<body[^>]*>(.*)</body>", raw_txt, perl = TRUE)
    brm <- regmatches(raw_txt, bm)[[1L]]
    inner <- if (length(brm) >= 2L) brm[2L] else raw_txt
    return(list(pages_html = inner, inline_html = inner, page_size_pt = NULL, margins_pt = NULL))
  }

  empty
}

#' Parse a VML inline style="..." attribute into a named character vector
#' @noRd
docx_parse_vml_style <- function(style_str) {
  if (is.null(style_str) || !nzchar(trimws(style_str))) return(character(0L))
  parts <- strsplit(style_str, ";", fixed = TRUE)[[1L]]
  out <- character(0L)
  for (pt in parts) {
    kv <- strsplit(pt, ":", fixed = TRUE)[[1L]]
    if (length(kv) >= 2L) {
      k <- tolower(trimws(kv[1L]))
      v <- trimws(paste(kv[-1L], collapse = ":"))
      if (nzchar(k) && nzchar(v)) out[[k]] <- v
    }
  }
  out
}

#' Convert a CSS/VML dimension token (pt, in, cm, mm, px, pc, emu) to numeric pt
#' @noRd
docx_css_dim_to_pt <- function(val) {
  if (is.null(val) || !nzchar(trimws(val))) return(NULL)
  s <- tolower(trimws(val))
  m <- regexec("^(-?[0-9]+(?:\\.[0-9]+)?)\\s*(pt|in|cm|mm|px|pc|emu)?$", s, perl = TRUE)
  rm <- regmatches(s, m)[[1L]]
  if (length(rm) < 2L) return(NULL)
  num <- suppressWarnings(as.numeric(rm[2L]))
  if (is.na(num)) return(NULL)
  unit <- if (length(rm) >= 3L && nzchar(rm[3L])) rm[3L] else "pt"
  switch(
    unit,
    pt  = num,
    `in` = num * 72,
    cm  = num * 72 / 2.54,
    mm  = num * 72 / 25.4,
    px  = num * 0.75,
    pc  = num * 12,
    emu = num / 12700,
    num
  )
}

#' Resolve a VML color attribute (hex, named color, or "color [idx]")
#' @noRd
docx_resolve_vml_color <- function(col_str) {
  if (is.null(col_str) || !nzchar(trimws(col_str))) return(NULL)
  s <- trimws(sub("\\s*\\[.*\\]$", "", col_str))
  if (!nzchar(s)) return(NULL)
  low <- tolower(s)
  if (low %in% c("none", "transparent", "auto")) return(NULL)
  hex <- normalize_hex_color(s)
  if (!is.null(hex)) return(hex)
  vml_named <- c(
    white = "#FFFFFF", black = "#000000", gray = "#808080", grey = "#808080",
    silver = "#C0C0C0", red = "#FF0000", maroon = "#800000", yellow = "#FFFF00",
    olive = "#808000", lime = "#00FF00", green = "#008000", aqua = "#00FFFF",
    teal = "#008080", blue = "#0000FF", navy = "#000080", fuchsia = "#FF00FF",
    purple = "#800080", orange = "#FFA500"
  )
  if (low %in% names(vml_named)) unname(vml_named[[low]]) else NULL
}

#' Render paragraphs/tables/math inside a <w:txbxContent> textbox container
#' @noRd
docx_render_txbx_content <- function(txbx_node, ctx, rels, page_num = 1L, total_pages = 1L) {
  if (is.null(txbx_node)) return("")
  blks <- docx_unwrap_nodes(txbx_node$children)
  if (length(blks) == 0L) return("")
  # Filter out completely deleted paragraphs
  keep <- vapply(blks, function(b) {
    if (identical(b$local, "p")) !docx_para_is_deleted(b) else (b$local %in% c("tbl", "oMathPara", "altChunk"))
  }, logical(1L))
  blks <- blks[keep]
  n_b <- length(blks)
  if (n_b == 0L) return("")

  b_sids <- vapply(blks, function(b) {
    if (!identical(b$local, "p")) return(NA_character_)
    ppr_n <- xml_child(b, local = "pPr")
    ps_n  <- if (!is.null(ppr_n)) xml_child(ppr_n, local = "pStyle") else NULL
    if (!is.null(ps_n)) xml_attr(ps_n, "w:val", NA_character_) else (ctx$styles$default_p_id %||% NA_character_)
  }, character(1L))
  b_bdrs <- lapply(blks, function(b) {
    if (identical(b$local, "p")) docx_para_eff_borders(b, ctx) else NULL
  })

  out <- character(0L)
  for (bi in seq_len(n_b)) {
    blk <- blks[[bi]]
    if (blk$local == "p") {
      p_sid <- if (bi > 1L && !is.na(b_sids[bi - 1L])) b_sids[bi - 1L] else NULL
      n_sid <- if (bi < n_b && !is.na(b_sids[bi + 1L])) b_sids[bi + 1L] else NULL
      p_bdr <- if (bi > 1L) b_bdrs[[bi - 1L]] else NULL
      n_bdr <- if (bi < n_b) b_bdrs[[bi + 1L]] else NULL
      out <- c(out, docx_render_paragraph(
        blk, ctx, rels, in_table = TRUE,
        page_num = page_num, total_pages = total_pages,
        prev_style_id = p_sid, next_style_id = n_sid,
        prev_borders = p_bdr, next_borders = n_bdr
      )$html)
    } else if (blk$local == "tbl") {
      out <- c(out, docx_render_table(blk, ctx, rels, page_num = page_num, total_pages = total_pages)$html)
    } else if (blk$local == "oMathPara") {
      out <- c(out, docx_render_omml(blk, ctx, is_para = TRUE))
    } else if (blk$local == "altChunk") {
      out <- c(out, docx_render_altchunk(blk, ctx, rels)$inline_html)
    }
  }
  paste0(out, collapse = "")
}

#' Resolve a DrawingML <a:solidFill> color (<a:srgbClr> or <a:schemeClr>)
#' @noRd
docx_resolve_dml_fill_color <- function(fill_node, theme) {
  if (is.null(fill_node)) return(NULL)
  srgb <- xml_child(fill_node, local = "srgbClr")
  if (!is.null(srgb)) {
    return(normalize_hex_color(xml_attr(srgb, "val")))
  }
  sch <- xml_child(fill_node, local = "schemeClr")
  if (!is.null(sch)) {
    return(docx_resolve_color(theme_color = xml_attr(sch, "val"), theme = theme))
  }
  NULL
}

#' Compute anchor positioning / float classes & CSS offsets for <wp:anchor>
#' @noRd
docx_anchor_layout <- function(anchor, w_pt = NULL, is_textbox = FALSE) {
  dist_t <- emu_to_pt(xml_attr(anchor, "distT")) %||% 0
  dist_b <- emu_to_pt(xml_attr(anchor, "distB")) %||% 0
  dist_l <- emu_to_pt(xml_attr(anchor, "distL")) %||% 9
  dist_r <- emu_to_pt(xml_attr(anchor, "distR")) %||% 9

  pos_h <- xml_child(anchor, local = "positionH")
  align_node <- if (!is.null(pos_h)) xml_child(pos_h, local = "align") else NULL
  h_align <- if (!is.null(align_node)) tolower(trimws(xml_text(align_node))) else ""
  h_rel <- if (!is.null(pos_h)) tolower(xml_attr(pos_h, "relativeFrom", "")) else ""
  pos_h_off_node <- if (!is.null(pos_h)) xml_child(pos_h, local = "posOffset") else NULL
  pos_h_pt <- if (!is.null(pos_h_off_node) && h_rel %in% c("column", "margin", "character")) {
    emu_to_pt(trimws(xml_text(pos_h_off_node)))
  } else NULL

  pos_v <- xml_child(anchor, local = "positionV")
  v_rel <- if (!is.null(pos_v)) tolower(xml_attr(pos_v, "relativeFrom", "")) else ""
  pos_v_off_node <- if (!is.null(pos_v)) xml_child(pos_v, local = "posOffset") else NULL
  pos_v_pt <- if (!is.null(pos_v_off_node) && v_rel %in% c("paragraph", "line")) {
    emu_to_pt(trimws(xml_text(pos_v_off_node)))
  } else NULL

  extra_css <- list()
  cls <- if (is_textbox) "word2html-textbox word2html-textbox-block" else "word2html-img-inline"

  if (!is.null(xml_child(anchor, local = "wrapSquare")) ||
      !is.null(xml_child(anchor, local = "wrapTight"))) {
    if (h_align == "center" || (!is.null(w_pt) && w_pt > 360)) {
      cls <- if (is_textbox) "word2html-textbox word2html-textbox-block" else "word2html-img-block"
      if (h_align == "center") {
        extra_css[["margin-left"]]  <- "auto"
        extra_css[["margin-right"]] <- "auto"
      }
    } else if (h_align == "right") {
      cls <- if (is_textbox) "word2html-textbox word2html-textbox-block word2html-img-float-right" else "word2html-img-float-right"
      extra_css[["margin-top"]]    <- fmt_pt(dist_t + (pos_v_pt %||% 0))
      extra_css[["margin-right"]]  <- "0pt"
      extra_css[["margin-bottom"]] <- fmt_pt(dist_b)
      extra_css[["margin-left"]]   <- fmt_pt(dist_l)
    } else {
      cls <- if (is_textbox) "word2html-textbox word2html-textbox-block word2html-img-float-left" else "word2html-img-float-left"
      extra_css[["margin-top"]]    <- fmt_pt(dist_t + (pos_v_pt %||% 0))
      extra_css[["margin-right"]]  <- fmt_pt(dist_r)
      extra_css[["margin-bottom"]] <- fmt_pt(dist_b)
      extra_css[["margin-left"]]   <- fmt_pt(pos_h_pt %||% 0)
    }
  } else if (!is.null(xml_child(anchor, local = "wrapTopAndBottom"))) {
    cls <- if (is_textbox) "word2html-textbox word2html-textbox-block" else "word2html-img-block"
    extra_css[["margin-top"]]    <- fmt_pt(max(0, dist_t))
    extra_css[["margin-bottom"]] <- fmt_pt(max(0, dist_b))
    if (h_align == "center") {
      extra_css[["margin-left"]]  <- "auto"
      extra_css[["margin-right"]] <- "auto"
    }
  } else if (is_textbox) {
    if (h_align == "right") {
      cls <- "word2html-textbox word2html-textbox-block word2html-img-float-right"
    } else if (h_align == "center") {
      extra_css[["margin-left"]]  <- "auto"
      extra_css[["margin-right"]] <- "auto"
    } else if (!is.null(pos_h_pt) && pos_h_pt > 0) {
      extra_css[["margin-left"]] <- fmt_pt(pos_h_pt)
    }
  }

  list(cls = cls, extra_css = extra_css)
}

#' Render an OOXML <w:drawing> (inline/anchored image OR DrawingML textbox wps:txbx)
#' @noRd
docx_render_drawing <- function(drawing_node, ctx, rels, page_num = 1L, total_pages = 1L) {
  blips <- xml_find_all(drawing_node, local = "blip")
  blip <- NULL
  if (length(blips) > 0L) {
    blip <- blips[[1L]]
    if (length(blips) > 1L) {
      web_exts <- c("png", "jpg", "jpeg", "gif", "webp", "bmp", "svg")
      for (bp in blips) {
        b_rid <- xml_attr(bp, "r:embed") %||% xml_attr(bp, "r:link")
        if (!is.null(b_rid) && !is.null(rels[[b_rid]])) {
          b_ext <- tolower(tools::file_ext(rels[[b_rid]]$target %||% ""))
          if (b_ext %in% web_exts) {
            blip <- bp
            break
          }
        }
      }
    }
  }
  ext  <- xml_find_first(drawing_node, local = "extent")
  if (is.null(ext)) {
    xfrm <- xml_find_first(drawing_node, local = "xfrm")
    ext  <- if (!is.null(xfrm)) xml_child(xfrm, local = "ext") else NULL
  }
  w_pt <- if (!is.null(ext)) emu_to_pt(xml_attr(ext, "cx")) else NULL
  h_pt <- if (!is.null(ext)) emu_to_pt(xml_attr(ext, "cy")) else NULL
  anchor <- xml_child(drawing_node, local = "anchor")

  if (!is.null(blip)) {
    rid <- xml_attr(blip, "r:embed") %||% xml_attr(blip, "r:link")
    if (is.null(rid) || is.null(rels[[rid]])) return("")

    rel_entry <- rels[[rid]]
    target <- rel_entry$target
    data_uri <- docx_resolve_media_data_uri(target, rel_entry$target_mode, ctx)
    if (!nzchar(data_uri)) return("")

    # Alt text / description
    docpr <- xml_find_first(drawing_node, local = "docPr")
    alt <- if (!is.null(docpr)) xml_attr(docpr, "descr") %||% xml_attr(docpr, "name", "") else ""

    # Determine inline vs anchored wrap and exact DrawingML offsets/distances
    cls <- "word2html-img-inline"
    extra_css <- list()
    if (!is.null(anchor)) {
      lay <- docx_anchor_layout(anchor, w_pt = w_pt, is_textbox = FALSE)
      cls <- lay$cls
      extra_css <- lay$extra_css
    }

    style_props <- extra_css
    if (!is.null(w_pt)) style_props[["width"]]  <- fmt_pt(w_pt)
    if (!is.null(h_pt)) style_props[["height"]] <- fmt_pt(h_pt)

    ctx$images_count <- ctx$images_count + 1L
    ctx$ast_images[[ctx$images_count]] <- list(
      src_target = target,
      width_pt   = w_pt,
      height_pt  = h_pt,
      alt        = alt
    )

    return(paste0(
      "<img class=\"", cls, "\" src=\"", data_uri, "\"",
      " alt=\"", html_attr_escape(alt), "\"",
      if (!is.null(w_pt)) paste0(" data-width-pt=\"", fmt_num(w_pt, 2L), "\"") else "",
      if (!is.null(h_pt)) paste0(" data-height-pt=\"", fmt_num(h_pt, 2L), "\"") else "",
      " style=\"", css_style_str(style_props), "\" />"
    ))
  }

  # No a:blip image -> check for DrawingML textbox (<wps:txbx><w:txbxContent>)
  txbx <- xml_find_first(drawing_node, local = "txbxContent")
  if (is.null(txbx)) return("")

  inner_html <- docx_render_txbx_content(txbx, ctx, rels, page_num = page_num, total_pages = total_pages)

  style_props <- list()
  if (!is.null(anchor)) {
    lay <- docx_anchor_layout(anchor, w_pt = w_pt, is_textbox = TRUE)
    cls <- lay$cls
    style_props <- lay$extra_css
    box_tag <- "div"
  } else {
    cls <- "word2html-textbox"
    box_tag <- "span"
  }

  if (!is.null(w_pt) && w_pt > 0) style_props[["width"]] <- fmt_pt(w_pt)
  if (!is.null(h_pt) && h_pt > 0) style_props[["min-height"]] <- fmt_pt(h_pt)

  # Shape fill and border from <wps:spPr> / <a:spPr>
  sppr <- xml_find_first(drawing_node, local = "spPr")
  if (!is.null(sppr)) {
    if (!is.null(xml_child(sppr, local = "noFill"))) {
      style_props[["background"]] <- "transparent"
    } else {
      sf <- xml_child(sppr, local = "solidFill")
      fcol <- docx_resolve_dml_fill_color(sf, ctx$theme)
      if (!is.null(fcol)) style_props[["background-color"]] <- fcol
    }
    ln <- xml_child(sppr, local = "ln")
    if (!is.null(ln)) {
      if (!is.null(xml_child(ln, local = "noFill"))) {
        style_props[["border"]] <- "none"
      } else {
        ln_w <- emu_to_pt(xml_attr(ln, "w")) %||% 0.75
        ln_col <- docx_resolve_dml_fill_color(xml_child(ln, local = "solidFill"), ctx$theme) %||% "#8C8C8C"
        pd <- xml_child(ln, local = "prstDash")
        pd_val <- if (!is.null(pd)) tolower(xml_attr(pd, "val", "solid")) else "solid"
        bstyle <- if (grepl("dot", pd_val)) "dotted" else if (grepl("dash", pd_val)) "dashed" else "solid"
        style_props[["border"]] <- paste0(fmt_pt(max(0.25, ln_w)), " ", bstyle, " ", ln_col)
      }
    }
  }

  # Optional text inset padding from <wps:bodyPr>
  bpr <- xml_find_first(drawing_node, local = "bodyPr")
  if (!is.null(bpr)) {
    li <- emu_to_pt(xml_attr(bpr, "lIns"))
    ri <- emu_to_pt(xml_attr(bpr, "rIns"))
    ti <- emu_to_pt(xml_attr(bpr, "tIns"))
    bi <- emu_to_pt(xml_attr(bpr, "bIns"))
    if (!is.null(ti)) style_props[["padding-top"]]    <- fmt_pt(max(0, ti))
    if (!is.null(ri)) style_props[["padding-right"]]  <- fmt_pt(max(0, ri))
    if (!is.null(bi)) style_props[["padding-bottom"]] <- fmt_pt(max(0, bi))
    if (!is.null(li)) style_props[["padding-left"]]   <- fmt_pt(max(0, li))
  }

  paste0(
    "<", box_tag, " class=\"", cls, "\" style=\"", css_style_str(style_props), "\">",
    inner_html, "</", box_tag, ">"
  )
}

#' Render legacy VML <w:pict> (v:imagedata embedded images & v:textbox textboxes)
#' @noRd
docx_render_pict <- function(pict_node, ctx, rels, page_num = 1L, total_pages = 1L) {
  if (is.null(pict_node)) return("")

  # Find containing shape element (<v:shape>, <v:rect>, <v:roundrect>, <v:oval>)
  shape <- xml_find_first(pict_node, local = "shape") %||%
    xml_find_first(pict_node, local = "rect") %||%
    xml_find_first(pict_node, local = "roundrect") %||%
    xml_find_first(pict_node, local = "oval")
  vstyle <- if (!is.null(shape)) docx_parse_vml_style(xml_attr(shape, "style", "")) else character(0L)
  w_pt <- if ("width"  %in% names(vstyle)) docx_css_dim_to_pt(vstyle[["width"]])  else NULL
  h_pt <- if ("height" %in% names(vstyle)) docx_css_dim_to_pt(vstyle[["height"]]) else NULL

  # Case 1: Legacy VML textbox (<v:textbox><w:txbxContent>)
  txbx <- xml_find_first(pict_node, local = "txbxContent")
  if (!is.null(txbx)) {
    inner_html <- docx_render_txbx_content(txbx, ctx, rels, page_num = page_num, total_pages = total_pages)
    style_props <- list()
    if (!is.null(w_pt) && w_pt > 0) style_props[["width"]] <- fmt_pt(w_pt)
    if (!is.null(h_pt) && h_pt > 0) style_props[["min-height"]] <- fmt_pt(h_pt)

    if (!is.null(shape)) {
      filled <- tolower(xml_attr(shape, "filled", "t"))
      if (filled %in% c("f", "false", "0")) {
        style_props[["background"]] <- "transparent"
      } else {
        fc <- docx_resolve_vml_color(xml_attr(shape, "fillcolor"))
        if (!is.null(fc)) style_props[["background-color"]] <- fc
      }
      stroked <- tolower(xml_attr(shape, "stroked", "t"))
      if (stroked %in% c("f", "false", "0")) {
        style_props[["border"]] <- "none"
      } else {
        sc <- docx_resolve_vml_color(xml_attr(shape, "strokecolor"))
        sw <- docx_css_dim_to_pt(xml_attr(shape, "strokeweight"))
        if (!is.null(sc) || !is.null(sw)) {
          style_props[["border"]] <- paste0(fmt_pt(max(0.25, sw %||% 0.75)), " solid ", sc %||% "#8C8C8C")
        }
      }
    }

    vtb <- xml_find_first(pict_node, local = "textbox")
    if (!is.null(vtb)) {
      inset <- xml_attr(vtb, "inset")
      if (!is.null(inset) && nzchar(trimws(inset))) {
        ins_parts <- trimws(strsplit(inset, ",", fixed = TRUE)[[1L]])
        if (length(ins_parts) == 4L) {
          # VML inset order: left, top, right, bottom
          li <- docx_css_dim_to_pt(ins_parts[1L])
          ti <- docx_css_dim_to_pt(ins_parts[2L])
          ri <- docx_css_dim_to_pt(ins_parts[3L])
          bi <- docx_css_dim_to_pt(ins_parts[4L])
          if (!is.null(ti)) style_props[["padding-top"]]    <- fmt_pt(max(0, ti))
          if (!is.null(ri)) style_props[["padding-right"]]  <- fmt_pt(max(0, ri))
          if (!is.null(bi)) style_props[["padding-bottom"]] <- fmt_pt(max(0, bi))
          if (!is.null(li)) style_props[["padding-left"]]   <- fmt_pt(max(0, li))
        }
      }
    }

    cls <- "word2html-textbox word2html-textbox-block"
    hpos <- if ("mso-position-horizontal" %in% names(vstyle)) tolower(vstyle[["mso-position-horizontal"]]) else ""
    if (hpos == "right") {
      cls <- paste(cls, "word2html-img-float-right")
    } else if (hpos == "left") {
      cls <- paste(cls, "word2html-img-float-left")
    } else if (hpos == "center") {
      style_props[["margin-left"]]  <- "auto"
      style_props[["margin-right"]] <- "auto"
    }

    return(paste0(
      "<div class=\"", cls, "\" style=\"", css_style_str(style_props), "\">",
      inner_html, "</div>"
    ))
  }

  # Case 2: Legacy VML image (<v:imagedata r:id="..." / o:relid="..."/>)
  imgdata <- xml_find_first(pict_node, local = "imagedata")
  if (is.null(imgdata)) return("")
  rid <- xml_attr(imgdata, "r:id") %||% xml_attr(imgdata, "o:relid") %||% xml_attr(imgdata, "id")
  if (is.null(rid) || is.null(rels[[rid]])) return("")

  rel_entry <- rels[[rid]]
  target <- rel_entry$target
  data_uri <- docx_resolve_media_data_uri(target, rel_entry$target_mode, ctx)
  if (!nzchar(data_uri)) return("")

  alt <- xml_attr(imgdata, "o:title") %||%
    (if (!is.null(shape)) xml_attr(shape, "alt") else NULL) %||% ""

  style_props <- list()
  if (!is.null(w_pt) && w_pt > 0) style_props[["width"]]  <- fmt_pt(w_pt)
  if (!is.null(h_pt) && h_pt > 0) style_props[["height"]] <- fmt_pt(h_pt)

  ctx$images_count <- ctx$images_count + 1L
  ctx$ast_images[[ctx$images_count]] <- list(
    src_target = target,
    width_pt   = w_pt,
    height_pt  = h_pt,
    alt        = alt
  )

  paste0(
    "<img class=\"word2html-img-inline\" src=\"", data_uri, "\"",
    " alt=\"", html_attr_escape(alt), "\"",
    if (!is.null(w_pt)) paste0(" data-width-pt=\"", fmt_num(w_pt, 2L), "\"") else "",
    if (!is.null(h_pt)) paste0(" data-height-pt=\"", fmt_num(h_pt, 2L), "\"") else "",
    " style=\"", css_style_str(style_props), "\" />"
  )
}

#' Render an OOXML <w:r> run node
#' @noRd
docx_render_run <- function(r_node, base_rpr, ctx, rels, page_num = 1L,
                            total_pages = 1L, p_tabs = NULL, tab_state = NULL) {
  direct_rpr <- docx_parse_rpr(xml_child(r_node, local = "rPr"), ctx$theme)

  # Apply character style if present
  rstyle_rpr <- list()
  if (!is.null(direct_rpr$rStyle)) {
    rstyle_rpr <- docx_resolve_style(ctx$styles, direct_rpr$rStyle)$rPr
  }
  eff_rpr <- merge_props(merge_props(base_rpr, rstyle_rpr), direct_rpr)

  inner_parts <- character(0L)
  plain_parts <- character(0L)
  has_page_break <- FALSE

  # Unwrap mc:AlternateContent, w:ins, w:sdt, etc. inside <w:r> and suppress w:delText / w:del
  r_kids <- docx_unwrap_nodes(r_node$children)
  for (ch in r_kids) {
    loc <- ch$local
    if (loc == "rPr") next

    if (loc == "t") {
      txt <- xml_text(ch)
      if (!is.null(eff_rpr$font) && grepl("symbol|wingdings", tolower(eff_rpr$font))) {
        txt <- map_symbol_char(txt, eff_rpr$font)
      }
      if (!is.null(tab_state)) {
        tab_state$cursor_pt <- tab_state$cursor_pt + estimate_text_width_pt(
          txt, size_pt = eff_rpr$size_pt %||% 11, font = eff_rpr$font, bold = isTRUE(eff_rpr$bold)
        )
      }
      inner_parts <- c(inner_parts, html_escape(txt))
      plain_parts <- c(plain_parts, txt)
    } else if (loc == "tab") {
      # Snap to next Word tab stop (explicit p_tabs or defaultTabStop grid)
      def_tab <- ctx$default_tab_pt %||% 36
      cur_x <- if (!is.null(tab_state)) tab_state$cursor_pt else 0
      matched <- NULL
      if (!is.null(p_tabs) && length(p_tabs) > 0L) {
        ord <- order(vapply(p_tabs, function(tb) as.numeric(tb$pos_pt %||% 0), numeric(1L)))
        for (tb in p_tabs[ord]) {
          if (tb$pos_pt > cur_x + 0.5) {
            matched <- tb
            break
          }
        }
      }
      if (!is.null(matched)) {
        target_pt <- matched$pos_pt
        leader_val <- tolower(matched$leader %||% "none")
      } else {
        target_pt <- (floor((cur_x + 0.5) / def_tab) + 1) * def_tab
        leader_val <- "none"
      }
      tab_w <- max(2, target_pt - cur_x)
      if (!is.null(tab_state)) {
        tab_state$cursor_pt <- target_pt
        tab_state$has_tabs <- TRUE
      }
      if (leader_val %in% c("dot", "hyphen", "underscore")) {
        bstyle <- if (leader_val == "dot") "dotted" else if (leader_val == "hyphen") "dashed" else "solid"
        inner_parts <- c(inner_parts, paste0(
          "<span class=\"word2html-tab-leader\" style=\"width: ", fmt_pt(tab_w),
          "; border-bottom: 1pt ", bstyle, " currentColor; margin: 0 2pt;\"></span>"
        ))
      } else {
        inner_parts <- c(inner_parts, paste0(
          "<span class=\"word2html-tab\" style=\"width: ", fmt_pt(tab_w), ";\"></span>"
        ))
      }
      plain_parts <- c(plain_parts, "\t")
    } else if (loc == "br") {
      btype <- tolower(xml_attr(ch, "w:type", "textWrapping"))
      if (btype == "page") {
        has_page_break <- TRUE
      } else if (btype == "column") {
        inner_parts <- c(inner_parts, "<span class=\"word2html-col-break\"></span>")
        plain_parts <- c(plain_parts, "\n")
        if (!is.null(tab_state)) tab_state$cursor_pt <- tab_state$indent_left_pt
      } else {
        inner_parts <- c(inner_parts, "<br />")
        plain_parts <- c(plain_parts, "\n")
        if (!is.null(tab_state)) tab_state$cursor_pt <- tab_state$indent_left_pt
      }
    } else if (loc == "cr") {
      inner_parts <- c(inner_parts, "<br />")
      plain_parts <- c(plain_parts, "\n")
      if (!is.null(tab_state)) tab_state$cursor_pt <- tab_state$indent_left_pt
    } else if (loc == "noBreakHyphen") {
      inner_parts <- c(inner_parts, "&#8209;")
      plain_parts <- c(plain_parts, "\u2011")
    } else if (loc == "softHyphen") {
      inner_parts <- c(inner_parts, "&shy;")
    } else if (loc == "sym") {
      sym_font <- xml_attr(ch, "w:font", "Symbol")
      sym_char <- xml_attr(ch, "w:char", "")
      cp <- suppressWarnings(strtoi(sym_char, 16L))
      if (!is.na(cp) && cp > 0L) {
        mapped <- map_symbol_char(intToUtf8(cp), sym_font)
        inner_parts <- c(inner_parts, html_escape(mapped))
        plain_parts <- c(plain_parts, mapped)
      }
    } else if (loc == "drawing") {
      inner_parts <- c(inner_parts, docx_render_drawing(ch, ctx, rels, page_num = page_num, total_pages = total_pages))
    } else if (loc %in% c("pict", "object")) {
      inner_parts <- c(inner_parts, docx_render_pict(ch, ctx, rels, page_num = page_num, total_pages = total_pages))
    } else if (loc %in% c("oMath", "oMathPara")) {
      inner_parts <- c(inner_parts, docx_render_omml(ch, ctx, is_para = (loc == "oMathPara")))
      plain_parts <- c(plain_parts, docx_omml_plain_text(ch))
    } else if (loc == "footnoteReference") {
      fn_id <- xml_attr(ch, "w:id")
      if (!is.null(fn_id) && fn_id %in% names(ctx$footnotes)) {
        ctx$used_footnotes <- unique(c(ctx$used_footnotes, fn_id))
        fn_idx <- match(fn_id, ctx$used_footnotes)
        inner_parts <- c(inner_parts, paste0(
          "<a class=\"word2html-fn-ref\" href=\"#fn-", html_attr_escape(fn_id), "\">", fn_idx, "</a>"
        ))
        plain_parts <- c(plain_parts, paste0("[", fn_idx, "]"))
      }
    } else if (loc == "endnoteReference") {
      en_id <- xml_attr(ch, "w:id")
      if (!is.null(en_id) && en_id %in% names(ctx$endnotes)) {
        ctx$used_endnotes <- unique(c(ctx$used_endnotes, en_id))
        en_idx <- match(en_id, ctx$used_endnotes)
        inner_parts <- c(inner_parts, paste0(
          "<a class=\"word2html-fn-ref\" href=\"#en-", html_attr_escape(en_id), "\">",
          tolower(int_to_roman(en_idx)), "</a>"
        ))
      }
    } else if (loc == "pgNum") {
      inner_parts <- c(inner_parts, as.character(page_num))
      plain_parts <- c(plain_parts, as.character(page_num))
    }
  }

  inner_html <- paste0(inner_parts, collapse = "")
  plain_txt  <- paste0(plain_parts, collapse = "")
  if (!nzchar(inner_html)) {
    return(list(html = "", text = "", rpr = eff_rpr, has_page_break = has_page_break))
  }

  style_str <- docx_rpr_to_css(eff_rpr, ctx)
  dir_attr  <- if (isTRUE(eff_rpr$rtl)) " dir=\"rtl\"" else ""
  data_attrs <- paste0(
    if (!is.null(eff_rpr$font)) paste0(" data-font=\"", html_attr_escape(eff_rpr$font), "\"") else "",
    if (!is.null(eff_rpr$size_pt)) paste0(" data-size-pt=\"", fmt_num(eff_rpr$size_pt, 2L), "\"") else "",
    if (!is.null(eff_rpr$color)) paste0(" data-color=\"", html_attr_escape(eff_rpr$color), "\"") else ""
  )

  html <- paste0("<span class=\"word2html-run\"", dir_attr, data_attrs, " style=\"", style_str, "\">", inner_html, "</span>")
  list(html = html, text = plain_txt, rpr = eff_rpr, has_page_break = has_page_break)
}

# --- Paragraph Rendering -----------------------------------------------------

#' Render an OOXML <w:p> paragraph node
#' @noRd
docx_render_paragraph <- function(p_node, ctx, rels, in_table = FALSE,
                                  table_ppr = list(), table_rpr = list(),
                                  page_num = 1L, total_pages = 1L,
                                  prev_style_id = NULL, next_style_id = NULL,
                                  prev_borders = NULL, next_borders = NULL) {
  direct_ppr <- docx_parse_ppr(xml_child(p_node, local = "pPr"), ctx$theme)

  # Style cascade: docDefaults -> default paragraph style -> explicit pStyle -> table style -> direct pPr
  style_id <- direct_ppr$pStyle %||% ctx$styles$default_p_id
  resolved_style <- docx_resolve_style(ctx$styles, style_id)

  eff_ppr <- merge_props(ctx$styles$doc_pPr, resolved_style$pPr)
  if (length(table_ppr) > 0L) eff_ppr <- merge_props(eff_ppr, table_ppr)
  eff_ppr <- merge_props(eff_ppr, direct_ppr)

  # Properly merge tab stops across docDefaults -> style -> table -> direct pPr, honoring w:val="clear"
  eff_tabs <- ctx$styles$doc_pPr$tabs
  eff_tabs <- docx_merge_tabs(eff_tabs, resolved_style$pPr$tabs, resolved_style$pPr$cleared_tabs)
  if (length(table_ppr) > 0L) {
    eff_tabs <- docx_merge_tabs(eff_tabs, table_ppr$tabs, table_ppr$cleared_tabs)
  }
  eff_tabs <- docx_merge_tabs(eff_tabs, direct_ppr$tabs, direct_ppr$cleared_tabs)
  eff_ppr$tabs <- eff_tabs

  # OOXML §17.3.1.24 <w:pBdr><w:between>: merge borders across consecutive identical boxed paragraphs
  orig_borders <- eff_ppr$borders
  if (!is.null(orig_borders) && !is.null(orig_borders$between)) {
    if (!is.null(next_borders) && docx_borders_equal(orig_borders, next_borders)) {
      if (!is.null(orig_borders$between$css) && !identical(orig_borders$between$css, "none")) {
        eff_ppr$borders$bottom <- orig_borders$between
      } else {
        eff_ppr$borders$bottom <- NULL
      }
    }
    if (!is.null(prev_borders) && docx_borders_equal(prev_borders, orig_borders)) {
      eff_ppr$borders$top <- NULL
    }
  }

  # OOXML §17.3.1.9 contextualSpacing: suppress space before/after between consecutive same-style paragraphs
  if (isTRUE(eff_ppr$contextual_spacing)) {
    if (!is.null(prev_style_id) && identical(prev_style_id, style_id)) {
      eff_ppr$space_before_pt <- 0
    }
    if (!is.null(next_style_id) && identical(next_style_id, style_id)) {
      eff_ppr$space_after_pt <- 0
    }
  }

  # In Word, TableNormal suppresses docDefaults after-spacing inside table cells
  # unless explicitly set by direct pPr, table style, or a non-Normal paragraph style.
  if (isTRUE(in_table) &&
      is.null(direct_ppr$space_after_pt) &&
      is.null(table_ppr$space_after_pt) &&
      is.null(resolved_style$pPr$space_after_pt)) {
    eff_ppr$space_after_pt <- 0
  }

  # Base run properties for all runs in this paragraph.
  # OOXML §17.3.1.29: <w:pPr><w:rPr> formats ONLY the paragraph mark (empty ¶),
  # NEVER child <w:r> text runs! Merging it into eff_rpr would erroneously bold/style all runs.
  eff_rpr <- merge_props(ctx$styles$doc_rPr, resolved_style$rPr)
  if (length(table_rpr) > 0L) eff_rpr <- merge_props(eff_rpr, table_rpr)
  mark_rpr <- if (!is.null(direct_ppr$rPr)) merge_props(eff_rpr, direct_ppr$rPr) else eff_rpr

  # Resolve list numbering if numId present (either direct or inherited from style)
  marker_html <- ""
  marker_text <- ""
  is_list <- FALSE
  if (!is.null(eff_ppr$numId) && !identical(as.character(eff_ppr$numId), "0")) {
    mk <- docx_next_list_marker(ctx, eff_ppr$numId, eff_ppr$ilvl %||% 0L)
    if (!is.null(mk)) {
      is_list <- TRUE
      # Apply level paragraph indentation if direct pPr didn't override it
      if (!is.null(mk$lvl$pPr)) {
        lvl_ppr <- mk$lvl$pPr
        if (is.null(direct_ppr$indent_left_pt) && !is.null(lvl_ppr$indent_left_pt)) {
          eff_ppr$indent_left_pt <- lvl_ppr$indent_left_pt
        }
        if (is.null(direct_ppr$indent_hanging_pt) && is.null(direct_ppr$indent_first_pt) &&
            !is.null(lvl_ppr$indent_first_pt)) {
          eff_ppr$indent_first_pt   <- lvl_ppr$indent_first_pt
          eff_ppr$indent_hanging_pt <- lvl_ppr$indent_hanging_pt
        }
      }
      mk_rpr <- merge_props(eff_rpr, mk$lvl$rPr)
      # If bullet font was Symbol/Wingdings, render mapped Unicode with text font for crisp glyphs
      if (!is.null(mk_rpr$font) && grepl("symbol|wingdings", tolower(mk_rpr$font))) {
        mk_rpr$font <- eff_rpr$font %||% "Calibri"
      }
      hang_pt <- eff_ppr$indent_hanging_pt %||% 18
      suff_sp <- if (identical(mk$lvl$suff, "space")) " " else if (identical(mk$lvl$suff, "nothing")) "" else ""
      mk_css <- paste0(
        docx_rpr_to_css(mk_rpr, ctx),
        "; min-width: ", fmt_pt(max(10, hang_pt)), ";"
      )
      marker_text <- mk$text
      marker_html <- paste0(
        "<span class=\"word2html-list-marker\" style=\"", mk_css, "\">",
        html_escape(paste0(mk$text, suff_sp)), "</span>"
      )
    }
  }

  # Process inline children (unwrapping mc:AlternateContent, w:sdt, w:ins, w:moveTo, w:smartTag, w:customXml
  # and suppressing w:del / w:moveFrom)
  run_htmls <- character(0L)
  run_texts <- character(0L)
  run_asts  <- list()
  tab_state <- new.env(parent = emptyenv())
  tab_state$indent_left_pt <- eff_ppr$indent_left_pt %||% 0
  tab_state$cursor_pt <- (eff_ppr$indent_left_pt %||% 0) + (if (is_list) 0 else (eff_ppr$indent_first_pt %||% 0))
  tab_state$has_tabs <- FALSE

  # Stack for Word complex fields: fldChar(begin) -> instrText -> fldChar(separate) -> result -> fldChar(end)
  field_stack <- list()

  # Route rendered inline HTML to an active hyperlink field buffer (if inside one) or to run_htmls
  emit_html <- function(h) {
    if (!nzchar(h)) return(invisible(NULL))
    fs_len <- length(field_stack)
    if (fs_len > 0L) {
      for (fi in seq(fs_len, 1L, by = -1L)) {
        if (isTRUE(field_stack[[fi]]$is_hyperlink) && identical(field_stack[[fi]]$phase, "result")) {
          field_stack[[fi]]$buf_html <<- c(field_stack[[fi]]$buf_html, h)
          return(invisible(NULL))
        }
      }
    }
    run_htmls <<- c(run_htmls, h)
    invisible(NULL)
  }

  # Render unwrapped inline nodes inside a container (hyperlink, fldSimple)
  render_inline_children <- function(nodes, href_ast = NULL) {
    parts <- character(0L)
    for (sub_ch in docx_unwrap_nodes(nodes)) {
      sloc <- sub_ch$local
      if (sloc == "r") {
        rr <- docx_render_run(sub_ch, eff_rpr, ctx, rels, page_num, total_pages, eff_ppr$tabs, tab_state)
        if (nzchar(rr$html)) {
          parts <- c(parts, rr$html)
          run_texts <<- c(run_texts, rr$text)
          entry <- list(text = rr$text, rpr = rr$rpr)
          if (!is.null(href_ast)) entry$href <- href_ast
          run_asts[[length(run_asts) + 1L]] <<- entry
        }
      } else if (sloc == "drawing") {
        parts <- c(parts, docx_render_drawing(sub_ch, ctx, rels, page_num = page_num, total_pages = total_pages))
      } else if (sloc %in% c("pict", "object")) {
        parts <- c(parts, docx_render_pict(sub_ch, ctx, rels, page_num = page_num, total_pages = total_pages))
      } else if (sloc %in% c("oMath", "oMathPara")) {
        parts <- c(parts, docx_render_omml(sub_ch, ctx, is_para = (sloc == "oMathPara")))
        run_texts <<- c(run_texts, docx_omml_plain_text(sub_ch))
      }
    }
    paste0(parts, collapse = "")
  }

  p_inlines <- docx_unwrap_nodes(p_node$children)
  for (ch in p_inlines) {
    loc <- ch$local
    if (loc == "pPr") next

    if (loc == "bookmarkStart") {
      bname <- xml_attr(ch, "w:name")
      if (!is.null(bname) && nzchar(bname) && !startsWith(bname, "_")) {
        emit_html(paste0("<a id=\"", html_attr_escape(bname), "\"></a>"))
      }
      next
    }

    if (loc == "hyperlink") {
      rid    <- xml_attr(ch, "r:id")
      anchor <- xml_attr(ch, "w:anchor")
      raw_href <- NULL
      if (!is.null(rid) && !is.null(rels[[rid]])) {
        raw_href <- rels[[rid]]$target
        if (!is.null(anchor) && nzchar(anchor) && !grepl("#", raw_href, fixed = TRUE)) {
          raw_href <- paste0(raw_href, "#", anchor)
        }
      } else if (!is.null(anchor) && nzchar(anchor)) {
        raw_href <- paste0("#", anchor)
      }
      safe_href <- sanitize_href(raw_href)
      link_inner_html <- render_inline_children(ch$children, href_ast = safe_href)
      emit_html(docx_wrap_link(link_inner_html, raw_href))
      next
    }

    if (loc == "fldSimple") {
      raw_instr <- trimws(xml_attr(ch, "w:instr", ""))
      instr_up  <- toupper(raw_instr)
      if (grepl("^PAGE\\b", instr_up)) {
        val <- as.character(page_num)
        emit_html(paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(eff_rpr, ctx), "\">", val, "</span>"))
        run_texts <- c(run_texts, val)
      } else if (grepl("^NUMPAGES\\b", instr_up)) {
        val <- as.character(total_pages)
        emit_html(paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(eff_rpr, ctx), "\">", val, "</span>"))
        run_texts <- c(run_texts, val)
      } else {
        hl_url <- docx_parse_hyperlink_instr(raw_instr)
        if (!is.null(hl_url)) {
          safe_hl <- sanitize_href(hl_url)
          fld_inner <- render_inline_children(ch$children, href_ast = safe_hl)
          emit_html(docx_wrap_link(fld_inner, hl_url))
        } else {
          emit_html(render_inline_children(ch$children))
        }
      }
      next
    }

    if (loc %in% c("oMath", "oMathPara")) {
      m_html <- docx_render_omml(ch, ctx, is_para = (loc == "oMathPara"))
      if (nzchar(m_html)) {
        emit_html(m_html)
        run_texts <- c(run_texts, docx_omml_plain_text(ch))
      }
      next
    }

    if (loc == "drawing") {
      emit_html(docx_render_drawing(ch, ctx, rels, page_num = page_num, total_pages = total_pages))
      next
    }

    if (loc %in% c("pict", "object")) {
      emit_html(docx_render_pict(ch, ctx, rels, page_num = page_num, total_pages = total_pages))
      next
    }

    if (loc == "r") {
      # Check for complex field markers inside run
      fc <- xml_child(ch, local = "fldChar")
      if (!is.null(fc)) {
        fct <- tolower(xml_attr(fc, "w:fldCharType", ""))
        if (fct == "begin") {
          field_stack[[length(field_stack) + 1L]] <- list(
            phase           = "instr",
            instr           = "",
            buf_html        = character(0L),
            is_hyperlink    = FALSE,
            href            = NULL,
            emitted_special = FALSE
          )
        } else if (fct == "separate" && length(field_stack) > 0L) {
          top_i <- length(field_stack)
          field_stack[[top_i]]$phase <- "result"
          hl_url <- docx_parse_hyperlink_instr(field_stack[[top_i]]$instr)
          if (!is.null(hl_url)) {
            field_stack[[top_i]]$is_hyperlink <- TRUE
            field_stack[[top_i]]$href <- hl_url
          }
        } else if (fct == "end" && length(field_stack) > 0L) {
          top_i <- length(field_stack)
          top_fld <- field_stack[[top_i]]
          field_stack <- if (top_i > 1L) field_stack[seq_len(top_i - 1L)] else list()
          if (isTRUE(top_fld$is_hyperlink)) {
            wrapped <- docx_wrap_link(paste0(top_fld$buf_html, collapse = ""), top_fld$href)
            emit_html(wrapped)
          } else if (identical(top_fld$phase, "instr")) {
            # Field with no separate/result (e.g., uncached PAGE / NUMPAGES)
            fi <- toupper(trimws(top_fld$instr))
            if (grepl("^PAGE\\b", fi)) {
              val <- as.character(page_num)
              emit_html(paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(eff_rpr, ctx), "\">", val, "</span>"))
              run_texts <- c(run_texts, val)
            } else if (grepl("^NUMPAGES\\b", fi)) {
              val <- as.character(total_pages)
              emit_html(paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(eff_rpr, ctx), "\">", val, "</span>"))
              run_texts <- c(run_texts, val)
            }
          }
        }
        next
      }

      itxt <- xml_child(ch, local = "instrText")
      if (!is.null(itxt)) {
        if (length(field_stack) > 0L) {
          top_i <- length(field_stack)
          if (identical(field_stack[[top_i]]$phase, "instr")) {
            field_stack[[top_i]]$instr <- paste0(field_stack[[top_i]]$instr, xml_text(itxt))
          }
        }
        next
      }

      # Suppress runs inside field instruction phase
      if (length(field_stack) > 0L) {
        top_i <- length(field_stack)
        if (identical(field_stack[[top_i]]$phase, "instr")) next

        if (identical(field_stack[[top_i]]$phase, "result")) {
          fi <- toupper(trimws(field_stack[[top_i]]$instr))
          if (grepl("^PAGE\\b", fi)) {
            if (!isTRUE(field_stack[[top_i]]$emitted_special)) {
              val <- as.character(page_num)
              rpr_loc <- merge_props(eff_rpr, docx_parse_rpr(xml_child(ch, local = "rPr"), ctx$theme))
              emit_html(paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(rpr_loc, ctx), "\">", val, "</span>"))
              run_texts <- c(run_texts, val)
              field_stack[[top_i]]$emitted_special <- TRUE
            }
            next
          }
          if (grepl("^NUMPAGES\\b", fi)) {
            if (!isTRUE(field_stack[[top_i]]$emitted_special)) {
              val <- as.character(total_pages)
              rpr_loc <- merge_props(eff_rpr, docx_parse_rpr(xml_child(ch, local = "rPr"), ctx$theme))
              emit_html(paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(rpr_loc, ctx), "\">", val, "</span>"))
              run_texts <- c(run_texts, val)
              field_stack[[top_i]]$emitted_special <- TRUE
            }
            next
          }
        }
      }

      rr <- docx_render_run(ch, eff_rpr, ctx, rels, page_num, total_pages, eff_ppr$tabs, tab_state)
      if (nzchar(rr$html)) {
        emit_html(rr$html)
        run_texts <- c(run_texts, rr$text)
        run_asts[[length(run_asts) + 1L]] <- list(text = rr$text, rpr = rr$rpr)
      }
    }
  }

  # Flush any unclosed complex hyperlink field cleanly so text is never lost
  while (length(field_stack) > 0L) {
    top_i <- length(field_stack)
    top_fld <- field_stack[[top_i]]
    field_stack <- if (top_i > 1L) field_stack[seq_len(top_i - 1L)] else list()
    if (isTRUE(top_fld$is_hyperlink) && length(top_fld$buf_html) > 0L) {
      wrapped <- docx_wrap_link(paste0(top_fld$buf_html, collapse = ""), top_fld$href)
      emit_html(wrapped)
    }
  }

  content_html <- paste0(marker_html, paste0(run_htmls, collapse = ""))
  plain_text   <- paste0(run_texts, collapse = "")
  is_empty <- !nzchar(content_html)
  if (is_empty) {
    # Word renders empty paragraphs with the line-height/font of paragraph mark rPr
    content_html <- paste0("<span class=\"word2html-run\" style=\"", docx_rpr_to_css(mark_rpr, ctx), "\">&nbsp;</span>")
  }

  # Detect heading level for outline / TOC anchor
  heading_lvl <- NULL
  if (!in_table) {
    if (!is.null(eff_ppr$outline_lvl) && eff_ppr$outline_lvl >= 0L && eff_ppr$outline_lvl <= 5L) {
      heading_lvl <- eff_ppr$outline_lvl + 1L
    } else if (!is.null(style_id) && grepl("^heading\\s*[1-6]$", tolower(resolved_style$name %||% style_id))) {
      heading_lvl <- as.integer(sub("^heading\\s*([1-6])$", "\\1", tolower(resolved_style$name %||% style_id)))
    } else if (!is.null(style_id) && identical(tolower(resolved_style$name %||% style_id), "title")) {
      heading_lvl <- 1L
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

  is_hr_para <- is_empty && isTRUE(in_table) && !is.null(eff_ppr$borders) &&
    ((!is.null(eff_ppr$borders$top) && !identical(eff_ppr$borders$top$css, "none")) ||
     (!is.null(eff_ppr$borders$bottom) && !identical(eff_ppr$borders$bottom$css, "none")))

  if (is_hr_para) {
    content_html <- ""
  }

  p_css <- docx_ppr_to_css(eff_ppr, in_table = in_table)
  # Ensure paragraph itself carries base font-size for accurate line-box strut metrics.
  # For empty paragraphs, use mark_rpr (paragraph mark font size, e.g. 4pt in HR cells).
  # For non-empty paragraphs, use the minimum/first run's font-size so an unused larger
  # style default (e.g. Normal=12pt when all runs are 11pt) never inflates line-height!
  if (is_hr_para) {
    p_css <- paste0(p_css, "; padding-top: 0pt; padding-bottom: 0pt; height: 0pt; line-height: 0; font-size: 0pt")
  } else {
    p_metric_rpr <- if (is_empty) {
      mark_rpr
    } else if (length(run_asts) > 0L && !is.null(run_asts[[1L]]$rpr)) {
      # Pick smallest positive run size_pt so CSS strut never exceeds actual run height
      run_sizes <- vapply(run_asts, function(ra) {
        s <- ra$rpr$size_pt
        if (is.null(s) || is.na(s)) NA_real_ else as.numeric(s)
      }, numeric(1L))
      valid_idx <- which(!is.na(run_sizes) & run_sizes > 0)
      if (length(valid_idx) > 0L) {
        min_idx <- valid_idx[which.min(run_sizes[valid_idx])]
        run_asts[[min_idx]]$rpr
      } else {
        eff_rpr
      }
    } else {
      eff_rpr
    }
    if (!is.null(p_metric_rpr$font))    p_css <- paste0(p_css, "; font-family: ", word_font_stack(p_metric_rpr$font))
    if (!is.null(p_metric_rpr$size_pt)) p_css <- paste0(p_css, "; font-size: ", fmt_pt(p_metric_rpr$size_pt))
  }

  cls <- paste(c(
    "word2html-p",
    if (is_empty)   "word2html-empty-p",
    if (is_hr_para) "word2html-hr-p",
    if (is_list)    "word2html-list-p"
  ), collapse = " ")

  tag <- if (!is.null(heading_lvl)) paste0("h", min(6L, heading_lvl)) else "p"
  dir_attr   <- if (isTRUE(eff_ppr$bidi)) " dir=\"rtl\"" else ""
  style_attr <- if (!is.null(style_id)) paste0(" data-style=\"", html_attr_escape(style_id), "\"") else ""
  list_attr  <- if (is_list) paste0(" data-list-marker=\"", html_attr_escape(marker_text), "\"") else ""
  tab_attrs  <- if (isTRUE(tab_state$has_tabs)) {
    tabs_ser <- serialize_tabs_attr(eff_ppr$tabs)
    paste0(
      " data-has-tabs=\"1\" data-default-tab-pt=\"", fmt_num(ctx$default_tab_pt %||% 36, 2L),
      "\" data-indent-left-pt=\"", fmt_num(eff_ppr$indent_left_pt %||% 0, 2L), "\"",
      if (nzchar(tabs_ser)) paste0(" data-tabs=\"", html_attr_escape(tabs_ser), "\"") else ""
    )
  } else ""

  html <- paste0(
    "<", tag, " class=\"", cls, "\"", dir_attr, anchor_attr, style_attr, list_attr, tab_attrs,
    " style=\"", p_css, "\">", content_html, "</", tag, ">"
  )

  if (!in_table) ctx$paragraphs_count <- ctx$paragraphs_count + 1L

  list(
    html = html,
    ast  = list(
      type        = "paragraph",
      style       = style_id,
      heading_lvl = heading_lvl,
      text        = plain_text,
      list_marker = if (is_list) marker_text else NULL,
      ppr         = eff_ppr,
      runs        = run_asts
    )
  )
}

# --- Table Rendering (Exact Word Table Grid, Merges, Borders & Conditional Styles) ---

#' Render an OOXML <w:tbl> node with full Word fidelity
#' @noRd
docx_render_table <- function(tbl_node, ctx, rels, page_num = 1L, total_pages = 1L) {
  direct_tblpr <- docx_parse_tblpr(xml_child(tbl_node, local = "tblPr"), ctx$theme)
  style_id <- direct_tblpr$tblStyle %||% ctx$styles$default_tbl_id
  resolved_tbl_style <- docx_resolve_style(ctx$styles, style_id)

  eff_tblpr <- merge_props(resolved_tbl_style$tblPr, direct_tblpr)
  look <- eff_tblpr$look %||% list(
    firstRow = TRUE, lastRow = FALSE, firstColumn = FALSE,
    lastColumn = FALSE, noHBand = FALSE, noVBand = TRUE
  )

  # Parse column grid (<w:tblGrid><w:gridCol w:w="..."/>)
  grid_node <- xml_child(tbl_node, local = "tblGrid")
  grid_cols_pt <- numeric(0L)
  if (!is.null(grid_node)) {
    for (gc in xml_children(grid_node, local = "gridCol")) {
      w <- twips_to_pt(xml_attr(gc, "w:w"))
      if (!is.null(w)) grid_cols_pt <- c(grid_cols_pt, w)
    }
  }

  # Collect all rows (unwrapping w:sdt, w:ins, mc:AlternateContent) and skip deleted rows (<w:trPr><w:del/>)
  raw_tbl_kids <- docx_unwrap_nodes(tbl_node$children)
  tr_nodes <- list()
  for (tk in raw_tbl_kids) {
    if (identical(tk$local, "tr") && !docx_row_is_deleted(tk)) {
      tr_nodes[[length(tr_nodes) + 1L]] <- tk
    }
  }
  n_rows <- length(tr_nodes)
  if (n_rows == 0L) return(list(html = "", ast = NULL))

  rows_data <- vector("list", n_rows)
  max_cols <- length(grid_cols_pt)

  for (r in seq_len(n_rows)) {
    tr <- tr_nodes[[r]]
    trpr <- xml_child(tr, local = "trPr")
    is_hdr <- !is.null(trpr) && isTRUE(docx_parse_bool(xml_child(trpr, local = "tblHeader")))
    trh_node <- if (!is.null(trpr)) xml_child(trpr, local = "trHeight") else NULL
    row_h_pt <- if (!is.null(trh_node)) twips_to_pt(xml_attr(trh_node, "w:val")) else NULL
    row_h_rule <- if (!is.null(trh_node)) tolower(xml_attr(trh_node, "w:hRule", "atLeast")) else NULL
    cant_split <- !is.null(trpr) && isTRUE(docx_parse_bool(xml_child(trpr, local = "cantSplit")))

    gb_node <- if (!is.null(trpr)) xml_child(trpr, local = "gridBefore") else NULL
    ga_node <- if (!is.null(trpr)) xml_child(trpr, local = "gridAfter")  else NULL
    grid_before <- if (!is.null(gb_node)) suppressWarnings(as.integer(xml_attr(gb_node, "w:val", "0"))) else 0L
    grid_after  <- if (!is.null(ga_node)) suppressWarnings(as.integer(xml_attr(ga_node, "w:val", "0"))) else 0L
    if (is.na(grid_before) || grid_before < 0L) grid_before <- 0L
    if (is.na(grid_after)  || grid_after  < 0L) grid_after  <- 0L
    w_before <- if (!is.null(trpr)) docx_parse_width(xml_child(trpr, local = "wBefore")) else NULL
    w_after  <- if (!is.null(trpr)) docx_parse_width(xml_child(trpr, local = "wAfter"))  else NULL

    # Unwrap cells inside <w:tr> (supports w:sdt, w:ins, mc:AlternateContent)
    tr_kids <- docx_unwrap_nodes(tr$children)
    tc_nodes <- list()
    for (tk in tr_kids) {
      if (identical(tk$local, "tc")) tc_nodes[[length(tc_nodes) + 1L]] <- tk
    }

    cells <- list()
    col_cursor <- 1L + grid_before
    for (tc in tc_nodes) {
      tcpr <- docx_parse_tcpr(xml_child(tc, local = "tcPr"), ctx$theme)
      cspan <- tcpr$gridSpan %||% 1L
      cells[[length(cells) + 1L]] <- list(
        node      = tc,
        tcpr      = tcpr,
        col_start = col_cursor,
        col_end   = col_cursor + cspan - 1L,
        colspan   = cspan,
        rowspan   = 1L,
        skip      = FALSE
      )
      col_cursor <- col_cursor + cspan
    }
    row_total_cols <- (col_cursor - 1L) + grid_after
    if (row_total_cols > max_cols) max_cols <- row_total_cols
    rows_data[[r]] <- list(
      is_header   = is_hdr,
      height_pt   = row_h_pt,
      height_rule = row_h_rule,
      cant_split  = cant_split,
      grid_before = grid_before,
      grid_after  = grid_after,
      w_before    = w_before,
      w_after     = w_after,
      last_col_end = col_cursor - 1L,
      cells       = cells
    )
  }

  # Resolve vertical merges (w:vMerge="restart" / "continue") -> exact rowspan
  # Tracks active_vmerge across all spanned grid columns (col_start:col_end) so multi-column
  # gridSpan + vMerge never corrupts column indices or double-increments rowspan.
  n_grid <- max(1L, max_cols)
  active_vmerge <- vector("list", n_grid)
  for (r in seq_len(n_rows)) {
    visited_cols <- logical(n_grid)
    inc_owners <- character(0L)
    for (ci in seq_along(rows_data[[r]]$cells)) {
      cell <- rows_data[[r]]$cells[[ci]]
      span_cols <- seq.int(cell$col_start, min(n_grid, cell$col_end))
      visited_cols[span_cols] <- TRUE
      vm <- cell$tcpr$vMerge
      if (identical(vm, "restart")) {
        owner_info <- list(row = r, cell_idx = ci, col_start = cell$col_start, col_end = cell$col_end)
        for (k in span_cols) active_vmerge[[k]] <- owner_info
      } else if (identical(vm, "continue")) {
        owner <- active_vmerge[[cell$col_start]]
        if (!is.null(owner)) {
          okey <- paste0(owner$row, ":", owner$cell_idx)
          if (!(okey %in% inc_owners)) {
            rows_data[[owner$row]]$cells[[owner$cell_idx]]$rowspan <-
              rows_data[[owner$row]]$cells[[owner$cell_idx]]$rowspan + 1L
            inc_owners <- c(inc_owners, okey)
          }
          rows_data[[r]]$cells[[ci]]$skip <- TRUE
        } else {
          for (k in span_cols) active_vmerge[k] <- list(NULL)
        }
      } else {
        for (k in span_cols) active_vmerge[k] <- list(NULL)
      }
    }
    for (k in seq_len(n_grid)) {
      if (!visited_cols[k]) active_vmerge[k] <- list(NULL)
    }
  }

  # Helper: resolve conditional style properties for cell at (r, col_start..col_end)
  get_cond_props <- function(r, cell) {
    csp <- resolved_tbl_style$tblStylePr
    if (is.null(csp) || length(csp) == 0L) {
      return(list(pPr = list(), rPr = list(), tcPr = list()))
    }
    ppr  <- list()
    rpr  <- list()
    tcpr <- resolved_tbl_style$tcPr %||% list()

    apply_cond <- function(key) {
      if (!is.null(csp[[key]])) {
        ppr  <<- merge_props(ppr,  csp[[key]]$pPr)
        rpr  <<- merge_props(rpr,  csp[[key]]$rPr)
        tcpr <<- merge_props(tcpr, csp[[key]]$tcPr)
      }
    }
    # Banded rows/cols first (lower precedence)
    if (!isTRUE(look$noHBand)) {
      data_row <- if (isTRUE(look$firstRow)) r - 1L else r
      if (data_row >= 1L) {
        if (data_row %% 2L == 1L) apply_cond("band1Horz") else apply_cond("band2Horz")
      }
    }
    if (!isTRUE(look$noVBand)) {
      if (cell$col_start %% 2L == 1L) apply_cond("band1Vert") else apply_cond("band2Vert")
    }
    if (isTRUE(look$firstColumn) && cell$col_start == 1L)       apply_cond("firstCol")
    if (isTRUE(look$lastColumn)  && cell$col_end   == max_cols) apply_cond("lastCol")
    if (isTRUE(look$firstRow)    && r == 1L)                    apply_cond("firstRow")
    if (isTRUE(look$lastRow)     && r == n_rows)                apply_cond("lastRow")
    if (isTRUE(look$firstRow) && isTRUE(look$firstColumn) && r == 1L && cell$col_start == 1L) apply_cond("nwCell")
    if (isTRUE(look$firstRow) && isTRUE(look$lastColumn)  && r == 1L && cell$col_end == max_cols) apply_cond("neCell")
    if (isTRUE(look$lastRow)  && isTRUE(look$firstColumn) && r == n_rows && cell$col_start == 1L) apply_cond("swCell")
    if (isTRUE(look$lastRow)  && isTRUE(look$lastColumn)  && r == n_rows && cell$col_end == max_cols) apply_cond("seCell")
    list(pPr = ppr, rPr = rpr, tcPr = tcpr)
  }

  # Table-level borders and default cell margins
  tbl_bdr <- eff_tblpr$borders %||% list()
  tbl_mar <- eff_tblpr$cell_margins %||% list(top = 0, bottom = 0, left = 5.4, right = 5.4)

  # Build <colgroup> from gridCol
  colgroup_html <- ""
  if (length(grid_cols_pt) > 0L) {
    cols_tags <- vapply(grid_cols_pt, function(w) {
      paste0("<col style=\"width: ", fmt_pt(w), ";\" />")
    }, character(1L))
    colgroup_html <- paste0("<colgroup>", paste0(cols_tags, collapse = ""), "</colgroup>")
  }

  # Table CSS: honor Word's AutoFit (default) vs Fixed layout strictly!
  is_fixed_layout <- identical(eff_tblpr$layout, "fixed")
  tbl_props <- list()
  if (is_fixed_layout) {
    tbl_props[["table-layout"]] <- "fixed"
    if (!is.null(eff_tblpr$width) && !is.null(eff_tblpr$width$css) && eff_tblpr$width$css != "auto") {
      tbl_props[["width"]] <- eff_tblpr$width$css
    } else if (length(grid_cols_pt) > 0L) {
      tbl_props[["width"]] <- fmt_pt(sum(grid_cols_pt))
    } else {
      tbl_props[["width"]] <- "100%"
    }
  } else {
    # Word AutoFit: expand columns naturally to avoid mid-word breaks while respecting target width
    tbl_props[["table-layout"]] <- "auto"
    if (!is.null(eff_tblpr$width) && !is.null(eff_tblpr$width$css) && eff_tblpr$width$css != "auto") {
      tbl_props[["width"]] <- eff_tblpr$width$css
    } else {
      tbl_props[["width"]] <- "auto"
    }
  }
  # Compute Word's exact left border offset:
  # Per OOXML §17.4.51, w:tblInd is measured to column 1's inner text edge, so the
  # outer left table border sits at (tblInd - first_cell_left_margin).
  # E.g. Word writes tblInd=108 twips (5.4pt) with 5.4pt cell margin -> border at 0pt (flush with text margin).
  first_cell_left_pad <- if (length(rows_data[[1L]]$cells) > 0L && (rows_data[[1L]]$grid_before %||% 0L) == 0L) {
    rows_data[[1L]]$cells[[1L]]$tcpr$margins$left %||% tbl_mar$left %||% 5.4
  } else {
    tbl_mar$left %||% 5.4
  }
  if (!is.null(eff_tblpr$align) && eff_tblpr$align == "center") {
    tbl_props[["margin-left"]]  <- "auto"
    tbl_props[["margin-right"]] <- "auto"
  } else if (!is.null(eff_tblpr$align) && eff_tblpr$align == "right") {
    tbl_props[["margin-left"]]  <- "auto"
    tbl_props[["margin-right"]] <- "0"
  } else if (!is.null(eff_tblpr$indent_pt)) {
    border_left_pt <- eff_tblpr$indent_pt - first_cell_left_pad
    if (abs(border_left_pt) > 0.05) {
      tbl_props[["margin-left"]] <- fmt_pt(border_left_pt)
      if (border_left_pt < 0) {
        tbl_props[["max-width"]] <- "none"
      }
    }
  }
  if (!is.null(eff_tblpr$cell_spacing_pt) && eff_tblpr$cell_spacing_pt > 0) {
    tbl_props[["border-collapse"]] <- "separate"
    tbl_props[["border-spacing"]]  <- fmt_pt(eff_tblpr$cell_spacing_pt * 2)
  }
  if (!is.null(eff_tblpr$bg) && !identical(eff_tblpr$bg, "transparent")) {
    tbl_props[["background-color"]] <- eff_tblpr$bg
  }

  # Render rows into <thead> (leading tblHeader rows) and <tbody>
  thead_rows <- character(0L)
  tbody_rows <- character(0L)
  ast_rows   <- list()
  in_thead   <- TRUE

  for (r in seq_len(n_rows)) {
    rd <- rows_data[[r]]
    if (!rd$is_header) in_thead <- FALSE
    tr_props <- list()
    if (!is.null(rd$height_pt)) {
      tr_props[["height"]] <- fmt_pt(rd$height_pt)
    }
    if (isTRUE(rd$cant_split)) {
      tr_props[["break-inside"]] <- "avoid"
    }

    cell_htmls <- character(0L)
    ast_cells  <- list()

    # Emit leading invisible spacer cells for <w:gridBefore>
    if ((rd$grid_before %||% 0L) > 0L) {
      if (length(grid_cols_pt) > 0L) {
        for (gk in seq_len(rd$grid_before)) {
          sp_w <- if (gk <= length(grid_cols_pt)) paste0(" width: ", fmt_pt(grid_cols_pt[gk]), ";") else ""
          cell_htmls <- c(cell_htmls, paste0(
            "<td class=\"word2html-grid-spacer\" style=\"border: none; background: transparent; padding: 0;", sp_w, "\"></td>"
          ))
        }
      } else {
        sp_w <- if (!is.null(rd$w_before) && !is.null(rd$w_before$css) && rd$w_before$css != "auto") {
          paste0(" width: ", rd$w_before$css, ";")
        } else ""
        cs_attr <- if (rd$grid_before > 1L) paste0(" colspan=\"", rd$grid_before, "\"") else ""
        cell_htmls <- c(cell_htmls, paste0(
          "<td class=\"word2html-grid-spacer\"", cs_attr,
          " style=\"border: none; background: transparent; padding: 0;", sp_w, "\"></td>"
        ))
      }
    }

    for (ci in seq_along(rd$cells)) {
      cell <- rd$cells[[ci]]
      if (isTRUE(cell$skip)) next

      cond <- get_cond_props(r, cell)
      eff_tcpr <- merge_props(cond$tcPr, cell$tcpr)

      # Border precedence: direct tcBorders > conditional tcBorders > table borders
      cb <- eff_tcpr$borders %||% list()
      is_top    <- (r == 1L)
      is_bottom <- (r + cell$rowspan - 1L == n_rows)
      is_left   <- (cell$col_start == 1L) || ((rd$grid_before %||% 0L) > 0L && ci == 1L)
      is_right  <- (cell$col_end == max_cols) || ((rd$grid_after %||% 0L) > 0L && ci == length(rd$cells))

      resolve_side <- function(side, is_outer, inside_key) {
        if (!is.null(cb[[side]]) && !is.null(cb[[side]]$css)) return(cb[[side]]$css)
        if (is_outer) {
          if (!is.null(tbl_bdr[[side]]) && !is.null(tbl_bdr[[side]]$css)) return(tbl_bdr[[side]]$css)
        } else {
          if (!is.null(tbl_bdr[[inside_key]]) && !is.null(tbl_bdr[[inside_key]]$css)) return(tbl_bdr[[inside_key]]$css)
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

      # Diagonal cell borders (<w:tl2br> / <w:tr2bl>) via CSS linear-gradient magic corners
      diag_grads <- character(0L)
      if (!is.null(cb$tl2br) && !is.null(cb$tl2br$css) && !identical(cb$tl2br$css, "none")) {
        dcol <- cb$tl2br$color %||% "#000000"
        dw <- max(0.5, cb$tl2br$width_pt %||% 0.5)
        half_w <- fmt_pt(dw / 2)
        diag_grads <- c(diag_grads, paste0(
          "linear-gradient(to top right, transparent calc(50% - ", half_w, "), ",
          dcol, " calc(50% - ", half_w, "), ", dcol, " calc(50% + ", half_w, "), transparent calc(50% + ", half_w, "))"
        ))
      }
      if (!is.null(cb$tr2bl) && !is.null(cb$tr2bl$css) && !identical(cb$tr2bl$css, "none")) {
        dcol <- cb$tr2bl$color %||% "#000000"
        dw <- max(0.5, cb$tr2bl$width_pt %||% 0.5)
        half_w <- fmt_pt(dw / 2)
        diag_grads <- c(diag_grads, paste0(
          "linear-gradient(to bottom right, transparent calc(50% - ", half_w, "), ",
          dcol, " calc(50% - ", half_w, "), ", dcol, " calc(50% + ", half_w, "), transparent calc(50% + ", half_w, "))"
        ))
      }
      if (length(diag_grads) > 0L) {
        td_props[["background-image"]] <- paste(diag_grads, collapse = ", ")
      }

      # Background shading
      bg <- eff_tcpr$bg %||% eff_tblpr$bg
      if (!is.null(bg) && !identical(bg, "transparent")) {
        td_props[["background-color"]] <- bg
      }

      # Vertical alignment
      td_props[["vertical-align"]] <- eff_tcpr$vAlign %||% "top"

      # Apply explicit row height directly onto non-rowspan cells so Chrome/Blink
      # honors exact Word trHeight splits adjacent to rowspan="2" cells (e.g. section-title rules)
      if (!is.null(rd$height_pt) && rd$height_pt > 0 && cell$rowspan == 1L) {
        td_props[["height"]] <- fmt_pt(rd$height_pt)
      }

      # Cell margins (padding)
      cm <- merge_props(tbl_mar, eff_tcpr$margins)
      td_props[["padding-top"]]    <- fmt_pt(cm$top %||% 0)
      td_props[["padding-right"]]  <- fmt_pt(cm$right %||% 5.4)
      td_props[["padding-bottom"]] <- fmt_pt(cm$bottom %||% 0)
      td_props[["padding-left"]]   <- fmt_pt(cm$left %||% 5.4)

      # Explicit cell width: fixed layout uses strict width; AutoFit-to-contents uses min-width so short cells never prematurely wrap
      if (!is.null(eff_tcpr$width) && !is.null(eff_tcpr$width$css) && eff_tcpr$width$css != "auto") {
        if (!is_fixed_layout && identical(tbl_props[["width"]], "auto") && identical(eff_tcpr$width$unit, "pt")) {
          td_props[["min-width"]] <- eff_tcpr$width$css
        } else {
          td_props[["width"]] <- eff_tcpr$width$css
        }
      }
      if (isTRUE(eff_tcpr$noWrap)) {
        td_props[["white-space"]] <- "nowrap"
      }

      # Render cell block children (unwrapping w:sdt, w:ins, mc:AlternateContent, suppressing deleted paras)
      cell_inner <- character(0L)
      cell_texts <- character(0L)
      tbl_ppr <- merge_props(resolved_tbl_style$pPr, cond$pPr)
      tbl_rpr <- merge_props(resolved_tbl_style$rPr, cond$rPr)

      raw_cell_els <- docx_unwrap_nodes(cell$node$children)
      keep_cel <- vapply(raw_cell_els, function(b) {
        if (identical(b$local, "p")) !docx_para_is_deleted(b) else (b$local %in% c("tbl", "oMathPara", "altChunk"))
      }, logical(1L))
      cell_els <- raw_cell_els[keep_cel]
      n_cel <- length(cell_els)
      cel_sids <- vapply(cell_els, function(b) {
        if (!identical(b$local, "p")) return(NA_character_)
        ppr_n <- xml_child(b, local = "pPr")
        ps_n  <- if (!is.null(ppr_n)) xml_child(ppr_n, local = "pStyle") else NULL
        if (!is.null(ps_n)) xml_attr(ps_n, "w:val", NA_character_) else (ctx$styles$default_p_id %||% NA_character_)
      }, character(1L))
      cel_bdrs <- lapply(cell_els, function(b) {
        if (identical(b$local, "p")) docx_para_eff_borders(b, ctx, table_ppr = tbl_ppr) else NULL
      })

      for (ci_el in seq_len(n_cel)) {
        cch <- cell_els[[ci_el]]
        if (cch$local == "p") {
          p_sid <- if (ci_el > 1L && !is.na(cel_sids[ci_el - 1L])) cel_sids[ci_el - 1L] else NULL
          n_sid <- if (ci_el < n_cel && !is.na(cel_sids[ci_el + 1L])) cel_sids[ci_el + 1L] else NULL
          p_bdr <- if (ci_el > 1L) cel_bdrs[[ci_el - 1L]] else NULL
          n_bdr <- if (ci_el < n_cel) cel_bdrs[[ci_el + 1L]] else NULL
          pr <- docx_render_paragraph(cch, ctx, rels, in_table = TRUE,
                                      table_ppr = tbl_ppr, table_rpr = tbl_rpr,
                                      page_num = page_num, total_pages = total_pages,
                                      prev_style_id = p_sid, next_style_id = n_sid,
                                      prev_borders = p_bdr, next_borders = n_bdr)
          cell_inner <- c(cell_inner, pr$html)
          cell_texts <- c(cell_texts, pr$ast$text)
        } else if (cch$local == "tbl") {
          nt <- docx_render_table(cch, ctx, rels, page_num = page_num, total_pages = total_pages)
          cell_inner <- c(cell_inner, nt$html)
        } else if (cch$local == "oMathPara") {
          cell_inner <- c(cell_inner, docx_render_omml(cch, ctx, is_para = TRUE))
          cell_texts <- c(cell_texts, docx_omml_plain_text(cch))
        } else if (cch$local == "altChunk") {
          cell_inner <- c(cell_inner, docx_render_altchunk(cch, ctx, rels)$inline_html)
        }
      }

      cell_inner_html <- paste0(cell_inner, collapse = "")
      # Vertical cell text direction (<w:textDirection w:val="tbRl|btLr|tbRlV|btLrV"/>)
      tdir <- tolower(eff_tcpr$textDirection %||% "")
      if (tdir %in% c("tbrl", "tbrlv")) {
        cell_inner_html <- paste0("<div class=\"word2html-vtext-tbrl\">", cell_inner_html, "</div>")
      } else if (tdir %in% c("btlr", "btlrv")) {
        cell_inner_html <- paste0("<div class=\"word2html-vtext-btlr\">", cell_inner_html, "</div>")
      }

      cell_tag <- if (in_thead && rd$is_header) "th" else "td"
      span_attrs <- paste0(
        if (cell$colspan > 1L) paste0(" colspan=\"", cell$colspan, "\"") else "",
        if (cell$rowspan > 1L) paste0(" rowspan=\"", cell$rowspan, "\"") else "",
        if (!is.null(bg)) paste0(" data-bg=\"", html_attr_escape(bg), "\"") else ""
      )
      cell_htmls <- c(cell_htmls, paste0(
        "<", cell_tag, span_attrs, " style=\"", css_style_str(td_props), "\">",
        cell_inner_html, "</", cell_tag, ">"
      ))
      ast_cells[[length(ast_cells) + 1L]] <- list(
        colspan = cell$colspan,
        rowspan = cell$rowspan,
        text    = paste(cell_texts, collapse = "\n"),
        bg      = bg,
        borders = list(top = bt, bottom = bb, left = bl, right = br),
        vAlign  = td_props[["vertical-align"]],
        padding = cm
      )
    }

    # Emit trailing invisible spacer cells for <w:gridAfter>
    if ((rd$grid_after %||% 0L) > 0L) {
      if (length(grid_cols_pt) > 0L) {
        start_col <- (rd$last_col_end %||% 0L) + 1L
        for (gk in seq_len(rd$grid_after)) {
          gidx <- start_col + gk - 1L
          sp_w <- if (gidx <= length(grid_cols_pt)) paste0(" width: ", fmt_pt(grid_cols_pt[gidx]), ";") else ""
          cell_htmls <- c(cell_htmls, paste0(
            "<td class=\"word2html-grid-spacer\" style=\"border: none; background: transparent; padding: 0;", sp_w, "\"></td>"
          ))
        }
      } else {
        sp_w <- if (!is.null(rd$w_after) && !is.null(rd$w_after$css) && rd$w_after$css != "auto") {
          paste0(" width: ", rd$w_after$css, ";")
        } else ""
        cs_attr <- if (rd$grid_after > 1L) paste0(" colspan=\"", rd$grid_after, "\"") else ""
        cell_htmls <- c(cell_htmls, paste0(
          "<td class=\"word2html-grid-spacer\"", cs_attr,
          " style=\"border: none; background: transparent; padding: 0;", sp_w, "\"></td>"
        ))
      }
    }

    tr_html <- paste0("<tr style=\"", css_style_str(tr_props), "\">", paste0(cell_htmls, collapse = ""), "</tr>")
    if (in_thead && rd$is_header) {
      thead_rows <- c(thead_rows, tr_html)
    } else {
      tbody_rows <- c(tbody_rows, tr_html)
    }
    ast_rows[[r]] <- list(is_header = rd$is_header, height_pt = rd$height_pt, cells = ast_cells)
  }

  ctx$tables_count <- ctx$tables_count + 1L
  tbl_cls <- paste("word2html-table", if (is_fixed_layout) "word2html-tbl-fixed" else "word2html-tbl-autofit")
  tbl_html <- paste0(
    "<div class=\"word2html-table-wrap\">",
    "<table class=\"", tbl_cls, "\" data-layout=\"", if (is_fixed_layout) "fixed" else "autofit",
    "\" data-rows=\"", n_rows, "\" data-cols=\"", max_cols, "\" style=\"", css_style_str(tbl_props), "\">",
    if (is_fixed_layout || !identical(tbl_props[["width"]], "auto")) colgroup_html else "",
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

# --- Header / Footer / Footnote Helpers --------------------------------------

#' Render a header or footer XML part
#' @noRd
docx_render_hf_part <- function(hf_rid, ctx, page_num, total_pages) {
  if (is.null(hf_rid) || is.null(ctx$doc_rels[[hf_rid]])) return("")
  tryCatch({
    target <- ctx$doc_rels[[hf_rid]]$target
    part_path <- normalizePath(file.path(ctx$word_dir, sub("^/?word/", "", target)), mustWork = FALSE)
    root <- parse_xml_file(part_path)
    if (is.null(root)) return("")

    # Load part-specific rels if present (for images/links inside headers/footers)
    part_rels_path <- file.path(dirname(part_path), "_rels", paste0(basename(part_path), ".rels"))
    part_rels <- if (file.exists(part_rels_path)) {
      tryCatch(docx_parse_rels(part_rels_path), error = function(e) ctx$doc_rels)
    } else ctx$doc_rels

    hf_els <- docx_unwrap_nodes(root$children)
    keep_hf <- vapply(hf_els, function(b) {
      if (identical(b$local, "p")) !docx_para_is_deleted(b) else (b$local %in% c("tbl", "oMathPara"))
    }, logical(1L))
    hf_els <- hf_els[keep_hf]
    n_hf <- length(hf_els)
    if (n_hf == 0L) return("")

    hf_sids <- vapply(hf_els, function(b) {
      if (!identical(b$local, "p")) return(NA_character_)
      ppr_n <- xml_child(b, local = "pPr")
      ps_n  <- if (!is.null(ppr_n)) xml_child(ppr_n, local = "pStyle") else NULL
      if (!is.null(ps_n)) xml_attr(ps_n, "w:val", NA_character_) else (ctx$styles$default_p_id %||% NA_character_)
    }, character(1L))
    hf_bdrs <- lapply(hf_els, function(b) {
      if (identical(b$local, "p")) docx_para_eff_borders(b, ctx) else NULL
    })

    out <- character(0L)
    for (hi in seq_len(n_hf)) {
      ch <- hf_els[[hi]]
      if (ch$local == "p") {
        p_sid <- if (hi > 1L && !is.na(hf_sids[hi - 1L])) hf_sids[hi - 1L] else NULL
        n_sid <- if (hi < n_hf && !is.na(hf_sids[hi + 1L])) hf_sids[hi + 1L] else NULL
        p_bdr <- if (hi > 1L) hf_bdrs[[hi - 1L]] else NULL
        n_bdr <- if (hi < n_hf) hf_bdrs[[hi + 1L]] else NULL
        out <- c(out, docx_render_paragraph(
          ch, ctx, part_rels, in_table = TRUE,
          page_num = page_num, total_pages = total_pages,
          prev_style_id = p_sid, next_style_id = n_sid,
          prev_borders = p_bdr, next_borders = n_bdr
        )$html)
      } else if (ch$local == "tbl") {
        out <- c(out, docx_render_table(ch, ctx, part_rels,
                                        page_num = page_num, total_pages = total_pages)$html)
      } else if (ch$local == "oMathPara") {
        out <- c(out, docx_render_omml(ch, ctx, is_para = TRUE))
      }
    }
    paste0(out, collapse = "")
  }, error = function(e) "")
}

#' Parse footnotes.xml or endnotes.xml
#' @noRd
docx_parse_notes <- function(path) {
  notes <- list()
  root <- parse_xml_file(path)
  if (is.null(root)) return(notes)
  for (ch in root$children) {
    if (!identical(ch$type, "element")) next
    if (ch$local %in% c("footnote", "endnote")) {
      id <- xml_attr(ch, "w:id")
      typ <- tolower(xml_attr(ch, "w:type", "normal"))
      if (!is.null(id) && !(typ %in% c("separator", "continuationseparator", "continuationnotice"))) {
        notes[[id]] <- ch
      }
    }
  }
  notes
}

#' Check if a paragraph node contains an explicit page break (<w:br w:type="page"/>)
#' @noRd
docx_para_has_page_break <- function(p_node) {
  ppr <- xml_child(p_node, local = "pPr")
  if (!is.null(ppr)) {
    pbb <- xml_child(ppr, local = "pageBreakBefore")
    if (!is.null(pbb) && isTRUE(docx_parse_bool(pbb))) return("before")
  }
  # Determine whether <w:br w:type="page"/> is the sole content ("only"),
  # precedes visible content ("before"), or follows visible content ("after").
  seen_content_before <- FALSE
  seen_content_after  <- FALSE
  found_page_br <- FALSE
  for (ch in docx_unwrap_nodes(p_node$children)) {
    if (ch$local == "pPr") next
    if (ch$local == "r") {
      for (rch in docx_unwrap_nodes(ch$children)) {
        if (rch$local == "br" && identical(tolower(xml_attr(rch, "w:type", "")), "page")) {
          found_page_br <- TRUE
          next
        }
        has_vis <- (rch$local == "t" && nzchar(xml_text(rch))) ||
          (rch$local %in% c("drawing", "pict", "object", "oMath", "oMathPara"))
        if (has_vis) {
          if (found_page_br) seen_content_after <- TRUE else seen_content_before <- TRUE
        }
      }
    } else if (ch$local %in% c("hyperlink", "fldSimple")) {
      if (nzchar(xml_text(ch)) || !is.null(xml_find_first(ch, local = "drawing")) || !is.null(xml_find_first(ch, local = "pict")) || !is.null(xml_find_first(ch, local = "object"))) {
        if (found_page_br) seen_content_after <- TRUE else seen_content_before <- TRUE
      }
    } else if (ch$local %in% c("drawing", "pict", "object", "oMath", "oMathPara")) {
      if (found_page_br) seen_content_after <- TRUE else seen_content_before <- TRUE
    }
  }
  if (!found_page_br) return(NULL)
  if (!seen_content_before && !seen_content_after) return("only")
  if (seen_content_before) return("after")
  "before"
}

#' Check if a paragraph node is an empty section-break carrier (<w:p><w:pPr><w:sectPr/></w:pPr></w:p>)
#' @noRd
docx_para_is_empty_sect_carrier <- function(p_node) {
  if (is.null(p_node) || !identical(p_node$local, "p")) return(FALSE)
  ppr <- xml_child(p_node, local = "pPr")
  if (is.null(ppr) || is.null(xml_child(ppr, local = "sectPr"))) return(FALSE)
  for (ch in docx_unwrap_nodes(p_node$children)) {
    if (ch$local != "pPr") return(FALSE)
  }
  TRUE
}

#' Clone <w:pPr> for a paragraph split across a page break
#' @noRd
docx_clone_ppr_for_split <- function(ppr_node, is_first = TRUE, is_last = TRUE) {
  if (is.null(ppr_node)) return(NULL)
  out <- new_xml_node(ppr_node$tag, attrs = ppr_node$attrs)
  for (ch in ppr_node$children) {
    if (!identical(ch$type, "element")) next
    loc <- ch$local
    if (!is_first && loc %in% c("pageBreakBefore", "numPr", "sectPr")) next
    if (!is_last && loc == "sectPr") next
    if (!is_first && loc == "ind") {
      at <- ch$attrs
      if (length(at) > 0L) {
        drop <- grepl("(^|:)(firstLine|hanging)$", names(at))
        at <- at[!drop]
      }
      if (length(at) > 0L) xml_append_child(out, new_xml_node(ch$tag, attrs = at))
      next
    }
    if (loc == "spacing" && (!is_first || !is_last)) {
      at <- ch$attrs
      if (length(at) > 0L) {
        drop <- logical(length(at))
        if (!is_first) drop <- drop | grepl("(^|:)before$", names(at))
        if (!is_last)  drop <- drop | grepl("(^|:)after$", names(at))
        at <- at[!drop]
      }
      if (length(at) > 0L) xml_append_child(out, new_xml_node(ch$tag, attrs = at))
      next
    }
    xml_append_child(out, ch)
  }
  out
}

#' Split a paragraph (<w:p>) on hard (<w:br w:type="page"/>) and soft (<w:lastRenderedPageBreak/>) page breaks
#' Returns a list of entries: list(node = <w:p>|NULL, break_before = lgl, break_after = lgl, break_only = lgl)
#' @noRd
docx_split_para_on_breaks <- function(p_node) {
  ppr <- xml_child(p_node, local = "pPr")
  has_pbb <- FALSE
  if (!is.null(ppr)) {
    pbb <- xml_child(ppr, local = "pageBreakBefore")
    if (!is.null(pbb) && isTRUE(docx_parse_bool(pbb))) has_pbb <- TRUE
  }

  unwrapped <- docx_unwrap_nodes(p_node$children)
  has_any_break <- FALSE
  has_soft_break <- FALSE
  has_hard_break <- FALSE
  seen_vis <- FALSE
  seen_vis_before <- FALSE
  seen_vis_after <- FALSE

  for (ch in unwrapped) {
    loc <- ch$local
    if (loc == "pPr") next
    if (loc == "lastRenderedPageBreak") {
      has_any_break <- TRUE
      has_soft_break <- TRUE
      next
    }
    if (loc == "r") {
      for (rch in docx_unwrap_nodes(ch$children)) {
        if (rch$local == "rPr") next
        if (rch$local == "br" && identical(tolower(xml_attr(rch, "w:type", "")), "page")) {
          has_any_break <- TRUE
          has_hard_break <- TRUE
          next
        }
        if (rch$local == "lastRenderedPageBreak") {
          has_any_break <- TRUE
          has_soft_break <- TRUE
          next
        }
        has_vis <- (rch$local == "t" && nzchar(xml_text(rch))) ||
          (rch$local %in% c("drawing", "pict", "object", "oMath", "oMathPara", "tab", "sym",
                            "footnoteReference", "endnoteReference", "pgNum", "noBreakHyphen"))
        if (has_vis) {
          seen_vis <- TRUE
          if (has_any_break) seen_vis_after <- TRUE else seen_vis_before <- TRUE
        }
      }
      next
    }
    if (loc %in% c("hyperlink", "fldSimple")) {
      if (nzchar(xml_text(ch)) ||
          !is.null(xml_find_first(ch, local = "drawing")) ||
          !is.null(xml_find_first(ch, local = "pict")) ||
          !is.null(xml_find_first(ch, local = "object"))) {
        seen_vis <- TRUE
        if (has_any_break) seen_vis_after <- TRUE else seen_vis_before <- TRUE
      }
      next
    }
    if (loc %in% c("drawing", "pict", "object", "oMath", "oMathPara")) {
      seen_vis <- TRUE
      if (has_any_break) seen_vis_after <- TRUE else seen_vis_before <- TRUE
    }
  }

  # Fast path: no inline hard or soft page breaks
  if (!has_any_break) {
    return(list(list(node = p_node, break_before = has_pbb, break_after = FALSE, break_only = FALSE)))
  }

  # Pure hard page-break paragraph (no visible content and no soft break) -> preserve "only" semantics
  if (!seen_vis && has_hard_break && !has_soft_break) {
    return(list(list(node = NULL, break_before = FALSE, break_after = FALSE, break_only = TRUE)))
  }

  # Single-side breaks (only before or only after visible content)
  if (!seen_vis_before && seen_vis_after) {
    return(list(list(node = p_node, break_before = TRUE, break_after = FALSE, break_only = FALSE)))
  }
  if (seen_vis_before && !seen_vis_after) {
    return(list(list(node = p_node, break_before = has_pbb, break_after = TRUE, break_only = FALSE)))
  }
  if (!seen_vis) {
    return(list(list(node = p_node, break_before = TRUE, break_after = FALSE, break_only = FALSE)))
  }

  # Mid-paragraph break(s): split into segments across <w:lastRenderedPageBreak/> / <w:br w:type="page"/>
  segments <- list(list())
  cur_seg <- 1L
  for (ch in unwrapped) {
    loc <- ch$local
    if (loc == "pPr") next
    if (loc == "lastRenderedPageBreak") {
      if (length(segments[[cur_seg]]) > 0L) {
        cur_seg <- cur_seg + 1L
        segments[[cur_seg]] <- list()
      }
      next
    }
    if (loc == "r") {
      r_kids <- docx_unwrap_nodes(ch$children)
      rpr_n <- xml_child(ch, local = "rPr")
      run_has_brk <- FALSE
      for (rk in r_kids) {
        if ((rk$local == "br" && identical(tolower(xml_attr(rk, "w:type", "")), "page")) ||
            rk$local == "lastRenderedPageBreak") {
          run_has_brk <- TRUE
          break
        }
      }
      if (!run_has_brk) {
        segments[[cur_seg]][[length(segments[[cur_seg]]) + 1L]] <- ch
        next
      }
      cur_rk <- list()
      flush_run <- function() {
        if (length(cur_rk) > 0L) {
          nr <- new_xml_node(ch$tag, attrs = ch$attrs)
          if (!is.null(rpr_n)) xml_append_child(nr, rpr_n)
          for (knode in cur_rk) xml_append_child(nr, knode)
          segments[[cur_seg]][[length(segments[[cur_seg]]) + 1L]] <<- nr
          cur_rk <<- list()
        }
      }
      for (rk in r_kids) {
        if (rk$local == "rPr") next
        if ((rk$local == "br" && identical(tolower(xml_attr(rk, "w:type", "")), "page")) ||
            rk$local == "lastRenderedPageBreak") {
          flush_run()
          if (length(segments[[cur_seg]]) > 0L) {
            cur_seg <- cur_seg + 1L
            segments[[cur_seg]] <- list()
          }
        } else {
          cur_rk[[length(cur_rk) + 1L]] <- rk
        }
      }
      flush_run()
      next
    }
    segments[[cur_seg]][[length(segments[[cur_seg]]) + 1L]] <- ch
  }

  # Drop empty trailing/leading segments while preserving break count
  non_empty <- Filter(function(s) length(s) > 0L, segments)
  if (length(non_empty) <= 1L) {
    return(list(list(node = p_node, break_before = has_pbb || !seen_vis_before, break_after = !seen_vis_after, break_only = FALSE)))
  }

  n_seg <- length(non_empty)
  out <- vector("list", n_seg)
  for (s in seq_len(n_seg)) {
    np <- new_xml_node(p_node$tag, attrs = p_node$attrs)
    sppr <- docx_clone_ppr_for_split(ppr, is_first = (s == 1L), is_last = (s == n_seg))
    if (!is.null(sppr)) xml_append_child(np, sppr)
    for (knode in non_empty[[s]]) xml_append_child(np, knode)
    out[[s]] <- list(
      node         = np,
      break_before = if (s == 1L) has_pbb else TRUE,
      break_after  = FALSE,
      break_only   = FALSE
    )
  }
  out
}

#' Check whether a table row (<w:tr>) contains a hard or soft page break trigger
#' @noRd
docx_row_has_page_break <- function(tr_node) {
  for (tc in docx_unwrap_nodes(tr_node$children)) {
    if (!identical(tc$local, "tc")) next
    for (ch in docx_unwrap_nodes(tc$children)) {
      if (!identical(ch$local, "p")) next
      ppr <- xml_child(ch, local = "pPr")
      if (!is.null(ppr)) {
        pbb <- xml_child(ppr, local = "pageBreakBefore")
        if (!is.null(pbb) && isTRUE(docx_parse_bool(pbb))) return(TRUE)
      }
      for (pch in docx_unwrap_nodes(ch$children)) {
        if (pch$local == "lastRenderedPageBreak") return(TRUE)
        if (pch$local == "r") {
          for (rk in docx_unwrap_nodes(pch$children)) {
            if (rk$local == "lastRenderedPageBreak") return(TRUE)
            if (rk$local == "br" && identical(tolower(xml_attr(rk, "w:type", "")), "page")) return(TRUE)
          }
        }
      }
    }
  }
  FALSE
}

#' Split a table (<w:tbl>) across page breaks while repeating leading <w:tblHeader/> rows
#' @noRd
docx_split_table_on_breaks <- function(tbl_node) {
  kids <- docx_unwrap_nodes(tbl_node$children)
  setup_nodes <- list()
  rows <- list()
  for (ch in kids) {
    if (ch$local %in% c("tblPr", "tblGrid")) {
      setup_nodes[[length(setup_nodes) + 1L]] <- ch
    } else if (ch$local == "tr" && !docx_row_is_deleted(ch)) {
      rows[[length(rows) + 1L]] <- ch
    }
  }
  if (length(rows) == 0L) {
    return(list(list(node = tbl_node, break_before = FALSE)))
  }

  row_breaks <- vapply(rows, docx_row_has_page_break, logical(1L))
  if (!any(row_breaks)) {
    return(list(list(node = tbl_node, break_before = FALSE)))
  }

  # Collect leading contiguous <w:tblHeader/> rows
  header_rows <- list()
  for (r in seq_along(rows)) {
    trpr <- xml_child(rows[[r]], local = "trPr")
    th <- if (!is.null(trpr)) xml_child(trpr, local = "tblHeader") else NULL
    if (!is.null(th) && isTRUE(docx_parse_bool(th))) {
      header_rows[[length(header_rows) + 1L]] <- rows[[r]]
    } else {
      break
    }
  }

  build_tbl <- function(slice_rows) {
    nt <- new_xml_node(tbl_node$tag, attrs = tbl_node$attrs)
    for (sn in setup_nodes) xml_append_child(nt, sn)
    for (sr in slice_rows) xml_append_child(nt, sr)
    nt
  }

  slices <- list()
  cur_rows <- list()
  has_data_row <- FALSE
  first_break_before <- FALSE
  n_hdr <- length(header_rows)

  for (r in seq_along(rows)) {
    is_hdr <- (r <= n_hdr)
    if (row_breaks[r]) {
      if (!has_data_row) {
        first_break_before <- TRUE
      } else {
        slices[[length(slices) + 1L]] <- list(
          node         = build_tbl(cur_rows),
          break_before = if (length(slices) == 0L) first_break_before else TRUE
        )
        cur_rows <- if (!is_hdr && n_hdr > 0L) header_rows else list()
        has_data_row <- FALSE
      }
    }
    cur_rows[[length(cur_rows) + 1L]] <- rows[[r]]
    if (!is_hdr) has_data_row <- TRUE
  }
  if (length(cur_rows) > 0L) {
    slices[[length(slices) + 1L]] <- list(
      node         = build_tbl(cur_rows),
      break_before = if (length(slices) == 0L) first_break_before else TRUE
    )
  }
  slices
}

# --- Main DOCX Entry Point ---------------------------------------------------

#' Parse and render a native Microsoft Word (.docx) document to exact HTML
#'
#' Pure base-R OOXML parser and HTML/CSS renderer. Does not depend on pandoc,
#' officer, xml2, or any third-party document package.
#'
#' @param path Path to a `.docx` file.
#' @param standalone Logical; if `TRUE` returns a complete HTML5 document, else fragment.
#' @param embed_css Logical; include `<style>` block with scoped Word CSS.
#' @param page_view Logical; render realistic Word pages with exact dimensions and margins.
#' @param title Optional HTML `<title>` override.
#' @return A list of class `"word2html_result"` containing `html`, `body_html`, `css`, `meta`, `ast`.
#' @export
docx_to_html <- function(path, standalone = TRUE, embed_css = TRUE,
                         page_view = TRUE, title = NULL,
                         font_url_prefix = NULL, embed_fonts = FALSE) {
  if (!file.exists(path)) stop("DOCX file not found: ", path, call. = FALSE)
  path <- normalizePath(path, mustWork = TRUE)

  tmp_dir <- tempfile("word2html_docx_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  utils::unzip(path, exdir = tmp_dir)

  word_dir <- file.path(tmp_dir, "word")
  doc_xml_path <- file.path(word_dir, "document.xml")
  if (!file.exists(doc_xml_path)) {
    stop("Invalid DOCX archive (missing word/document.xml): ", path, call. = FALSE)
  }

  # Parse optional parts resiliently so minimal or slightly non-standard .docx files never crash
  theme <- tryCatch(
    docx_parse_theme(file.path(word_dir, "theme", "theme1.xml")),
    error = function(e) docx_parse_theme("")
  )
  doc_rels <- tryCatch(
    docx_parse_rels(file.path(word_dir, "_rels", "document.xml.rels")),
    error = function(e) list()
  )
  styles <- tryCatch(
    docx_parse_styles(file.path(word_dir, "styles.xml"), theme),
    error = function(e) docx_parse_styles("", theme)
  )
  numbering <- tryCatch(
    docx_parse_numbering(file.path(word_dir, "numbering.xml"), theme),
    error = function(e) list(abstract = list(), nums = list())
  )
  footnotes <- tryCatch(
    docx_parse_notes(file.path(word_dir, "footnotes.xml")),
    error = function(e) list()
  )
  endnotes <- tryCatch(
    docx_parse_notes(file.path(word_dir, "endnotes.xml")),
    error = function(e) list()
  )
  fn_rels <- tryCatch({
    p <- file.path(word_dir, "_rels", "footnotes.xml.rels")
    if (file.exists(p)) docx_parse_rels(p) else doc_rels
  }, error = function(e) doc_rels)

  # Default tab stop from settings.xml
  default_tab_pt <- 36
  settings_root <- tryCatch(parse_xml_file(file.path(word_dir, "settings.xml")), error = function(e) NULL)
  if (!is.null(settings_root)) {
    dts <- xml_find_first(settings_root, local = "defaultTabStop")
    if (!is.null(dts)) {
      default_tab_pt <- twips_to_pt(xml_attr(dts, "w:val")) %||% 36
    }
  }

  # Core document metadata (title, author)
  doc_title <- title
  doc_author <- NULL
  core_root <- tryCatch(parse_xml_file(file.path(tmp_dir, "docProps", "core.xml")), error = function(e) NULL)
  if (!is.null(core_root)) {
    t_node <- xml_find_first(core_root, local = "title")
    c_node <- xml_find_first(core_root, local = "creator")
    if (is.null(doc_title) && !is.null(t_node) && nzchar(trimws(xml_text(t_node)))) {
      doc_title <- trimws(xml_text(t_node))
    }
    if (!is.null(c_node) && nzchar(trimws(xml_text(c_node)))) {
      doc_author <- trimws(xml_text(c_node))
    }
  }
  if (is.null(doc_title) || !nzchar(doc_title)) doc_title <- basename(path)

  # Parse document.xml
  doc_root <- parse_xml_file(doc_xml_path)
  if (is.null(doc_root)) stop("Invalid DOCX document.xml (failed to parse XML): ", path, call. = FALSE)
  bg_node <- xml_child(doc_root, local = "background")
  page_bg <- if (!is.null(bg_node)) {
    docx_resolve_color(
      val         = xml_attr(bg_node, "w:color"),
      theme_color = xml_attr(bg_node, "w:themeColor"),
      theme_tint  = xml_attr(bg_node, "w:themeTint"),
      theme_shade = xml_attr(bg_node, "w:themeShade"),
      theme       = theme
    ) %||% "#FFFFFF"
  } else {
    "#FFFFFF"
  }

  body <- xml_child(doc_root, local = "body")
  if (is.null(body)) stop("Invalid DOCX document.xml (missing w:body)", call. = FALSE)

  # Partition unwrapped body elements into sections (each ending with sectPr)
  # Recursively unwraps mc:AlternateContent, w:sdt, w:ins, w:moveTo, w:smartTag, w:customXml
  # and suppresses w:del / w:moveFrom blocks.
  final_sectpr <- docx_parse_sectpr(xml_child(body, local = "sectPr"), theme)
  sections <- list()
  cur_blocks <- list()

  body_els <- docx_unwrap_nodes(body$children)
  for (ch in body_els) {
    if (ch$local == "sectPr") next
    if (ch$local == "p") {
      ppr <- xml_child(ch, local = "pPr")
      p_sect <- if (!is.null(ppr)) xml_child(ppr, local = "sectPr") else NULL
      cur_blocks[[length(cur_blocks) + 1L]] <- ch
      if (!is.null(p_sect)) {
        sections[[length(sections) + 1L]] <- list(
          sectPr = docx_parse_sectpr(p_sect, theme),
          blocks = cur_blocks
        )
        cur_blocks <- list()
      }
    } else if (ch$local %in% c("tbl", "oMathPara", "altChunk")) {
      cur_blocks[[length(cur_blocks) + 1L]] <- ch
    }
  }
  if (length(cur_blocks) > 0L || length(sections) == 0L) {
    sections[[length(sections) + 1L]] <- list(
      sectPr = final_sectpr,
      blocks = cur_blocks
    )
  }

  # Partition sections into visual pages, honoring continuous sections (<w:type w:val="continuous"/>)
  # and explicit page breaks (<w:br w:type="page"/>, <w:pageBreakBefore/>).
  # Each page contains one or more section flows (e.g., 1-col flow followed by continuous 2-col flow).
  pages_spec <- list()
  for (si in seq_along(sections)) {
    sec <- sections[[si]]
    is_cont <- (si > 1L) && identical(tolower(sec$sectPr$break_type %||% "nextPage"), "continuous")

    # Split this section's blocks by hard & soft page breaks (<w:br w:type="page"/>,
    # <w:pageBreakBefore/>, <w:lastRenderedPageBreak/>) across paragraphs and tables
    sec_chunks <- list()
    cur_chunk <- list()
    for (blk in sec$blocks) {
      if (docx_para_is_empty_sect_carrier(blk)) next
      if (identical(blk$local, "p")) {
        if (docx_para_is_deleted(blk)) next
        pieces <- docx_split_para_on_breaks(blk)
        for (pc in pieces) {
          if (isTRUE(pc$break_only)) {
            sec_chunks[[length(sec_chunks) + 1L]] <- cur_chunk
            cur_chunk <- list()
          } else {
            if (isTRUE(pc$break_before) && length(cur_chunk) > 0L) {
              sec_chunks[[length(sec_chunks) + 1L]] <- cur_chunk
              cur_chunk <- list()
            }
            if (!is.null(pc$node)) cur_chunk[[length(cur_chunk) + 1L]] <- pc$node
            if (isTRUE(pc$break_after)) {
              sec_chunks[[length(sec_chunks) + 1L]] <- cur_chunk
              cur_chunk <- list()
            }
          }
        }
      } else if (identical(blk$local, "tbl")) {
        slices <- docx_split_table_on_breaks(blk)
        for (sl in slices) {
          if (isTRUE(sl$break_before) && length(cur_chunk) > 0L) {
            sec_chunks[[length(sec_chunks) + 1L]] <- cur_chunk
            cur_chunk <- list()
          }
          if (!is.null(sl$node)) cur_chunk[[length(cur_chunk) + 1L]] <- sl$node
        }
      } else {
        cur_chunk[[length(cur_chunk) + 1L]] <- blk
      }
    }
    if (length(cur_chunk) > 0L || length(sec_chunks) == 0L) {
      sec_chunks[[length(sec_chunks) + 1L]] <- cur_chunk
    }

    for (ci in seq_along(sec_chunks)) {
      flow <- list(section_idx = si, sectPr = sec$sectPr, blocks = sec_chunks[[ci]])
      if (ci == 1L && is_cont && length(pages_spec) > 0L) {
        # Attach continuous section flow onto the current page (no page break!)
        last_idx <- length(pages_spec)
        pages_spec[[last_idx]]$flows[[length(pages_spec[[last_idx]]$flows) + 1L]] <- flow
      } else {
        pages_spec[[length(pages_spec) + 1L]] <- list(
          section_idx = si,
          sectPr      = sec$sectPr,
          flows       = list(flow)
        )
      }
    }
  }

  # Shared mutable rendering context
  ctx <- new.env(parent = emptyenv())
  ctx$unzip_dir        <- tmp_dir
  ctx$word_dir         <- word_dir
  ctx$theme            <- theme
  ctx$doc_rels         <- doc_rels
  ctx$styles           <- styles
  ctx$numbering        <- numbering
  ctx$footnotes        <- footnotes
  ctx$endnotes         <- endnotes
  ctx$default_tab_pt   <- default_tab_pt
  ctx$list_counters    <- list()
  ctx$used_footnotes   <- character(0L)
  ctx$used_endnotes    <- character(0L)
  ctx$fonts_used       <- list()
  ctx$headings         <- list()
  ctx$paragraphs_count <- 0L
  ctx$tables_count     <- 0L
  ctx$images_count     <- 0L
  ctx$ast_images       <- list()

  # Pre-resolve <w:altChunk> blocks (expanding multi-page embedded RTF/DOCX chunks into pages)
  expanded_pages <- list()
  for (ps in pages_spec) {
    if (length(ps$flows) == 1L && length(ps$flows[[1L]]$blocks) == 1L &&
        identical(ps$flows[[1L]]$blocks[[1L]]$local, "altChunk")) {
      ac <- docx_render_altchunk(ps$flows[[1L]]$blocks[[1L]], ctx, doc_rels)
      sp_eff <- ps$sectPr
      if (!isTRUE(sp_eff$has_explicit_pgsz) && !is.null(ac$page_size_pt)) {
        sp_eff$width_pt    <- ac$page_size_pt$width %||% sp_eff$width_pt
        sp_eff$height_pt   <- ac$page_size_pt$height %||% sp_eff$height_pt
        sp_eff$orientation <- ac$page_size_pt$orientation %||% sp_eff$orientation
        if (!is.null(ac$margins_pt)) {
          sp_eff$margin_top_pt    <- ac$margins_pt$top %||% sp_eff$margin_top_pt
          sp_eff$margin_right_pt  <- ac$margins_pt$right %||% sp_eff$margin_right_pt
          sp_eff$margin_bottom_pt <- ac$margins_pt$bottom %||% sp_eff$margin_bottom_pt
          sp_eff$margin_left_pt   <- ac$margins_pt$left %||% sp_eff$margin_left_pt
        }
      }
      pg_list <- if (length(ac$pages_html) > 0L) ac$pages_html else ac$inline_html
      for (pg_h in pg_list) {
        expanded_pages[[length(expanded_pages) + 1L]] <- list(
          section_idx = ps$section_idx,
          sectPr      = sp_eff,
          flows       = list(list(
            section_idx = ps$section_idx,
            sectPr      = sp_eff,
            blocks      = list(list(local = "altChunk_html", html = pg_h))
          ))
        )
      }
    } else {
      expanded_pages[[length(expanded_pages) + 1L]] <- ps
    }
  }
  pages_spec <- expanded_pages
  total_pages <- length(pages_spec)

  # Render every page
  page_htmls <- character(total_pages)
  ast_pages  <- vector("list", total_pages)

  for (pi in seq_len(total_pages)) {
    ps  <- pages_spec[[pi]]
    sp  <- ps$sectPr
    flow_htmls <- character(0L)
    ast_blocks <- list()
    prev_fn_count <- length(ctx$used_footnotes)

    for (fl in ps$flows) {
      fl_sp <- fl$sectPr
      fl_block_htmls <- character(0L)
      n_fl <- length(fl$blocks)
      # Pre-extract styleIds and effective borders for contextualSpacing & pBdr/between lookahead
      fl_sids <- vapply(fl$blocks, function(b) {
        if (!identical(b$local, "p")) return(NA_character_)
        ppr_n <- xml_child(b, local = "pPr")
        ps_n  <- if (!is.null(ppr_n)) xml_child(ppr_n, local = "pStyle") else NULL
        if (!is.null(ps_n)) xml_attr(ps_n, "w:val", NA_character_) else (ctx$styles$default_p_id %||% NA_character_)
      }, character(1L))
      fl_bdrs <- lapply(fl$blocks, function(b) {
        if (identical(b$local, "p")) docx_para_eff_borders(b, ctx) else NULL
      })
      for (bi in seq_len(n_fl)) {
        blk <- fl$blocks[[bi]]
        if (blk$local == "p") {
          prev_sid <- if (bi > 1L && !is.na(fl_sids[bi - 1L])) fl_sids[bi - 1L] else NULL
          next_sid <- if (bi < n_fl && !is.na(fl_sids[bi + 1L])) fl_sids[bi + 1L] else NULL
          prev_bdr <- if (bi > 1L) fl_bdrs[[bi - 1L]] else NULL
          next_bdr <- if (bi < n_fl) fl_bdrs[[bi + 1L]] else NULL
          pr <- docx_render_paragraph(blk, ctx, doc_rels, in_table = FALSE,
                                      page_num = pi, total_pages = total_pages,
                                      prev_style_id = prev_sid, next_style_id = next_sid,
                                      prev_borders = prev_bdr, next_borders = next_bdr)
          fl_block_htmls <- c(fl_block_htmls, pr$html)
          ast_blocks[[length(ast_blocks) + 1L]] <- pr$ast
        } else if (blk$local == "tbl") {
          tr <- docx_render_table(blk, ctx, doc_rels, page_num = pi, total_pages = total_pages)
          fl_block_htmls <- c(fl_block_htmls, tr$html)
          ast_blocks[[length(ast_blocks) + 1L]] <- tr$ast
        } else if (blk$local == "oMathPara") {
          m_html <- docx_render_omml(blk, ctx, is_para = TRUE)
          fl_block_htmls <- c(fl_block_htmls, m_html)
          ast_blocks[[length(ast_blocks) + 1L]] <- list(type = "math", text = docx_omml_plain_text(blk))
        } else if (blk$local == "altChunk_html") {
          fl_block_htmls <- c(fl_block_htmls, blk$html %||% "")
          ast_blocks[[length(ast_blocks) + 1L]] <- list(type = "altchunk", text = "")
        } else if (blk$local == "altChunk") {
          ac <- docx_render_altchunk(blk, ctx, doc_rels)
          fl_block_htmls <- c(fl_block_htmls, ac$inline_html)
          ast_blocks[[length(ast_blocks) + 1L]] <- list(type = "altchunk", text = "")
        }
      }
      fl_props <- list()
      if (fl_sp$cols > 1L) {
        fl_props[["column-count"]] <- as.character(fl_sp$cols)
        fl_props[["column-gap"]]   <- fmt_pt(fl_sp$col_space_pt)
        if (isTRUE(fl_sp$col_sep)) fl_props[["column-rule"]] <- "0.5pt solid #BFBFBF"
      }
      # Honor continuous section left/right margin changes relative to the page box
      dl <- fl_sp$margin_left_pt - sp$margin_left_pt
      dr <- fl_sp$margin_right_pt - sp$margin_right_pt
      if (abs(dl) > 0.05) fl_props[["margin-left"]]  <- fmt_pt(dl)
      if (abs(dr) > 0.05) fl_props[["margin-right"]] <- fmt_pt(dr)
      if (abs(dl) > 0.05 || abs(dr) > 0.05) fl_props[["width"]] <- "auto"
      if (length(ps$flows) > 1L || fl_sp$cols > 1L || length(fl_props) > 0L) {
        flow_htmls <- c(flow_htmls, paste0(
          "<div class=\"word2html-section-flow\" data-cols=\"", fl_sp$cols,
          "\" style=\"", css_style_str(fl_props), "\">\n",
          paste0(fl_block_htmls, collapse = "\n"),
          "\n</div>"
        ))
      } else {
        flow_htmls <- c(flow_htmls, fl_block_htmls)
      }
    }
    block_htmls <- flow_htmls

    # Render footnotes referenced on this page
    fn_html <- ""
    if (length(ctx$used_footnotes) > prev_fn_count) {
      new_fns <- ctx$used_footnotes[(prev_fn_count + 1L):length(ctx$used_footnotes)]
      fn_items <- vapply(new_fns, function(fn_id) {
        fn_idx <- match(fn_id, ctx$used_footnotes)
        fn_node <- ctx$footnotes[[fn_id]]
        fn_kids <- docx_unwrap_nodes(fn_node$children)
        fn_ps <- character(0L)
        for (fp in fn_kids) {
          if (identical(fp$local, "p") && !docx_para_is_deleted(fp)) {
            fn_ps <- c(fn_ps, docx_render_paragraph(fp, ctx, fn_rels, in_table = TRUE,
                                                    page_num = pi, total_pages = total_pages)$html)
          } else if (identical(fp$local, "tbl")) {
            fn_ps <- c(fn_ps, docx_render_table(fp, ctx, fn_rels,
                                                page_num = pi, total_pages = total_pages)$html)
          }
        }
        paste0(
          "<div class=\"word2html-footnote-item\" id=\"fn-", html_attr_escape(fn_id), "\">",
          "<span class=\"word2html-fn-ref\">", fn_idx, "</span> ",
          paste0(fn_ps, collapse = ""), "</div>"
        )
      }, character(1L))
      fn_html <- paste0("<div class=\"word2html-footnotes\">", paste0(fn_items, collapse = ""), "</div>")
    }

    # Resolve header & footer for this page
    hf_type <- if (isTRUE(sp$title_pg) && pi == 1L) "first" else if (pi %% 2L == 0L && !is.null(sp$headers$even)) "even" else "default"
    hdr_rid <- sp$headers[[hf_type]] %||% sp$headers[["default"]]
    ftr_rid <- sp$footers[[hf_type]] %||% sp$footers[["default"]]
    hdr_html <- docx_render_hf_part(hdr_rid, ctx, pi, total_pages)
    ftr_html <- docx_render_hf_part(ftr_rid, ctx, pi, total_pages)

    # Exact page box geometry
    page_props <- list(
      width            = fmt_pt(sp$width_pt),
      `min-height`     = fmt_pt(sp$height_pt),
      `padding-top`    = fmt_pt(sp$margin_top_pt),
      `padding-right`  = fmt_pt(sp$margin_right_pt),
      `padding-bottom` = fmt_pt(sp$margin_bottom_pt),
      `padding-left`   = fmt_pt(sp$margin_left_pt + sp$gutter_pt)
    )
    if (!is.null(sp$page_borders)) {
      for (side in c("top", "bottom", "left", "right")) {
        b <- sp$page_borders[[side]]
        if (!is.null(b) && !is.null(b$css)) {
          page_props[[paste0("border-", side)]] <- b$css
        }
      }
    }

    body_props <- list()

    hdr_div <- if (nzchar(hdr_html)) {
      paste0(
        "<header class=\"word2html-page-header\" style=\"padding-top: ", fmt_pt(sp$header_pt),
        "; padding-left: ", fmt_pt(sp$margin_left_pt),
        "; padding-right: ", fmt_pt(sp$margin_right_pt), ";\">",
        hdr_html, "</header>"
      )
    } else ""

    ftr_div <- if (nzchar(ftr_html)) {
      paste0(
        "<footer class=\"word2html-page-footer\" style=\"padding-bottom: ", fmt_pt(sp$footer_pt),
        "; padding-left: ", fmt_pt(sp$margin_left_pt),
        "; padding-right: ", fmt_pt(sp$margin_right_pt), ";\">",
        ftr_html, "</footer>"
      )
    } else ""

    page_htmls[pi] <- paste0(
      "<section class=\"word2html-page word2html-clearfix\" data-page=\"", pi,
      "\" data-section=\"", ps$section_idx,
      "\" data-width-pt=\"", fmt_num(sp$width_pt, 2L),
      "\" data-height-pt=\"", fmt_num(sp$height_pt, 2L),
      "\" data-orientation=\"", sp$orientation,
      "\" style=\"", css_style_str(page_props), "\">",
      hdr_div,
      "<div class=\"word2html-page-body\" style=\"", css_style_str(body_props), "\">",
      paste0(block_htmls, collapse = "\n"),
      fn_html,
      "</div>",
      ftr_div,
      "</section>"
    )

    ast_pages[[pi]] <- list(
      page        = pi,
      section     = ps$section_idx,
      page_size   = list(width_pt = sp$width_pt, height_pt = sp$height_pt, orientation = sp$orientation),
      margins_pt  = list(top = sp$margin_top_pt, right = sp$margin_right_pt,
                         bottom = sp$margin_bottom_pt, left = sp$margin_left_pt),
      has_header  = nzchar(hdr_html),
      has_footer  = nzchar(ftr_html),
      blocks      = ast_blocks
    )
  }

  # Build @page print CSS and Word @font-face rules
  first_sp <- pages_spec[[1L]]$sectPr
  print_page_css <- paste0(
    "@page { size: ", fmt_pt(first_sp$width_pt), " ", fmt_pt(first_sp$height_pt),
    "; margin: 0; }\n"
  )
  fonts_used_vec <- sort(names(ctx$fonts_used) %||% character(0L))
  font_face_css <- word_font_face_css(
    fonts_used      = fonts_used_vec,
    font_url_prefix = font_url_prefix,
    embed_fonts     = embed_fonts
  )
  css <- paste0(font_face_css, "\n", word2html_base_css(page_view = page_view, page_bg = page_bg), "\n", print_page_css)

  body_html <- paste0(
    "<div class=\"word2html-root\" data-format=\"docx\" data-filename=\"",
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
    format           = "docx",
    filename         = basename(path),
    path             = path,
    title            = doc_title,
    author           = doc_author,
    page_count       = total_pages,
    page_size_pt     = list(width = first_sp$width_pt, height = first_sp$height_pt,
                            orientation = first_sp$orientation),
    margins_pt       = list(top = first_sp$margin_top_pt, right = first_sp$margin_right_pt,
                            bottom = first_sp$margin_bottom_pt, left = first_sp$margin_left_pt),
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
