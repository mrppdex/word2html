/* ============================================================================
   word2html — Editorial-Grade Multi-Document Viewer (htmlwidgets + Standalone)
   Shadow DOM CSS-isolated Word page renderer with pill tabs, thumbnails,
   interactive page nav, split compare, zoom presets, live search, outline,
   inspector, keyboard shortcuts, HTML export, print, and Shiny proxy support.
   ============================================================================ */

(function () {
  "use strict";

  var IS_MAC = typeof navigator !== "undefined" && /Mac|iPhone|iPad|iPod/i.test(navigator.platform || navigator.userAgent || "");
  var MOD_LABEL = IS_MAC ? "⌘" : "Ctrl";
  var THUMB_RENDER_CAP = 36;

  function escapeHtml(s) {
    return String(s == null ? "" : s)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  function svgIcon(paths, cls) {
    return (
      '<svg class="w2h-icon' + (cls ? " " + cls : "") + '" viewBox="0 0 24 24" fill="none" ' +
      'stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">' +
      paths +
      "</svg>"
    );
  }

  var ICONS = {
    panelLeft: svgIcon('<rect width="18" height="18" x="3" y="3" rx="2"/><path d="M9 3v18"/>'),
    fileText: svgIcon('<path d="M15 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V7Z"/><path d="M14 2v4a2 2 0 0 0 2 2h4"/><path d="M10 9H8"/><path d="M16 13H8"/><path d="M16 17H8"/>'),
    globe: svgIcon('<circle cx="12" cy="12" r="10"/><path d="M12 2a14.5 14.5 0 0 0 0 20 14.5 14.5 0 0 0 0-20"/><path d="M2 12h20"/>'),
    columns: svgIcon('<rect width="18" height="18" x="3" y="3" rx="2"/><path d="M12 3v18"/>'),
    chevronLeft: svgIcon('<path d="m15 18-6-6 6-6"/>'),
    chevronRight: svgIcon('<path d="m9 18 6-6-6-6"/>'),
    chevronUp: svgIcon('<path d="m18 15-6-6-6 6"/>', "w2h-icon-sm"),
    chevronDown: svgIcon('<path d="m6 9 6 6 6-6"/>', "w2h-icon-sm"),
    minus: svgIcon('<path d="M5 12h14"/>'),
    plus: svgIcon('<path d="M5 12h14"/><path d="M12 5v14"/>'),
    fitWidth: svgIcon('<path d="M4 12h16"/><path d="m8 8-4 4 4 4"/><path d="m16 8 4 4-4 4"/><path d="M2 5v14"/><path d="M22 5v14"/>'),
    fitPage: svgIcon('<path d="M8 3H5a2 2 0 0 0-2 2v3"/><path d="M21 8V5a2 2 0 0 0-2-2h-3"/><path d="M3 16v3a2 2 0 0 0 2 2h3"/><path d="M16 21h3a2 2 0 0 0 2-2v-3"/>'),
    search: svgIcon('<circle cx="11" cy="11" r="8"/><path d="m21 21-4.3-4.3"/>', "w2h-icon-sm"),
    x: svgIcon('<path d="M18 6 6 18"/><path d="m6 6 12 12"/>', "w2h-icon-sm"),
    download: svgIcon('<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="7 10 12 15 17 10"/><line x1="12" x2="12" y1="15" y2="3"/>'),
    printer: svgIcon('<path d="M6 18H4a2 2 0 0 1-2-2v-5a2 2 0 0 1 2-2h16a2 2 0 0 1 2 2v5a2 2 0 0 1-2 2h-2"/><path d="M6 9V3a1 1 0 0 1 1-1h10a1 1 0 0 1 1 1v6"/><rect x="6" y="14" width="12" height="8" rx="1"/>'),
    sun: svgIcon('<circle cx="12" cy="12" r="4"/><path d="M12 2v2"/><path d="M12 20v2"/><path d="m4.93 4.93 1.41 1.41"/><path d="m17.66 17.66 1.41 1.41"/><path d="M2 12h2"/><path d="M20 12h2"/><path d="m6.34 17.66-1.41 1.41"/><path d="m19.07 4.93-1.41 1.41"/>'),
    moon: svgIcon('<path d="M12 3a6 6 0 0 0 9 9 9 9 0 1 1-9-9Z"/>'),
    help: svgIcon('<circle cx="12" cy="12" r="10"/><path d="M9.09 9a3 3 0 0 1 5.83 1c0 2-3 3-3 3"/><path d="M12 17h.01"/>'),
    thumbs: svgIcon('<rect width="7" height="9" x="3" y="3" rx="1"/><rect width="7" height="5" x="14" y="3" rx="1"/><rect width="7" height="9" x="14" y="12" rx="1"/><rect width="7" height="5" x="3" y="16" rx="1"/>', "w2h-icon-sm"),
    outline: svgIcon('<path d="M21 12h-8"/><path d="M21 6H8"/><path d="M21 18h-8"/><path d="M3 6v4c0 1.1.9 2 2 2h3"/><path d="M3 10v6c0 1.1.9 2 2 2h3"/>', "w2h-icon-sm"),
    inspector: svgIcon('<circle cx="12" cy="12" r="10"/><path d="M12 16v-4"/><path d="M12 8h.01"/>', "w2h-icon-sm"),
    link: svgIcon('<path d="M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71"/><path d="M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"/>', "w2h-icon-sm"),
    emptyDoc: '<svg width="28" height="28" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M15 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V7Z"/><path d="M14 2v4a2 2 0 0 0 2 2h4"/><path d="M8 13h8"/><path d="M8 17h5"/><path d="M8 9h2"/></svg>'
  };

  function detectPaperName(widthPt, heightPt) {
    var w = Math.min(Number(widthPt) || 612, Number(heightPt) || 792);
    var h = Math.max(Number(widthPt) || 612, Number(heightPt) || 792);
    if (Math.abs(w - 612) < 5 && Math.abs(h - 792) < 5) return "US Letter";
    if (Math.abs(w - 595.3) < 6 && Math.abs(h - 841.9) < 6) return "A4";
    if (Math.abs(w - 612) < 5 && Math.abs(h - 1008) < 6) return "US Legal";
    if (Math.abs(w - 419.5) < 6 && Math.abs(h - 595.3) < 6) return "A5";
    return (w / 72).toFixed(1) + '" × ' + (h / 72).toFixed(1) + '"';
  }

  function formatNumber(n) {
    var v = Number(n) || 0;
    return v.toLocaleString ? v.toLocaleString() : String(v);
  }

  function estimateWordCountFromHtml(html) {
    if (!html) return 0;
    var text = String(html)
      .replace(/<style[\s\S]*?<\/style>/gi, " ")
      .replace(/<[^>]+>/g, " ")
      .replace(/&[a-z0-9#]+;/gi, " ")
      .trim();
    if (!text) return 0;
    return text.split(/\s+/).length;
  }

  // ==========================================================================
  // Critical Shadow DOM Invariant 1: Hoist @font-face into Light DOM <head>
  // Chromium/WebKit require @font-face in outer light DOM to resolve inside ShadowRoot.
  // ==========================================================================
  function hoistDocumentFontFaces(cssText) {
    if (!cssText) return;
    var matches = cssText.match(/@font-face\s*\{[^}]*\}/gi);
    if (!matches || matches.length === 0) return;
    var styleEl = document.getElementById("w2h-host-fonts");
    if (!styleEl) {
      styleEl = document.createElement("style");
      styleEl.id = "w2h-host-fonts";
      document.head.appendChild(styleEl);
    }
    var existing = styleEl.textContent || "";
    var added = [];
    matches.forEach(function (rule) {
      if (existing.indexOf(rule) === -1) added.push(rule);
    });
    if (added.length > 0) {
      styleEl.textContent = existing + "\n" + added.join("\n");
    }
  }

  // ==========================================================================
  // Critical Shadow DOM Invariant 2: Live 100pt DOM pxPerPt probe + Tab Layout
  // ==========================================================================
  function measurePxPerPt(container) {
    if (!container) return 96 / 72;
    var probe = document.createElement("span");
    probe.style.cssText =
      "display:inline-block;width:100pt;height:0;visibility:hidden;position:absolute;pointer-events:none;";
    container.appendChild(probe);
    var w = probe.getBoundingClientRect().width;
    container.removeChild(probe);
    return w > 10 ? w / 100 : 96 / 72;
  }

  function layoutTabsInShadow(root) {
    if (!root) return;
    var paras = root.querySelectorAll('[data-has-tabs="1"]');
    if (!paras.length) return;
    for (var pi = 0; pi < paras.length; pi++) {
      var p = paras[pi];
      var tabs = p.querySelectorAll(".word2html-tab, .word2html-tab-leader");
      if (!tabs.length) continue;
      var page = p.closest(".word2html-page") || p;
      var pxPerPt = measurePxPerPt(page);
      var defTab = parseFloat(p.dataset.defaultTabPt || "36") || 36;
      var indLeft = parseFloat(p.dataset.indentLeftPt || "0") || 0;
      var explicit = [];
      if (p.dataset.tabs) {
        p.dataset.tabs.split(",").forEach(function (item) {
          var parts = item.split(":");
          var pos = parseFloat(parts[0]);
          if (isFinite(pos) && pos > 0) {
            explicit.push({ pos: pos, align: parts[1] || "left", leader: parts[2] || "none" });
          }
        });
        explicit.sort(function (a, b) { return a.pos - b.pos; });
      }
      // Suspend justification while measuring tab stops so stretched spaces never distort tab positions
      var origAlign = p.style.textAlign;
      if (origAlign === "justify") p.style.textAlign = "left";
      var pRect = p.getBoundingClientRect();
      var originX = pRect.left - indLeft * pxPerPt;
      for (var ti = 0; ti < tabs.length; ti++) {
        tabs[ti].style.width = "0px";
        tabs[ti].style.margin = "0";
      }
      for (var ti2 = 0; ti2 < tabs.length; ti2++) {
        var tb = tabs[ti2];
        var tRect = tb.getBoundingClientRect();
        var xPt = (tRect.left - originX) / pxPerPt;
        var stop = null;
        for (var ei = 0; ei < explicit.length; ei++) {
          if (explicit[ei].pos > xPt + 0.5) { stop = explicit[ei]; break; }
        }
        if (!stop) {
          var nextPos = (Math.floor((xPt + 0.5) / defTab) + 1) * defTab;
          stop = { pos: nextPos, align: "left", leader: "none" };
        }
        var wPt = stop.pos - xPt;
        if (stop.align === "right" || stop.align === "center" || stop.align === "decimal") {
          var segW = 0;
          try {
            var rng = document.createRange();
            rng.setStartAfter(tb);
            var endNode = null;
            var nextTab = (ti2 + 1 < tabs.length) ? tabs[ti2 + 1] : null;
            var brs = p.querySelectorAll("br");
            for (var bi = 0; bi < brs.length; bi++) {
              if (
                (tb.compareDocumentPosition(brs[bi]) & Node.DOCUMENT_POSITION_FOLLOWING) &&
                (!nextTab || (brs[bi].compareDocumentPosition(nextTab) & Node.DOCUMENT_POSITION_FOLLOWING))
              ) {
                endNode = brs[bi];
                break;
              }
            }
            if (endNode) rng.setEndBefore(endNode);
            else if (nextTab) rng.setEndBefore(nextTab);
            else rng.setEndAfter(p.lastChild);
            segW = rng.getBoundingClientRect().width / pxPerPt;
            if (stop.align === "decimal") {
              var walker = document.createTreeWalker(rng.commonAncestorContainer, NodeFilter.SHOW_TEXT, null, false);
              var tn;
              while ((tn = walker.nextNode())) {
                if (!rng.intersectsNode(tn)) continue;
                var val = tn.nodeValue || "";
                var dotIdx = val.indexOf(".");
                if (dotIdx !== -1) {
                  var decRng = document.createRange();
                  decRng.setStartAfter(tb);
                  decRng.setEnd(tn, dotIdx);
                  segW = decRng.getBoundingClientRect().width / pxPerPt;
                  break;
                }
              }
            }
          } catch (e) {
            segW = 0;
          }
          if (stop.align === "right" || stop.align === "decimal") wPt = stop.pos - xPt - segW - 0.5;
          else if (stop.align === "center") wPt = stop.pos - xPt - segW / 2;
        }
        var hasLeader = stop.leader && stop.leader !== "none";
        if (hasLeader) wPt -= 4;
        if (wPt < 2) wPt = 2;
        tb.style.width = wPt.toFixed(2) + "pt";
        if (hasLeader) {
          var bStyle = stop.leader === "dot" ? "dotted" : (stop.leader === "hyphen" ? "dashed" : "solid");
          tb.style.borderBottom = "1pt " + bStyle + " currentColor";
          tb.style.margin = "0 2pt";
        }
      }
      // Per Word behavior, do not stretch spaces on justified lines containing tabs
      if (origAlign === "justify") {
        p.style.textAlign = "left";
      }
    }
  }

  function measureUnscaledPxPerPt(container) {
    if (!container) return 96 / 72;
    var probe = document.createElement("span");
    probe.style.cssText =
      "display:inline-block;width:100pt;height:0;visibility:hidden;position:absolute;pointer-events:none;";
    container.appendChild(probe);
    var w = probe.offsetWidth;
    container.removeChild(probe);
    return w > 10 ? w / 100 : 96 / 72;
  }

  function getFlowContainer(page) {
    var body = page.querySelector(":scope > .word2html-page-body");
    if (!body) return null;
    if (body.children.length === 1 && body.children[0].classList.contains("word2html-section-flow")) {
      var cols = parseInt(body.children[0].getAttribute("data-cols") || "1", 10);
      if (cols > 1) return null;
      return body.children[0];
    }
    return body;
  }

  function clonePageShell(page) {
    var shell = page.cloneNode(false);
    var hdr = page.querySelector(":scope > .word2html-page-header");
    if (hdr) shell.appendChild(hdr.cloneNode(true));
    var newBody = document.createElement("div");
    newBody.className = "word2html-page-body";
    var oldBody = page.querySelector(":scope > .word2html-page-body");
    if (oldBody && oldBody.getAttribute("style")) {
      newBody.setAttribute("style", oldBody.getAttribute("style"));
    }
    var targetContainer = newBody;
    if (oldBody && oldBody.children.length === 1 && oldBody.children[0].classList.contains("word2html-section-flow")) {
      var flowClone = oldBody.children[0].cloneNode(false);
      newBody.appendChild(flowClone);
      targetContainer = flowClone;
    }
    shell.appendChild(newBody);
    var ftr = page.querySelector(":scope > .word2html-page-footer");
    if (ftr) shell.appendChild(ftr.cloneNode(true));
    return { shell: shell, container: targetContainer };
  }

  function computeRowspanGroupEnds(trs) {
    var n = trs.length;
    var activeEnds = [];
    var groupEnd = new Array(n);
    for (var r = 0; r < n; r++) {
      var col = 0;
      var maxEnd = r;
      var cells = trs[r].children;
      for (var ci = 0; ci < cells.length; ci++) {
        while (activeEnds[col] !== undefined && activeEnds[col] >= r) col++;
        var cs = Math.max(1, parseInt(cells[ci].getAttribute("colspan") || "1", 10));
        var rs = Math.max(1, parseInt(cells[ci].getAttribute("rowspan") || "1", 10));
        var endR = Math.min(n - 1, r + rs - 1);
        if (endR > maxEnd) maxEnd = endR;
        for (var k = 0; k < cs; k++) {
          activeEnds[col + k] = endR;
        }
        col += cs;
      }
      for (var c = 0; c < activeEnds.length; c++) {
        if (activeEnds[c] !== undefined && activeEnds[c] >= r && activeEnds[c] > maxEnd) {
          maxEnd = activeEnds[c];
        }
      }
      groupEnd[r] = maxEnd;
    }
    for (var r2 = 0; r2 < n; r2++) {
      var ge = groupEnd[r2];
      for (var scan = r2 + 1; scan <= ge; scan++) {
        if (groupEnd[scan] > ge) ge = groupEnd[scan];
      }
      groupEnd[r2] = ge;
    }
    return groupEnd;
  }

  function relTop(el, ancestor) {
    var top = 0;
    var cur = el;
    while (cur && cur !== ancestor) {
      top += cur.offsetTop;
      cur = cur.offsetParent;
    }
    return top;
  }

  function splitTableWrapAtHeight(wrapEl, container, maxBodyH) {
    var tbl = wrapEl.querySelector(":scope > table");
    if (!tbl) return null;
    var tbody = tbl.querySelector(":scope > tbody");
    if (!tbody) return null;
    var trs = Array.prototype.slice.call(tbody.children);
    if (trs.length <= 1) return null;

    var groupEnd = computeRowspanGroupEnds(trs);
    var splitIdx = -1;
    var r = 0;
    while (r < trs.length) {
      var gEnd = groupEnd[r];
      var lastTr = trs[gEnd];
      var bottom = relTop(lastTr, container) + lastTr.offsetHeight;
      if (bottom > maxBodyH && r > 0) {
        splitIdx = r;
        break;
      }
      r = gEnd + 1;
    }
    if (splitIdx <= 0) return null;

    var newWrap = wrapEl.cloneNode(false);
    var newTbl = tbl.cloneNode(false);
    var colgroup = tbl.querySelector(":scope > colgroup");
    if (colgroup) newTbl.appendChild(colgroup.cloneNode(true));
    var thead = tbl.querySelector(":scope > thead");
    if (thead) newTbl.appendChild(thead.cloneNode(true));
    var newTbody = tbody.cloneNode(false);
    for (var ri = splitIdx; ri < trs.length; ri++) {
      newTbody.appendChild(trs[ri]);
    }
    newTbl.appendChild(newTbody);
    newWrap.appendChild(newTbl);
    return newWrap;
  }

  function paginateOverflowingPages(root) {
    if (!root) return 0;
    var rootEl = root.querySelector(".word2html-root");
    var docFmt = rootEl ? (rootEl.getAttribute("data-format") || "").toLowerCase() : "";
    var srcPages = Array.prototype.slice.call(root.querySelectorAll(".word2html-page[data-height-pt]"));
    if (!srcPages.length) return 0;
    var addedPages = 0;

    for (var pi = 0; pi < srcPages.length; pi++) {
      var curPage = srcPages[pi];
      if (curPage.getAttribute("data-w2h-paginated") === "1") continue;
      curPage.setAttribute("data-w2h-paginated", "1");

      var cs = window.getComputedStyle(curPage);
      if (cs.minHeight === "auto") continue;
      var pageHPt = parseFloat(curPage.getAttribute("data-height-pt") || "0");
      if (!isFinite(pageHPt) || pageHPt <= 0) continue;

      var pxPerPt = measureUnscaledPxPerPt(curPage);
      var pageHPx = pageHPt * pxPerPt;
      var hasImg = !!curPage.querySelector("img");
      if (docFmt === "rtf") {
        if (curPage.scrollHeight <= pageHPx * (hasImg ? 2.0 : 1.5)) continue;
      } else {
        if (curPage.scrollHeight <= pageHPx + 24 * pxPerPt) continue;
      }

      var padTop = parseFloat(cs.paddingTop) || 0;
      var padBot = parseFloat(cs.paddingBottom) || 0;
      var maxBodyH = Math.max(120, pageHPx - padTop - padBot + 4);

      var iter = 0;
      while (iter < 500) {
        iter++;
        var container = getFlowContainer(curPage);
        if (!container || container.children.length === 0) break;
        var children = Array.prototype.slice.call(container.children);

        var overIdx = -1;
        for (var ci = 0; ci < children.length; ci++) {
          var ch = children[ci];
          var bottom = relTop(ch, container) + ch.offsetHeight;
          if (bottom > maxBodyH) {
            overIdx = ci;
            break;
          }
        }
        if (overIdx === -1) break;

        var overEl = children[overIdx];
        if (docFmt !== "rtf" && overIdx > 0 && overEl.querySelector && overEl.querySelector("img") &&
            curPage.scrollHeight <= pageHPx * 1.45) {
          break;
        }
        var nextWrap = null;
        if (overEl.classList.contains("word2html-table-wrap")) {
          var remH = maxBodyH - relTop(overEl, container);
          if (overIdx === 0 || remH > 72) {
            nextWrap = splitTableWrapAtHeight(overEl, container, maxBodyH);
          }
        }

        if (!nextWrap && overIdx === 0 && children.length <= 1) {
          break;
        }

        var nextObj = clonePageShell(curPage);
        nextObj.shell.setAttribute("data-w2h-paginated", "1");
        if (nextWrap) {
          nextObj.container.appendChild(nextWrap);
          for (var mi = overIdx + 1; mi < children.length; mi++) {
            nextObj.container.appendChild(children[mi]);
          }
        } else {
          var moveStart = overIdx > 0 ? overIdx : 1;
          for (var mi2 = moveStart; mi2 < children.length; mi2++) {
            nextObj.container.appendChild(children[mi2]);
          }
        }

        curPage.parentNode.insertBefore(nextObj.shell, curPage.nextSibling);
        addedPages++;
        curPage = nextObj.shell;
      }
    }

    if (addedPages > 0) {
      var allPages = root.querySelectorAll(".word2html-page");
      for (var k = 0; k < allPages.length; k++) {
        allPages[k].setAttribute("data-page", String(k + 1));
      }
      return allPages.length;
    }
    return 0;
  }

  function createDocViewerInstance(el) {
    var state = {
      docs: [],
      activeIdx: 0,
      splitRightIdx: 1,
      mode: "page",          // "page" | "web" | "split"
      zoom: "fit",           // "fit" | "fit-page" | numeric percent (50..200)
      showOutline: true,
      showToolbar: true,
      sideTab: "thumbs",     // "thumbs" | "outline" | "details"
      theme: "light",        // "light" | "dark"
      syncScroll: true,
      currentPage: 1,
      totalPages: 1,
      activeHeadingId: null,
      shortcutsOpen: false,
      searchQuery: "",
      searchHits: [],
      searchActive: -1
    };

    var shadowRoots = [];
    var paneRefs = [];
    var resizeObs = null;
    var pageObs = null;
    var thumbObs = null;
    var fontDoneCleanups = [];
    var isHovered = false;
    var keyListenerBound = false;
    var docClickBound = false;
    var updateAllZoomsFn = null;

    function cleanupObserversAndFontListeners() {
      if (resizeObs) { resizeObs.disconnect(); resizeObs = null; }
      if (pageObs) { pageObs.disconnect(); pageObs = null; }
      if (thumbObs) { thumbObs.disconnect(); thumbObs = null; }
      while (fontDoneCleanups.length > 0) {
        var fn = fontDoneCleanups.pop();
        try { fn(); } catch (e) {}
      }
    }

    function notifyShiny() {
      if (window.Shiny && typeof window.Shiny.setInputValue === "function") {
        var activeDoc = state.docs[state.activeIdx] || null;
        var payload = {
          active_index: state.activeIdx + 1,
          active_filename: activeDoc ? activeDoc.filename : null,
          active_format: activeDoc ? activeDoc.format : null,
          mode: state.mode,
          zoom: state.zoom,
          theme: state.theme,
          current_page: state.currentPage,
          doc_count: state.docs.length
        };
        var sentIds = {};
        var emitFor = function (id) {
          if (id && !sentIds[id]) {
            sentIds[id] = true;
            window.Shiny.setInputValue(id + "_state", payload);
          }
        };
        var shinyWrap = el.closest ? el.closest(".shiny-html-output") : null;
        if (shinyWrap && shinyWrap.id) emitFor(shinyWrap.id);
        if (el.id) emitFor(el.id);
      }
    }

    function triggerFontsAndLayout(sr, cssText, viewMode, onPagesChanged) {
      var paginatedOnce = false;
      var relayout = function (allowPaginate) {
        layoutTabsInShadow(sr);
        if (allowPaginate && !paginatedOnce && viewMode !== "web") {
          paginatedOnce = true;
          var newTotal = paginateOverflowingPages(sr);
          if (newTotal > 0 && typeof onPagesChanged === "function") {
            onPagesChanged(newTotal);
          }
        }
      };
      requestAnimationFrame(function () { relayout(false); });
      if (document.fonts) {
        var fontFams = [];
        var fm;
        var reFam = /font-family\s*:\s*['"]([^'"]+)['"]/gi;
        while ((fm = reFam.exec(cssText || "")) !== null) {
          if (fontFams.indexOf(fm[1]) === -1) fontFams.push(fm[1]);
        }
        var loads = fontFams.map(function (fam) {
          return document.fonts.load("11pt '" + fam + "'").catch(function () {});
        });
        Promise.all(loads).then(function () {
          requestAnimationFrame(function () { relayout(true); });
        });
        if (document.fonts.ready) {
          document.fonts.ready.then(function () {
            requestAnimationFrame(function () { relayout(true); });
          });
        }
        if (typeof document.fonts.addEventListener === "function") {
          var onDone = function () { requestAnimationFrame(function () { relayout(false); }); };
          document.fonts.addEventListener("loadingdone", onDone);
          fontDoneCleanups.push(function () {
            document.fonts.removeEventListener("loadingdone", onDone);
          });
        }
      }
      setTimeout(function () { relayout(true); }, 200);
    }

    function computeFitWidthScale(viewportEl, doc) {
      if (!viewportEl || !doc || !doc.meta || !doc.meta.page_size_pt) return 1;
      var pageW_px = (doc.meta.page_size_pt.width || 612) * (96 / 72);
      var avail = Math.max(240, viewportEl.clientWidth - 52);
      var s = avail / pageW_px;
      return Math.max(0.4, Math.min(1.4, s));
    }

    function computeFitPageScale(viewportEl, doc) {
      if (!viewportEl || !doc || !doc.meta || !doc.meta.page_size_pt) return 1;
      var pageW_px = (doc.meta.page_size_pt.width || 612) * (96 / 72);
      var pageH_px = (doc.meta.page_size_pt.height || 792) * (96 / 72);
      var availW = Math.max(240, viewportEl.clientWidth - 52);
      var availH = Math.max(240, viewportEl.clientHeight - 52);
      var s = Math.min(availW / pageW_px, availH / pageH_px);
      return Math.max(0.32, Math.min(1.4, s));
    }

    function applyZoomToPane(viewportEl, stageEl, doc) {
      if (!viewportEl || !stageEl || !doc) return 100;
      var scale = 1;
      if (state.mode === "web") {
        if (state.zoom === "fit" || state.zoom === "fit-page") scale = 1;
        else scale = Number(state.zoom) / 100;
      } else {
        if (state.zoom === "fit") scale = computeFitWidthScale(viewportEl, doc);
        else if (state.zoom === "fit-page") scale = computeFitPageScale(viewportEl, doc);
        else scale = Number(state.zoom) / 100;
      }
      if (!isFinite(scale) || scale <= 0) scale = 1;

      if (Math.abs(scale - 1) < 0.005) {
        stageEl.style.transform = "";
        stageEl.style.width = "100%";
        stageEl.style.marginLeft = "";
        stageEl.style.height = "";
      } else {
        stageEl.style.transformOrigin = "top center";
        stageEl.style.transform = "scale(" + scale.toFixed(4) + ")";
        stageEl.style.width = (100 / scale).toFixed(3) + "%";
        stageEl.style.marginLeft = ((100 - 100 / scale) / 2).toFixed(3) + "%";
      }
      return Math.round(scale * 100);
    }

    function mountDocumentIntoShadow(hostEl, doc, viewMode, onPagesChanged) {
      // Chromium/WebKit require @font-face in outer light DOM to resolve inside ShadowRoot
      hoistDocumentFontFaces(doc.css || "");
      var sr = hostEl.shadowRoot || hostEl.attachShadow({ mode: "open" });
      var isDark = state.theme === "dark";
      var canvasBg = isDark ? "#14161a" : "#e5e8ef";
      var pageShadow = isDark
        ? "0 2px 6px rgba(0,0,0,0.36), 0 14px 36px rgba(0,0,0,0.48), 0 0 0 1px rgba(255,255,255,0.06)"
        : "0 1px 2px rgba(15,23,42,0.06), 0 8px 24px rgba(15,23,42,0.09), 0 0 0 1px rgba(15,23,42,0.04)";

      var modeOverrides = viewMode === "web"
        ? "\n.word2html-root { background: " + (isDark ? canvasBg : "#ffffff") + " !important; padding: 24px 28px !important; align-items: center !important; gap: 0 !important; }\n" +
          ".word2html-page { background: #ffffff !important; width: 100% !important; max-width: 920px !important; min-height: auto !important; box-shadow: " + (isDark ? pageShadow : "none") + " !important; border-radius: " + (isDark ? "6px" : "0") + " !important; margin: 0 auto !important; padding: 22pt 28pt !important; }\n" +
          ".word2html-page-header, .word2html-page-footer { position: static !important; padding: 4pt 0 !important; opacity: 0.72; }\n"
        : "\n.word2html-root { background: " + canvasBg + " !important; padding: 26px 24px 36px 24px !important; gap: 22px !important; }\n" +
          ".word2html-page { background: #ffffff !important; box-shadow: " + pageShadow + " !important; border-radius: 2px; }\n";

      var searchHighlightCss =
        "\nmark.word2html-search-hit { background: #fef08a; color: #111827; border-radius: 2px; padding: 0 1px; }\n" +
        "mark.word2html-search-hit.word2html-search-hit-active { background: #f59e0b; color: #ffffff; outline: 2px solid rgba(245,158,11,0.45); }\n";

      sr.innerHTML =
        "<style>" + (doc.css || "") + modeOverrides + searchHighlightCss + "</style>" +
        (doc.body_html || "");

      triggerFontsAndLayout(sr, doc.css || "", viewMode, onPagesChanged);
      return sr;
    }

    function updatePageIndicatorUI() {
      var pageInput = el.querySelector(".w2h-page-input");
      if (pageInput && document.activeElement !== pageInput) {
        pageInput.value = String(state.currentPage);
      }
      var prevBtn = el.querySelector('[data-act="page-prev"]');
      var nextBtn = el.querySelector('[data-act="page-next"]');
      if (prevBtn) prevBtn.disabled = state.currentPage <= 1;
      if (nextBtn) nextBtn.disabled = state.currentPage >= state.totalPages;

      var statusPage = el.querySelector(".w2h-status-page");
      if (statusPage) {
        statusPage.textContent = "Page " + state.currentPage + " / " + state.totalPages;
      }

      var thumbCards = el.querySelectorAll(".w2h-thumb-card");
      thumbCards.forEach(function (card) {
        var pg = Number(card.getAttribute("data-page-num"));
        card.classList.toggle("is-active", pg === state.currentPage);
      });
    }

    function scrollToPage(pageNum) {
      var clamped = Math.max(1, Math.min(state.totalPages, Math.round(Number(pageNum) || 1)));
      state.currentPage = clamped;
      updatePageIndicatorUI();
      if (shadowRoots[0]) {
        var pages = shadowRoots[0].querySelectorAll(".word2html-page");
        var target = pages[clamped - 1];
        if (target) {
          target.scrollIntoView({ behavior: "smooth", block: "start" });
        }
      }
    }

    function setupPageIntersectionObserver() {
      if (pageObs) { pageObs.disconnect(); pageObs = null; }
      if (!window.IntersectionObserver || !shadowRoots[0] || !paneRefs[0]) return;
      var pages = shadowRoots[0].querySelectorAll(".word2html-page");
      state.totalPages = Math.max(1, pages.length);
      if (state.currentPage > state.totalPages) state.currentPage = state.totalPages;
      updatePageIndicatorUI();
      if (pages.length <= 1) return;

      var ratios = {};
      pageObs = new IntersectionObserver(function (entries) {
        entries.forEach(function (entry) {
          var idx = Number(entry.target.getAttribute("data-w2h-pidx"));
          if (isFinite(idx)) ratios[idx] = entry.intersectionRatio;
        });
        var bestIdx = state.currentPage;
        var bestRatio = -1;
        Object.keys(ratios).forEach(function (k) {
          if (ratios[k] > bestRatio) {
            bestRatio = ratios[k];
            bestIdx = Number(k);
          }
        });
        if (bestRatio > 0 && bestIdx !== state.currentPage) {
          state.currentPage = bestIdx;
          updatePageIndicatorUI();
        }
      }, {
        root: paneRefs[0].viewport,
        threshold: [0, 0.15, 0.35, 0.55, 0.75, 1.0]
      });

      for (var i = 0; i < pages.length; i++) {
        pages[i].setAttribute("data-w2h-pidx", String(i + 1));
        pageObs.observe(pages[i]);
      }
    }

    function mountThumbnails() {
      if (state.sideTab !== "thumbs" || !state.showOutline) return;
      var activeDoc = state.docs[state.activeIdx];
      var primarySr = shadowRoots[0];
      if (!activeDoc || !primarySr) return;

      var srcPages = primarySr.querySelectorAll(".word2html-page");
      var frames = el.querySelectorAll(".w2h-thumb-frame[data-thumb-idx]");
      if (!frames.length || !srcPages.length) return;

      var psz = (activeDoc.meta && activeDoc.meta.page_size_pt) || { width: 612, height: 792 };
      var pageW_px = (Number(psz.width) || 612) * (96 / 72);
      var pageH_px = (Number(psz.height) || 792) * (96 / 72);
      var sideBody = el.querySelector(".w2h-side-body");

      function renderOneThumb(frameEl) {
        if (frameEl.dataset.rendered === "1") return;
        var idx = Number(frameEl.getAttribute("data-thumb-idx"));
        if (!isFinite(idx) || idx >= THUMB_RENDER_CAP || !srcPages[idx]) return;
        frameEl.dataset.rendered = "1";

        var frameW = parseFloat(frameEl.style.width) || 176;
        var scale = frameW / pageW_px;

        var canvas = document.createElement("div");
        canvas.className = "w2h-thumb-canvas";
        canvas.style.width = pageW_px.toFixed(1) + "px";
        canvas.style.height = pageH_px.toFixed(1) + "px";
        canvas.style.transform = "scale(" + scale.toFixed(4) + ")";

        var tsr = canvas.attachShadow({ mode: "open" });
        var styleTag = document.createElement("style");
        styleTag.textContent =
          (activeDoc.css || "") +
          "\n.word2html-page { margin: 0 !important; box-shadow: none !important; background: #ffffff !important; }\n";
        tsr.appendChild(styleTag);
        tsr.appendChild(srcPages[idx].cloneNode(true));

        frameEl.innerHTML = "";
        frameEl.appendChild(canvas);
      }

      if (thumbObs) { thumbObs.disconnect(); thumbObs = null; }
      if (window.IntersectionObserver && sideBody) {
        thumbObs = new IntersectionObserver(function (entries) {
          entries.forEach(function (entry) {
            if (entry.isIntersecting) {
              renderOneThumb(entry.target);
              thumbObs.unobserve(entry.target);
            }
          });
        }, { root: sideBody, rootMargin: "160px 0px" });

        frames.forEach(function (f) {
          var idx = Number(f.getAttribute("data-thumb-idx"));
          if (idx < THUMB_RENDER_CAP) thumbObs.observe(f);
        });
      } else {
        frames.forEach(function (f) { renderOneThumb(f); });
      }
    }

    function clearSearchHighlights() {
      shadowRoots.forEach(function (sr) {
        var marks = sr.querySelectorAll("mark.word2html-search-hit");
        marks.forEach(function (m) {
          var parent = m.parentNode;
          if (!parent) return;
          parent.replaceChild(document.createTextNode(m.textContent), m);
          parent.normalize();
        });
      });
      state.searchHits = [];
      state.searchActive = -1;
    }

    function updateSearchUI() {
      var box = el.querySelector(".w2h-search-box");
      var cntEl = el.querySelector(".w2h-search-count");
      var hasQ = !!(state.searchQuery && state.searchQuery.trim());
      if (box) box.classList.toggle("has-query", hasQ);
      if (!cntEl) return;
      if (!hasQ) {
        cntEl.textContent = "";
        cntEl.classList.add("is-empty");
      } else if (state.searchHits.length === 0) {
        cntEl.textContent = "0 / 0";
        cntEl.classList.remove("is-empty");
      } else {
        cntEl.textContent = (state.searchActive + 1) + " / " + state.searchHits.length;
        cntEl.classList.remove("is-empty");
      }
    }

    function focusSearchHit(idx) {
      if (state.searchHits.length === 0) return;
      if (state.searchActive >= 0 && state.searchHits[state.searchActive]) {
        state.searchHits[state.searchActive].classList.remove("word2html-search-hit-active");
      }
      var wrapped = ((idx % state.searchHits.length) + state.searchHits.length) % state.searchHits.length;
      state.searchActive = wrapped;
      var hit = state.searchHits[wrapped];
      hit.classList.add("word2html-search-hit-active");
      hit.scrollIntoView({ behavior: "smooth", block: "center" });
      updateSearchUI();
    }

    function runSearch(query) {
      clearSearchHighlights();
      state.searchQuery = query;
      var q = (query || "").trim();
      updateSearchUI();
      if (!q || shadowRoots.length === 0) return;

      var re = new RegExp(q.replace(/[.*+?^${}()|[\]\\]/g, "\\$&"), "gi");
      var hits = [];

      shadowRoots.forEach(function (sr) {
        var rootNode = sr.querySelector(".word2html-root");
        if (!rootNode) return;
        var walker = document.createTreeWalker(rootNode, NodeFilter.SHOW_TEXT, null);
        var textNodes = [];
        var n;
        while ((n = walker.nextNode())) {
          if (n.nodeValue && re.test(n.nodeValue)) {
            textNodes.push(n);
          }
          re.lastIndex = 0;
        }
        textNodes.forEach(function (tn) {
          var text = tn.nodeValue;
          var frag = document.createDocumentFragment();
          var lastIdx = 0;
          re.lastIndex = 0;
          var m;
          while ((m = re.exec(text)) !== null) {
            if (m.index > lastIdx) {
              frag.appendChild(document.createTextNode(text.slice(lastIdx, m.index)));
            }
            var mark = document.createElement("mark");
            mark.className = "word2html-search-hit";
            mark.textContent = m[0];
            frag.appendChild(mark);
            hits.push(mark);
            lastIdx = m.index + m[0].length;
            if (m[0].length === 0) break;
          }
          if (lastIdx < text.length) {
            frag.appendChild(document.createTextNode(text.slice(lastIdx)));
          }
          if (tn.parentNode) tn.parentNode.replaceChild(frag, tn);
        });
      });

      state.searchHits = hits;
      if (hits.length > 0) {
        focusSearchHit(0);
      }
      updateSearchUI();
    }

    function setShortcutsPopover(open) {
      state.shortcutsOpen = !!open;
      var pop = el.querySelector(".w2h-shortcuts-popover");
      var btn = el.querySelector('[data-act="shortcuts"]');
      if (pop) pop.classList.toggle("is-open", state.shortcutsOpen);
      if (btn) {
        btn.classList.toggle("is-active", state.shortcutsOpen);
        btn.setAttribute("aria-expanded", state.shortcutsOpen ? "true" : "false");
      }
    }

    function stepZoom(delta) {
      var cur = (state.zoom === "fit" || state.zoom === "fit-page")
        ? parseInt((el.querySelector(".w2h-zoom-readout") || {}).textContent || "100", 10)
        : Number(state.zoom);
      var next = Math.max(50, Math.min(200, Math.round((cur + delta) / 5) * 5));
      state.zoom = next;
      syncZoomControlsUI();
      if (updateAllZoomsFn) updateAllZoomsFn();
      notifyShiny();
    }

    function setZoomMode(z) {
      state.zoom = z;
      syncZoomControlsUI();
      if (updateAllZoomsFn) updateAllZoomsFn();
      notifyShiny();
    }

    function syncZoomControlsUI() {
      var zoomSel = el.querySelector(".w2h-zoom-select");
      if (zoomSel) {
        var valStr = String(state.zoom);
        var hasOpt = false;
        for (var i = 0; i < zoomSel.options.length; i++) {
          if (zoomSel.options[i].value === valStr) { hasOpt = true; break; }
        }
        var customOpt = zoomSel.querySelector('option[data-custom="1"]');
        if (!hasOpt && isFinite(Number(state.zoom))) {
          if (!customOpt) {
            customOpt = document.createElement("option");
            customOpt.setAttribute("data-custom", "1");
            zoomSel.appendChild(customOpt);
          }
          customOpt.value = valStr;
          customOpt.textContent = valStr + "%";
        } else if (customOpt && hasOpt) {
          customOpt.remove();
        }
        zoomSel.value = valStr;
      }
      var fitWBtn = el.querySelector('[data-act="fit-width"]');
      var fitPBtn = el.querySelector('[data-act="fit-page"]');
      if (fitWBtn) fitWBtn.classList.toggle("is-active", state.zoom === "fit");
      if (fitPBtn) fitPBtn.classList.toggle("is-active", state.zoom === "fit-page");
    }

    function exportActiveHtml() {
      var doc = state.docs[state.activeIdx];
      if (!doc) return;
      var blob = new Blob([doc.full_html || doc.body_html || ""], { type: "text/html;charset=utf-8" });
      var url = URL.createObjectURL(blob);
      var a = document.createElement("a");
      a.href = url;
      a.download = (doc.filename || "document").replace(/\.(docx|rtf)$/i, "") + ".html";
      document.body.appendChild(a);
      a.click();
      document.body.removeChild(a);
      setTimeout(function () { URL.revokeObjectURL(url); }, 1000);
    }

    function printActiveDoc() {
      var doc = state.docs[state.activeIdx];
      if (!doc) return;
      var w = window.open("", "_blank", "width=920,height=780");
      if (!w) return;
      w.document.open();
      w.document.write(
        doc.full_html ||
        ("<!DOCTYPE html><html><head><style>" + (doc.css || "") + "</style></head><body>" + (doc.body_html || "") + "</body></html>")
      );
      w.document.close();
      w.focus();
      setTimeout(function () { w.print(); }, 250);
    }

    function ensureGlobalListeners() {
      if (!keyListenerBound) {
        keyListenerBound = true;
        el.addEventListener("mouseenter", function () { isHovered = true; });
        el.addEventListener("mouseleave", function () { isHovered = false; });

        document.addEventListener("keydown", function (ev) {
          if (!document.body.contains(el) || state.docs.length === 0) return;
          var activeEl = document.activeElement;
          var insideWidget = el.contains(activeEl);
          var isTypingInExternalInput =
            !insideWidget &&
            activeEl &&
            /^(INPUT|TEXTAREA|SELECT)$/i.test(activeEl.tagName);
          if (isTypingInExternalInput) return;

          var mod = ev.metaKey || ev.ctrlKey;
          var key = ev.key;

          // Cmd/Ctrl + F: Focus search input
          if (mod && (key === "f" || key === "F")) {
            if (insideWidget || isHovered || document.querySelectorAll(".w2h-widget").length === 1) {
              var sInput = el.querySelector(".w2h-search-input");
              if (sInput) {
                ev.preventDefault();
                sInput.focus();
                sInput.select();
              }
            }
            return;
          }

          // Zoom shortcuts when focused or hovered
          if (mod && (insideWidget || isHovered)) {
            if (key === "=" || key === "+") {
              ev.preventDefault();
              stepZoom(15);
              return;
            }
            if (key === "-") {
              ev.preventDefault();
              stepZoom(-15);
              return;
            }
            if (key === "0") {
              ev.preventDefault();
              setZoomMode(state.zoom === "fit" ? 100 : "fit");
              return;
            }
          }

          // Alt + Left / Right for Prev / Next page
          if (ev.altKey && !mod && (insideWidget || isHovered)) {
            if (key === "ArrowLeft") {
              ev.preventDefault();
              scrollToPage(state.currentPage - 1);
              return;
            }
            if (key === "ArrowRight") {
              ev.preventDefault();
              scrollToPage(state.currentPage + 1);
              return;
            }
          }

          // PageUp / PageDown when focus is inside widget (but not inside text input)
          if (insideWidget && activeEl && !/^(INPUT|TEXTAREA|SELECT)$/i.test(activeEl.tagName)) {
            if (key === "PageDown") {
              ev.preventDefault();
              scrollToPage(state.currentPage + 1);
              return;
            }
            if (key === "PageUp") {
              ev.preventDefault();
              scrollToPage(state.currentPage - 1);
              return;
            }
            if (key === "?") {
              ev.preventDefault();
              setShortcutsPopover(!state.shortcutsOpen);
              return;
            }
          }

          // Escape: close shortcuts popover or clear search
          if (key === "Escape") {
            if (state.shortcutsOpen) {
              setShortcutsPopover(false);
            } else if (insideWidget && state.searchQuery) {
              var si = el.querySelector(".w2h-search-input");
              if (si) si.value = "";
              runSearch("");
            }
          }
        });
      }

      if (!docClickBound) {
        docClickBound = true;
        document.addEventListener("click", function (ev) {
          if (!state.shortcutsOpen) return;
          var anchor = el.querySelector(".w2h-shortcuts-anchor");
          if (anchor && !anchor.contains(ev.target)) {
            setShortcutsPopover(false);
          }
        });
      }
    }

    function buildThumbnailsHtml(doc) {
      var m = doc.meta || {};
      var psz = m.page_size_pt || { width: 612, height: 792 };
      var wPt = Number(psz.width) || 612;
      var hPt = Number(psz.height) || 792;
      var pageCount = Math.max(1, Number(m.page_count) || 1);

      var thumbW = wPt > hPt ? 196 : 168;
      var thumbH = Math.max(84, Math.round(thumbW * (hPt / wPt)));

      var cards = [];
      for (var i = 0; i < pageCount; i++) {
        var pg = i + 1;
        var activeCls = pg === state.currentPage ? " is-active" : "";
        cards.push(
          '<button type="button" class="w2h-thumb-card' + activeCls + '" data-page-num="' + pg + '" aria-label="Jump to page ' + pg + '">' +
          '  <div class="w2h-thumb-frame" data-thumb-idx="' + i + '" style="width:' + thumbW + 'px;height:' + thumbH + 'px;">' +
          '    <div class="w2h-thumb-placeholder">' +
          '      <div class="w2h-thumb-skel" style="width:62%;"></div>' +
          '      <div class="w2h-thumb-skel" style="width:90%;"></div>' +
          '      <div class="w2h-thumb-skel" style="width:82%;"></div>' +
          '      <div class="w2h-thumb-skel" style="width:74%;"></div>' +
          '    </div>' +
          '  </div>' +
          '  <span class="w2h-thumb-label">' + pg + '</span>' +
          '</button>'
        );
      }
      return '<div class="w2h-thumbs-grid">' + cards.join("") + '</div>';
    }

    function buildOutlineHtml(headings) {
      if (!headings || headings.length === 0) {
        return (
          '<div class="w2h-side-empty">' +
          '  ' + ICONS.outline +
          '  <div>No headings detected in this document.</div>' +
          '</div>'
        );
      }
      return (
        '<div class="w2h-outline-list">' +
        headings.map(function (h) {
          var lvl = Math.min(3, Math.max(1, Number(h.level || 1)));
          var activeCls = state.activeHeadingId === h.id ? " is-active" : "";
          return (
            '<button type="button" class="w2h-outline-item w2h-outline-lvl-' + lvl + activeCls + '" data-heading-id="' + escapeHtml(h.id) + '" title="' + escapeHtml(h.text) + '">' +
            '  <span class="w2h-outline-text">' + escapeHtml(h.text) + '</span>' +
            '  <span class="w2h-outline-page">p.' + escapeHtml(h.page || 1) + '</span>' +
            '</button>'
          );
        }).join("") +
        '</div>'
      );
    }

    function buildInspectorHtml(doc) {
      var m = doc.meta || {};
      var psz = m.page_size_pt || { width: 612, height: 792, orientation: "portrait" };
      var mar = m.margins_pt || { top: 72, right: 72, bottom: 72, left: 72 };
      var fonts = Array.isArray(m.fonts_used) ? m.fonts_used : [];
      var fmt = (doc.format || "docx").toLowerCase();
      var paperName = detectPaperName(psz.width, psz.height);
      var words = (m.word_count != null && isFinite(Number(m.word_count)))
        ? Number(m.word_count)
        : estimateWordCountFromHtml(doc.body_html);

      var fmtRounded = function (v) { return Math.round(Number(v) || 0); };

      return (
        '<div class="w2h-inspector">' +
        '  <div class="w2h-kpi-grid">' +
        '    <div class="w2h-kpi-card"><span class="w2h-kpi-val">' + formatNumber(m.page_count || 1) + '</span><span class="w2h-kpi-label">Pages</span></div>' +
        '    <div class="w2h-kpi-card"><span class="w2h-kpi-val">' + formatNumber(words) + '</span><span class="w2h-kpi-label">Words</span></div>' +
        '    <div class="w2h-kpi-card"><span class="w2h-kpi-val">' + formatNumber(m.tables_count || 0) + '</span><span class="w2h-kpi-label">Tables</span></div>' +
        '    <div class="w2h-kpi-card"><span class="w2h-kpi-val">' + formatNumber(m.images_count || 0) + '</span><span class="w2h-kpi-label">Images</span></div>' +
        '  </div>' +
        '  <div class="w2h-insp-section">' +
        '    <div class="w2h-insp-heading">Page Geometry &amp; Margins (pt)</div>' +
        '    <div class="w2h-margin-box-wrap">' +
        '      <div class="w2h-margin-diagram">' +
        '        <span class="w2h-margin-val w2h-margin-t">' + fmtRounded(mar.top) + '</span>' +
        '        <span class="w2h-margin-val w2h-margin-b">' + fmtRounded(mar.bottom) + '</span>' +
        '        <span class="w2h-margin-val w2h-margin-l">' + fmtRounded(mar.left) + '</span>' +
        '        <span class="w2h-margin-val w2h-margin-r">' + fmtRounded(mar.right) + '</span>' +
        '        <div class="w2h-margin-inner"><span>' + escapeHtml(paperName) + '</span><span style="font-weight:500;opacity:0.85;">' + escapeHtml(psz.orientation || "portrait") + '</span></div>' +
        '      </div>' +
        '      <div class="w2h-margin-caption">' +
                 Number(psz.width).toFixed(1) + ' &times; ' + Number(psz.height).toFixed(1) + ' pt &middot; ' +
                 (psz.width / 72).toFixed(2) + '&quot; &times; ' + (psz.height / 72).toFixed(2) + '&quot;' +
        '      </div>' +
        '    </div>' +
        '  </div>' +
        '  <div class="w2h-insp-section">' +
        '    <div class="w2h-insp-heading">Document Properties</div>' +
        '    <div class="w2h-meta-card">' +
        '      <div class="w2h-meta-row"><span class="w2h-meta-key">Format</span><span class="w2h-badge w2h-badge-' + fmt + '">' + escapeHtml(fmt) + '</span></div>' +
        '      <div class="w2h-meta-row"><span class="w2h-meta-key">Paragraphs</span><span class="w2h-meta-val">' + formatNumber(m.paragraphs_count || 0) + '</span></div>' +
               (m.author ? '<div class="w2h-meta-row"><span class="w2h-meta-key">Author</span><span class="w2h-meta-val">' + escapeHtml(m.author) + '</span></div>' : '') +
               (m.parse_ms != null ? '<div class="w2h-meta-row"><span class="w2h-meta-key">Parse Time</span><span class="w2h-meta-val">' + escapeHtml(m.parse_ms) + ' ms</span></div>' : '') +
        '    </div>' +
        '  </div>' +
        '  <div class="w2h-insp-section">' +
        '    <div class="w2h-insp-heading">Fonts (' + fonts.length + ')</div>' +
        '    <div class="w2h-font-pills">' +
               (fonts.length
                 ? fonts.map(function (f) { return '<span class="w2h-font-pill">' + escapeHtml(f) + '</span>'; }).join("")
                 : '<span class="w2h-font-pill">Default</span>') +
        '    </div>' +
        '  </div>' +
        '  <div class="w2h-engine-badge">' +
             (fmt === "rtf" ? "Pure Base-R &middot; RTF 1.9 Engine" : "Pure Base-R &middot; OOXML Engine") +
        '  </div>' +
        '</div>'
      );
    }

    function render() {
      cleanupObserversAndFontListeners();
      ensureGlobalListeners();

      if (state.docs.length === 0) {
        shadowRoots = [];
        paneRefs = [];
        el.innerHTML =
          '<div class="w2h-widget' + (state.theme === "dark" ? " w2h-dark" : "") + '" tabindex="-1">' +
          '  <div class="w2h-empty-state">' +
          '    <div class="w2h-empty-card">' +
          '      <div class="w2h-empty-art">' + ICONS.emptyDoc + '</div>' +
          '      <div class="w2h-empty-title">No documents open</div>' +
          '      <div class="w2h-empty-desc">Drop or select one or more Microsoft Word or Rich Text files to preview with exact typography, margins, and table fidelity.</div>' +
          '      <div class="w2h-empty-formats">' +
          '        <span class="w2h-badge w2h-badge-docx">.DOCX</span>' +
          '        <span class="w2h-badge w2h-badge-rtf">.RTF</span>' +
          '      </div>' +
          '    </div>' +
          '  </div>' +
          '</div>';
        return;
      }

      if (state.activeIdx >= state.docs.length) state.activeIdx = state.docs.length - 1;
      if (state.activeIdx < 0) state.activeIdx = 0;
      if (state.splitRightIdx >= state.docs.length) state.splitRightIdx = Math.max(0, state.docs.length - 1);
      if (state.docs.length < 2 && state.mode === "split") state.mode = "page";

      var activeDoc = state.docs[state.activeIdx];
      var m = activeDoc.meta || {};
      var psz = m.page_size_pt || { width: 612, height: 792, orientation: "portrait" };
      var headings = Array.isArray(m.headings) ? m.headings : [];
      var fonts = Array.isArray(m.fonts_used) ? m.fonts_used : [];
      var activeFmt = (activeDoc.format || "docx").toLowerCase();
      var paperName = detectPaperName(psz.width, psz.height);
      var wordCount = (m.word_count != null && isFinite(Number(m.word_count)))
        ? Number(m.word_count)
        : estimateWordCountFromHtml(activeDoc.body_html);
      var fontSummary = fonts.length > 0
        ? (fonts.length === 1 ? fonts[0] : fonts[0] + " +" + (fonts.length - 1))
        : "Default font";

      state.totalPages = Math.max(1, Number(m.page_count) || 1);
      if (state.currentPage > state.totalPages) state.currentPage = 1;

      // Tabs HTML
      var tabsHtml = state.docs.map(function (d, idx) {
        var fmt = (d.format || "docx").toLowerCase();
        var pgHint = (d.meta && d.meta.page_count) ? (d.meta.page_count + "p") : "";
        return (
          '<div class="w2h-tab' + (idx === state.activeIdx ? " is-active" : "") + '" data-tab-idx="' + idx + '" role="tab" tabindex="0" aria-selected="' + (idx === state.activeIdx ? "true" : "false") + '" title="' + escapeHtml(d.filename) + '">' +
          '  <span class="w2h-badge w2h-badge-' + fmt + '">' + escapeHtml(fmt) + '</span>' +
          '  <span class="w2h-tab-title">' + escapeHtml(d.filename || d.title || ("Doc " + (idx + 1))) + '</span>' +
             (pgHint ? '<span class="w2h-tab-pages">' + escapeHtml(pgHint) + '</span>' : '') +
             (state.docs.length > 1
               ? '<button type="button" class="w2h-tab-close" data-close-idx="' + idx + '" aria-label="Close ' + escapeHtml(d.filename) + '" title="Close tab">' + ICONS.x + '</button>'
               : '') +
          '</div>'
        );
      }).join("");

      // Sidebar active panel HTML
      var sideBodyHtml = state.sideTab === "thumbs"
        ? buildThumbnailsHtml(activeDoc)
        : (state.sideTab === "outline" ? buildOutlineHtml(headings) : buildInspectorHtml(activeDoc));

      // Split selector options
      var docOpts = function (selIdx) {
        return state.docs.map(function (d, i) {
          return '<option value="' + i + '"' + (i === selIdx ? " selected" : "") + '>' + escapeHtml("[" + (d.format || "").toUpperCase() + "] " + d.filename) + '</option>';
        }).join("");
      };

      var panesHtml = state.mode === "split"
        ? (
          '<div class="w2h-pane" data-pane="left">' +
          '  <div class="w2h-pane-header">' +
          '    <span class="w2h-pane-label">Left Pane</span>' +
          '    <select class="w2h-select w2h-select-bordered w2h-split-select" data-side="left" aria-label="Left pane document">' + docOpts(state.activeIdx) + '</select>' +
          '  </div>' +
          '  <div class="w2h-viewport"><div class="w2h-zoom-stage"><div class="w2h-shadow-host"></div></div></div>' +
          '</div>' +
          '<div class="w2h-pane" data-pane="right">' +
          '  <div class="w2h-pane-header">' +
          '    <span class="w2h-pane-label">Right Pane</span>' +
          '    <div style="display:flex;align-items:center;gap:8px;">' +
          '      <label class="w2h-sync-label">' +
          '        <input type="checkbox" class="w2h-sync-scroll"' + (state.syncScroll ? " checked" : "") + ' /> ' + ICONS.link + ' Sync scroll' +
          '      </label>' +
          '      <select class="w2h-select w2h-select-bordered w2h-split-select" data-side="right" aria-label="Right pane document">' + docOpts(state.splitRightIdx) + '</select>' +
          '    </div>' +
          '  </div>' +
          '  <div class="w2h-viewport"><div class="w2h-zoom-stage"><div class="w2h-shadow-host"></div></div></div>' +
          '</div>'
        )
        : (
          '<div class="w2h-pane" data-pane="single">' +
          '  <div class="w2h-viewport"><div class="w2h-zoom-stage"><div class="w2h-shadow-host"></div></div></div>' +
          '</div>'
        );

      var zoomPresets = [
        { v: "fit",      l: "Fit Width" },
        { v: "fit-page", l: "Fit Page" },
        { v: "50",       l: "50%" },
        { v: "75",       l: "75%" },
        { v: "90",       l: "90%" },
        { v: "100",      l: "100%" },
        { v: "125",      l: "125%" },
        { v: "150",      l: "150%" },
        { v: "200",      l: "200%" }
      ];
      var zoomOptions = zoomPresets.map(function (o) {
        return '<option value="' + o.v + '"' + (String(state.zoom) === o.v ? " selected" : "") + '>' + o.l + '</option>';
      }).join("");

      var toolbarHtml = state.showToolbar
        ? (
          '  <div class="w2h-toolbar" role="toolbar" aria-label="Document controls">' +
          '    <div class="w2h-tb-group">' +
          '      <button type="button" class="w2h-btn w2h-btn-icon' + (state.showOutline ? " is-active" : "") + '" data-act="toggle-sidebar" title="Toggle Navigation Sidebar" aria-label="Toggle sidebar" aria-pressed="' + (state.showOutline ? "true" : "false") + '">' + ICONS.panelLeft + '</button>' +
          '      <div class="w2h-seg" role="group" aria-label="View mode">' +
          '        <button type="button" class="w2h-btn' + (state.mode === "page" ? " is-active" : "") + '" data-mode="page" title="Exact Word Page Layout">' + ICONS.fileText + '<span class="w2h-btn-label-hide-sm">Page</span></button>' +
          '        <button type="button" class="w2h-btn' + (state.mode === "web" ? " is-active" : "") + '" data-mode="web" title="Continuous Web View">' + ICONS.globe + '<span class="w2h-btn-label-hide-sm">Web</span></button>' +
          '        <button type="button" class="w2h-btn' + (state.mode === "split" ? " is-active" : "") + '" data-mode="split"' + (state.docs.length < 2 ? " disabled" : "") + ' title="Compare Two Open Documents Side-by-Side">' + ICONS.columns + '<span class="w2h-btn-label-hide-sm">Split</span></button>' +
          '      </div>' +
          '    </div>' +
          '    <div class="w2h-tb-group">' +
          '      <div class="w2h-page-nav" role="group" aria-label="Page navigation">' +
          '        <button type="button" class="w2h-btn w2h-btn-icon" data-act="page-prev" title="Previous Page (Alt+Left)" aria-label="Previous page"' + (state.currentPage <= 1 ? " disabled" : "") + '>' + ICONS.chevronLeft + '</button>' +
          '        <span class="w2h-page-field">' +
          '          <input type="text" inputmode="numeric" class="w2h-page-input" value="' + state.currentPage + '" aria-label="Current page number" title="Enter page number" />' +
          '          <span class="w2h-page-total">/ ' + state.totalPages + '</span>' +
          '        </span>' +
          '        <button type="button" class="w2h-btn w2h-btn-icon" data-act="page-next" title="Next Page (Alt+Right)" aria-label="Next page"' + (state.currentPage >= state.totalPages ? " disabled" : "") + '>' + ICONS.chevronRight + '</button>' +
          '      </div>' +
          '    </div>' +
          '    <div class="w2h-tb-group">' +
          '      <div class="w2h-zoom-cluster" role="group" aria-label="Zoom controls">' +
          '        <button type="button" class="w2h-btn w2h-btn-icon" data-act="zoom-out" title="Zoom Out (' + MOD_LABEL + '+-)" aria-label="Zoom out">' + ICONS.minus + '</button>' +
          '        <select class="w2h-select w2h-zoom-select" aria-label="Zoom level" title="Zoom level">' + zoomOptions + '</select>' +
          '        <button type="button" class="w2h-btn w2h-btn-icon" data-act="zoom-in" title="Zoom In (' + MOD_LABEL + '++)" aria-label="Zoom in">' + ICONS.plus + '</button>' +
          '        <span class="w2h-tb-sep" style="height:14px;margin:0 1px;"></span>' +
          '        <button type="button" class="w2h-btn w2h-btn-icon' + (state.zoom === "fit" ? " is-active" : "") + '" data-act="fit-width" title="Fit Width (' + MOD_LABEL + '+0)" aria-label="Fit width">' + ICONS.fitWidth + '</button>' +
          '        <button type="button" class="w2h-btn w2h-btn-icon' + (state.zoom === "fit-page" ? " is-active" : "") + '" data-act="fit-page" title="Fit Page" aria-label="Fit page">' + ICONS.fitPage + '</button>' +
          '      </div>' +
          '      <div class="w2h-search-box' + (state.searchQuery.trim() ? " has-query" : "") + '">' +
          '        <span class="w2h-search-icon">' + ICONS.search + '</span>' +
          '        <input type="text" class="w2h-search-input" placeholder="Find..." value="' + escapeHtml(state.searchQuery) + '" aria-label="Find in document" />' +
          '        <span class="w2h-search-kbd">' + MOD_LABEL + 'F</span>' +
          '        <span class="w2h-search-count is-empty"></span>' +
          '        <span class="w2h-search-nav">' +
          '          <button type="button" class="w2h-btn w2h-btn-xs" data-act="find-prev" title="Previous match (Shift+Enter)" aria-label="Previous match">' + ICONS.chevronUp + '</button>' +
          '          <button type="button" class="w2h-btn w2h-btn-xs" data-act="find-next" title="Next match (Enter)" aria-label="Next match">' + ICONS.chevronDown + '</button>' +
          '          <button type="button" class="w2h-btn w2h-btn-xs" data-act="find-clear" title="Clear search (Esc)" aria-label="Clear search">' + ICONS.x + '</button>' +
          '        </span>' +
          '      </div>' +
          '      <span class="w2h-tb-sep"></span>' +
          '      <button type="button" class="w2h-btn w2h-btn-icon" data-act="export" title="Export Standalone HTML" aria-label="Export HTML">' + ICONS.download + '</button>' +
          '      <button type="button" class="w2h-btn w2h-btn-icon" data-act="print" title="Print Document" aria-label="Print">' + ICONS.printer + '</button>' +
          '      <button type="button" class="w2h-btn w2h-btn-icon" data-act="theme" title="Toggle ' + (state.theme === "dark" ? "Light" : "Dark") + ' Chrome" aria-label="Toggle chrome theme">' + (state.theme === "dark" ? ICONS.sun : ICONS.moon) + '</button>' +
          '      <div class="w2h-shortcuts-anchor">' +
          '        <button type="button" class="w2h-btn w2h-btn-icon' + (state.shortcutsOpen ? " is-active" : "") + '" data-act="shortcuts" title="Keyboard Shortcuts (?)" aria-label="Keyboard shortcuts" aria-expanded="' + (state.shortcutsOpen ? "true" : "false") + '">' + ICONS.help + '</button>' +
          '        <div class="w2h-shortcuts-popover' + (state.shortcutsOpen ? " is-open" : "") + '" role="dialog" aria-label="Keyboard shortcuts">' +
          '          <div class="w2h-pop-header">' +
          '            <span class="w2h-pop-title">Keyboard Shortcuts</span>' +
          '            <button type="button" class="w2h-btn w2h-btn-xs" data-act="shortcuts-close" aria-label="Close shortcuts">' + ICONS.x + '</button>' +
          '          </div>' +
          '          <div class="w2h-shortcut-list">' +
          '            <div class="w2h-shortcut-row"><span>Find in document</span><span class="w2h-kbd-group"><kbd class="w2h-kbd">' + MOD_LABEL + '</kbd><kbd class="w2h-kbd">F</kbd></span></div>' +
          '            <div class="w2h-shortcut-row"><span>Zoom in / out</span><span class="w2h-kbd-group"><kbd class="w2h-kbd">' + MOD_LABEL + '</kbd><kbd class="w2h-kbd">+</kbd><kbd class="w2h-kbd">&minus;</kbd></span></div>' +
          '            <div class="w2h-shortcut-row"><span>Fit Width / 100%</span><span class="w2h-kbd-group"><kbd class="w2h-kbd">' + MOD_LABEL + '</kbd><kbd class="w2h-kbd">0</kbd></span></div>' +
          '            <div class="w2h-shortcut-row"><span>Previous / Next page</span><span class="w2h-kbd-group"><kbd class="w2h-kbd">Alt</kbd><kbd class="w2h-kbd">&larr;</kbd><kbd class="w2h-kbd">&rarr;</kbd></span></div>' +
          '            <div class="w2h-shortcut-row"><span>Clear search / Close</span><span class="w2h-kbd-group"><kbd class="w2h-kbd">Esc</kbd></span></div>' +
          '          </div>' +
          '        </div>' +
          '      </div>' +
          '    </div>' +
          '  </div>'
        )
        : "";

      el.innerHTML =
        '<div class="w2h-widget' + (state.theme === "dark" ? " w2h-dark" : "") + '" tabindex="-1">' +
        '  <div class="w2h-tabbar" role="tablist" aria-label="Open documents">' + tabsHtml + '</div>' +
           toolbarHtml +
        '  <div class="w2h-workspace">' +
        '    <aside class="w2h-sidebar' + (state.showOutline ? "" : " is-hidden") + '" aria-label="Document navigation">' +
        '      <div class="w2h-side-tabs" role="tablist">' +
        '        <button type="button" class="w2h-side-tab' + (state.sideTab === "thumbs" ? " is-active" : "") + '" data-sidetab="thumbs" role="tab" aria-selected="' + (state.sideTab === "thumbs" ? "true" : "false") + '">' + ICONS.thumbs + '<span>Pages</span></button>' +
        '        <button type="button" class="w2h-side-tab' + (state.sideTab === "outline" ? " is-active" : "") + '" data-sidetab="outline" role="tab" aria-selected="' + (state.sideTab === "outline" ? "true" : "false") + '">' + ICONS.outline + '<span>Outline</span></button>' +
        '        <button type="button" class="w2h-side-tab' + (state.sideTab === "details" ? " is-active" : "") + '" data-sidetab="details" role="tab" aria-selected="' + (state.sideTab === "details" ? "true" : "false") + '">' + ICONS.inspector + '<span>Inspect</span></button>' +
        '      </div>' +
        '      <div class="w2h-side-body">' + sideBodyHtml + '</div>' +
        '    </aside>' +
        '    <div class="w2h-panes">' + panesHtml + '</div>' +
        '  </div>' +
        '  <div class="w2h-statusbar">' +
        '    <div class="w2h-status-group">' +
        '      <span class="w2h-status-doc"><span class="w2h-status-dot' + (activeFmt === "rtf" ? " w2h-status-dot-rtf" : "") + '"></span>' + escapeHtml(activeDoc.filename || activeDoc.title) + '</span>' +
        '      <span class="w2h-status-sep"></span>' +
        '      <span>' + escapeHtml(paperName) + ' &middot; ' + escapeHtml(psz.orientation || "portrait") + '</span>' +
        '      <span class="w2h-status-sep"></span>' +
        '      <span>' + formatNumber(wordCount) + ' words</span>' +
        '      <span class="w2h-status-sep"></span>' +
        '      <span>' + escapeHtml(fontSummary) + '</span>' +
        '    </div>' +
        '    <div class="w2h-status-group">' +
        '      <span class="w2h-status-page">Page ' + state.currentPage + ' / ' + state.totalPages + '</span>' +
        '      <span class="w2h-status-sep"></span>' +
        '      <span class="w2h-status-pill w2h-zoom-readout">100%</span>' +
        '    </div>' +
        '  </div>' +
        '</div>';

      // Mount Shadow DOM document(s)
      shadowRoots = [];
      paneRefs = [];
      var paneNodes = el.querySelectorAll(".w2h-pane");
      paneNodes.forEach(function (paneEl, pIdx) {
        var docIdx = (state.mode === "split" && pIdx === 1) ? state.splitRightIdx : state.activeIdx;
        var doc = state.docs[docIdx];
        var host = paneEl.querySelector(".w2h-shadow-host");
        var viewport = paneEl.querySelector(".w2h-viewport");
        var stage = paneEl.querySelector(".w2h-zoom-stage");
        if (host && doc) {
          var onPages = (pIdx === 0) ? function (newCount) {
            state.totalPages = newCount;
            if (doc.meta) doc.meta.page_count = newCount;
            var totalEl = el.querySelector(".w2h-page-total");
            if (totalEl) totalEl.textContent = "/ " + newCount;
            var tabMeta = el.querySelector('.w2h-tab[data-tab-idx="' + docIdx + '"] .w2h-tab-meta');
            if (tabMeta) tabMeta.textContent = newCount + "p";
            if (state.sideTab === "thumbs" && state.showOutline) {
              var sideBody = el.querySelector(".w2h-side-body");
              if (sideBody) {
                sideBody.innerHTML = buildThumbnailsHtml(doc);
                el.querySelectorAll(".w2h-thumb-card[data-page-num]").forEach(function (card) {
                  card.addEventListener("click", function () {
                    scrollToPage(Number(card.getAttribute("data-page-num")));
                  });
                });
                mountThumbnails();
              }
            }
            setupPageIntersectionObserver();
            updatePageIndicatorUI();
          } : null;
          var sr = mountDocumentIntoShadow(host, doc, state.mode === "web" ? "web" : "page", onPages);
          shadowRoots.push(sr);
          paneRefs.push({ viewport: viewport, stage: stage, doc: doc });
        }
      });

      syncZoomControlsUI();

      updateAllZoomsFn = function () {
        var pct = 100;
        paneRefs.forEach(function (pr, i) {
          var p = applyZoomToPane(pr.viewport, pr.stage, pr.doc);
          if (i === 0) pct = p;
        });
        var zEl = el.querySelector(".w2h-zoom-readout");
        if (zEl) zEl.textContent = pct + "%";
        // Critical invariant: re-run tab stop layout inside every ShadowRoot after zoom
        shadowRoots.forEach(function (sr) { layoutTabsInShadow(sr); });
      };
      requestAnimationFrame(updateAllZoomsFn);

      // Observe container resize for Fit Width / Fit Page modes
      if (window.ResizeObserver) {
        resizeObs = new ResizeObserver(function () {
          if ((state.zoom === "fit" || state.zoom === "fit-page") && updateAllZoomsFn) {
            updateAllZoomsFn();
          }
        });
        resizeObs.observe(el);
      }

      // Live page number tracking & lazy thumbnail rendering
      setupPageIntersectionObserver();
      requestAnimationFrame(mountThumbnails);

      // Synchronized scrolling in Split mode
      if (state.mode === "split" && paneRefs.length === 2) {
        var syncing = false;
        var vpL = paneRefs[0].viewport;
        var vpR = paneRefs[1].viewport;
        vpL.addEventListener("scroll", function () {
          if (!state.syncScroll || syncing) return;
          syncing = true;
          var ratio = vpL.scrollTop / Math.max(1, vpL.scrollHeight - vpL.clientHeight);
          vpR.scrollTop = ratio * Math.max(1, vpR.scrollHeight - vpR.clientHeight);
          syncing = false;
        });
        vpR.addEventListener("scroll", function () {
          if (!state.syncScroll || syncing) return;
          syncing = true;
          var ratio = vpR.scrollTop / Math.max(1, vpR.scrollHeight - vpR.clientHeight);
          vpL.scrollTop = ratio * Math.max(1, vpL.scrollHeight - vpL.clientHeight);
          syncing = false;
        });
      }

      // Wire tab interactions
      el.querySelectorAll(".w2h-tab").forEach(function (tabEl) {
        var activate = function () {
          var nextIdx = Number(tabEl.getAttribute("data-tab-idx"));
          if (nextIdx !== state.activeIdx) {
            state.activeIdx = nextIdx;
            state.currentPage = 1;
            state.activeHeadingId = null;
            render();
            notifyShiny();
          }
        };
        tabEl.addEventListener("click", function (ev) {
          if (ev.target.closest(".w2h-tab-close")) return;
          activate();
        });
        tabEl.addEventListener("keydown", function (ev) {
          if (ev.key === "Enter" || ev.key === " ") {
            ev.preventDefault();
            activate();
          }
        });
      });

      el.querySelectorAll(".w2h-tab-close").forEach(function (btn) {
        btn.addEventListener("click", function (ev) {
          ev.stopPropagation();
          var ci = Number(btn.getAttribute("data-close-idx"));
          state.docs.splice(ci, 1);
          if (state.activeIdx >= state.docs.length) state.activeIdx = Math.max(0, state.docs.length - 1);
          if (state.splitRightIdx >= state.docs.length) state.splitRightIdx = Math.max(0, state.docs.length - 1);
          state.currentPage = 1;
          render();
          notifyShiny();
        });
      });

      // View mode segmented buttons
      el.querySelectorAll("[data-mode]").forEach(function (btn) {
        btn.addEventListener("click", function () {
          var mval = btn.getAttribute("data-mode");
          if (mval === "split" && state.docs.length < 2) return;
          state.mode = mval;
          if (mval === "split" && state.splitRightIdx === state.activeIdx) {
            state.splitRightIdx = (state.activeIdx + 1) % state.docs.length;
          }
          render();
          notifyShiny();
        });
      });

      // Sidebar tabs
      el.querySelectorAll("[data-sidetab]").forEach(function (btn) {
        btn.addEventListener("click", function () {
          var st = btn.getAttribute("data-sidetab");
          if (st !== state.sideTab) {
            state.sideTab = st;
            render();
          }
        });
      });

      // Thumbnail click -> jump to page
      el.querySelectorAll(".w2h-thumb-card[data-page-num]").forEach(function (card) {
        card.addEventListener("click", function () {
          scrollToPage(Number(card.getAttribute("data-page-num")));
        });
      });

      // Outline click -> jump to heading
      el.querySelectorAll("[data-heading-id]").forEach(function (btn) {
        btn.addEventListener("click", function () {
          var hid = btn.getAttribute("data-heading-id");
          state.activeHeadingId = hid;
          el.querySelectorAll("[data-heading-id]").forEach(function (other) {
            other.classList.toggle("is-active", other === btn);
          });
          if (shadowRoots[0]) {
            var target = shadowRoots[0].getElementById(hid);
            if (target) target.scrollIntoView({ behavior: "smooth", block: "start" });
          }
        });
      });

      // Split selectors & sync scroll
      el.querySelectorAll(".w2h-split-select").forEach(function (sel) {
        sel.addEventListener("change", function () {
          var side = sel.getAttribute("data-side");
          if (side === "left") {
            state.activeIdx = Number(sel.value);
            state.currentPage = 1;
          } else {
            state.splitRightIdx = Number(sel.value);
          }
          render();
          notifyShiny();
        });
      });

      var syncCb = el.querySelector(".w2h-sync-scroll");
      if (syncCb) {
        syncCb.addEventListener("change", function () {
          state.syncScroll = !!syncCb.checked;
        });
      }

      // Page number input
      var pageInput = el.querySelector(".w2h-page-input");
      if (pageInput) {
        var commitPage = function () {
          var parsed = parseInt(pageInput.value, 10);
          if (isFinite(parsed)) scrollToPage(parsed);
          else pageInput.value = String(state.currentPage);
        };
        pageInput.addEventListener("keydown", function (ev) {
          if (ev.key === "Enter") {
            ev.preventDefault();
            commitPage();
            pageInput.blur();
          }
        });
        pageInput.addEventListener("blur", commitPage);
      }

      // Zoom dropdown
      var zoomSel = el.querySelector(".w2h-zoom-select");
      if (zoomSel) {
        zoomSel.addEventListener("change", function () {
          var v = zoomSel.value;
          setZoomMode((v === "fit" || v === "fit-page") ? v : Number(v));
        });
      }

      // Toolbar actions
      el.querySelectorAll("[data-act]").forEach(function (btn) {
        btn.addEventListener("click", function (ev) {
          var act = btn.getAttribute("data-act");
          if (act === "toggle-sidebar") {
            state.showOutline = !state.showOutline;
            render();
          } else if (act === "theme") {
            state.theme = state.theme === "dark" ? "light" : "dark";
            render();
            notifyShiny();
          } else if (act === "page-prev") {
            scrollToPage(state.currentPage - 1);
          } else if (act === "page-next") {
            scrollToPage(state.currentPage + 1);
          } else if (act === "zoom-in") {
            stepZoom(15);
          } else if (act === "zoom-out") {
            stepZoom(-15);
          } else if (act === "fit-width") {
            setZoomMode("fit");
          } else if (act === "fit-page") {
            setZoomMode("fit-page");
          } else if (act === "find-next") {
            focusSearchHit(state.searchActive + 1);
          } else if (act === "find-prev") {
            focusSearchHit(state.searchActive - 1);
          } else if (act === "find-clear") {
            var si = el.querySelector(".w2h-search-input");
            if (si) { si.value = ""; si.focus(); }
            runSearch("");
          } else if (act === "export") {
            exportActiveHtml();
          } else if (act === "print") {
            printActiveDoc();
          } else if (act === "shortcuts") {
            ev.stopPropagation();
            setShortcutsPopover(!state.shortcutsOpen);
          } else if (act === "shortcuts-close") {
            setShortcutsPopover(false);
          }
        });
      });

      // Live Search input
      var searchInput = el.querySelector(".w2h-search-input");
      if (searchInput) {
        var timer = null;
        searchInput.addEventListener("input", function () {
          clearTimeout(timer);
          timer = setTimeout(function () { runSearch(searchInput.value); }, 140);
        });
        searchInput.addEventListener("keydown", function (ev) {
          if (ev.key === "Enter") {
            ev.preventDefault();
            if (state.searchHits.length === 0) runSearch(searchInput.value);
            else focusSearchHit(state.searchActive + (ev.shiftKey ? -1 : 1));
          } else if (ev.key === "Escape") {
            searchInput.value = "";
            runSearch("");
            searchInput.blur();
          }
        });
      }

      // Restore active search highlights if user had a query
      if (state.searchQuery && state.searchQuery.trim()) {
        runSearch(state.searchQuery);
      } else {
        updateSearchUI();
      }
    }

    var instanceApi = {
      renderValue: function (x) {
        state.docs = Array.isArray(x.docs) ? x.docs : [];
        state.activeIdx = Math.max(0, Math.min(state.docs.length - 1, (Number(x.active || 1) - 1)));
        state.splitRightIdx = state.docs.length > 1
          ? (state.activeIdx === 0 ? 1 : 0)
          : 0;
        state.mode = x.mode || "page";
        state.zoom = x.zoom || "fit";
        state.showOutline = x.show_outline !== false;
        state.showToolbar = x.show_toolbar !== false;
        state.theme = x.theme || "light";
        state.currentPage = 1;
        state.shortcutsOpen = false;
        render();
        notifyShiny();
      },
      resize: function () {
        if ((state.zoom === "fit" || state.zoom === "fit-page") && updateAllZoomsFn) {
          updateAllZoomsFn();
        }
      },
      handleProxy: function (method, args) {
        args = args || {};
        if (method === "add_doc_tab" && args.doc) {
          state.docs.push(args.doc);
          if (args.select !== false) {
            state.activeIdx = state.docs.length - 1;
            state.currentPage = 1;
          }
          render();
          notifyShiny();
        } else if (method === "select_doc_tab") {
          var idx = state.activeIdx;
          if (typeof args.index === "string") {
            for (var i = 0; i < state.docs.length; i++) {
              if (state.docs[i].filename === args.index) { idx = i; break; }
            }
          } else if (isFinite(Number(args.index))) {
            idx = Math.max(0, Math.min(state.docs.length - 1, Number(args.index) - 1));
          }
          state.activeIdx = idx;
          state.currentPage = 1;
          render();
          notifyShiny();
        } else if (method === "set_view_mode" && args.mode) {
          if (args.mode === "split" && state.docs.length < 2) return;
          state.mode = args.mode;
          if (state.mode === "split" && state.splitRightIdx === state.activeIdx && state.docs.length > 1) {
            state.splitRightIdx = (state.activeIdx + 1) % state.docs.length;
          }
          render();
          notifyShiny();
        } else if (method === "set_zoom" && args.zoom != null) {
          setZoomMode(args.zoom);
        } else if (method === "set_theme" && args.theme) {
          state.theme = args.theme === "dark" ? "dark" : "light";
          render();
          notifyShiny();
        }
      }
    };

    el.__w2hInstance = instanceApi;
    return instanceApi;
  }

  // Register Shiny proxy custom message handler once
  function bindShinyProxyHandler() {
    if (window.__w2hProxyBound) return;
    if (window.Shiny && typeof window.Shiny.addCustomMessageHandler === "function") {
      window.__w2hProxyBound = true;
      window.Shiny.addCustomMessageHandler("w2h_proxy", function (msg) {
        if (!msg || !msg.id) return;
        var container = document.getElementById(msg.id);
        if (!container) return;
        var inst = container.__w2hInstance;
        if (!inst) {
          var child = container.querySelector(".doc_viewer");
          if (child) inst = child.__w2hInstance;
        }
        if (inst && typeof inst.handleProxy === "function") {
          inst.handleProxy(msg.method, msg.args);
        }
      });
    }
  }
  bindShinyProxyHandler();
  document.addEventListener("shiny:connected", bindShinyProxyHandler);

  // Register as official htmlwidgets binding when available
  if (window.HTMLWidgets && typeof window.HTMLWidgets.widget === "function") {
    window.HTMLWidgets.widget({
      name: "doc_viewer",
      type: "output",
      factory: function (el) {
        return createDocViewerInstance(el);
      }
    });
  }

  // Also expose standalone initializer for non-installed / htmltools direct usage
  window.Word2HtmlViewer = {
    mount: function (el, payload) {
      if (!el) return;
      bindShinyProxyHandler();
      if (!el.__w2hInstance) {
        el.__w2hInstance = createDocViewerInstance(el);
      }
      el.__w2hInstance.renderValue(payload);
    },
    hoistDocumentFontFaces: hoistDocumentFontFaces,
    measurePxPerPt: measurePxPerPt,
    layoutTabsInShadow: layoutTabsInShadow
  };
})();
