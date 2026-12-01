# =============================================================================
# word2html — Modern Multi-Document Studio (Shiny + bslib Demo App)
# Run with: shiny::runApp("app.R")
# =============================================================================

library(shiny)
library(bslib)

# Allow real-world Word/RTF documents with embedded high-res images (default 5 MB is too small)
options(shiny.maxRequestSize = 100 * 1024^2)

# Load pure base-R core & widget (works whether installed as package or sourced)
if (nzchar(system.file("DESCRIPTION", package = "word2html"))) {
  library(word2html)
} else {
  for (f in c("R/utils.R", "R/xml_parser.R", "R/docx_parser.R", "R/rtf_parser.R",
              "R/word2html.R", "R/fixture_generator.R", "R/widget.R")) {
    source(f, local = FALSE)
  }
}

# Mount local Microsoft Word / Office font directory (if installed) so browsers
# render exact Calibri, Aptos, Cambria, Consolas glyphs matching Word metrics.
word_fonts_dir <- find_word_fonts_dir()
word_font_prefix <- NULL
if (!is.null(word_fonts_dir)) {
  shiny::addResourcePath("w2h-wordfonts", word_fonts_dir)
  word_font_prefix <- "w2h-wordfonts"
}

# Ensure built-in sample DOCX & RTF documents exist
sample_dir <- "samples"
expected_samples <- c(
  "executive_report.docx",
  "technical_spec.docx",
  "clinical_memo.rtf",
  "parity_benchmark.docx",
  "parity_benchmark.rtf"
)
if (!all(file.exists(file.path(sample_dir, expected_samples)))) {
  build_sample_documents(sample_dir)
}

# Curated sample catalog (grouped by category)
sample_catalog <- list(
  "executive_report.docx" = list(
    path     = file.path(sample_dir, "executive_report.docx"),
    label    = "Executive Report",
    format   = "docx",
    category = "business",
    desc     = "2-page US Letter, merged table, theme colors, lists, footnote, embedded PNG"
  ),
  "technical_spec.docx" = list(
    path     = file.path(sample_dir, "technical_spec.docx"),
    label    = "Technical Spec",
    format   = "docx",
    category = "business",
    desc     = "Landscape orientation, callout box, monospace code, nested sub-table"
  ),
  "clinical_memo.rtf" = list(
    path     = file.path(sample_dir, "clinical_memo.rtf"),
    label    = "Clinical Memo",
    format   = "rtf",
    category = "business",
    desc     = "RTF 1.9, merged table, Unicode/CP1252, footnote, embedded PNG, 2 pages"
  ),
  "parity_benchmark.docx" = list(
    path     = file.path(sample_dir, "parity_benchmark.docx"),
    label    = "Parity Benchmark (DOCX)",
    format   = "docx",
    category = "parity",
    desc     = "DOCX twin for side-by-side ground-truth parity verification"
  ),
  "parity_benchmark.rtf" = list(
    path     = file.path(sample_dir, "parity_benchmark.rtf"),
    label    = "Parity Benchmark (RTF)",
    format   = "rtf",
    category = "parity",
    desc     = "RTF twin for side-by-side ground-truth parity verification"
  )
)

# Gracefully detect optional edge-case torture-test fixtures if present
torture_candidates <- list(
  "torture_redline_contract.docx" = list(
    label = "Redline Contract",
    format = "docx",
    desc = "Tracked changes, comments, multi-level numbering, hanging tables"
  ),
  "torture_dashboard_mixed.docx" = list(
    label = "Mixed Dashboard",
    format = "docx",
    desc = "Mixed portrait/landscape sections, columns, floats, dense tables"
  ),
  "torture_complex.rtf" = list(
    label = "Complex RTF Torture",
    format = "rtf",
    desc = "Nested tables, Unicode escapes, tabs, borders, mixed shading"
  )
)

for (nm in names(torture_candidates)) {
  p <- file.path(sample_dir, nm)
  if (file.exists(p)) {
    sample_catalog[[nm]] <- list(
      path     = p,
      label    = torture_candidates[[nm]]$label,
      format   = torture_candidates[[nm]]$format,
      category = "torture",
      desc     = torture_candidates[[nm]]$desc
    )
  }
}

make_choice_labels <- function(cat_key) {
  keys <- names(sample_catalog)[vapply(sample_catalog, function(x) identical(x$category, cat_key), logical(1L))]
  if (length(keys) == 0L) return(NULL)
  choice_names <- lapply(keys, function(k) {
    item <- sample_catalog[[k]]
    badge_cls <- if (item$format == "rtf") "studio-fmt studio-fmt-rtf" else "studio-fmt studio-fmt-docx"
    tags$span(
      class = "studio-sample-opt",
      title = item$desc,
      tags$span(toupper(item$format), class = badge_cls),
      tags$span(item$label, class = "studio-sample-name")
    )
  })
  list(keys = keys, names = choice_names)
}

biz_choices     <- make_choice_labels("business")
parity_choices  <- make_choice_labels("parity")
torture_choices <- make_choice_labels("torture")

# Inline SVG helpers for studio chrome
brand_svg <- HTML(
  '<svg class="studio-brand-svg" width="22" height="22" viewBox="0 0 24 24" fill="none" aria-hidden="true">'
  , '<rect x="2" y="2" width="20" height="20" rx="6" fill="url(#w2h-grad)"/>'
  , '<path d="M8 7.5h5.2L16.5 10.8V16.5a1 1 0 0 1-1 1h-7.5a1 1 0 0 1-1-1v-8a1 1 0 0 1 1-1Z" stroke="#fff" stroke-width="1.5" stroke-linejoin="round"/>'
  , '<path d="M13 7.5v3.5h3.5M9.5 13h5M9.5 15.2h3.4" stroke="#fff" stroke-width="1.4" stroke-linecap="round"/>'
  , '<defs><linearGradient id="w2h-grad" x1="2" y1="2" x2="22" y2="22" gradientUnits="userSpaceOnUse">'
  , '<stop stop-color="#2563EB"/><stop offset="1" stop-color="#4F46E5"/></linearGradient></defs>'
  , '</svg>'
)

upload_svg <- HTML(
  '<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
  , '<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/>'
  , '<polyline points="17 8 12 3 7 8"/>'
  , '<line x1="12" x2="12" y1="3" y2="15"/>'
  , '</svg>'
)

nav_upload_svg <- HTML(
  '<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
  , '<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/>'
  , '<polyline points="17 8 12 3 7 8"/>'
  , '<line x1="12" x2="12" y1="3" y2="15"/>'
  , '</svg>'
)

studio_css <- "
:root {
  --st-bg: #f6f7f9;
  --st-surface: #ffffff;
  --st-surface-alt: #f8f9fb;
  --st-border: #e3e6ee;
  --st-border-strong: #cbd2df;
  --st-text: #111827;
  --st-text-sec: #374151;
  --st-text-muted: #6b7280;
  --st-accent: #2563eb;
  --st-accent-soft: rgba(37, 99, 235, 0.10);
  --st-rtf: #7c3aed;
  --st-rtf-soft: rgba(124, 58, 237, 0.10);
  --st-hover: #eef1f6;
  --st-nav-h: 56px;
}

body.studio-dark {
  --st-bg: #111318;
  --st-surface: #181b21;
  --st-surface-alt: #14171d;
  --st-border: #262b35;
  --st-border-strong: #373f4e;
  --st-text: #f3f4f6;
  --st-text-sec: #d1d5db;
  --st-text-muted: #8b95a5;
  --st-accent: #60a5fa;
  --st-accent-soft: rgba(96, 165, 250, 0.15);
  --st-rtf: #c084fc;
  --st-rtf-soft: rgba(192, 132, 252, 0.16);
  --st-hover: #222731;
}

html, body {
  font-family: -apple-system, BlinkMacSystemFont, 'Inter', 'SF Pro Text', 'Segoe UI', system-ui, sans-serif;
  background: var(--st-bg);
  color: var(--st-text);
  margin: 0;
  padding: 0;
  -webkit-font-smoothing: antialiased;
}

/* Minimal 56px Studio Top Bar */
.navbar.navbar-expand-md,
.navbar {
  height: var(--st-nav-h);
  min-height: var(--st-nav-h) !important;
  padding: 0 16px !important;
  background: var(--st-surface) !important;
  border-bottom: 1px solid var(--st-border) !important;
  box-shadow: none !important;
  position: relative;
  z-index: 1050;
}

.navbar .navbar-brand {
  display: inline-flex;
  align-items: center;
  gap: 10px;
  padding: 0;
  margin-right: 18px;
  color: var(--st-text) !important;
}

.studio-wordmark {
  font-size: 15px;
  font-weight: 700;
  letter-spacing: -0.025em;
  color: var(--st-text);
}

.studio-engine-pill {
  font-size: 10.5px;
  font-weight: 600;
  color: var(--st-text-muted);
  background: var(--st-bg);
  border: 1px solid var(--st-border);
  padding: 2px 8px;
  border-radius: 99px;
  letter-spacing: 0.01em;
}

.navbar .nav-link {
  font-size: 13px !important;
  font-weight: 500 !important;
  color: var(--st-text-muted) !important;
  padding: 6px 11px !important;
  border-radius: 7px !important;
  margin: 0 2px;
  transition: background 0.14s ease, color 0.14s ease;
}

.navbar .nav-link:hover {
  color: var(--st-text) !important;
  background: var(--st-hover) !important;
}

.navbar .nav-link.active {
  color: var(--st-text) !important;
  font-weight: 600 !important;
  background: var(--st-hover) !important;
}

.studio-nav-actions {
  display: inline-flex;
  align-items: center;
  gap: 8px;
}

.studio-perf-pill {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  height: 28px;
  padding: 0 10px;
  border-radius: 99px;
  background: var(--st-bg);
  border: 1px solid var(--st-border);
  font-size: 11.5px;
  font-weight: 500;
  color: var(--st-text-sec);
  font-variant-numeric: tabular-nums;
}

.studio-live-dot {
  width: 7px;
  height: 7px;
  border-radius: 99px;
  background: #10b981;
  box-shadow: 0 0 0 2px rgba(16, 185, 129, 0.22);
}

.studio-nav-btn {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  gap: 6px;
  height: 30px;
  padding: 0 11px;
  border-radius: 7px;
  border: 1px solid var(--st-border);
  background: var(--st-surface);
  color: var(--st-text);
  font-size: 12px;
  font-weight: 600;
  cursor: pointer;
  transition: background 0.14s ease, border-color 0.14s ease;
}

.studio-nav-btn:hover {
  background: var(--st-hover);
  border-color: var(--st-border-strong);
}

.studio-nav-btn-primary {
  background: var(--st-accent);
  border-color: var(--st-accent);
  color: #ffffff;
}

.studio-nav-btn-primary:hover {
  filter: brightness(0.94);
  background: var(--st-accent);
  border-color: var(--st-accent);
  color: #ffffff;
}

/* Full-bleed edge-to-edge workspace layout */
.bslib-page-navbar > .tab-content,
.bslib-page-navbar > .bslib-sidebar-layout {
  height: calc(100vh - var(--st-nav-h)) !important;
  min-height: calc(100vh - var(--st-nav-h)) !important;
}

.bslib-sidebar-layout > .main {
  padding: 0 !important;
  background: var(--st-bg);
}

.bslib-sidebar-layout > .sidebar {
  background: var(--st-surface) !important;
  border-right: 1px solid var(--st-border) !important;
  color: var(--st-text) !important;
}

.bslib-sidebar-layout > .sidebar .sidebar-content {
  padding: 14px 14px 18px 14px !important;
  gap: 14px !important;
}

.bslib-sidebar-layout .collapse-toggle {
  color: var(--st-text-muted) !important;
  background: var(--st-surface) !important;
  border-color: var(--st-border) !important;
}

/* Left Rail Sections */
.studio-section {
  display: flex;
  flex-direction: column;
  gap: 8px;
}

.studio-section-head {
  display: flex;
  align-items: center;
  justify-content: space-between;
  font-size: 10.5px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: var(--st-text-muted);
}

.studio-divider {
  height: 1px;
  background: var(--st-border);
  margin: 2px 0;
}

/* Drag-and-Drop Upload Zone */
.studio-dropzone {
  position: relative;
  border: 1.5px dashed var(--st-border-strong);
  border-radius: 10px;
  background: var(--st-surface-alt);
  padding: 14px 12px 12px 12px;
  text-align: center;
  cursor: pointer;
  transition: border-color 0.16s ease, background 0.16s ease, box-shadow 0.16s ease;
}

.studio-dropzone:hover,
.studio-dropzone.is-dragover {
  border-color: var(--st-accent);
  background: var(--st-accent-soft);
}

.studio-drop-icon {
  width: 34px;
  height: 34px;
  border-radius: 9px;
  background: var(--st-surface);
  border: 1px solid var(--st-border);
  color: var(--st-accent);
  display: inline-flex;
  align-items: center;
  justify-content: center;
  margin-bottom: 6px;
}

.studio-drop-title {
  font-size: 12.5px;
  font-weight: 600;
  color: var(--st-text);
  margin-bottom: 2px;
}

.studio-drop-sub {
  font-size: 11px;
  color: var(--st-text-muted);
  margin-bottom: 8px;
}

.studio-dropzone .shiny-input-container {
  margin-bottom: 0 !important;
  width: 100% !important;
}

.studio-dropzone .input-group {
  justify-content: center;
}

.studio-dropzone .btn-file {
  border-radius: 7px !important;
  font-size: 11.5px !important;
  font-weight: 600 !important;
  padding: 4px 12px !important;
  background: var(--st-surface) !important;
  color: var(--st-text) !important;
  border: 1px solid var(--st-border-strong) !important;
}

.studio-dropzone .btn-file:hover {
  background: var(--st-hover) !important;
}

.studio-dropzone .form-control {
  display: none !important;
}

.studio-dropzone .progress {
  height: 18px !important;
  margin-top: 8px !important;
  margin-bottom: 0 !important;
  border-radius: 99px;
  background: var(--st-hover) !important;
  overflow: hidden;
}

.studio-dropzone .progress-bar {
  font-size: 10.5px !important;
  font-weight: 600 !important;
  line-height: 18px !important;
  text-align: center;
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
}

.studio-upload-status {
  font-size: 11px;
  color: var(--st-text-muted);
  margin-top: 6px;
  line-height: 1.35;
  text-align: left;
}

.studio-upload-status.is-error {
  color: #b91c1c;
}

/* Sample Gallery Checkboxes */
.studio-quick-row {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 6px;
}

.studio-chip-btn {
  height: 29px;
  border-radius: 7px !important;
  font-size: 11.5px !important;
  font-weight: 600 !important;
  padding: 0 8px !important;
  border: 1px solid var(--st-border) !important;
  background: var(--st-surface-alt) !important;
  color: var(--st-text) !important;
  transition: background 0.13s ease, border-color 0.13s ease;
}

.studio-chip-btn:hover {
  background: var(--st-hover) !important;
  border-color: var(--st-border-strong) !important;
}

.studio-chip-btn-accent {
  background: var(--st-accent-soft) !important;
  border-color: transparent !important;
  color: var(--st-accent) !important;
}

.studio-chip-btn-accent:hover {
  background: var(--st-accent) !important;
  color: #ffffff !important;
}

.studio-cat-group {
  display: flex;
  flex-direction: column;
  gap: 4px;
}

.studio-cat-label {
  font-size: 10.5px;
  font-weight: 600;
  color: var(--st-text-muted);
  margin-bottom: 1px;
}

.studio-cat-group .shiny-input-container {
  margin-bottom: 4px !important;
}

.studio-cat-group .shiny-options-group {
  display: flex;
  flex-direction: column;
  gap: 3px;
}

.studio-cat-group .checkbox {
  margin: 0 !important;
}

.studio-cat-group .checkbox label {
  display: flex;
  align-items: center;
  gap: 7px;
  padding: 5px 7px;
  border-radius: 7px;
  cursor: pointer;
  font-size: 12px;
  color: var(--st-text-sec);
  transition: background 0.12s ease;
  width: 100%;
}

.studio-cat-group .checkbox label:hover {
  background: var(--st-hover);
  color: var(--st-text);
}

.studio-cat-group input[type='checkbox'] {
  margin: 0 !important;
  accent-color: var(--st-accent);
  width: 14px;
  height: 14px;
  flex-shrink: 0;
}

.studio-sample-opt {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  min-width: 0;
  flex: 1;
}

.studio-sample-name {
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
  font-weight: 500;
}

.studio-fmt {
  font-size: 9px;
  font-weight: 700;
  letter-spacing: 0.05em;
  padding: 2px 5px;
  border-radius: 4px;
  line-height: 1;
  flex-shrink: 0;
}

.studio-fmt-docx {
  background: var(--st-accent-soft);
  color: var(--st-accent);
}

.studio-fmt-rtf {
  background: var(--st-rtf-soft);
  color: var(--st-rtf);
}

/* Open Documents Rail List */
.studio-doc-list {
  display: flex;
  flex-direction: column;
  gap: 3px;
  max-height: 185px;
  overflow-y: auto;
}

.studio-doc-row {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 8px;
  padding: 5px 8px;
  border-radius: 7px;
  border: 1px solid transparent;
  background: transparent;
  color: var(--st-text-sec);
  font-size: 11.5px;
  width: 100%;
  text-align: left;
  cursor: pointer;
  transition: background 0.12s ease, border-color 0.12s ease;
}

.studio-doc-row:hover {
  background: var(--st-hover);
  color: var(--st-text);
}

.studio-doc-row.is-active {
  background: var(--st-accent-soft);
  border-color: rgba(37, 99, 235, 0.22);
  color: var(--st-text);
  font-weight: 600;
}

.studio-doc-left {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  min-width: 0;
  flex: 1;
}

.studio-doc-name {
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.studio-doc-meta {
  font-size: 10.5px;
  color: var(--st-text-muted);
  font-variant-numeric: tabular-nums;
  white-space: nowrap;
  flex-shrink: 0;
}

.studio-rail-actions {
  display: flex;
  flex-direction: column;
  gap: 6px;
  margin-top: 4px;
}

.studio-export-btn {
  width: 100%;
  height: 31px;
  border-radius: 7px !important;
  font-size: 12px !important;
  font-weight: 600 !important;
  display: inline-flex !important;
  align-items: center;
  justify-content: center;
  gap: 6px;
  background: var(--st-accent) !important;
  border-color: var(--st-accent) !important;
  color: #ffffff !important;
}

.studio-export-btn:hover {
  filter: brightness(0.94);
}

/* Edge-to-Edge Viewer Canvas */
.studio-viewer-stage {
  height: calc(100vh - var(--st-nav-h));
  width: 100%;
  display: flex;
  flex-direction: column;
  overflow: hidden;
}

.studio-viewer-stage .w2h-widget {
  border: none !important;
  border-radius: 0 !important;
  box-shadow: none !important;
  min-height: 100% !important;
}

/* Inspector & Parity Studio Pages */
.studio-subpage {
  padding: 20px 24px;
  height: calc(100vh - var(--st-nav-h));
  overflow-y: auto;
  background: var(--st-bg);
}

.studio-panel {
  background: var(--st-surface);
  border: 1px solid var(--st-border);
  border-radius: 10px;
  padding: 16px;
  color: var(--st-text);
}

.studio-panel-title {
  font-size: 13.5px;
  font-weight: 650;
  color: var(--st-text);
  margin-bottom: 10px;
  letter-spacing: -0.01em;
}

.studio-code-pre {
  background: var(--st-surface-alt);
  border: 1px solid var(--st-border);
  border-radius: 8px;
  padding: 14px;
  font-family: ui-monospace, 'SF Mono', 'JetBrains Mono', Menlo, monospace;
  font-size: 11.5px;
  line-height: 1.5;
  max-height: calc(100vh - 210px);
  overflow: auto;
  color: var(--st-text-sec);
  margin: 0;
}

body.studio-dark .card,
body.studio-dark .nav-tabs,
body.studio-dark .table,
body.studio-dark .form-select,
body.studio-dark .selectize-input {
  background-color: var(--st-surface) !important;
  color: var(--st-text) !important;
  border-color: var(--st-border) !important;
}

body.studio-dark .table > :not(caption) > * > * {
  background-color: transparent !important;
  color: var(--st-text-sec) !important;
  border-color: var(--st-border) !important;
}

.studio-match-badge {
  display: inline-flex;
  align-items: center;
  padding: 2px 8px;
  border-radius: 99px;
  font-size: 10.5px;
  font-weight: 700;
  background: rgba(16, 185, 129, 0.14);
  color: #059669;
}

body.studio-dark .studio-match-badge {
  color: #34d399;
}

.studio-diff-badge {
  display: inline-flex;
  align-items: center;
  padding: 2px 8px;
  border-radius: 99px;
  font-size: 10.5px;
  font-weight: 700;
  background: rgba(239, 68, 68, 0.14);
  color: #dc2626;
}
"

studio_js <- "
(function() {
  function openFilePicker() {
    var fileIn = document.getElementById('upload_docs');
    if (fileIn) {
      try { fileIn.value = ''; } catch (e) {}
      fileIn.click();
    }
  }

  document.addEventListener('click', function(ev) {
    var upBtn = ev.target.closest('#nav_quick_upload');
    if (upBtn) {
      ev.preventDefault();
      openFilePicker();
      return;
    }
    var dz = ev.target.closest('#studio_dropzone');
    if (dz && !ev.target.closest('.btn-file') && !ev.target.closest('input[type=\"file\"]')) {
      ev.preventDefault();
      openFilePicker();
      return;
    }
    // Reset value before native Choose Files click so re-selecting the same file always fires change
    var btnFile = ev.target.closest('#studio_dropzone .btn-file');
    if (btnFile) {
      var fi = document.getElementById('upload_docs');
      if (fi) { try { fi.value = ''; } catch (e) {} }
    }
    var docRow = ev.target.closest('.studio-doc-row[data-doc-name]');
    if (docRow && window.Shiny) {
      window.Shiny.setInputValue('select_open_doc', {
        name: docRow.getAttribute('data-doc-name'),
        nonce: Date.now()
      });
    }
  });

  // Real drag-and-drop forwarding into Shiny's fileInput (#upload_docs)
  function bindDropzone() {
    var dz = document.getElementById('studio_dropzone');
    if (!dz || dz.dataset.bound === '1') return;
    dz.dataset.bound = '1';
    ['dragenter', 'dragover'].forEach(function(evt) {
      dz.addEventListener(evt, function(e) {
        e.preventDefault();
        e.stopPropagation();
        dz.classList.add('is-dragover');
      });
    });
    dz.addEventListener('dragleave', function(e) {
      e.preventDefault();
      e.stopPropagation();
      if (!dz.contains(e.relatedTarget)) dz.classList.remove('is-dragover');
    });
    dz.addEventListener('drop', function(e) {
      e.preventDefault();
      e.stopPropagation();
      dz.classList.remove('is-dragover');
      var files = e.dataTransfer && e.dataTransfer.files;
      var fileIn = document.getElementById('upload_docs');
      if (files && files.length && fileIn && typeof DataTransfer !== 'undefined') {
        var dt = new DataTransfer();
        for (var i = 0; i < files.length; i++) {
          dt.items.add(files[i]);
        }
        fileIn.files = dt.files;
        fileIn.dispatchEvent(new Event('change', { bubbles: true }));
      }
    });
  }

  function bindStudioThemeHandler() {
    if (window.__studioThemeBound) return;
    if (window.Shiny && typeof window.Shiny.addCustomMessageHandler === 'function') {
      window.__studioThemeBound = true;
      window.Shiny.addCustomMessageHandler('studio_theme', function(msg) {
        document.body.classList.toggle('studio-dark', msg && msg.theme === 'dark');
      });
    }
  }

  document.addEventListener('DOMContentLoaded', function() {
    bindDropzone();
    bindStudioThemeHandler();
  });
  document.addEventListener('shiny:connected', function() {
    bindDropzone();
    bindStudioThemeHandler();
  });
  bindStudioThemeHandler();
})();
"

# --- UI ----------------------------------------------------------------------

ui <- page_navbar(
  id = "studio_nav",
  title = tags$span(
    class = "d-inline-flex align-items-center gap-2",
    brand_svg,
    tags$span("word2html", class = "studio-wordmark"),
    tags$span("Pure Base R \u2022 Zero Pandoc", class = "studio-engine-pill d-none d-lg-inline-flex")
  ),
  header = tags$head(
    tags$style(HTML(studio_css)),
    tags$script(HTML(studio_js))
  ),
  theme = bs_theme(
    version   = 5,
    preset    = "bootstrap",
    bg        = "#F6F7F9",
    fg        = "#111827",
    primary   = "#2563EB",
    secondary = "#4B5563",
    success   = "#15803D",
    info      = "#0369A1",
    warning   = "#B45309",
    danger    = "#B91C1C"
  ),
  fillable = TRUE,

  sidebar = sidebar(
    width = 296,
    open = "open",
    title = NULL,

    # Drag-and-Drop Upload Zone
    div(
      class = "studio-section",
      div(class = "studio-section-head", tags$span("Open Files")),
      div(
        id = "studio_dropzone",
        class = "studio-dropzone",
        div(class = "studio-drop-icon", upload_svg),
        div(class = "studio-drop-title", "Drop Word or RTF files"),
        div(class = "studio-drop-sub", ".docx & .rtf \u2022 Parsed locally in base R"),
        fileInput(
          "upload_docs",
          label = NULL,
          multiple = TRUE,
          accept = c(
            ".docx", ".rtf",
            "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
            "application/rtf", "text/rtf"
          ),
          buttonLabel = "Choose Files...",
          placeholder = NULL
        )
      ),
      uiOutput("upload_status_ui")
    ),

    div(class = "studio-divider"),

    # Curated Sample Gallery
    div(
      class = "studio-section",
      div(class = "studio-section-head", tags$span("Sample Gallery")),
      div(
        class = "studio-quick-row",
        actionButton("load_all_samples", "Load All", class = "studio-chip-btn"),
        actionButton("open_parity_split", "Parity Split", class = "studio-chip-btn studio-chip-btn-accent")
      ),

      div(
        class = "studio-cat-group",
        div(class = "studio-cat-label", "Business & Technical"),
        checkboxGroupInput(
          "sample_business",
          label = NULL,
          choiceNames = biz_choices$names,
          choiceValues = biz_choices$keys,
          selected = c("executive_report.docx", "clinical_memo.rtf", "technical_spec.docx")
        )
      ),

      div(
        class = "studio-cat-group",
        div(class = "studio-cat-label", "Cross-Format Parity"),
        checkboxGroupInput(
          "sample_parity",
          label = NULL,
          choiceNames = parity_choices$names,
          choiceValues = parity_choices$keys,
          selected = character(0L)
        )
      ),

      if (!is.null(torture_choices)) {
        div(
          class = "studio-cat-group",
          div(class = "studio-cat-label", "Edge-Case Torture Tests"),
          checkboxGroupInput(
            "sample_torture",
            label = NULL,
            choiceNames = torture_choices$names,
            choiceValues = torture_choices$keys,
            selected = character(0L)
          )
        )
      }
    ),

    div(class = "studio-divider"),

    # Page Setup Override
    div(
      class = "studio-section",
      div(
        class = "studio-section-head",
        tags$span("Page Setup")
      ),
      layout_columns(
        col_widths = c(6, 6),
        selectInput(
          "override_page_size",
          label = "Size",
          choices = c("Auto (Doc)" = "auto", "A4" = "a4", "US Letter" = "letter", "US Legal" = "legal"),
          selected = "auto",
          width = "100%"
        ),
        selectInput(
          "override_orientation",
          label = "Orientation",
          choices = c("Auto (Doc)" = "auto", "Landscape" = "landscape", "Portrait" = "portrait"),
          selected = "auto",
          width = "100%"
        )
      )
    ),

    div(class = "studio-divider"),

    # Open Documents Rail
    div(
      class = "studio-section",
      div(
        class = "studio-section-head",
        tags$span("Open Documents"),
        uiOutput("open_docs_count", inline = TRUE)
      ),
      uiOutput("loaded_docs_list"),
      div(
        class = "studio-rail-actions",
        downloadButton("download_active_html", "Export Active HTML", class = "studio-export-btn"),
        div(
          class = "studio-quick-row",
          actionButton("clear_uploads", "Clear Uploads", class = "studio-chip-btn"),
          actionButton("reset_workspace", "Reset", class = "studio-chip-btn")
        )
      )
    )
  ),

  nav_panel(
    title = "Viewer",
    value = "viewer",
    div(
      class = "studio-viewer-stage",
      doc_viewerOutput("main_viewer", width = "100%", height = "100%")
    )
  ),

  nav_panel(
    title = "Code & AST",
    value = "inspector",
    div(
      class = "studio-subpage",
      layout_columns(
        col_widths = c(4, 8),
        div(
          class = "studio-panel",
          div(class = "studio-panel-title", "Document Telemetry"),
          selectInput("inspect_doc", "Active Document", choices = character(0L), width = "100%"),
          tableOutput("inspect_metrics_tbl"),
          tags$div(
            class = "small mt-3",
            style = "color: var(--st-text-muted); line-height: 1.5;",
            "Pure base-R OOXML & RTF 1.9 parsers. All geometry maps directly to CSS points (pt) with Shadow DOM CSS isolation."
          )
        ),
        navset_card_tab(
          nav_panel("Body HTML",  tags$pre(class = "studio-code-pre", textOutput("inspect_html"))),
          nav_panel("Scoped CSS", tags$pre(class = "studio-code-pre", textOutput("inspect_css"))),
          nav_panel("Parsed AST", tags$pre(class = "studio-code-pre", textOutput("inspect_ast")))
        )
      )
    )
  ),

  nav_panel(
    title = "Parity Check",
    value = "parity",
    div(
      class = "studio-subpage",
      div(
        class = "studio-panel",
        div(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-3",
          div(
            div(class = "studio-panel-title mb-1", "Automated DOCX vs. RTF Ground-Truth Parity"),
            tags$div(
              class = "small",
              style = "color: var(--st-text-muted);",
              "Verifies native OOXML (", tags$code("parity_benchmark.docx"), ") against native RTF 1.9 (",
              tags$code("parity_benchmark.rtf"), ") across geometry, margins, fonts, text, merges, and shading."
            )
          ),
          uiOutput("parity_summary_pill")
        ),
        uiOutput("parity_table_ui")
      )
    )
  ),

  nav_spacer(),

  nav_item(
    div(
      class = "studio-nav-actions",
      uiOutput("nav_perf_pill", inline = TRUE),
      tags$button(
        id = "nav_quick_upload",
        type = "button",
        class = "studio-nav-btn studio-nav-btn-primary",
        nav_upload_svg,
        tags$span("Upload")
      ),
      actionButton(
        "toggle_studio_theme",
        label = NULL,
        icon = icon("moon"),
        class = "studio-nav-btn",
        title = "Toggle Light / Dark Chrome"
      )
    )
  )
)

# --- Server ------------------------------------------------------------------

server <- function(input, output, session) {
  uploaded_store <- reactiveVal(list())
  upload_status  <- reactiveVal(NULL)
  viewer_active  <- reactiveVal(1L)
  viewer_mode    <- reactiveVal("page")
  studio_theme   <- reactiveVal("light")

  # Combine selected sample keys from all gallery categories
  selected_sample_keys <- reactive({
    c(input$sample_business, input$sample_parity, input$sample_torture)
  })

  # Parse samples lazily with cache
  sample_cache <- new.env(parent = emptyenv())

  active_docs <- reactive({
    docs <- list()
    for (nm in selected_sample_keys()) {
      if (nm %in% names(sample_catalog)) {
        if (!exists(nm, envir = sample_cache, inherits = FALSE)) {
          t0 <- proc.time()[["elapsed"]]
          res <- doc_to_html(
            sample_catalog[[nm]]$path,
            standalone = TRUE,
            embed_css = TRUE,
            page_view = TRUE,
            font_url_prefix = word_font_prefix
          )
          res$meta$filename <- nm
          res$meta$parse_ms <- round((proc.time()[["elapsed"]] - t0) * 1000, 1)
          assign(nm, res, envir = sample_cache)
        }
        docs[[nm]] <- get(nm, envir = sample_cache, inherits = FALSE)
      }
    }
    ups <- uploaded_store()
    for (nm in names(ups)) {
      docs[[nm]] <- ups[[nm]]
    }
    psz <- input$override_page_size %||% "auto"
    ori <- input$override_orientation %||% "auto"
    if (!identical(psz, "auto") || !identical(ori, "auto")) {
      docs <- lapply(docs, apply_page_layout_override, page_size = psz, orientation = ori)
    }
    docs
  })

  output$upload_status_ui <- renderUI({
    st <- upload_status()
    if (is.null(st) || !nzchar(st$text %||% "")) return(NULL)
    cls <- paste0("studio-upload-status", if (isTRUE(st$is_error)) " is-error" else "")
    tags$div(class = cls, st$text)
  })

  # Handle multi-file upload
  observeEvent(input$upload_docs, {
    req(input$upload_docs)
    df <- input$upload_docs
    cur <- uploaded_store()
    last_ok <- NULL
    n_files <- nrow(df)
    errs <- character(0L)

    withProgress(message = "Converting document...", value = 0, {
      for (i in seq_len(n_files)) {
        incProgress(1 / max(1L, n_files), detail = df$name[i])
        t0 <- proc.time()[["elapsed"]]
        parsed <- tryCatch(
          {
            res <- doc_to_html(
              df$datapath[i],
              standalone = TRUE,
              embed_css = TRUE,
              page_view = TRUE,
              font_url_prefix = word_font_prefix
            )
            res$meta$filename <- df$name[i]
            res$meta$parse_ms <- round((proc.time()[["elapsed"]] - t0) * 1000, 1)
            res
          },
          error = function(e) {
            msg <- paste0("Failed to parse ", df$name[i], ": ", conditionMessage(e))
            message("[word2html] ", msg)
            errs <<- c(errs, msg)
            showNotification(msg, type = "error", duration = 8)
            NULL
          }
        )
        if (!is.null(parsed)) {
          cur[[df$name[i]]] <- parsed
          last_ok <- df$name[i]
        }
      }
    })

    if (!is.null(last_ok)) {
      uploaded_store(cur)
      all_docs <- active_docs()
      idx <- match(last_ok, names(all_docs))
      viewer_active(if (!is.na(idx)) idx else length(all_docs))
      nav_select("studio_nav", "viewer")
      d_ok <- cur[[last_ok]]
      status_txt <- sprintf(
        "Loaded %s (%dp \u00B7 %.1f ms)",
        last_ok, d_ok$meta$page_count %||% 1L, d_ok$meta$parse_ms %||% 0
      )
      upload_status(list(text = status_txt, is_error = FALSE))
      showNotification(status_txt, type = "message", duration = 4)
    } else if (length(errs) > 0L) {
      upload_status(list(text = errs[1L], is_error = TRUE))
    }
  })

  observeEvent(input$clear_uploads, {
    uploaded_store(list())
    upload_status(NULL)
  })

  observeEvent(input$reset_workspace, {
    uploaded_store(list())
    upload_status(NULL)
    updateCheckboxGroupInput(session, "sample_business",
                             selected = c("executive_report.docx", "clinical_memo.rtf", "technical_spec.docx"))
    updateCheckboxGroupInput(session, "sample_parity", selected = character(0L))
    if (!is.null(torture_choices)) {
      updateCheckboxGroupInput(session, "sample_torture", selected = character(0L))
    }
    viewer_mode("page")
    viewer_active(1L)
    updateSelectInput(session, "override_page_size", selected = "auto")
    updateSelectInput(session, "override_orientation", selected = "auto")
  })

  observeEvent(input$load_all_samples, {
    updateCheckboxGroupInput(session, "sample_business", selected = biz_choices$keys)
    updateCheckboxGroupInput(session, "sample_parity", selected = parity_choices$keys)
    if (!is.null(torture_choices)) {
      updateCheckboxGroupInput(session, "sample_torture", selected = torture_choices$keys)
    }
    viewer_mode("page")
    nav_select("studio_nav", "viewer")
  })

  observeEvent(input$open_parity_split, {
    updateCheckboxGroupInput(session, "sample_business", selected = character(0L))
    updateCheckboxGroupInput(session, "sample_parity",
                             selected = c("parity_benchmark.docx", "parity_benchmark.rtf"))
    if (!is.null(torture_choices)) {
      updateCheckboxGroupInput(session, "sample_torture", selected = character(0L))
    }
    viewer_mode("split")
    viewer_active(1L)
    nav_select("studio_nav", "viewer")
  })

  # Click document in Open Documents rail -> select tab cleanly via proxy
  observeEvent(input$select_open_doc, {
    nm <- input$select_open_doc$name
    req(nzchar(nm))
    select_doc_tab(doc_viewer_proxy("main_viewer", session), nm)
    nav_select("studio_nav", "viewer")
  })

  # Sync Light / Dark studio chrome bidirectionally with viewer toolbar
  apply_studio_theme <- function(th, push_to_widget = TRUE) {
    studio_theme(th)
    session$sendCustomMessage("studio_theme", list(theme = th))
    updateActionButton(session, "toggle_studio_theme",
                       icon = icon(if (th == "dark") "sun" else "moon"))
    if (push_to_widget) {
      set_doc_theme(doc_viewer_proxy("main_viewer", session), th)
    }
  }

  observeEvent(input$toggle_studio_theme, {
    next_th <- if (identical(studio_theme(), "dark")) "light" else "dark"
    apply_studio_theme(next_th, push_to_widget = TRUE)
  })

  observeEvent(input$main_viewer_state, {
    st <- input$main_viewer_state
    if (!is.null(st$theme) && !identical(st$theme, studio_theme())) {
      apply_studio_theme(st$theme, push_to_widget = FALSE)
    }
  })

  # Top-bar live timing pill
  output$nav_perf_pill <- renderUI({
    docs <- active_docs()
    n <- length(docs)
    if (n == 0L) {
      return(tags$span(class = "studio-perf-pill", "Idle"))
    }
    ms_vals <- vapply(docs, function(d) as.numeric(d$meta$parse_ms %||% 0), numeric(1L))
    total_ms <- round(sum(ms_vals), 1)
    tags$span(
      class = "studio-perf-pill",
      tags$span(class = "studio-live-dot"),
      sprintf("%d %s \u00B7 %.1f ms", n, if (n == 1L) "doc" else "docs", total_ms)
    )
  })

  output$open_docs_count <- renderUI({
    tags$span(style = "font-variant-numeric: tabular-nums;", length(active_docs()))
  })

  # Keep inspector dropdown synchronized
  observe({
    docs <- active_docs()
    nms <- names(docs)
    updateSelectInput(
      session, "inspect_doc",
      choices = nms,
      selected = if (length(nms) > 0L) nms[1L] else character(0L)
    )
  })

  # Sidebar Open Documents rail
  output$loaded_docs_list <- renderUI({
    docs <- active_docs()
    if (length(docs) == 0L) {
      return(tags$div(class = "small", style = "color: var(--st-text-muted); padding: 4px 2px;", "No documents open."))
    }
    st <- input$main_viewer_state
    active_nm <- if (!is.null(st$active_filename)) st$active_filename else names(docs)[1L]

    tags$div(
      class = "studio-doc-list",
      lapply(names(docs), function(nm) {
        d <- docs[[nm]]
        fmt <- tolower(d$meta$format %||% "docx")
        badge_cls <- if (fmt == "rtf") "studio-fmt studio-fmt-rtf" else "studio-fmt studio-fmt-docx"
        row_cls <- paste0("studio-doc-row", if (identical(nm, active_nm)) " is-active" else "")
        tags$button(
          type = "button",
          class = row_cls,
          `data-doc-name` = nm,
          title = nm,
          tags$span(
            class = "studio-doc-left",
            tags$span(toupper(fmt), class = badge_cls),
            tags$span(nm, class = "studio-doc-name")
          ),
          tags$span(
            class = "studio-doc-meta",
            paste0(d$meta$page_count %||% 1L, "p \u00B7 ", d$meta$parse_ms %||% "—", "ms")
          )
        )
      })
    )
  })

  # Main Shiny doc_viewer widget
  output$main_viewer <- renderDoc_viewer({
    docs <- active_docs()
    doc_viewer(
      docs         = unname(docs),
      active       = min(viewer_active(), max(1L, length(docs))),
      mode         = viewer_mode(),
      zoom         = "fit",
      show_outline = TRUE,
      theme        = isolate(studio_theme()),
      width        = "100%",
      height       = "100%"
    )
  })

  # Download standalone HTML of currently active document
  output$download_active_html <- downloadHandler(
    filename = function() {
      docs <- active_docs()
      if (length(docs) == 0L) return("document.html")
      st <- input$main_viewer_state
      idx <- if (!is.null(st$active_index)) as.integer(st$active_index) else 1L
      idx <- max(1L, min(length(docs), idx))
      paste0(tools::file_path_sans_ext(names(docs)[idx]), ".html")
    },
    content = function(file) {
      docs <- active_docs()
      req(length(docs) > 0L)
      st <- input$main_viewer_state
      idx <- if (!is.null(st$active_index)) as.integer(st$active_index) else 1L
      idx <- max(1L, min(length(docs), idx))
      con <- file(file, open = "wb")
      on.exit(close(con), add = TRUE)
      writeBin(charToRaw(enc2utf8(docs[[idx]]$html)), con)
    }
  )

  # Inspector outputs
  inspected <- reactive({
    docs <- active_docs()
    req(length(docs) > 0L, input$inspect_doc %in% names(docs))
    docs[[input$inspect_doc]]
  })

  output$inspect_metrics_tbl <- renderTable({
    d <- inspected()
    m <- d$meta
    data.frame(
      Property = c("Filename", "Format", "Pages", "Page Size (pt)", "Margins T/R/B/L (pt)",
                   "Paragraphs", "Tables", "Images", "Headings", "Fonts"),
      Value = c(
        m$filename, toupper(m$format), as.character(m$page_count),
        sprintf("%.1f x %.1f (%s)", m$page_size_pt$width, m$page_size_pt$height, m$page_size_pt$orientation),
        sprintf("%.1f / %.1f / %.1f / %.1f", m$margins_pt$top, m$margins_pt$right, m$margins_pt$bottom, m$margins_pt$left),
        as.character(m$paragraphs_count), as.character(m$tables_count),
        as.character(m$images_count), as.character(length(m$headings)),
        paste(m$fonts_used, collapse = ", ")
      ),
      stringsAsFactors = FALSE
    )
  }, striped = FALSE, bordered = FALSE, hover = TRUE, width = "100%")

  output$inspect_html <- renderText({ inspected()$body_html })
  output$inspect_css  <- renderText({ inspected()$css })
  output$inspect_ast  <- renderText({
    paste(utils::capture.output(utils::str(inspected()$ast, max.level = 4L)), collapse = "\n")
  })

  # Live DOCX vs RTF Parity Verification
  parity_checks <- reactive({
    d_docx <- doc_to_html(sample_catalog[["parity_benchmark.docx"]]$path)
    d_rtf  <- doc_to_html(sample_catalog[["parity_benchmark.rtf"]]$path)

    tbl_docx <- d_docx$ast$pages[[1L]]$blocks[[3L]]
    tbl_rtf  <- d_rtf$ast$pages[[1L]]$blocks[[3L]]

    checks <- data.frame(
      Dimension = c(
        "Page Width (pt)", "Page Height (pt)", "Margins T/R/B/L (pt)",
        "Page Count", "Font Inventory", "Heading Text", "Body Paragraph Text",
        "Table Dimensions (R x C)", "Column Widths (pt)",
        "Header Row Colspan", "Column 1 Rowspan", "Header Background Color",
        "Shaded Row Background"
      ),
      DOCX = c(
        sprintf("%.1f", d_docx$meta$page_size_pt$width),
        sprintf("%.1f", d_docx$meta$page_size_pt$height),
        sprintf("%.1f/%.1f/%.1f/%.1f", d_docx$meta$margins_pt$top, d_docx$meta$margins_pt$right, d_docx$meta$margins_pt$bottom, d_docx$meta$margins_pt$left),
        as.character(d_docx$meta$page_count),
        paste(d_docx$meta$fonts_used, collapse = ", "),
        d_docx$ast$pages[[1L]]$blocks[[1L]]$text,
        d_docx$ast$pages[[1L]]$blocks[[2L]]$text,
        sprintf("%d x %d", tbl_docx$rows_count, tbl_docx$cols_count),
        paste(sprintf("%.1f", tbl_docx$col_widths_pt), collapse = ", "),
        as.character(tbl_docx$rows[[1L]]$cells[[3L]]$colspan),
        as.character(tbl_docx$rows[[2L]]$cells[[1L]]$rowspan),
        tbl_docx$rows[[1L]]$cells[[1L]]$bg %||% "",
        tbl_docx$rows[[4L]]$cells[[1L]]$bg %||% ""
      ),
      RTF = c(
        sprintf("%.1f", d_rtf$meta$page_size_pt$width),
        sprintf("%.1f", d_rtf$meta$page_size_pt$height),
        sprintf("%.1f/%.1f/%.1f/%.1f", d_rtf$meta$margins_pt$top, d_rtf$meta$margins_pt$right, d_rtf$meta$margins_pt$bottom, d_rtf$meta$margins_pt$left),
        as.character(d_rtf$meta$page_count),
        paste(d_rtf$meta$fonts_used, collapse = ", "),
        d_rtf$ast$pages[[1L]]$blocks[[1L]]$text,
        d_rtf$ast$pages[[1L]]$blocks[[2L]]$text,
        sprintf("%d x %d", tbl_rtf$rows_count, tbl_rtf$cols_count),
        paste(sprintf("%.1f", tbl_rtf$col_widths_pt), collapse = ", "),
        as.character(tbl_rtf$rows[[1L]]$cells[[3L]]$colspan),
        as.character(tbl_rtf$rows[[2L]]$cells[[1L]]$rowspan),
        tbl_rtf$rows[[1L]]$cells[[1L]]$bg %||% "",
        tbl_rtf$rows[[4L]]$cells[[1L]]$bg %||% ""
      ),
      stringsAsFactors = FALSE
    )
    checks$Match <- checks$DOCX == checks$RTF
    checks
  })

  output$parity_summary_pill <- renderUI({
    df <- parity_checks()
    ok <- sum(df$Match)
    tot <- nrow(df)
    tags$span(
      class = if (ok == tot) "studio-match-badge" else "studio-diff-badge",
      sprintf("%d / %d EXACT MATCH", ok, tot)
    )
  })

  output$parity_table_ui <- renderUI({
    df <- parity_checks()
    rows <- lapply(seq_len(nrow(df)), function(i) {
      badge <- if (df$Match[i]) {
        tags$span("EXACT MATCH", class = "studio-match-badge")
      } else {
        tags$span("DIFF", class = "studio-diff-badge")
      }
      tags$tr(
        tags$td(style = "font-weight:600;", df$Dimension[i]),
        tags$td(tags$code(df$DOCX[i])),
        tags$td(tags$code(df$RTF[i])),
        tags$td(style = "text-align:right;", badge)
      )
    })
    tags$div(
      class = "table-responsive",
      tags$table(
        class = "table table-hover align-middle mb-0 small",
        tags$thead(
          tags$tr(
            tags$th("Dimension"),
            tags$th("DOCX (.docx)"),
            tags$th("RTF (.rtf)"),
            tags$th(style = "text-align:right;", "Status")
          )
        ),
        tags$tbody(rows)
      )
    )
  })
}

shinyApp(ui, server)
