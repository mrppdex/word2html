# =============================================================================
# Optional Helper: Export Microsoft Word / LibreOffice Ground-Truth PDFs
# Run locally to generate reference PDFs in tests/ground_truth/word_refs/
# which tests/visual_compare.py will automatically compare pixel-by-pixel!
# =============================================================================

export_word_ground_truth <- function(samples_dir = "samples",
                                     out_dir = "tests/ground_truth/word_refs") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  docs <- list.files(samples_dir, pattern = "\\.(docx|rtf)$", full.names = TRUE)
  if (length(docs) == 0L) stop("No sample .docx/.rtf files found in ", samples_dir)

  soffice <- Sys.which(c("soffice", "libreoffice"))
  soffice <- soffice[nzchar(soffice)][1L]

  if (!is.na(soffice) && nzchar(soffice)) {
    for (d in docs) {
      system2(soffice, c("--headless", "--convert-to", "pdf", "--outdir", out_dir, d))
    }
    message("Exported ground-truth PDFs via LibreOffice into: ", out_dir)
    return(invisible(list.files(out_dir, pattern = "\\.pdf$", full.names = TRUE)))
  }

  # macOS Microsoft Word AppleScript export
  if (Sys.info()[["sysname"]] == "Darwin" && dir.exists("/Applications/Microsoft Word.app")) {
    for (d in docs) {
      in_abs  <- normalizePath(d, mustWork = TRUE)
      out_abs <- file.path(normalizePath(out_dir, mustWork = TRUE),
                           paste0(tools::file_path_sans_ext(basename(d)), ".pdf"))
      script <- sprintf(
        'tell application "Microsoft Word"
           open POSIX file "%s"
           set docRef to active document
           save as docRef file name (POSIX file "%s" as text) file format format PDF
           close docRef saving no
         end tell',
        in_abs, out_abs
      )
      system2("osascript", c("-e", script))
    }
    message("Exported ground-truth PDFs via Microsoft Word into: ", out_dir)
    return(invisible(list.files(out_dir, pattern = "\\.pdf$", full.names = TRUE)))
  }

  stop("Neither LibreOffice nor macOS Microsoft Word was found.")
}
