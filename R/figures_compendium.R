triomics_report_pdflatex <- function() {
  executable <- unname(Sys.which("pdflatex"))
  if (nzchar(executable)) return(executable)
  macos_tex <- "/Library/TeX/texbin/pdflatex"
  if (file.access(macos_tex, mode = 1L) == 0L) macos_tex else ""
}

triomics_report_write_compendium <- function(staging, pdflatex = triomics_report_pdflatex()) {
  stems <- c("fig1-advisory-qc", "fig2-volcano", "fig3-top-hits", "fig4-integration",
             "fig5-enrichment", "fig6-networks", "fig7-clinical-objectives",
             "fig8-paired-change", "fig9-magnitude-consistency", "fig10-study-coverage",
             "fig11-visit-feature-map", "fig12-participant-change-heatmap", "fig13-zero-patterns")
  titles <- c("Assay quality control", "Feature effects", "Top features by group",
              "Integration results", "Enrichment", "Networks", "Clinical objectives",
              "Paired-feature change spotlight", "Magnitude and consistency",
              "Study coverage and exclusions", "First-visit versus last-visit feature map",
              "Participant-by-feature change heatmap", "Recorded-zero patterns across visits")
  previous_dir <- setwd(staging)
  on.exit(setwd(previous_dir), add = TRUE)
  paths <- paste0("figures/", stems, ".pdf")
  if (triomics_is_symlink("figures") || any(vapply(paths, triomics_is_symlink, logical(1)))) {
    triomics_report_abort("D_REPORT_RENDER_UNSAFE", "A figure input is a symbolic link.",
                          "report.figure_compendium")
  }
  included <- which(file.exists(paths) & !dir.exists(paths))
  result <- list(status = "unavailable", reason = "no_figures", figures = as.list(paths[included]))
  if (!length(included)) return(result)

  pages <- vapply(included, function(i) {
    paste0("\\section*{Figure ", i, ". ", titles[i], "}\n",
           "\\noindent\\includegraphics[width=\\linewidth,height=0.82\\textheight,",
           "keepaspectratio]{", paths[i], "}")
  }, character(1))
  tex <- c("\\documentclass[landscape]{article}", "\\usepackage{graphicx}",
           "\\usepackage[margin=12mm]{geometry}", "\\pagestyle{empty}",
           "\\begin{document}", paste(pages, collapse = "\n\\clearpage\n"), "\\end{document}")
  writeLines(tex, "figures-compendium.tex", useBytes = TRUE)
  if (!nzchar(pdflatex)) {
    result$reason <- "pdflatex_unavailable"
    return(result)
  }

  on.exit(unlink(c("figures-compendium.log", "figures-compendium.aux")), add = TRUE, after = FALSE)
  status <- system2(pdflatex, c("-no-shell-escape", "-interaction=nonstopmode",
                                "-halt-on-error", "figures-compendium.tex"),
                    stdout = FALSE, stderr = FALSE, timeout = 120L)
  if (status != 0L || !file.exists("figures-compendium.pdf") ||
      !identical(readBin("figures-compendium.pdf", "raw", 5L), charToRaw("%PDF-"))) {
    triomics_report_abort("D_REPORT_RENDER_FAILED", "The figure compendium PDF did not compile.",
                          "report.figure_compendium")
  }
  result$status <- "available"
  result$reason <- NULL
  result
}
