if (getRversion() >= "2.15.1") utils::globalVariables(".data")

triomics_figure_palette <- function() {
  c(
    navy = "#0072B2",
    vermilion = "#D55E00",
    teal = "#009E73",
    amber = "#E69F00",
    sky = "#56B4E9",
    plum = "#CC79A7",
    slate = "#6B7280",
    up = "#B2182B",
    down = "#2166AC",
    neutral = "#9CA3AF"
  )
}

triomics_figure_theme <- function(base_size = 10) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#eef1f5", linewidth = 0.35),
      panel.border = ggplot2::element_rect(color = "#cbd5e1", fill = NA, linewidth = 0.5),
      strip.background = ggplot2::element_rect(fill = "#f1f5f9", color = "#cbd5e1", linewidth = 0.4),
      strip.text = ggplot2::element_text(face = "bold", color = "#1e293b", size = base_size - 0.5),
      axis.title = ggplot2::element_text(color = "#1e293b", face = "bold", size = base_size - 0.5),
      axis.text = ggplot2::element_text(color = "#334155", size = base_size - 1.5),
      plot.title = ggplot2::element_text(face = "bold", color = "#0f172a", size = base_size + 1.5),
      plot.subtitle = ggplot2::element_text(color = "#475569", size = base_size - 1),
      plot.margin = ggplot2::margin(t = 8, r = 10, b = 8, l = 8),
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 1),
      legend.text = ggplot2::element_text(size = base_size - 1.5)
    )
}

triomics_figure_clean_label <- function(x, max_chars = 28L, wrap_width = NULL) {
  s <- as.character(x)
  s[is.na(s)] <- ""
  s <- gsub("_+", " ", trimws(s))
  if (!is.null(max_chars) && is.finite(max_chars) && max_chars > 3L) {
    too_long <- nchar(s) > max_chars
    s[too_long] <- paste0(substr(s[too_long], 1L, max_chars - 3L), "...")
  }
  if (!is.null(wrap_width) && is.finite(wrap_width) && wrap_width >= 6L) {
    s <- vapply(s, function(item) paste(strwrap(item, width = wrap_width), collapse = "\n"),
                character(1L), USE.NAMES = FALSE)
  }
  s
}

triomics_figure_feature_labels <- function(feature_keys, loaded = NULL, max_chars = 30L) {
  keys <- as.character(feature_keys)
  reg <- if (is.list(loaded) && is.list(loaded$d) && is.list(loaded$d$inherited_evidence)) {
    loaded$d$inherited_evidence$feature_registry
  } else NULL
  resolved <- vapply(keys, function(k) {
    if (is.list(reg) && !is.data.frame(reg) && !is.null(reg[[k]]) && is.list(reg[[k]])) {
      oid <- as.character(reg[[k]]$original_id %||% "")
      if (length(oid) == 1L && !is.na(oid) && nzchar(trimws(oid))) return(trimws(oid))
    } else if (is.data.frame(reg) && all(c("feature_key", "original_id") %in% names(reg))) {
      idx <- match(k, as.character(reg$feature_key))
      if (!is.na(idx)) {
        oid <- as.character(reg$original_id[[idx]])
        if (!is.na(oid) && nzchar(trimws(oid))) return(trimws(oid))
      }
    }
    k
  }, character(1L), USE.NAMES = FALSE)
  resolved <- gsub("[\u2010-\u2015\u2212]", "-", resolved, perl = TRUE)
  short <- vapply(resolved, function(lbl) {
    if (nchar(lbl) > max_chars) paste0(substr(lbl, 1L, max_chars - 3L), "...") else lbl
  }, character(1L), USE.NAMES = FALSE)
  if (anyDuplicated(short)) {
    dup_vals <- unique(short[duplicated(short)])
    for (dv in dup_vals) {
      idx <- which(short == dv)
      if (length(unique(keys[idx])) > 1L) {
        short[idx] <- make.unique(short[idx], sep = " #")
      }
    }
  }
  stats::setNames(short, keys)
}

triomics_figure_save_pair <- function(plot_obj, pdf_path, png_path, width = 12, height = 4.8) {
  dir.create(dirname(pdf_path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(filename = pdf_path, plot = plot_obj, width = width, height = height, units = "in", device = "pdf")
  ggplot2::ggsave(filename = png_path, plot = plot_obj, width = width, height = height, units = "in", dpi = 300, bg = "white")
  list(pdf = pdf_path, png = png_path)
}

triomics_figure_escape <- function(x) {
  s <- if (length(x) != 1L || is.na(x)) "" else as.character(x)
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  s <- gsub(">", "&gt;", s, fixed = TRUE)
  s <- gsub("\"", "&quot;", s, fixed = TRUE)
  gsub("'", "&#39;", s, fixed = TRUE)
}

triomics_figure_data_uri <- function(path, mime = "image/png") {
  size <- file.info(path)$size
  raw_bytes <- if (is.finite(size) && size > 0) readBin(path, what = "raw", n = size) else raw()
  encoded <- gsub("[\r\n]+", "", jsonlite::base64_enc(raw_bytes))
  paste0("data:", mime, ";base64,", encoded)
}

triomics_figure_html_block <- function(fig_id, title, caption, png_path, pdf_rel) {
  uri <- triomics_figure_data_uri(png_path, "image/png")
  paste0(
    "<figure class=\"report-figure\" id=\"", triomics_figure_escape(fig_id), "\">",
    "<img src=\"", uri, "\" alt=\"", triomics_figure_escape(title), "\" style=\"max-width:100%;height:auto;\"/>",
    "<figcaption><strong>", triomics_figure_escape(title), ":</strong> ", triomics_figure_escape(caption),
    " (<code>", triomics_figure_escape(pdf_rel), "</code>)</figcaption>",
    "</figure>"
  )
}

triomics_render_figure_qc <- function(qc_summary, figures_dir,
                                      audience = "approved_aggregate",
                                      privacy_class = "sensitive") {
  needed <- c("ggplot2", "patchwork", "ggrepel", "scales")
  if (!all(vapply(needed, requireNamespace, logical(1L), quietly = TRUE))) {
    return(list(status = "unavailable", reason = "Missing ggplot2/patchwork/ggrepel/scales."))
  }
  if (!is.list(qc_summary) || !is.list(qc_summary$blocks) || !length(qc_summary$blocks)) {
    return(list(status = "unavailable", reason = "No Stage-A advisory QC summary present."))
  }

  pal <- triomics_figure_palette()
  show_sample_ids <- identical(audience, "private_research") ||
    (identical(audience, "synthetic_demo") && identical(privacy_class, "synthetic"))

  all_raw_ids <- unique(unlist(lapply(qc_summary$blocks, function(blk) {
    vapply(blk$samples %||% list(), function(s) as.character(s$sample_id), character(1L))
  }), use.names = FALSE))
  anon_labels <- if (length(all_raw_ids)) {
    stats::setNames(sprintf("Sample %02d", seq_along(all_raw_ids)), all_raw_ids)
  } else character()

  sample_rows <- list()
  crit_lines <- list()
  exo_total <- 0L
  for (bid in names(qc_summary$blocks)) {
    blk <- qc_summary$blocks[[bid]]
    exo_total <- exo_total + as.integer(blk$n_exogenous_flags %||% 0L)
    if (!is.null(blk$pca$leverage_crit_chisq) && is.finite(blk$pca$leverage_crit_chisq)) {
      crit_lines[[length(crit_lines) + 1L]] <- data.frame(
        block_id = bid,
        crit = as.numeric(blk$pca$leverage_crit_chisq),
        stringsAsFactors = FALSE
      )
    }
    for (s in blk$samples %||% list()) {
      raw_id <- as.character(s$sample_id)
      disp_id <- if (show_sample_ids) raw_id else anon_labels[[raw_id]]
      short_id <- if (nchar(disp_id) > 22L) paste0("...", substr(disp_id, nchar(disp_id) - 18L, nchar(disp_id))) else disp_id
      sample_rows[[length(sample_rows) + 1L]] <- data.frame(
        block_id = bid,
        sample_id = disp_id,
        short_id = short_id,
        status = if (isTRUE(s$outlier_flag)) "Outlier (p < 0.001)" else "Normal",
        split = if (isTRUE(s$is_training)) "Training" else "Held-out",
        run_order = if (!is.null(s$run_order) && is.finite(s$run_order)) as.numeric(s$run_order) else NA_real_,
        pc1 = if (!is.null(s$pc1) && is.finite(s$pc1)) as.numeric(s$pc1) else NA_real_,
        pc2 = if (!is.null(s$pc2) && is.finite(s$pc2)) as.numeric(s$pc2) else NA_real_,
        leverage = if (!is.null(s$leverage_stat) && is.finite(s$leverage_stat)) as.numeric(s$leverage_stat) else NA_real_,
        missing_rate = if (!is.null(s$missing_rate) && is.finite(s$missing_rate)) as.numeric(s$missing_rate) else 0,
        zero_rate = if (!is.null(s$zero_rate) && is.finite(s$zero_rate)) as.numeric(s$zero_rate) else 0,
        stringsAsFactors = FALSE
      )
    }
  }
  df <- if (length(sample_rows)) do.call(rbind, sample_rows) else data.frame()
  if (!nrow(df)) {
    return(list(status = "unavailable", reason = "Advisory QC summary contains zero sample rows."))
  }

  # Panel A: Exploratory outcome-blind PCA across blocks (full width so facets are spacious)
  df_pca <- df[is.finite(df$pc1) & is.finite(df$pc2), , drop = FALSE]
  if (nrow(df_pca) > 0L) {
    df_pca$label <- ifelse(df_pca$status != "Normal", df_pca$short_id, "")
    p_a <- ggplot2::ggplot(df_pca, ggplot2::aes(x = .data$pc1, y = .data$pc2, color = .data$status, shape = .data$split)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
      ggplot2::geom_point(size = 2.4, alpha = 0.85) +
      ggplot2::scale_color_manual(values = c("Normal" = pal[["navy"]], "Outlier (p < 0.001)" = pal[["vermilion"]])) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.14)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.14)) +
      ggplot2::facet_wrap(~ block_id, scales = "free", nrow = 1L) +
      ggrepel::geom_label_repel(
        data = df_pca[nzchar(df_pca$label), , drop = FALSE],
        ggplot2::aes(label = .data$label),
        size = 2.6, label.size = 0.2, fill = "white", alpha = 0.9,
        box.padding = 0.35, min.segment.length = 0, max.overlaps = 15,
        seed = 1, show.legend = FALSE
      ) +
      ggplot2::labs(title = "Outcome-blind sample PCA", x = "PC1 score", y = "PC2 score", color = NULL, shape = NULL) +
      triomics_figure_theme()
  } else {
    p_a <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = "PCA requires >= 3 samples and >= 2 variable features") +
      ggplot2::theme_void() + ggplot2::labs(title = "Outcome-blind sample PCA")
  }

  # Panel B: Missingness and zero rates vs run order (or sample index per block)
  df <- df[order(df$block_id, ifelse(is.finite(df$run_order), df$run_order, seq_len(nrow(df)))), , drop = FALSE]
  df$x_pos <- numeric(nrow(df))
  block_uses_run <- logical(length(unique(df$block_id)))
  names(block_uses_run) <- unique(df$block_id)
  for (bid in names(block_uses_run)) {
    idx <- which(df$block_id == bid)
    ro <- df$run_order[idx]
    if (length(ro) && all(is.finite(ro))) {
      df$x_pos[idx] <- ro
      block_uses_run[[bid]] <- TRUE
    } else {
      df$x_pos[idx] <- seq_along(idx)
      block_uses_run[[bid]] <- FALSE
    }
  }
  x_lab_b <- if (all(block_uses_run)) {
    "Run order"
  } else if (any(block_uses_run)) {
    "Run order (or sample index where absent)"
  } else {
    "Sample index"
  }
  long_b <- rbind(
    data.frame(block_id = df$block_id, x_pos = df$x_pos, metric = "Missingness", rate = df$missing_rate, stringsAsFactors = FALSE),
    data.frame(block_id = df$block_id, x_pos = df$x_pos, metric = "Zero rate", rate = df$zero_rate, stringsAsFactors = FALSE)
  )
  p_b <- ggplot2::ggplot(long_b, ggplot2::aes(x = .data$x_pos, y = .data$rate, color = .data$metric)) +
    ggplot2::geom_line(linewidth = 0.55, alpha = 0.75) +
    ggplot2::geom_point(size = 1.8, alpha = 0.9) +
    ggplot2::scale_color_manual(values = c("Missingness" = pal[["amber"]], "Zero rate" = pal[["teal"]])) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, NA),
                                expand = ggplot2::expansion(mult = c(0.02, 0.1))) +
    ggplot2::facet_wrap(~ block_id, scales = "free_x", nrow = 1L) +
    ggplot2::labs(title = "Missingness and zero-rate drift", x = x_lab_b, y = "Rate (% of features)", color = NULL) +
    triomics_figure_theme()

  # Panel C: Hotelling leverage distribution (histogram with p < 0.001 cutoff + top outlier rug)
  df_lev <- df[is.finite(df$leverage), , drop = FALSE]
  if (nrow(df_lev) > 0L) {
    crit_df <- if (length(crit_lines)) do.call(rbind, crit_lines) else data.frame(block_id = character(), crit = numeric())
    n_outliers <- sum(df_lev$status != "Normal")
    p_c <- ggplot2::ggplot(df_lev, ggplot2::aes(x = .data$leverage, fill = .data$status)) +
      ggplot2::geom_histogram(bins = min(24L, max(8L, floor(nrow(df_lev) / max(1L, length(unique(df_lev$block_id))) / 2L))),
                              color = "white", linewidth = 0.25, alpha = 0.88) +
      ggplot2::scale_fill_manual(values = c("Normal" = pal[["sky"]], "Outlier (p < 0.001)" = pal[["vermilion"]])) +
      ggplot2::facet_wrap(~ block_id, scales = "free", nrow = 1L) +
      ggplot2::labs(
        title = "Hotelling leverage distribution",
        subtitle = paste0("Flagged outliers (p < 0.001): ", n_outliers,
                          " | Advisory exogenous feature flags: ", exo_total,
                          if (!show_sample_ids) " | Sample labels redacted (aggregate mode)" else ""),
        x = expression(chi^2 ~ "leverage statistic"),
        y = "Sample count",
        fill = NULL
      ) +
      triomics_figure_theme()
    if (nrow(crit_df) > 0L) {
      p_c <- p_c + ggplot2::geom_vline(
        data = crit_df,
        ggplot2::aes(xintercept = .data$crit),
        linetype = "dashed", color = pal[["vermilion"]], linewidth = 0.65
      )
    }
  } else {
    p_c <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = "Leverage unavailable (PCA < 1 axis)") +
      ggplot2::theme_void() + ggplot2::labs(title = "Hotelling leverage distribution")
  }

  combined <- patchwork::wrap_plots(p_a, p_b, p_c, ncol = 1L, heights = c(1.15, 0.95, 0.95)) +
    patchwork::plot_annotation(
      title = "Figure 1. Outcome-Blind Advisory Pre-Model Quality Control",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )

  pdf_path <- file.path(figures_dir, "fig1-advisory-qc.pdf")
  png_path <- file.path(figures_dir, "fig1-advisory-qc.png")
  triomics_figure_save_pair(combined, pdf_path, png_path, width = 13, height = 10.5)
  html <- triomics_figure_html_block(
    fig_id = "figure-1-advisory-qc",
    title = "Figure 1. Outcome-Blind Advisory Pre-Model QC",
    caption = "Exploratory sample PCA (A), missingness/zero drift across acquisition order (B), and Hotelling chi-square leverage histogram with p < 0.001 cutoff (C).",
    png_path = png_path,
    pdf_rel = "figures/fig1-advisory-qc.pdf"
  )
  list(
    status = "available",
    figure_id = "fig1_advisory_qc",
    sample_labels = df$sample_id,
    pdf_path = pdf_path,
    png_path = png_path,
    html = html
  )
}
