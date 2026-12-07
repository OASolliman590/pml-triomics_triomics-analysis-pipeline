if (getRversion() >= "2.15.1") utils::globalVariables(".data")

triomics_figure_suite_unavailable <- function(reason, reason_code = "D_FIGURE_SOURCE_UNAVAILABLE") {
  list(status = "unavailable", reason = reason, reason_code = reason_code)
}

triomics_figure_suite_config_raw <- function(config) {
  if (is.list(config$config)) config$config else config
}

triomics_figure_suite_scalar <- function(value) {
  if (is.null(value) || !length(value)) return(NA)
  if (is.list(value) && length(value) == 1L) value <- value[[1L]]
  if (length(value) != 1L) return(NA)
  value
}

triomics_figure_suite_matrix <- function(value, allow_missing = FALSE) {
  if (!is.list(value) || !is.list(value$rows) || !is.list(value$columns) ||
      !is.list(value$values) || !length(value$rows) || !length(value$columns) ||
      length(value$values) != length(value$rows)) return(NULL)
  rows <- as.character(unlist(value$rows, use.names = FALSE))
  columns <- as.character(unlist(value$columns, use.names = FALSE))
  if (length(rows) != length(value$rows) || length(columns) != length(value$columns) ||
      anyNA(rows) || anyNA(columns) || any(!nzchar(rows)) || any(!nzchar(columns)) ||
      anyDuplicated(rows) || anyDuplicated(columns)) return(NULL)
  out <- matrix(NA_real_, nrow = length(rows), ncol = length(columns),
                dimnames = list(rows, columns))
  for (i in seq_along(value$values)) {
    row <- value$values[[i]]
    if (!is.list(row) || length(row) != length(columns)) return(NULL)
    cells <- vapply(row, function(cell) {
      if (is.null(cell) && allow_missing) return(NA_real_)
      if (!is.numeric(cell) || length(cell) != 1L || is.nan(cell) || is.infinite(cell)) return(NA_real_)
      as.numeric(cell)
    }, numeric(1L))
    if (!allow_missing && any(!is.finite(cells))) return(NULL)
    out[i, ] <- cells
  }
  out
}

triomics_figure_suite_records <- function(value, fields) {
  if (is.data.frame(value)) return(value)
  if (!is.list(value)) return(data.frame())
  records <- lapply(value, function(record) {
    if (!is.list(record)) return(NULL)
    values <- lapply(fields, function(field) triomics_figure_suite_scalar(record[[field]]))
    names(values) <- fields
    as.data.frame(values, stringsAsFactors = FALSE, check.names = FALSE)
  })
  records <- Filter(Negate(is.null), records)
  if (!length(records)) return(data.frame())
  result <- do.call(rbind, records)
  rownames(result) <- NULL
  result
}

triomics_figure_suite_number <- function(value) {
  scalar <- triomics_figure_suite_scalar(value)
  if (is.numeric(scalar) && length(scalar) == 1L && !is.nan(scalar) && is.finite(scalar)) {
    return(as.numeric(scalar))
  }
  NA_real_
}

triomics_figure_suite_c_profile_metadata <- function(loaded, prepared) {
  root <- loaded$root
  profile_path <- tryCatch(
    triomics_report_safe_child(root, file.path("D", "stage-handoff-provenance.json"),
                               "D.stage-handoff-provenance"),
    error = function(error) NULL
  )
  expected_profile_sha <- as.character(loaded$d$immutable_inputs$c_profile_sha256 %||% "")
  if (is.null(profile_path) || !triomics_sha256_text(expected_profile_sha) ||
      !identical(triomics_sha256(profile_path), expected_profile_sha)) {
    return(list(status = "unavailable",
                reason = "The normalized metadata lacks the hash-bound same-run C profile."))
  }
  profile <- tryCatch(
    jsonlite::read_json(profile_path, simplifyVector = FALSE),
    error = function(error) NULL
  )
  if (!is.list(profile) || is.null(names(profile))) {
    return(list(status = "unavailable", reason = "The same-run C profile is not readable JSON."))
  }
  metadata_entities <- triomics_d_profile_entities(profile, "normalized_metadata")
  if (length(metadata_entities) != 1L) {
    return(list(status = "unavailable",
                reason = "The same-run C profile does not bind exactly one normalized metadata value."))
  }
  normalized_metadata <- list(
    sample_metadata = prepared$sample_metadata,
    sample_registry = prepared$sample_registry,
    declared_factor_levels = prepared$declared_factor_levels
  )
  expected_digest <- as.character(metadata_entities[[1L]]$digest %||% "")
  observed_digest <- triomics_b07_prov_value_sha256(normalized_metadata)
  if (!triomics_sha256_text(expected_digest) || !identical(expected_digest, observed_digest)) {
    return(list(status = "unavailable",
                reason = "The configured metadata values differ from same-run C provenance."))
  }
  list(status = "verified", binding = "same_run_c_profile", prepared = prepared)
}

triomics_figure_suite_verified_metadata <- function(config, loaded, sample_ids) {
  raw <- triomics_figure_suite_config_raw(config)
  config_path <- if (is.list(config)) config$path %||% config$config_path else NULL
  expected_config_hash <- if (is.list(config)) config$config_sha256 else NULL
  if (!is.list(raw) || !is.list(raw$metadata) || !is.character(config_path) ||
      length(config_path) != 1L || !file.exists(config_path) || dir.exists(config_path) ||
      !triomics_sha256_text(as.character(expected_config_hash)) ||
      !identical(triomics_sha256(config_path), as.character(expected_config_hash))) {
    return(list(status = "unavailable", reason = "The producing configuration identity is not verified."))
  }
  root <- dirname(normalizePath(config_path, winslash = "/", mustWork = TRUE))
  metadata_path <- tryCatch(
    triomics_resolve_declared_input(raw$metadata$file, "metadata.file", root),
    error = function(error) NULL
  )
  if (is.null(metadata_path) || !file.exists(metadata_path) || dir.exists(metadata_path) ||
      triomics_is_symlink(metadata_path)) {
    return(list(status = "unavailable", reason = "The configured sample metadata is unavailable."))
  }
  sources <- raw$sources %||% list()
  if (!is.list(sources) || !length(sources)) {
    return(list(status = "unavailable", reason = "The configured sample metadata has no source lineage."))
  }
  source_matches <- which(vapply(sources, function(source) {
    if (!is.list(source) || !identical(as.character(source$role %||% ""), "sample_metadata")) return(FALSE)
    path <- tryCatch(triomics_resolve_declared_input(source$file, "sources.sample_metadata.file", root),
                     error = function(error) NULL)
    !is.null(path) && identical(path, metadata_path)
  }, logical(1L)))
  if (length(source_matches) != 1L) {
    return(list(status = "unavailable", reason = "The configured sample metadata source is ambiguous."))
  }
  source <- sources[[source_matches[[1L]]]]
  source_id <- as.character(source$source_id %||% "")
  if (length(source_id) != 1L || is.na(source_id) || !nzchar(source_id)) {
    return(list(status = "unavailable", reason = "The configured sample metadata source identity is invalid."))
  }
  inputs <- loaded$envelopes$b$inputs %||% list()
  if (!is.list(inputs)) {
    return(list(status = "unavailable", reason = "The Stage-B source bindings are malformed."))
  }
  metadata_hash <- triomics_sha256(metadata_path)
  has_declared_hash <- !is.null(source$sha256)
  declared_hash <- as.character(source$sha256 %||% "")
  if (has_declared_hash &&
      (length(declared_hash) != 1L || !triomics_sha256_text(declared_hash) ||
       !identical(declared_hash, metadata_hash))) {
    return(list(status = "unavailable", reason = "The declared metadata hash conflicts with the observed bytes."))
  }
  matching_inputs <- Filter(function(input) {
    is.list(input) && identical(as.character(input$artifact_id %||% ""), source_id)
  }, inputs)
  if (length(matching_inputs) > 1L) {
    return(list(status = "unavailable", reason = "The Stage-B metadata source binding is ambiguous."))
  }
  has_envelope_binding <- length(matching_inputs) == 1L
  if (has_envelope_binding) {
    bound_hash <- as.character(matching_inputs[[1L]]$sha256 %||% "")
    if (length(bound_hash) != 1L || !triomics_sha256_text(bound_hash) ||
        !identical(bound_hash, metadata_hash)) {
      return(list(status = "unavailable", reason = "The metadata bytes conflict with the Stage-B source binding."))
    }
  }
  prepared <- tryCatch(triomics_prepare_sample_metadata(raw, metadata_path), error = function(error) NULL)
  if (is.null(prepared) || !identical(triomics_sha256(metadata_path), metadata_hash)) {
    return(list(status = "unavailable", reason = "The configured metadata could not be parsed from stable verified bytes."))
  }
  metadata_binding <- if (has_declared_hash || has_envelope_binding) {
    list(status = "verified", binding = if (has_envelope_binding) "stage_b_envelope" else "config_sha256",
         prepared = prepared)
  } else {
    triomics_figure_suite_c_profile_metadata(loaded, prepared)
  }
  if (!identical(metadata_binding$status, "verified")) return(metadata_binding)
  prepared <- metadata_binding$prepared
  design <- raw$analyses[[1L]]$design %||% list()
  condition <- as.character(design$condition %||% "")
  sample_column <- as.character(raw$metadata$sample_id %||% "")
  if (!nzchar(condition) || !nzchar(sample_column) ||
      !identical(as.character(design$condition_type %||% ""), "factor")) {
    return(list(status = "unavailable", reason = "A declared categorical sample grouping is unavailable."))
  }
  sample_metadata <- prepared$sample_metadata
  sample_registry <- prepared$sample_registry
  if (!is.data.frame(sample_metadata) || !sample_column %in% names(sample_metadata) ||
      !condition %in% names(sample_metadata) || !is.data.frame(sample_registry) ||
      !all(c("sample_id", "subject_id") %in% names(sample_registry))) {
    return(list(status = "unavailable", reason = "The verified metadata lacks the declared sample grouping."))
  }
  sample_values <- as.character(sample_metadata[[sample_column]])
  if (!length(sample_values) || any(!nzchar(sample_values)) || anyDuplicated(sample_values)) {
    return(list(status = "unavailable", reason = "The verified metadata sample identities are not unique."))
  }
  match_rows <- match(as.character(sample_ids), sample_values)
  if (!length(match_rows) || anyNA(match_rows)) {
    return(list(status = "unavailable", reason = "Assay samples are not fully bound to verified grouping metadata."))
  }
  conditions <- as.character(sample_metadata[[condition]][match_rows])
  if (anyNA(conditions) || any(!nzchar(conditions))) {
    return(list(status = "unavailable", reason = "The declared grouping contains missing sample values."))
  }
  declared_levels <- prepared$declared_factor_levels[[condition]]
  declared_levels <- as.character(unlist(declared_levels, use.names = FALSE))
  if (length(declared_levels) < 2L || any(!conditions %in% declared_levels)) {
    return(list(status = "unavailable", reason = "The declared grouping has fewer than two verified levels."))
  }
  subject_column <- as.character(design$subject_id %||% raw$metadata$subject_id %||% "")
  subjects <- if (nzchar(subject_column) && subject_column %in% names(sample_metadata)) {
    as.character(sample_metadata[[subject_column]][match_rows])
  } else if (nzchar(subject_column) && identical(subject_column, as.character(raw$metadata$subject_id %||% ""))) {
    as.character(sample_registry$subject_id[match_rows])
  } else rep(NA_character_, length(match_rows))
  list(
    status = "verified", reason = "", binding = metadata_binding$binding,
    source_id = source_id, source_sha256 = metadata_hash,
    sample_metadata = data.frame(
      sample_id = as.character(sample_ids), condition = factor(conditions, levels = declared_levels),
      subject_id = subjects, stringsAsFactors = FALSE
    ),
    design = design, condition_column = condition, condition_levels = declared_levels
  )
}

triomics_figure_suite_figure2 <- function(data, figures_dir, loaded = NULL) {
  pal <- triomics_figure_palette()
  rows <- data$block_results
  required <- c("block_id", "feature_key", "effect", "effect_unit")
  if (!is.data.frame(rows) || !all(required %in% names(rows)) || !nrow(rows)) {
    return(triomics_figure_suite_unavailable("No block-level effects are available."))
  }
  rows$block_id <- as.character(rows$block_id)
  rows$feature_key <- as.character(rows$feature_key)
  rows$effect_unit <- as.character(rows$effect_unit)
  rows$effect <- suppressWarnings(as.numeric(rows$effect))
  keep <- is.finite(rows$effect) & !is.na(rows$block_id) & nzchar(rows$block_id) &
    !is.na(rows$feature_key) & nzchar(rows$feature_key) & !is.na(rows$effect_unit) & nzchar(rows$effect_unit)
  rows <- rows[keep, , drop = FALSE]
  if (!nrow(rows)) return(triomics_figure_suite_unavailable("No finite effects with declared units are available."))
  label_map <- triomics_figure_feature_labels(unique(rows$feature_key), loaded = loaded, max_chars = 24L)
  rows$display_name <- unname(label_map[rows$feature_key])

  exploratory <- "inferential_status" %in% names(rows) &&
    any(as.character(rows$inferential_status) == "withheld_exploratory_scope")
  if (exploratory) {
    rows$effect_rank <- ave(abs(rows$effect), interaction(rows$block_id, rows$effect_unit, drop = TRUE),
                            FUN = function(values) rank(-values, ties.method = "first"))
    rows$direction <- ifelse(rows$effect >= 0, "Higher (> 0)", "Lower (< 0)")
    p_rank <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$effect, y = .data$effect_rank, color = .data$effect)) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.45) +
      ggplot2::geom_point(alpha = 0.78, size = 1.7) +
      ggplot2::scale_color_gradient2(low = pal[["down"]], mid = pal[["neutral"]], high = pal[["up"]],
                                     midpoint = 0, name = "Effect") +
      ggrepel::geom_label_repel(
        data = rows[rows$effect_rank <= 4, , drop = FALSE],
        ggplot2::aes(label = .data$display_name), size = 2.6, fill = "white", alpha = 0.92,
        label.size = 0.2, box.padding = 0.35, min.segment.length = 0, force = 2,
        max.overlaps = 20, seed = 1, color = "#0f172a", show.legend = FALSE
      ) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.14)) +
      ggplot2::scale_y_reverse(expand = ggplot2::expansion(mult = c(0.08, 0.04))) +
      ggplot2::facet_grid(effect_unit ~ block_id, scales = "free") +
      ggplot2::labs(
        title = "Block-wise exploratory effect ranking",
        subtitle = "Ranked by |effect| within each block and declared effect unit (inferential p/q withheld)",
        x = "Effect", y = "Effect rank within block and effect unit"
      ) + triomics_figure_theme()
    p_hist <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$effect, fill = .data$direction)) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.45) +
      ggplot2::geom_histogram(bins = 28L, color = "white", linewidth = 0.2, alpha = 0.85) +
      ggplot2::scale_fill_manual(values = c("Higher (> 0)" = pal[["up"]], "Lower (< 0)" = pal[["down"]])) +
      ggplot2::facet_grid(effect_unit ~ block_id, scales = "free") +
      ggplot2::labs(
        title = "Effect-size distribution across features",
        x = "Effect", y = "Feature count", fill = NULL
      ) + triomics_figure_theme()
    plot <- patchwork::wrap_plots(p_rank, p_hist, ncol = 1L, heights = c(1.35, 0.85)) +
      patchwork::plot_annotation(
        title = "Figure 2. Block-wise Exploratory Effect Ranking and Distributions",
        tag_levels = "A",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
      )
    mode <- "effect_rank"
    y_axis <- "Effect rank within block and effect unit"
    caption <- "Exploratory effects are ranked within each block and effect unit alongside per-block effect histograms; interpretation is limited to the exported feature scope."
    fig_height <- 9.5
  } else {
    q_values <- if ("q" %in% names(rows)) suppressWarnings(as.numeric(rows$q)) else rep(NA_real_, nrow(rows))
    p_values <- if ("p" %in% names(rows)) suppressWarnings(as.numeric(rows$p)) else rep(NA_real_, nrow(rows))
    valid_q <- is.finite(q_values) & q_values >= 0 & q_values <= 1
    valid_p <- is.finite(p_values) & p_values >= 0 & p_values <= 1
    use_q <- any(valid_q)
    probability <- if (use_q) q_values else p_values
    valid_probability <- if (use_q) valid_q else valid_p
    rows <- rows[valid_probability, , drop = FALSE]
    probability <- probability[valid_probability]
    if (!length(probability)) {
      return(triomics_figure_suite_unavailable("No reportable inferential probabilities accompany the effects."))
    }
    probability[probability == 0] <- .Machine$double.xmin
    rows$minus_log_probability <- -log10(probability)
    rows <- rows[is.finite(rows$minus_log_probability) & rows$minus_log_probability >= 0, , drop = FALSE]
    if (!nrow(rows)) return(triomics_figure_suite_unavailable("No reportable inferential probabilities accompany the effects."))
    probability_label <- if (use_q) "BH-adjusted q-value" else "p-value"
    sig <- rows$minus_log_probability >= -log10(0.05)
    rows$sig_group <- ifelse(!sig, "Not significant", ifelse(rows$effect >= 0, "Up (sig)", "Down (sig)"))
    rows$label_rank <- ave(rows$minus_log_probability, interaction(rows$block_id, rows$effect_unit, drop = TRUE),
                           FUN = function(values) rank(-values, ties.method = "first"))
    plot <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$effect, y = .data$minus_log_probability, color = .data$sig_group)) +
      ggplot2::geom_hline(yintercept = -log10(0.05), linetype = "dashed", color = "#64748b", linewidth = 0.45) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.45) +
      ggplot2::geom_point(alpha = 0.82, size = 1.9) +
      ggrepel::geom_label_repel(
        data = rows[rows$label_rank <= 5, , drop = FALSE],
        ggplot2::aes(label = .data$display_name), size = 2.6, fill = "white", alpha = 0.92,
        label.size = 0.2, box.padding = 0.35, min.segment.length = 0, force = 2,
        max.overlaps = 20, seed = 1, show.legend = FALSE
      ) +
      ggplot2::scale_color_manual(values = c("Not significant" = pal[["neutral"]],
                                             "Up (sig)" = pal[["up"]],
                                             "Down (sig)" = pal[["down"]])) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.14)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.04, 0.14))) +
      ggplot2::facet_grid(effect_unit ~ block_id, scales = "free") +
      ggplot2::labs(
        title = "Block-wise differential volcano plots",
        subtitle = "Panels retain source effect units; vertical guide at 0 and dashed guide at threshold 0.05",
        x = "Effect", y = paste0("-log10(", probability_label, ")"), color = NULL
      ) + triomics_figure_theme()
    plot <- plot + patchwork::plot_annotation(
      title = "Figure 2. Block-wise Effects by Effect Unit",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
    mode <- if (use_q) "q_volcano" else "p_volcano"
    y_axis <- paste0("-log10(", probability_label, ")")
    caption <- paste0("Differential effects are separated by block and effect unit; the vertical reference is zero and the dashed reference is ", probability_label, " = 0.05.")
    fig_height <- 7.5
  }
  pdf <- file.path(figures_dir, "fig2-volcano.pdf")
  png <- file.path(figures_dir, "fig2-volcano.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13, height = fig_height)
  list(
    status = "available", display_mode = mode, y_axis = y_axis,
    n_plotted = as.integer(nrow(rows)), caption = caption,
    pdf_path = pdf, png_path = png,
    html = triomics_figure_html_block("figure-2", "Figure 2. Differential effects", caption, png,
                                      "figures/fig2-volcano.pdf")
  )
}

triomics_figure_suite_top_features <- function(results, block_id, feature_keys, top_n = 6L, loaded = NULL) {
  required <- c("block_id", "feature_key", "effect", "effect_unit")
  if (!is.data.frame(results) || !all(required %in% names(results))) return(data.frame())
  rows <- results[as.character(results$block_id) == block_id, , drop = FALSE]
  rows$feature_key <- as.character(rows$feature_key)
  rows$effect_unit <- as.character(rows$effect_unit)
  rows$effect <- suppressWarnings(as.numeric(rows$effect))
  rows <- rows[is.finite(rows$effect) & rows$feature_key %in% feature_keys &
                 !is.na(rows$effect_unit) & nzchar(rows$effect_unit), , drop = FALSE]
  if (!nrow(rows)) return(data.frame())
  exploratory <- "inferential_status" %in% names(rows) &&
    any(as.character(rows$inferential_status) == "withheld_exploratory_scope")
  selected <- list()
  for (unit in unique(rows$effect_unit)) {
    current <- rows[rows$effect_unit == unit, , drop = FALSE]
    if (!exploratory && "q" %in% names(current)) {
      q <- suppressWarnings(as.numeric(current$q))
      current$order_q <- ifelse(is.finite(q) & q >= 0 & q <= 1, q, Inf)
      current <- current[order(current$order_q, -abs(current$effect), method = "radix"), , drop = FALSE]
    } else {
      current <- current[order(-abs(current$effect), method = "radix"), , drop = FALSE]
    }
    current <- current[!duplicated(current$feature_key), , drop = FALSE]
    selected[[length(selected) + 1L]] <- utils::head(current, top_n)
  }
  out <- do.call(rbind, selected)
  label_map <- triomics_figure_feature_labels(unique(out$feature_key), loaded = loaded, max_chars = 26L)
  base_lbl <- unname(label_map[out$feature_key])
  out$feature_label <- if (length(unique(out$effect_unit)) > 1L) {
    paste0(base_lbl, " [", out$effect_unit, "]")
  } else {
    paste0(block_id, ": ", base_lbl)
  }
  out$short_feature <- base_lbl
  rownames(out) <- NULL
  out
}

triomics_figure_suite_pairing <- function(long, metadata, config) {
  design <- metadata$design
  if (!identical(as.character(design$kind %||% ""), "paired")) {
    return(list(status = "grouped", data = long, mode = "grouped_distributions"))
  }
  reference <- as.character(design$reference_level %||% "")
  target <- as.character(design$target_level %||% "")
  if (!nzchar(reference) || !nzchar(target) || identical(reference, target) ||
      !all(c(reference, target) %in% metadata$condition_levels) ||
      anyNA(long$subject_id) || any(!nzchar(long$subject_id))) {
    return(list(status = "unavailable", reason = "The declared paired design lacks verified subject and visit bindings."))
  }
  long <- long[as.character(long$condition) %in% c(reference, target), , drop = FALSE]
  pair_key <- interaction(long$feature_label, long$subject_id, long$condition, drop = TRUE)
  if (anyDuplicated(pair_key)) {
    return(list(status = "unavailable", reason = "The verified paired design has duplicated subject-condition values."))
  }
  complete <- lapply(split(long, interaction(long$feature_label, long$subject_id, drop = TRUE)), function(rows) {
    if (setequal(as.character(rows$condition), c(reference, target)) && nrow(rows) == 2L) rows else NULL
  })
  complete <- Filter(Negate(is.null), complete)
  if (!length(complete)) {
    return(list(status = "unavailable", reason = "The configured reference and target conditions do not form complete pairs."))
  }
  paired_long <- do.call(rbind, complete)
  subject_counts <- vapply(split(paired_long$subject_id, paired_long$feature_label), function(ids) {
    length(unique(ids))
  }, integer(1L))
  if (!length(subject_counts) || any(subject_counts < 2L)) {
    return(list(status = "unavailable", reason = "Fewer than two complete declared pairs are available for a feature."))
  }
  if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
    grouped <- lapply(split(paired_long, interaction(paired_long$feature_label, paired_long$subject_id, drop = TRUE)), function(rows) {
      reference_value <- rows$value[as.character(rows$condition) == reference]
      target_value <- rows$value[as.character(rows$condition) == target]
      data.frame(feature_label = rows$feature_label[[1L]],
                 condition = paste(target, "minus", reference), value = target_value - reference_value,
                 stringsAsFactors = FALSE)
    })
    return(list(status = "paired", data = do.call(rbind, grouped), heat_data = paired_long,
                mode = "paired_summary_only",
                reference = reference, target = target))
  }
  paired_long$condition <- factor(as.character(paired_long$condition), levels = c(reference, target))
  list(status = "paired", data = paired_long, heat_data = paired_long, mode = "verified_paired_segments",
       reference = reference, target = target)
}

triomics_figure_suite_figure3 <- function(data, config, loaded, figures_dir) {
  assays <- loaded$payloads$a$blocks %||% list()
  if (!is.list(assays) || !length(assays)) {
    return(triomics_figure_suite_unavailable("No keyed Stage-A assay values are available."))
  }
  long_parts <- list()
  heat_parts <- list()
  metadata_status <- "verified"
  pairing_mode <- "grouped_distributions"
  for (block in assays) {
    if (!is.list(block)) next
    block_id <- as.character(block$block_id %||% "")
    feature_keys <- as.character(unlist(block$feature_keys %||% list(), use.names = FALSE))
    sample_ids <- as.character(unlist(block$sample_ids %||% list(), use.names = FALSE))
    matrix <- triomics_figure_suite_matrix(
      list(rows = as.list(feature_keys), columns = as.list(sample_ids), values = block$values),
      allow_missing = TRUE
    )
    if (!nzchar(block_id) || is.null(matrix)) next
    metadata <- triomics_figure_suite_verified_metadata(config, loaded, sample_ids)
    if (!identical(metadata$status, "verified")) {
      metadata_status <- "unavailable"
      next
    }
    if (length(unique(as.character(metadata$sample_metadata$condition))) < 2L) next
    hits <- triomics_figure_suite_top_features(data$block_results, block_id, feature_keys, loaded = loaded)
    if (!nrow(hits)) next
    block_long <- list()
    for (hit_index in seq_len(nrow(hits))) {
      hit <- hits[hit_index, , drop = FALSE]
      feature_index <- match(hit$feature_key[[1L]], rownames(matrix))
      if (is.na(feature_index)) next
      observed <- matrix[feature_index, ]
      finite <- is.finite(observed)
      if (!any(finite)) next
      block_long[[length(block_long) + 1L]] <- data.frame(
        block_id = block_id, feature_key = hit$feature_key[[1L]],
        feature_label = hit$feature_label[[1L]], effect_unit = hit$effect_unit[[1L]],
        sample_id = sample_ids[finite],
        condition = metadata$sample_metadata$condition[finite],
        subject_id = metadata$sample_metadata$subject_id[finite], value = observed[finite],
        stringsAsFactors = FALSE
      )
    }
    if (!length(block_long)) next
    block_long <- do.call(rbind, block_long)
    if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
      group_counts <- table(as.character(block_long$condition))
      if (length(group_counts) < 2L || any(group_counts < 2L)) {
        metadata_status <- "unavailable"
        next
      }
      counts <- table(
        factor(block_long$feature_label, levels = unique(block_long$feature_label)),
        factor(as.character(block_long$condition), levels = names(group_counts))
      )
      eligible_features <- rownames(counts)[apply(counts >= 2L, 1L, all)]
      block_long <- block_long[block_long$feature_label %in% eligible_features, , drop = FALSE]
      if (!nrow(block_long)) {
        metadata_status <- "unavailable"
        next
      }
    }
    pairing <- triomics_figure_suite_pairing(block_long, metadata, config)
    if (identical(pairing$status, "unavailable")) {
      metadata_status <- "unavailable"
      next
    }
    if (identical(pairing$status, "paired")) pairing_mode <- pairing$mode
    plot_values <- pairing$data
    if (!nrow(plot_values)) next
    long_parts[[length(long_parts) + 1L]] <- transform(plot_values, block_id = block_id)
    heat_values <- pairing$heat_data %||% plot_values
    conditions <- unique(as.character(heat_values$condition))
    means <- lapply(unique(plot_values$feature_label), function(label) {
      current <- heat_values[heat_values$feature_label == label, , drop = FALSE]
      values <- vapply(conditions, function(condition) {
        observed <- current$value[as.character(current$condition) == condition]
        if (!length(observed)) NA_real_ else mean(observed, na.rm = TRUE)
      }, numeric(1L))
      data.frame(block_id = block_id, feature_label = label, condition = conditions,
                 mean_value = values, stringsAsFactors = FALSE)
    })
    heat_parts[[length(heat_parts) + 1L]] <- do.call(rbind, means)
  }
  if (!length(long_parts) || !length(heat_parts)) {
    reason <- if (identical(metadata_status, "unavailable")) {
      "Hash-verified grouping or declared paired metadata is unavailable."
    } else "No top-ranked block features have usable Stage-A values and verified groups."
    return(triomics_figure_suite_unavailable(reason))
  }
  long <- do.call(rbind, long_parts)
  heat <- do.call(rbind, heat_parts)
  heat$display_value <- ave(heat$mean_value, heat$feature_label, FUN = function(values) {
    if (!all(is.finite(values))) return(rep(NA_real_, length(values)))
    spread <- stats::sd(values)
    if (!is.finite(spread) || spread == 0) return(rep(0, length(values)))
    (values - mean(values)) / spread
  })
  heat <- heat[is.finite(heat$display_value), , drop = FALSE]
  if (!nrow(heat)) return(triomics_figure_suite_unavailable("No grouped heatmap values remain after source validation."))
  pal <- triomics_figure_palette()
  cond_levels <- unique(as.character(heat$condition))
  cond_display <- stats::setNames(triomics_figure_clean_label(cond_levels, max_chars = 36L, wrap_width = 12L), cond_levels)
  heat$condition_disp <- factor(unname(cond_display[as.character(heat$condition)]), levels = unname(cond_display))
  heat$short_y <- sub("^[^:]+: ", "", as.character(heat$feature_label))
  heat$tile_text <- ifelse(abs(heat$mean_value) >= 10, sprintf("%.1f", heat$mean_value), sprintf("%.2f", heat$mean_value))
  heat_plot <- ggplot2::ggplot(heat, ggplot2::aes(x = .data$condition_disp, y = .data$short_y,
                                                   fill = .data$display_value)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.5) +
    ggplot2::geom_text(ggplot2::aes(label = .data$tile_text), size = 2.7, color = "#0f172a", fontface = "bold") +
    ggplot2::scale_fill_gradient2(low = pal[["down"]], mid = "#f8fafc", high = pal[["up"]], midpoint = 0) +
    ggplot2::facet_wrap(~ block_id, scales = "free_y", nrow = 1L) +
    ggplot2::labs(title = "Top-ranked feature profiles",
                  subtitle = "Tile fill shows row-standardized group mean; numbers report Stage-A source-scale means",
                  x = NULL, y = NULL, fill = "Row z-score") +
    triomics_figure_theme() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank())

  box_pal <- unname(c(pal[["sky"]], pal[["amber"]], pal[["teal"]], pal[["plum"]], pal[["navy"]], pal[["vermilion"]]))
  if (identical(pairing_mode, "paired_summary_only")) {
    long$condition_disp <- triomics_figure_clean_label(as.character(long$condition), max_chars = 36L, wrap_width = 16L)
    box_plot <- ggplot2::ggplot(long, ggplot2::aes(x = .data$condition_disp, y = .data$value)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
      ggplot2::geom_boxplot(fill = pal[["sky"]], color = pal[["navy"]], width = 0.5, outlier.shape = NA, alpha = 0.85) +
      ggplot2::facet_wrap(~ feature_label, scales = "free_y", labeller = ggplot2::label_wrap_gen(width = 22L)) +
      ggplot2::labs(title = "Paired change distributions",
                    subtitle = "Paired target-minus-reference values; participant labels and paired segments are omitted",
                    x = "Configured paired contrast", y = "Source-scale difference") + triomics_figure_theme()
  } else {
    long_cond <- as.character(long$condition)
    long_levels <- if (is.factor(long$condition)) levels(long$condition) else unique(long_cond)
    long_map <- stats::setNames(triomics_figure_clean_label(long_levels, max_chars = 36L, wrap_width = 12L), long_levels)
    long$condition_disp <- factor(unname(long_map[long_cond]), levels = unname(long_map))
    box_plot <- ggplot2::ggplot(long, ggplot2::aes(x = .data$condition_disp, y = .data$value, fill = .data$condition_disp))
    if (identical(pairing_mode, "verified_paired_segments")) {
      box_plot <- box_plot + ggplot2::geom_line(
        data = long, ggplot2::aes(group = interaction(.data$feature_label, .data$subject_id)),
        inherit.aes = TRUE, color = "#64748b", alpha = 0.3, linewidth = 0.35
      )
    }
    box_plot <- box_plot +
      ggplot2::geom_boxplot(width = 0.52, outlier.shape = NA, alpha = 0.82, color = "#1e293b", linewidth = 0.4) +
      ggplot2::scale_fill_manual(values = rep(box_pal, length.out = length(long_levels))) +
      ggplot2::facet_wrap(~ feature_label, scales = "free_y", labeller = ggplot2::label_wrap_gen(width = 22L)) +
      ggplot2::labs(title = "Group distributions", subtitle = if (identical(pairing_mode, "verified_paired_segments")) {
        "Grey segments connect verified participant pairs across declared reference and target conditions; labels withheld"
      } else "No individual sample labels are shown",
      x = NULL, y = "Stage-A source-scale value", fill = NULL) + triomics_figure_theme()
  }
  plot <- patchwork::wrap_plots(heat_plot, box_plot, ncol = 1L, heights = c(0.85, 1.45)) +
    patchwork::plot_annotation(
      title = "Figure 3. Top-Ranked Feature Heatmaps and Distributions",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
  pdf <- file.path(figures_dir, "fig3-top-hits.pdf")
  png <- file.path(figures_dir, "fig3-top-hits.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13.5, height = 11.5)
  caption <- paste0(
    "Heatmaps summarize verified condition means from Stage-A source-scale values; group distributions use the declared grouping,",
    " with paired observations connected only where a verified subject map and explicit reference/target levels exist."
  )
  list(
    status = "available", metadata_status = "verified", pairing_mode = pairing_mode,
    metadata_source_sha256 = metadata$source_sha256,
    pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-3", "Figure 3. Top-ranked features", caption, png,
                                      "figures/fig3-top-hits.pdf")
  )
}

triomics_figure_suite_integration_spec <- function(config, integration_id) {
  raw <- triomics_figure_suite_config_raw(config)
  analyses <- raw$analyses %||% list()
  if (!is.list(analyses) || length(analyses) != 1L) return(NULL)
  integrations <- analyses[[1L]]$integration %||% list()
  matches <- which(vapply(integrations, function(item) {
    is.list(item) && identical(as.character(item$integration_id %||% ""), integration_id)
  }, logical(1L)))
  if (length(matches) != 1L) NULL else integrations[[matches[[1L]]]]
}

triomics_figure_suite_nested_cv_rows <- function(config, loaded) {
  integrations <- loaded$payloads$c$integrations %||% list()
  if (!is.list(integrations)) return(data.frame())
  records <- list()
  for (integration in integrations) {
    if (!is.list(integration)) next
    integration_id <- as.character(integration$integration_id %||% "")
    specification <- triomics_figure_suite_integration_spec(config, integration_id)
    if (is.null(specification) || !identical(as.character(specification$evaluation$mode %||% ""), "nested_cv")) next
    evaluation <- integration$evaluation
    if (!is.list(evaluation) || !length(evaluation$outer_folds)) next
    predictions <- triomics_figure_suite_records(
      evaluation$predictions,
      c("fold_id", "unit_id", "truth", "prediction", "status", "baseline_prediction", "training_intercept")
    )
    if (!nrow(predictions) || !all(c("fold_id", "truth", "prediction", "status", "baseline_prediction") %in% names(predictions))) next
    fold_ids <- unique(as.character(predictions$fold_id))
    mode <- as.character(evaluation$mode %||% "")
    primary <- as.character(specification$evaluation$primary_metric %||% "")
    allowed <- if (identical(mode, "continuous")) c("rmse", "mae", "r_squared") else
      if (identical(mode, "categorical")) c("balanced_error", "accuracy") else character()
    metric <- if (primary %in% allowed) primary else ""
    if (!nzchar(metric)) next
    raw <- triomics_figure_suite_config_raw(config)
    outcome <- as.character(specification$outcome %||% "")
    levels <- as.character(unlist(raw$metadata$factor_levels[[outcome]] %||% character(), use.names = FALSE))
    if (identical(mode, "categorical") && length(levels) < 2L) next
    for (fold_id in fold_ids) {
      current <- predictions[as.character(predictions$fold_id) == fold_id, , drop = FALSE]
      if (!nrow(current)) next
      truth <- if (identical(mode, "continuous")) suppressWarnings(as.numeric(current$truth)) else as.character(current$truth)
      prediction <- if (identical(mode, "continuous")) suppressWarnings(as.numeric(current$prediction)) else as.character(current$prediction)
      baseline <- if (identical(mode, "continuous")) suppressWarnings(as.numeric(current$baseline_prediction)) else as.character(current$baseline_prediction)
      status <- as.character(current$status)
      if ("unit_id" %in% names(current)) {
        unit_ids <- as.character(current$unit_id)
      } else unit_ids <- paste0("fold-row-", seq_len(nrow(current)))
      training_intercept <- if ("training_intercept" %in% names(current)) {
        suppressWarnings(as.numeric(current$training_intercept))
      } else NULL
      comparison <- tryCatch(triomics_evaluation_compare_metrics(
        mode, truth, prediction, baseline, status,
        training_intercept = training_intercept, declared_levels = levels, unit_ids = unit_ids
      ), error = function(error) NULL)
      if (is.null(comparison)) next
      model_value <- comparison$model[[metric]]
      baseline_value <- comparison$baseline[[metric]]
      if (!is.finite(model_value) || !is.finite(baseline_value)) next
      records[[length(records) + 1L]] <- data.frame(
        integration_id = integration_id, fold_id = fold_id,
        comparator = c("Integration model", "Training-only baseline"),
        metric = metric, value = c(as.numeric(model_value), as.numeric(baseline_value)),
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(records)) return(data.frame())
  values <- do.call(rbind, records)
  groups <- split(values, interaction(values$integration_id, values$comparator, drop = TRUE))
  summaries <- lapply(groups, function(rows) {
    if (length(unique(rows$fold_id)) < 2L) return(NULL)
    data.frame(
      integration_id = rows$integration_id[[1L]], comparator = rows$comparator[[1L]],
      metric = rows$metric[[1L]], mean_value = mean(rows$value),
      lower = min(rows$value), upper = max(rows$value), stringsAsFactors = FALSE
    )
  })
  summaries <- Filter(Negate(is.null), summaries)
  if (!length(summaries)) data.frame() else do.call(rbind, summaries)
}

triomics_figure_suite_figure4 <- function(data, config, loaded, figures_dir) {
  evidence <- loaded$d$inherited_evidence$integration_evidence$integrations %||% list()
  score_rows <- list()
  loading_rows <- list()
  for (item in evidence) {
    if (!is.list(item) || !identical(as.character(item$status %||% ""), "complete")) next
    integration_id <- as.character(item$integration_id %||% "")
    common <- item$common %||% list()
    scores <- triomics_figure_suite_matrix(common$scores)
    if (!is.null(scores) && ncol(scores) >= 2L) {
      frame <- data.frame(
        unit_id = rownames(scores), integration_id = integration_id,
        component_1 = scores[, 1L], component_2 = scores[, 2L], stringsAsFactors = FALSE
      )
      if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
        metadata <- triomics_figure_suite_verified_metadata(config, loaded, frame$unit_id)
        if (identical(metadata$status, "verified")) {
          frame$condition <- as.character(metadata$sample_metadata$condition)
          group_counts <- table(frame$condition)
          if (length(group_counts) >= 2L && all(group_counts >= 2L)) {
            score_rows[[length(score_rows) + 1L]] <- stats::aggregate(
              cbind(component_1, component_2) ~ integration_id + condition, data = frame,
              FUN = mean, na.rm = TRUE
            )
          }
        }
      } else {
        score_rows[[length(score_rows) + 1L]] <- frame
      }
    }
    loadings <- common$loadings
    if (!is.list(loadings) || is.null(names(loadings))) next
    for (block_id in names(loadings)) {
      matrix <- triomics_figure_suite_matrix(loadings[[block_id]])
      if (is.null(matrix)) next
      for (component in colnames(matrix)) {
        values <- matrix[, component]
        take <- utils::head(order(abs(values), decreasing = TRUE, method = "radix"), 5L)
        loading_rows[[length(loading_rows) + 1L]] <- data.frame(
          integration_id = integration_id, block_id = block_id, component_id = component,
          feature_key = rownames(matrix)[take], loading = values[take], stringsAsFactors = FALSE
        )
      }
    }
  }
  pal <- triomics_figure_palette()
  block_pal <- unname(c(pal[["navy"]], pal[["teal"]], pal[["vermilion"]], pal[["amber"]], pal[["plum"]], pal[["sky"]]))
  plots <- list()
  score_mode <- "unavailable"
  if (length(score_rows)) {
    scores <- do.call(rbind, score_rows)
    if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
      score_mode <- "verified_group_means"
      score_plot <- ggplot2::ggplot(scores, ggplot2::aes(x = .data$component_1, y = .data$component_2,
                                                          color = .data$condition)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
        ggplot2::geom_point(size = 3.2, alpha = 0.92) +
        ggplot2::scale_color_manual(values = rep(block_pal, length.out = length(unique(scores$condition)))) +
        ggrepel::geom_label_repel(ggplot2::aes(label = .data$condition), size = 2.8, fill = "white",
                                  label.size = 0.2, max.overlaps = 20, seed = 1, show.legend = FALSE) +
        ggplot2::facet_wrap(~ integration_id, scales = "free") +
        ggplot2::labs(title = "Stage-C integration scores", subtitle = "Verified group means; no sample-level marks",
                      x = "Component 1 score", y = "Component 2 score", color = "Group") + triomics_figure_theme()
    } else {
      score_mode <- "unit_scores_unlabelled"
      score_plot <- ggplot2::ggplot(scores, ggplot2::aes(x = .data$component_1, y = .data$component_2)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.4) +
        ggplot2::geom_point(color = pal[["navy"]], size = 2.4, alpha = 0.85) +
        ggplot2::facet_wrap(~ integration_id, scales = "free") +
        ggplot2::labs(title = "Stage-C integration scores", subtitle = "Native common scores; unit labels omitted",
                      x = "Component 1 score", y = "Component 2 score") + triomics_figure_theme()
    }
    plots[[length(plots) + 1L]] <- score_plot
  }
  variance <- data$integration_variance
  if (is.data.frame(variance) && all(c("integration_id", "block_id", "component_id", "variance_value") %in% names(variance))) {
    variance$variance_value <- suppressWarnings(as.numeric(variance$variance_value))
    variance <- variance[is.finite(variance$variance_value), , drop = FALSE]
    if (nrow(variance)) {
      n_blk <- length(unique(variance$block_id))
      plots[[length(plots) + 1L]] <- ggplot2::ggplot(
        variance, ggplot2::aes(x = .data$component_id, y = .data$variance_value, fill = .data$block_id)
      ) +
        ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.7, alpha = 0.9) +
        ggplot2::geom_text(
          ggplot2::aes(label = scales::percent(.data$variance_value, accuracy = 0.1)),
          position = ggplot2::position_dodge(width = 0.78), vjust = -0.4, size = 2.7, color = "#1e293b"
        ) +
        ggplot2::scale_fill_manual(values = rep(block_pal, length.out = n_blk)) +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                                    expand = ggplot2::expansion(mult = c(0, 0.16))) +
        ggplot2::facet_wrap(~ integration_id, scales = "free_y") +
        ggplot2::labs(title = "Explained variance by block and component", x = "Component",
                      y = "Explained variance (%)", fill = "Block") +
        triomics_figure_theme()
    }
  }
  if (length(loading_rows)) {
    loadings <- do.call(rbind, loading_rows)
    lbl_map <- triomics_figure_feature_labels(unique(loadings$feature_key), loaded = loaded, max_chars = 24L)
    loadings$display_name <- unname(lbl_map[loadings$feature_key])
    loadings$facet_label <- paste0(loadings$block_id, " - ", loadings$component_id)
    if (length(unique(loadings$integration_id)) > 1L) {
      loadings$facet_label <- paste0(loadings$integration_id, ": ", loadings$facet_label)
    }
    loadings <- loadings[order(loadings$facet_label, abs(loadings$loading)), , drop = FALSE]
    loadings$y_key <- paste0(loadings$facet_label, ":::", loadings$display_name)
    loadings$y_key <- factor(loadings$y_key, levels = unique(loadings$y_key))
    y_lookup <- stats::setNames(loadings$display_name, as.character(loadings$y_key))
    loadings$sign_dir <- ifelse(loadings$loading >= 0, "Positive", "Negative")
    plots[[length(plots) + 1L]] <- ggplot2::ggplot(
      loadings, ggplot2::aes(x = .data$y_key, y = .data$loading, fill = .data$sign_dir)
    ) +
      ggplot2::geom_hline(yintercept = 0, color = "#64748b", linewidth = 0.45) +
      ggplot2::geom_col(width = 0.68, alpha = 0.9) +
      ggplot2::scale_x_discrete(labels = function(x) unname(y_lookup[x])) +
      ggplot2::scale_fill_manual(values = c("Positive" = pal[["up"]], "Negative" = pal[["down"]])) +
      ggplot2::coord_flip() +
      ggplot2::facet_wrap(~ facet_label, scales = "free_y", ncol = 3L) +
      ggplot2::labs(title = "Top native loadings", x = NULL, y = "Loading", fill = NULL) +
      triomics_figure_theme()
  }
  nested <- triomics_figure_suite_nested_cv_rows(config, loaded)
  nested_cv_mode <- "unavailable"
  if (is.data.frame(nested) && nrow(nested)) {
    nested_cv_mode <- "observed_outer_fold_ranges"
    plots[[length(plots) + 1L]] <- ggplot2::ggplot(
      nested, ggplot2::aes(x = .data$comparator, y = .data$mean_value, color = .data$comparator)
    ) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$lower, ymax = .data$upper), width = 0.16, linewidth = 0.7) +
      ggplot2::geom_point(size = 3.0) +
      ggplot2::scale_color_manual(values = c("Integration model" = pal[["navy"]], "Training-only baseline" = pal[["slate"]])) +
      ggplot2::facet_wrap(~ integration_id, scales = "free_y") +
      ggplot2::labs(title = "Nested-CV model vs baseline",
                    subtitle = "Observed outer-fold ranges (not confidence intervals; fold training sets overlap)",
                    x = NULL, y = unique(nested$metric)[[1L]], color = NULL) + triomics_figure_theme() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 15, hjust = 1))
  }
  if (!length(plots)) return(triomics_figure_suite_unavailable("No hash-bound Stage-C scores, variance, loadings, or nested evaluation are available."))
  if (length(plots) == 3L) {
    plot <- (plots[[1L]] | plots[[2L]]) / plots[[3L]] +
      patchwork::plot_layout(heights = c(0.95, 1.35)) +
      patchwork::plot_annotation(
        title = "Figure 4. Stage-C Integration and Evaluation",
        tag_levels = "A",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
      )
    fig_height <- 10.5
  } else {
    plot <- patchwork::wrap_plots(plots, ncol = 2L) +
      patchwork::plot_annotation(
        title = "Figure 4. Stage-C Integration and Evaluation",
        tag_levels = "A",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
      )
    fig_height <- max(7, 4.8 * ceiling(length(plots) / 2))
  }
  pdf <- file.path(figures_dir, "fig4-integration.pdf")
  png <- file.path(figures_dir, "fig4-integration.png")
  triomics_figure_save_pair(plot, pdf, png, width = 14, height = fig_height)
  caption <- "Scores, variance, and loadings come from the D hash-bound native integration evidence. Nested-CV fold ranges use only native held-out predictions and are descriptive ranges, not confidence intervals."
  list(
    status = "available", score_mode = score_mode, nested_cv_mode = nested_cv_mode,
    pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-4", "Figure 4. Stage-C integration", caption, png,
                                      "figures/fig4-integration.pdf")
  )
}

triomics_figure_suite_figure7 <- function(data, config, figures_dir) {
  if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
    return(triomics_figure_suite_unavailable(
      "Clinical figures are not released for the approved aggregate audience.",
      "D_FIGURE_CLINICAL_DISCLOSURE_UNAVAILABLE"
    ))
  }
  clinical <- data$extended_sections$clinical
  if (!is.list(clinical) || !as.character(clinical$status %||% "") %in% c("complete", "partial")) {
    return(triomics_figure_suite_unavailable("No reportable clinical objective associations are available."))
  }
  rows <- clinical$tables$associations
  required <- c("objective_id", "endpoint_id", "clinical_variable", "effect", "effect_unit",
                "interval_lower", "interval_upper", "interval_status", "endpoint_lineage_status", "evidence_class")
  if (!is.data.frame(rows) || !all(required %in% names(rows)) || !nrow(rows)) {
    return(triomics_figure_suite_unavailable("The verified clinical association table is empty or incomplete."))
  }
  rows$effect <- suppressWarnings(as.numeric(rows$effect))
  rows$interval_lower <- suppressWarnings(as.numeric(rows$interval_lower))
  rows$interval_upper <- suppressWarnings(as.numeric(rows$interval_upper))
  allowed_classes <- c("producer_qualified_independent_B_association", "descriptive_score_association",
                       "training_outcome_descriptive", "outcome_selected_descriptive")
  keep <- as.character(rows$endpoint_lineage_status) == "saved_C_endpoint_verified" &
    as.character(rows$evidence_class) %in% allowed_classes &
    as.character(rows$interval_status) == "source_reported" &
    is.finite(rows$effect) & is.finite(rows$interval_lower) & is.finite(rows$interval_upper) &
    rows$interval_lower <= rows$interval_upper & !is.na(rows$effect_unit) & nzchar(as.character(rows$effect_unit))
  if ("status" %in% names(rows)) keep <- keep & !as.character(rows$status) %in% c("failed", "not_estimable", "unavailable")
  rows <- rows[keep, , drop = FALSE]
  if (!nrow(rows)) return(triomics_figure_suite_unavailable("No eligible verified clinical endpoints have source-reported intervals."))
  pal <- triomics_figure_palette()
  cls_pal <- unname(c(pal[["navy"]], pal[["teal"]], pal[["amber"]], pal[["plum"]]))
  rows$label <- paste(rows$objective_id, rows$clinical_variable, rows$endpoint_id, sep = " | ")
  rows$label <- factor(rows$label, levels = rev(unique(rows$label)))
  plot <- ggplot2::ggplot(rows, ggplot2::aes(y = .data$label, x = .data$effect,
                                              color = .data$evidence_class)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.45) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$interval_lower, xmax = .data$interval_upper),
                           width = 0.22, linewidth = 0.65, orientation = "y") +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_color_manual(values = rep(cls_pal, length.out = length(unique(rows$evidence_class)))) +
    ggplot2::facet_wrap(~ effect_unit, scales = "free_x") +
    ggplot2::labs(title = "Clinical objective and score associations",
                  subtitle = "Only verified score endpoints with source-reported intervals are shown",
                  x = "Association effect", y = NULL, color = "Evidence class") + triomics_figure_theme()
  plot <- plot + patchwork::plot_annotation(
    title = "Figure 7. Clinical Objective and Score Associations",
    tag_levels = "A",
    theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
  )
  pdf <- file.path(figures_dir, "fig7-clinical-objectives.pdf")
  png <- file.path(figures_dir, "fig7-clinical-objectives.png")
  triomics_figure_save_pair(plot, pdf, png, width = 12, height = max(5, 2.2 + 0.4 * nrow(rows)))
  caption <- "Clinical associations are limited to hash-verified C score endpoints; intervals are taken directly from the report_clinical projection and no participant-level values are plotted."
  list(
    status = "available", association_count = as.integer(nrow(rows)),
    pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-7", "Figure 7. Clinical objectives", caption, png,
                                      "figures/fig7-clinical-objectives.pdf")
  )
}

triomics_render_figure_suite <- function(data, config, loaded, figures_dir) {
  required <- c("ggplot2", "patchwork", "ggrepel", "scales")
  if (!all(vapply(required, requireNamespace, logical(1L), quietly = TRUE))) {
    reason <- "Missing ggplot2, patchwork, ggrepel, or scales."
    unavailable <- triomics_figure_suite_unavailable(reason, "D_FIGURE_PACKAGES_UNAVAILABLE")
    return(list(fig2 = unavailable, fig3 = unavailable, fig4 = unavailable, fig7 = unavailable))
  }
  list(
    fig2 = triomics_figure_suite_figure2(data, figures_dir, loaded = loaded),
    fig3 = triomics_figure_suite_figure3(data, config, loaded, figures_dir),
    fig4 = triomics_figure_suite_figure4(data, config, loaded, figures_dir),
    fig7 = triomics_figure_suite_figure7(data, config, figures_dir)
  )
}
