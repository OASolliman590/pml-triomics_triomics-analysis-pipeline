triomics_exported_feature_pca <- function(config, analysis, request, ingested, block_ids) {
  if (!is.list(config) || !is.list(analysis) || !is.list(request) ||
      !is.list(ingested) || !is.character(block_ids) || length(block_ids) < 2L ||
      anyNA(block_ids) || any(!nzchar(trimws(block_ids))) || anyDuplicated(block_ids)) {
    return(FALSE)
  }

  statistics <- analysis$statistics
  integration_requests <- analysis$integration
  clinical <- config$clinical
  annotation <- config$annotation
  targets <- config$target_investigation
  selection <- request$selection
  evaluation <- request$evaluation
  if (!is.list(statistics) || !identical(statistics$selection_validity, "descriptive_only") ||
      !is.list(integration_requests) || length(integration_requests) != 1L ||
      !identical(integration_requests[[1L]], request) ||
      !is.list(clinical) || !identical(clinical$enabled, FALSE) ||
      !is.list(clinical$objectives) || length(clinical$objectives) != 0L ||
      !is.list(annotation) || !is.list(annotation$requests) || length(annotation$requests) != 0L ||
      !is.list(targets) || !identical(targets$enabled, FALSE) ||
      !is.list(targets$targets) || length(targets$targets) != 0L ||
      !is.null(config$clinical_prediction) ||
      !identical(request$method, "concat_pca") || !is.null(request$outcome) ||
      !is.list(selection) || !identical(selection$method, "none") ||
      !is.null(selection$value) || length(request$keepX %||% list()) != 0L ||
      !is.null(request$keepY) || !is.null(request$design_matrix) ||
      !is.null(request$tuning_grid_ref) || !is.null(request$prediction_rule) ||
      !is.list(evaluation) || !identical(evaluation$mode, "exploratory")) {
    return(FALSE)
  }

  source_selection <- ingested$selection
  if (!is.data.frame(source_selection) ||
      !all(c("block_id", "selection_history") %in% names(source_selection)) ||
      anyDuplicated(source_selection$block_id)) {
    return(FALSE)
  }
  history_rows <- match(block_ids, as.character(source_selection$block_id))
  if (anyNA(history_rows)) return(FALSE)
  histories <- as.character(source_selection$selection_history[history_rows])
  allowed_histories <- c("full_unselected", "prespecified_panel", "outcome_selected", "unknown")
  if (anyNA(histories) || any(!histories %in% allowed_histories) ||
      !any(histories == "unknown") || any(histories == "outcome_selected")) {
    return(FALSE)
  }
  TRUE
}
