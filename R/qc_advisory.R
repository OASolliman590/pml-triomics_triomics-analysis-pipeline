triomics_qc_exogenous_pattern <- function() {
  paste0(
    "(?i)(?:^|[_\\-. :])(",
    "contam(?:inant)?|spike|internal_std|qc_std|bsa|trypsin|",
    "krt\\d+|keratin|phthalate|peg\\d*|edta|siloxane|exogenous",
    ")(?:$|[_\\-. ])"
  )
}

triomics_qc_excluded_metadata_cols <- function(config) {
  reserved <- c("sample_id", "subject_id", "visit_id", "sample_role", "time", "time_unit",
                "condition", "group", "outcome", "response", "status", "label", "phenotype")
  analyses <- if (is.list(config) && is.list(config$analyses)) config$analyses else list()
  for (an in analyses) {
    if (!is.list(an)) next
    if (is.list(an$design)) {
      reserved <- c(
        reserved, an$design$condition, an$design$subject_id,
        an$design$visit_column, an$design$between_group,
        an$design$time_column, an$design$covariates
      )
    }
    if (is.list(an$integration)) {
      for (integ in an$integration) {
        if (!is.list(integ)) next
        reserved <- c(reserved, integ$outcome)
        if (is.list(integ$evaluation)) {
          reserved <- c(reserved, integ$evaluation$stratification)
        }
      }
    }
    reserved <- c(reserved, an$response_ref, an$endpoint_ref)
  }
  objectives <- if (is.list(config) && is.list(config$clinical) && is.list(config$clinical$objectives)) {
    config$clinical$objectives
  } else list()
  for (obj in objectives) {
    if (!is.list(obj)) next
    reserved <- c(reserved, obj$response_ref, obj$endpoint_ref, obj$predictor_ref, obj$modifier_ref)
  }
  out <- unique(tolower(as.character(unlist(reserved, use.names = FALSE))))
  out[!is.na(out) & nzchar(out)]
}

triomics_qc_pick_metadata_column <- function(sample_df, candidates, excluded_cols, numeric_only = FALSE) {
  if (!is.data.frame(sample_df) || !nrow(sample_df)) return(NULL)
  nms <- names(sample_df)
  lower_nms <- tolower(nms)
  for (cand in candidates) {
    idx <- which(lower_nms == tolower(cand))
    if (length(idx) == 1L) {
      col <- nms[[idx]]
      if (tolower(col) %in% excluded_cols) next
      vals <- sample_df[[col]]
      if (isTRUE(numeric_only)) {
        num <- suppressWarnings(as.numeric(as.character(vals)))
        if (sum(is.finite(num)) >= 3L && length(unique(num[is.finite(num)])) >= 3L) {
          return(list(name = col, values = num))
        }
      } else {
        chr <- trimws(as.character(vals))
        chr[is.na(vals)] <- ""
        non_empty <- chr[nzchar(chr)]
        if (length(unique(non_empty)) >= 2L && length(non_empty) >= 3L) {
          return(list(name = col, values = chr))
        }
      }
    }
  }
  NULL
}

triomics_qc_safe_cor_p <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3L || length(unique(x[ok])) < 2L || length(unique(y[ok])) < 2L) {
    return(list(rho = NA_real_, p_value = NA_real_, slope = NA_real_))
  }
  ct <- suppressWarnings(stats::cor.test(x[ok], y[ok], method = "spearman", exact = FALSE))
  fit <- tryCatch(stats::lm(y[ok] ~ x[ok]), error = function(e) NULL)
  slope <- if (!is.null(fit) && length(stats::coef(fit)) >= 2L) unname(stats::coef(fit)[[2L]]) else NA_real_
  list(
    rho = unname(as.numeric(ct$estimate)),
    p_value = unname(as.numeric(ct$p.value)),
    slope = if (is.finite(slope)) unname(as.numeric(slope)) else NA_real_
  )
}

triomics_qc_batch_p <- function(values, batches) {
  ok <- is.finite(values) & nzchar(batches)
  if (sum(ok) < 3L) return(NA_real_)
  grp <- factor(batches[ok])
  if (nlevels(grp) < 2L || all(table(grp) < 1L)) return(NA_real_)
  if (length(unique(values[ok])) < 2L) return(1.0)
  kw <- tryCatch(stats::kruskal.test(values[ok] ~ grp), error = function(e) NULL)
  if (is.null(kw) || !is.finite(kw$p.value)) NA_real_ else unname(as.numeric(kw$p.value))
}

triomics_qc_block_summary <- function(block_id, assay, mask, feat_rows, sample_df,
                                      excluded_cols, training_unit_ids = NULL) {
  sample_ids <- colnames(assay)
  n_features <- nrow(assay)
  n_samples <- ncol(assay)
  assay_num <- matrix(as.numeric(assay), nrow = n_features, ncol = n_samples, dimnames = dimnames(assay))
  mask_chr <- matrix(as.character(mask), nrow = n_features, ncol = n_samples, dimnames = dimnames(assay))

  if (!is.null(training_unit_ids)) {
    if (!is.character(training_unit_ids) || !length(training_unit_ids)) {
      triomics_abort(
        "A_STATE_PARTIAL",
        "Declared training_unit_ids must be a non-empty character vector matching block samples.",
        key = "training_unit_ids", module = "qc_advisory", stage = "A",
        remediation = "Provide valid training sample IDs or omit training_unit_ids."
      )
    }
    fit_cols <- intersect(as.character(training_unit_ids), sample_ids)
    if (!length(fit_cols)) {
      triomics_abort(
        "A_STATE_PARTIAL",
        "Declared training_unit_ids have zero overlap with block sample_ids.",
        key = "training_unit_ids", module = "qc_advisory", stage = "A",
        remediation = "Pass training sample IDs belonging to the block instead of falling back to all samples."
      )
    }
    fit_scope <- "training_unit_ids"
  } else {
    fit_cols <- sample_ids
    fit_scope <- "stage_a_all_samples"
  }

  # Per-sample missingness & zero rates (outcome-blind)
  missing_rate <- numeric(n_samples)
  zero_rate <- numeric(n_samples)
  n_obs <- integer(n_samples)
  n_mis <- integer(n_samples)
  n_imp <- integer(n_samples)
  for (j in seq_len(n_samples)) {
    m_j <- mask_chr[, j]
    v_j <- assay_num[, j]
    is_mis <- (m_j == "known_missing") | !is.finite(v_j)
    is_obs <- m_j == "known_observed" & is.finite(v_j)
    is_imp <- m_j == "known_imputed" & is.finite(v_j)
    n_mis[[j]] <- sum(is_mis)
    n_obs[[j]] <- sum(is_obs)
    n_imp[[j]] <- sum(is_imp)
    missing_rate[[j]] <- if (n_features > 0L) n_mis[[j]] / n_features else NA_real_
    denom <- sum(is.finite(v_j))
    zero_rate[[j]] <- if (denom > 0L) sum(is.finite(v_j) & v_j == 0) / denom else NA_real_
  }

  # Mean-fill NAs from fit_cols ONLY for outcome-blind exploratory PCA visualization & leverage
  pca_mat <- assay_num
  keep_feat <- logical(n_features)
  train_means <- numeric(n_features)
  train_sds <- numeric(n_features)
  for (i in seq_len(n_features)) {
    t_vals <- pca_mat[i, fit_cols]
    t_fin <- t_vals[is.finite(t_vals)]
    if (!length(t_fin)) next
    mu <- mean(t_fin)
    train_means[[i]] <- mu
    pca_mat[i, !is.finite(pca_mat[i, ])] <- mu
    sd_val <- if (length(t_fin) >= 2L) stats::sd(pca_mat[i, fit_cols]) else 0
    if (is.finite(sd_val) && sd_val > 1e-12) {
      train_sds[[i]] <- sd_val
      keep_feat[[i]] <- TRUE
    }
  }

  pc1 <- rep(NA_real_, n_samples)
  pc2 <- rep(NA_real_, n_samples)
  pc3 <- rep(NA_real_, n_samples)
  lev_stat <- rep(NA_real_, n_samples)
  lev_p <- rep(NA_real_, n_samples)
  outlier_flag <- rep(FALSE, n_samples)
  var_exp <- c(pc1 = NA_real_, pc2 = NA_real_, pc3 = NA_real_)
  n_pcs_used <- 0L
  crit_999 <- NA_real_

  if (length(fit_cols) >= 3L && sum(keep_feat) >= 2L) {
    fit_x <- t(pca_mat[keep_feat, fit_cols, drop = FALSE])
    all_x <- t(pca_mat[keep_feat, , drop = FALSE])
    mu_vec <- train_means[keep_feat]
    sd_vec <- train_sds[keep_feat]
    fit_scaled <- sweep(sweep(fit_x, 2L, mu_vec, "-"), 2L, sd_vec, "/")
    all_scaled <- sweep(sweep(all_x, 2L, mu_vec, "-"), 2L, sd_vec, "/")
    pr <- tryCatch(stats::prcomp(fit_scaled, center = FALSE, scale. = FALSE), error = function(e) NULL)
    if (!is.null(pr) && length(pr$sdev) >= 1L) {
      eigs <- pr$sdev^2
      tot_var <- sum(eigs)
      if (tot_var > 0) {
        if (length(eigs) >= 1L) var_exp[["pc1"]] <- unname(eigs[[1L]] / tot_var)
        if (length(eigs) >= 2L) var_exp[["pc2"]] <- unname(eigs[[2L]] / tot_var)
        if (length(eigs) >= 3L) var_exp[["pc3"]] <- unname(eigs[[3L]] / tot_var)
      }
      proj <- all_scaled %*% pr$rotation
      if (ncol(proj) >= 1L) pc1 <- unname(as.numeric(proj[, 1L]))
      if (ncol(proj) >= 2L) pc2 <- unname(as.numeric(proj[, 2L]))
      if (ncol(proj) >= 3L) pc3 <- unname(as.numeric(proj[, 3L]))

      # Chi-square leverage over retained PCs (up to PC3) fit strictly on training samples
      use_pcs <- which(eigs[seq_len(min(3L, length(eigs)))] > 1e-12)
      n_pcs_used <- length(use_pcs)
      if (n_pcs_used >= 1L) {
        crit_999 <- stats::qchisq(0.999, df = n_pcs_used)
        for (j in seq_len(n_samples)) {
          sc <- proj[j, use_pcs]
          d2 <- sum((sc^2) / eigs[use_pcs])
          lev_stat[[j]] <- unname(as.numeric(d2))
          pv <- stats::pchisq(d2, df = n_pcs_used, lower.tail = FALSE)
          lev_p[[j]] <- unname(as.numeric(pv))
          outlier_flag[[j]] <- is.finite(pv) && pv < 0.001
        }
      }
    }
  }

  # Outcome-blind run-order & batch drift checks
  sample_meta <- if (is.data.frame(sample_df) && "sample_id" %in% names(sample_df)) {
    sample_df[match(sample_ids, as.character(sample_df$sample_id)), , drop = FALSE]
  } else NULL
  ro_info <- triomics_qc_pick_metadata_column(
    sample_meta, c("run_order", "injection_order", "acquisition_order", "run_idx", "order"),
    excluded_cols, numeric_only = TRUE
  )
  batch_info <- triomics_qc_pick_metadata_column(
    sample_meta, c("batch", "plate", "instrument_batch", "assay_batch", "run_batch"),
    excluded_cols, numeric_only = FALSE
  )

  run_order_drift <- if (!is.null(ro_info)) {
    miss_cor <- triomics_qc_safe_cor_p(ro_info$values, missing_rate)
    zero_cor <- triomics_qc_safe_cor_p(ro_info$values, zero_rate)
    pc1_cor <- triomics_qc_safe_cor_p(ro_info$values, pc1)
    pc2_cor <- triomics_qc_safe_cor_p(ro_info$values, pc2)
    pc3_cor <- triomics_qc_safe_cor_p(ro_info$values, pc3)
    pvals <- c(miss_cor$p_value, zero_cor$p_value, pc1_cor$p_value, pc2_cor$p_value, pc3_cor$p_value)
    pvals <- pvals[is.finite(pvals)]
    list(
      column = ro_info$name,
      missingness_spearman_rho = miss_cor$rho,
      missingness_p_value = miss_cor$p_value,
      missingness_slope = miss_cor$slope,
      zero_rate_spearman_rho = zero_cor$rho,
      zero_rate_p_value = zero_cor$p_value,
      pc1_spearman_rho = pc1_cor$rho,
      pc1_p_value = pc1_cor$p_value,
      pc2_p_value = pc2_cor$p_value,
      pc3_p_value = pc3_cor$p_value,
      drift_flag = length(pvals) > 0L && any(pvals < 0.05)
    )
  } else {
    list(column = NULL, drift_flag = FALSE)
  }

  batch_drift <- if (!is.null(batch_info)) {
    p_miss <- triomics_qc_batch_p(missing_rate, batch_info$values)
    p_zero <- triomics_qc_batch_p(zero_rate, batch_info$values)
    p_pc1 <- triomics_qc_batch_p(pc1, batch_info$values)
    p_pc2 <- triomics_qc_batch_p(pc2, batch_info$values)
    p_pc3 <- triomics_qc_batch_p(pc3, batch_info$values)
    pvals <- c(p_miss, p_zero, p_pc1, p_pc2, p_pc3)
    pvals <- pvals[is.finite(pvals)]
    list(
      column = batch_info$name,
      levels = as.list(sort(unique(batch_info$values[nzchar(batch_info$values)]))),
      missingness_p_value = p_miss,
      zero_rate_p_value = p_zero,
      pc1_p_value = p_pc1,
      pc2_p_value = p_pc2,
      pc3_p_value = p_pc3,
      batch_flag = length(pvals) > 0L && any(pvals < 0.05)
    )
  } else {
    list(column = NULL, batch_flag = FALSE)
  }

  # Advisory exogenous / contaminant / extreme-missingness feature flags (never drops features)
  exo_rx <- triomics_qc_exogenous_pattern()
  exo_flags <- list()
  feat_lookup <- if (is.data.frame(feat_rows) && all(c("feature_key", "original_id") %in% names(feat_rows))) {
    stats::setNames(as.character(feat_rows$original_id), as.character(feat_rows$feature_key))
  } else NULL
  if (n_features > 0L) {
    for (i in seq_len(n_features)) {
      fk <- rownames(assay_num)[[i]]
      cand_orig <- if (!is.null(feat_lookup) && fk %in% names(feat_lookup)) feat_lookup[[fk]] else NA_character_
      orig_id <- if (length(cand_orig) == 1L && !is.na(cand_orig) && nzchar(cand_orig)) cand_orig else fk
      reasons <- character()
      if (grepl(exo_rx, orig_id, perl = TRUE) || grepl(exo_rx, fk, perl = TRUE)) {
        reasons <- c(reasons, "exogenous_identifier_pattern")
      }
      f_miss <- sum((mask_chr[i, ] == "known_missing") | !is.finite(assay_num[i, ])) / max(1L, n_samples)
      if (f_miss >= 0.8) {
        reasons <- c(reasons, "extreme_missingness")
      }
      if (length(reasons)) {
        exo_flags[[length(exo_flags) + 1L]] <- list(
          feature_key = fk,
          original_id = orig_id,
          reasons = as.list(reasons),
          missing_rate = unname(f_miss),
          advisory_only = TRUE
        )
      }
    }
  }

  samples_out <- lapply(seq_len(n_samples), function(j) {
    list(
      sample_id = sample_ids[[j]],
      is_training = sample_ids[[j]] %in% fit_cols,
      run_order = if (!is.null(ro_info)) unname(ro_info$values[[j]]) else NULL,
      batch = if (!is.null(batch_info) && nzchar(batch_info$values[[j]])) batch_info$values[[j]] else NULL,
      pc1 = pc1[[j]],
      pc2 = pc2[[j]],
      pc3 = pc3[[j]],
      leverage_stat = lev_stat[[j]],
      leverage_p_value = lev_p[[j]],
      outlier_flag = isTRUE(outlier_flag[[j]]),
      missing_rate = missing_rate[[j]],
      zero_rate = zero_rate[[j]],
      n_observed = as.integer(n_obs[[j]]),
      n_missing = as.integer(n_mis[[j]]),
      n_imputed = as.integer(n_imp[[j]])
    )
  })

  list(
    block_id = block_id,
    n_features = as.integer(n_features),
    n_samples = as.integer(n_samples),
    outcome_blind = TRUE,
    pca = list(
      fit_scope = fit_scope,
      fit_sample_ids = as.list(fit_cols),
      n_features_used = as.integer(sum(keep_feat)),
      n_pcs_used = as.integer(n_pcs_used),
      leverage_threshold_p = 0.001,
      leverage_crit_chisq = crit_999,
      variance_explained = as.list(var_exp),
      n_outliers = as.integer(sum(outlier_flag))
    ),
    samples = samples_out,
    run_order_drift = run_order_drift,
    batch_drift = batch_drift,
    exogenous_features = exo_flags,
    n_exogenous_flags = as.integer(length(exo_flags))
  )
}

triomics_compute_advisory_qc <- function(ingested, config = NULL, training_unit_ids = NULL) {
  excluded_cols <- triomics_qc_excluded_metadata_cols(config)
  sample_df <- if (is.data.frame(ingested$sample_metadata) && nrow(ingested$sample_metadata)) {
    ingested$sample_metadata
  } else {
    ingested$sample_registry
  }
  feat_reg <- ingested$feature_registry
  blocks <- list()
  for (bid in names(ingested$assays)) {
    f_sub <- if (is.data.frame(feat_reg) && "block_id" %in% names(feat_reg)) {
      feat_reg[feat_reg$block_id == bid, , drop = FALSE]
    } else NULL
    blocks[[bid]] <- triomics_qc_block_summary(
      block_id = bid,
      assay = ingested$assays[[bid]],
      mask = ingested$original_masks[[bid]],
      feat_rows = f_sub,
      sample_df = sample_df,
      excluded_cols = excluded_cols,
      training_unit_ids = training_unit_ids
    )
  }
  list(
    schema_version = "2.0",
    artifact_type = "advisory_pre_model_qc",
    study_id = as.character(ingested$study_id),
    outcome_blind = TRUE,
    advisory_only = TRUE,
    blocks = blocks
  )
}

triomics_write_advisory_qc_artifact <- function(ingested, config, config_sha, output,
                                                run_id = "stage-a", privacy_class = "sensitive",
                                                producer_commit = NULL, training_unit_ids = NULL) {
  qc_obj <- triomics_compute_advisory_qc(ingested, config, training_unit_ids = training_unit_ids)
  payload_path <- file.path(output, "A", "qc-summary.json")
  triomics_write_json_atomic(qc_obj, payload_path)
  inputs <- lapply(ingested$source_manifests, function(item) {
    list(artifact_id = item$source_id, sha256 = item$sha256)
  })
  envelope <- triomics_artifact_envelope(
    artifact_type = "advisory_pre_model_qc",
    artifact_id = "advisory-qc-summary",
    study_id = ingested$study_id,
    run_id = run_id,
    status = "complete",
    config_sha256 = config_sha,
    payload = payload_path,
    producer_commit = producer_commit %||% triomics_source_revision(),
    inputs = inputs,
    reason_codes = character(),
    privacy_class = privacy_class
  )
  triomics_write_envelope(envelope, file.path(output, "A", "qc-summary.envelope.json"))
  qc_obj
}
