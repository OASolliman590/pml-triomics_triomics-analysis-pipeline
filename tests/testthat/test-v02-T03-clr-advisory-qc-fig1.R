testthat::test_that("T03 shared fold-safe CLR works across proteomics, metabolomics, and lipidomics without leakage", {
  triomics_reset_profiles()
  triomics_register_proteomics_profile()
  triomics_register_metabolomics_profile()
  triomics_register_lipidomics_profile()

  make_study <- function(mat, mask = NULL, block_id = "blk") {
    if (is.null(mask)) {
      mask <- matrix("known_observed", nrow(mat), ncol(mat), dimnames = dimnames(mat))
    }
    n <- nrow(mat)
    sids <- colnames(mat)
    raw <- list(
      study_id = "t03_clr_study",
      sample_registry = data.frame(
        sample_id = sids, sample_role = rep("undeclared", length(sids)), stringsAsFactors = FALSE
      ),
      feature_registry = data.frame(
        study_id = rep("t03_clr_study", n), block_id = rep(block_id, n),
        feature_key = rownames(mat), original_id = rownames(mat),
        id_namespace = rep("synthetic", n), source_id = rep(block_id, n),
        source_row = as.character(seq_len(n)), measured_or_derived = rep("measured", n),
        quantity = rep("intensity", n), scale = rep("linear", n),
        units = rep("synthetic_arbitrary_units", n), structural_resolution = rep("protein", n),
        alias_refs = rep("", n), parent_refs = rep("", n), annotation_route = rep("none", n),
        stringsAsFactors = FALSE
      ),
      sample_maps = stats::setNames(list(data.frame(
        block_id = rep(block_id, length(sids)), assay_column = sids,
        sample_id = sids, source_column = sids, stringsAsFactors = FALSE
      )), block_id),
      assays = stats::setNames(list(mat), block_id),
      original_masks = stats::setNames(list(mask), block_id),
      availability = data.frame(
        study_id = "t03_clr_study", block_id = block_id, sample_id = sids,
        presence = "present", cell_imputation_eligible = FALSE, stringsAsFactors = FALSE
      ),
      source_manifests = list(), selection = data.frame(), column_accounting = data.frame(),
      clinical_observations = list(), upstream_steps = stats::setNames(list(character()), block_id)
    )
    triomics_assemble_study(raw, display_names = stats::setNames(block_id, block_id))
  }

  clr_ops <- function(log_base = 2, zero_policy = "error", zero_value = NULL,
                      reference_set = NULL, reference_features = NULL, normalise = "none") {
    list(
      list(stage = "validate", method = "identity"),
      list(stage = "filter", method = "none", min_observed = NULL, prevalence = NULL),
      list(stage = "derive", method = "none"),
      list(stage = "transform", method = "clr", zero_policy = zero_policy, zero_value = zero_value,
           reference_set = reference_set, reference_features = reference_features, log_base = log_base),
      list(stage = "normalise", method = normalise, reference = "none"),
      list(stage = "impute", method = "none")
    )
  }

  # Training has min positive observed = 4 -> half_min = 2.0 (ignore held-out tiny value 0.001 & imputed 0.01)
  mat_train <- matrix(c(4, 16, 8, 8), nrow = 2L, ncol = 2L,
                      dimnames = list(c("F1", "F2"), c("T1", "T2")))
  mat_train_zero <- matrix(c(4, 16, 0, 16), nrow = 2L, ncol = 2L,
                           dimnames = list(c("F1", "F2"), c("T1", "T2")))
  mat_holdout <- matrix(c(0, 8, 0.001, 4), nrow = 2L, ncol = 2L,
                        dimnames = list(c("F1", "F2"), c("H1", "H2")))
  # Inject an imputed tiny cell into training that must NOT leak into known_observed half-min
  mat_imp <- matrix(c(4, 16, 0.01, 8), nrow = 2L, ncol = 2L,
                    dimnames = list(c("F1", "F2"), c("T1", "T2")))
  mask_imp <- matrix(c("known_observed", "known_observed", "known_imputed", "known_observed"),
                     nrow = 2L, ncol = 2L, dimnames = dimnames(mat_imp))

  for (prof in c("proteomics", "metabolomics", "lipidomics")) {
    # 1. Basic clr_log2 and clr_ln without zeros
    sdir <- tempfile(paste0("t03-state-", prof, "-"))
    dir.create(sdir)
    on.exit(unlink(sdir, recursive = TRUE, force = TRUE), add = TRUE)
    ops_log2 <- clr_ops(2, "error", reference_set = "all_retained")
    fit_log2 <- prepare_fit(
      make_study(mat_train, block_id = prof),
      list(preparation_context_id = paste0("ctx-", prof), training_unit_ids = c("T1", "T2"),
           seed = 1L, state_dir = sdir,
           blocks = list(list(block_id = prof, profile_id = prof, operations = ops_log2)))
    )
    a_log2 <- SummarizedExperiment::assay(fit_log2$experiments[[prof]], "analysis")
    testthat::expect_equal(unname(a_log2[, "T1"]), c(-1, 1), tolerance = 1e-8)

    se <- fit_log2$experiments[[prof]]
    code <- function(expr) tryCatch({ force(expr); NULL }, triomics_error = function(e) e$code)
    log_op <- list(operation = list(method = "log2", defer_until_pqn = TRUE))
    testthat::expect_identical(code(triomics_metabolomics_transform(se, log_op)), "A_SCALE_DOUBLE_LOG")
    log_input <- triomics_set_triomics(se, utils::modifyList(triomics_meta(se), list(scale = "log2")))
    testthat::expect_identical(code(triomics_shared_transform(log_input,
      list(operation = ops_log2[[4L]]))), "A_SCALE_DOUBLE_LOG")
    testthat::expect_identical(code(triomics_metabolomics_transform(se,
      list(operation = list(method = "clr", defer_until_pqn = TRUE)))), "A_SCALE_INPUT")
    for (value in list(NULL, 0, -1)) {
      ops <- clr_ops(2, "declared_replacement", value, reference_set = "all_retained")
      testthat::expect_identical(code(prepare_fit(make_study(mat_train, block_id = prof),
        list(preparation_context_id = "bad_zero", training_unit_ids = c("T1", "T2"),
             seed = 1L, state_dir = sdir, blocks = list(list(block_id = prof, profile_id = prof,
                                                             operations = ops))))), "A_SCALE_ZERO")
    }
    ops_ln <- clr_ops(exp(1), "error", reference_set = "all_retained")
    fit_ln <- prepare_fit(
      make_study(mat_train, block_id = prof),
      list(preparation_context_id = paste0("ctx-ln-", prof), training_unit_ids = c("T1", "T2"),
           seed = 1L, state_dir = sdir,
           blocks = list(list(block_id = prof, profile_id = prof, operations = ops_ln)))
    )
    a_ln <- SummarizedExperiment::assay(fit_ln$experiments[[prof]], "analysis")
    testthat::expect_equal(unname(a_ln[, "T1"]), c(-log(2), log(2)), tolerance = 1e-8)

    # 2. zero_policy = "error" fails closed on zero
    err_zero <- tryCatch(
      prepare_fit(
        make_study(mat_train_zero, block_id = prof),
        list(preparation_context_id = paste0("ctx-err-", prof), training_unit_ids = c("T1", "T2"),
             seed = 1L, state_dir = sdir,
             blocks = list(list(block_id = prof, profile_id = prof, operations = ops_log2)))
      ),
      triomics_error = identity
    )
    testthat::expect_s3_class(err_zero, "triomics_error")
    testthat::expect_identical(err_zero$code, "A_SCALE_ZERO")

    # 3. zero_policy = "training_half_min" ignores imputed cell (0.01) -> uses 0.5 * 4 = 2.0 and freezes for apply!
    ops_hm <- clr_ops(2, "training_half_min", reference_set = "all_retained")
    fit_hm <- prepare_fit(
      make_study(mat_imp, mask_imp, block_id = prof),
      list(preparation_context_id = paste0("ctx-hm-", prof), training_unit_ids = c("T1", "T2"),
           seed = 1L, state_dir = sdir,
           blocks = list(list(block_id = prof, profile_id = prof, operations = ops_hm)))
    )
    applied_hm <- prepare_apply(
      make_study(mat_holdout, block_id = prof),
      list(preparation_context_id = paste0("ctx-hm-", prof), training_unit_ids = NULL,
           seed = 1L, state_dir = sdir,
           blocks = list(list(block_id = prof, profile_id = prof, operations = ops_hm))),
      fit_hm$state_refs
    )
    h_assay <- SummarizedExperiment::assay(applied_hm$experiments[[prof]], "analysis")
    # H1 has (0, 8): 0 replaced with frozen 2.0 -> log2(2/8)/2 = -1, +1
    testthat::expect_equal(unname(h_assay[, "H1"]), c(-1, 1), tolerance = 1e-8)
  }

  # Combining clr + vsn (double log) fails closed
  err_vsn <- tryCatch(
    prepare_fit(
      make_study(mat_train, block_id = "proteomics"),
      list(preparation_context_id = "ctx-vsn", training_unit_ids = c("T1", "T2"),
           seed = 1L, state_dir = tempfile("t03-vsn-"),
           blocks = list(list(block_id = "proteomics", profile_id = "proteomics",
                              operations = clr_ops(2, "error", normalise = "vsn"))))
    ),
    triomics_error = identity
  )
  testthat::expect_s3_class(err_vsn, "triomics_error")
  testthat::expect_identical(err_vsn$code, "A_SCALE_DOUBLE_LOG")

  # Schema accepts training_half_min and clr for proteomics
  tmp_root <- tempfile("t03-schema-")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines(c("sample_id\tsubject_id\tgroup", "S1\tSUB1\tcontrol", "S2\tSUB2\tcase"), file.path(tmp_root, "meta.tsv"))
  writeLines(c("feature_id\tS1\tS2", "F1\t4\t8", "F2\t16\t8"), file.path(tmp_root, "prot.tsv"))
  cfg_path <- file.path(tmp_root, "cfg.yaml")
  yaml::write_yaml(list(
    schema_version = "2.0", study_id = "t03_schema_clr", data_class = "synthetic",
    sources = list(
      list(source_id = "sample_metadata", file = "meta.tsv", format = "tsv",
           role = "sample_metadata", selection_history = "full_unselected", selection_evidence = "Fixture."),
      list(source_id = "prot", file = "prot.tsv", format = "tsv",
           role = "measurement_matrix", selection_history = "full_unselected", selection_evidence = "Fixture.")
    ),
    metadata = list(file = "meta.tsv", sample_id = "sample_id", subject_id = "subject_id",
                    column_types = list(sample_id = "string", subject_id = "string", group = "factor"),
                    factor_levels = list(group = list("control", "case"))),
    blocks = list(list(
      block_id = "prot", name = "Proteomics", profile = "proteomics", profile_spec_ref = NULL,
      file = "prot.tsv", feature_id_column = "feature_id", id_namespace = "synthetic",
      feature_metadata = NULL, source_refs = list("prot"), sample_map = NULL, cell_mask = NULL,
      missing_tokens = list("NA", ""),
      measurement = list(quantity = "intensity", scale = "linear", units = "u", acquisition = "Fixture.",
                         missingness_assumption = "unknown", missingness_evidence = "Fixture.",
                         upstream_steps = list(), original_mask_status = "known", denominator_ref = NULL),
      preprocessing = list(
        context_id = "ctx",
        filter = list(prevalence = 0.5, min_observed = 1L, scope = "global", stratum = NULL, selection_justification = "Fixture."),
        transform = list(method = "clr", zero_policy = "training_half_min", zero_value = NULL,
                         reference_set = "all_retained", log_base = 2L),
        normalisation = list(method = "none", reference = "none", reference_file = NULL,
                             metadata_column = NULL, standards_map = NULL, qualification_ref = NULL),
        imputation = list(method = "none", tail_probability = NULL, scale_multiplier = NULL,
                          k = NULL, trees = NULL, qualification_ref = NULL),
        derive = list()
      ),
      annotation_route = "none"
    )),
    analyses = list(list(
      analysis_id = "t03_an", block_ids = list("prot"), preparation_context_id = "ctx",
      design = list(kind = "independent", condition = "group", condition_type = "factor",
                    subject_id = NULL, repeated = FALSE, representation = "levels",
                    reference_level = "control", target_level = "case", between_group = NULL,
                    visit_column = NULL, reference_visit = NULL, target_visit = NULL,
                    covariates = list(), missing_visits = "error", time_column = NULL,
                    time_unit = NULL, time_origin = NULL, spline_knots = list(),
                    spline_boundary = list(), residual_contract_ref = NULL),
      statistics = list(method = "limma",
                        contrasts = list(list(contrast_id = "c", weights = list(condition.control = -1, condition.case = 1),
                                              interpretation = "Fixture.")),
                        trend = FALSE, robust = FALSE, q_threshold = 0.05, effect_threshold = 0.5,
                        effect_unit = "clr_difference", family_scope = "one_scalar_contrast_all_retained_features",
                        selection_validity = "qualified", selection_justification = "All.",
                        dependence_justification = "Indep.", rank_sensitivity = FALSE, count_metadata = NULL, fallback = "none"),
      integration = list(), completeness = "strict"
    )),
    clinical = list(enabled = FALSE, dictionary_file = NULL, observations_file = NULL, links_file = NULL,
                    objectives = list()),
    annotation = list(resources = list(), requests = list()),
    target_investigation = list(enabled = FALSE, mode = "assess", targets = list(), drug_ref = NULL,
                                context_ref = NULL, universe_ref = NULL, external_evidence_file = NULL,
                                mechanism_file = NULL, protocol_ref = NULL, quantitative_method_ref = NULL,
                                required = FALSE),
    execution = list(seed = 1L, network_policy = "offline", workers = 1L, cpu_limit = 1L,
                     memory_gib = 1L, max_fits = 10L, audience = "private_research", disclosure_policy_ref = NULL)
  ), cfg_path)
  cfg_read <- triomics_read_config(cfg_path)
  for (profile in c("proteomics", "metabolomics")) {
    for (base in c(2, exp(1))) {
      block <- cfg_read$blocks[[1L]]
      block$profile <- profile
      block$preprocessing$transform$log_base <- base
      operations <- triomics_c02_block_operations(block)
      testthat::expect_identical(operations[[4L]]$method, "clr")
      testthat::expect_equal(operations[[4L]]$log_base, base)
      testthat::expect_identical(operations[[4L]]$reference_set, "all_retained")
    }
  }
  testthat::expect_identical(cfg_read$blocks[[1L]]$preprocessing$transform$zero_policy, "training_half_min")
})

testthat::test_that("T03 Stage A emits outcome-blind A/qc-summary.json and Figure 1 renders in report assets", {
  root <- tempfile("t03-qc-fig1-")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  samples <- sprintf("S%02d", 1:10)
  meta <- data.frame(
    sample_id = samples,
    subject_id = sprintf("SUBJ%02d", 1:10),
    group = c(rep("control", 5L), rep("case", 5L)),
    run_order = 1:10,
    batch = c(rep("B1", 5L), rep("B2", 5L)),
    stringsAsFactors = FALSE
  )
  meta_path <- file.path(root, "metadata.tsv")
  meta_perm_path <- file.path(root, "metadata_perm.tsv")
  write.table(meta, meta_path, sep = "\t", quote = FALSE, row.names = FALSE)
  meta_perm <- meta
  meta_perm$group <- rev(meta_perm$group)
  write.table(meta_perm, meta_perm_path, sep = "\t", quote = FALSE, row.names = FALSE)

  # Build matrix with strong batch effect + increasing missingness with run_order + S10 leverage outlier + CONTAM_KRT19
  set.seed(42)
  feat_ids <- c(paste0("P_", 1:8), "CONTAM_KRT19")
  mat <- matrix(rnorm(9L * 10L, mean = 10, sd = 0.25), nrow = 9L, ncol = 10L,
                dimnames = list(feat_ids, samples))
  mat[1:4, 6:10] <- mat[1:4, 6:10] + 2.0
  # Increasing zeros / missingness across run_order
  mat[5, 8:10] <- NA_real_
  mat[6, 9:10] <- NA_real_
  mat[7, 7:10] <- 0
  # Extreme outlier at S10 across all features
  mat[1:8, "S10"] <- mat[1:8, "S10"] + c(8, -8, 9, -9, 7, -7, 8, -8)

  assay_df <- data.frame(feature_id = feat_ids, stringsAsFactors = FALSE)
  for (s in samples) {
    vals <- ifelse(is.na(mat[, s]), "NA", formatC(mat[, s], format = "f", digits = 6))
    assay_df[[s]] <- vals
  }
  assay_path <- file.path(root, "proteomics.tsv")
  write.table(assay_df, assay_path, sep = "\t", quote = FALSE, row.names = FALSE)

  write_cfg <- function(meta_file, path) {
    yaml::write_yaml(list(
      schema_version = "2.0", study_id = "t03_qc_study", data_class = "synthetic",
      sources = list(
        list(source_id = "sample_metadata", file = basename(meta_file), format = "tsv",
             role = "sample_metadata", selection_history = "full_unselected", selection_evidence = "Fixture."),
        list(source_id = "prot", file = "proteomics.tsv", format = "tsv",
             role = "measurement_matrix", selection_history = "full_unselected", selection_evidence = "Fixture.")
      ),
      metadata = list(
        file = basename(meta_file), sample_id = "sample_id", subject_id = "subject_id",
        column_types = list(sample_id = "string", subject_id = "string",
                            group = "factor", run_order = "numeric", batch = "factor"),
        factor_levels = list(group = list("control", "case"), batch = list("B1", "B2"))
      ),
      blocks = list(list(
        block_id = "prot", name = "Proteomics", profile = "proteomics", profile_spec_ref = NULL,
        file = "proteomics.tsv", feature_id_column = "feature_id", id_namespace = "synthetic",
        feature_metadata = NULL, source_refs = list("prot"), sample_map = NULL, cell_mask = NULL,
        missing_tokens = list("NA", ""),
        measurement = list(quantity = "intensity", scale = "linear", units = "u", acquisition = "Fixture.",
                           missingness_assumption = "unknown", missingness_evidence = "Fixture.",
                           upstream_steps = list(), original_mask_status = "known", denominator_ref = NULL),
        preprocessing = list(
          context_id = "ctx",
          filter = list(prevalence = 0.2, min_observed = 1L, scope = "global", stratum = NULL, selection_justification = "Fixture."),
          transform = list(method = "none", zero_policy = "error", zero_value = NULL, reference_set = NULL, log_base = NULL),
          normalisation = list(method = "none", reference = "none", reference_file = NULL,
                               metadata_column = NULL, standards_map = NULL, qualification_ref = NULL),
          imputation = list(method = "none", tail_probability = NULL, scale_multiplier = NULL,
                            k = NULL, trees = NULL, qualification_ref = NULL),
          derive = list()
        ),
        annotation_route = "none"
      )),
      analyses = list(list(
        analysis_id = "t03_qc_an", block_ids = list("prot"), preparation_context_id = "ctx",
        design = list(kind = "independent", condition = "group", condition_type = "factor",
                      subject_id = NULL, repeated = FALSE, representation = "levels",
                      reference_level = "control", target_level = "case", between_group = NULL,
                      visit_column = NULL, reference_visit = NULL, target_visit = NULL,
                      covariates = list(), missing_visits = "error", time_column = NULL,
                      time_unit = NULL, time_origin = NULL, spline_knots = list(),
                      spline_boundary = list(), residual_contract_ref = NULL),
        statistics = list(method = "limma",
                          contrasts = list(list(contrast_id = "c", weights = list(condition.control = -1, condition.case = 1),
                                                interpretation = "Fixture.")),
                          trend = FALSE, robust = FALSE, q_threshold = 0.05, effect_threshold = 0.5,
                          effect_unit = "diff", family_scope = "one_scalar_contrast_all_retained_features",
                          selection_validity = "qualified", selection_justification = "All.",
                          dependence_justification = "Indep.", rank_sensitivity = FALSE, count_metadata = NULL, fallback = "none"),
        integration = list(), completeness = "strict"
      )),
      clinical = list(enabled = FALSE, dictionary_file = NULL, observations_file = NULL, links_file = NULL, objectives = list()),
      annotation = list(resources = list(), requests = list()),
      target_investigation = list(enabled = FALSE, mode = "assess", targets = list(), drug_ref = NULL,
                                  context_ref = NULL, universe_ref = NULL, external_evidence_file = NULL,
                                  mechanism_file = NULL, protocol_ref = NULL, quantitative_method_ref = NULL,
                                  required = FALSE),
      execution = list(seed = 1L, network_policy = "offline", workers = 1L, cpu_limit = 1L,
                       memory_gib = 1L, max_fits = 10L, audience = "private_research", disclosure_policy_ref = NULL)
    ), path)
  }

  cfg_a <- file.path(root, "cfg_a.yaml")
  cfg_b <- file.path(root, "cfg_b.yaml")
  write_cfg(meta_path, cfg_a)
  write_cfg(meta_perm_path, cfg_b)

  out_a <- file.path(root, "out-a")
  out_b <- file.path(root, "out-b")
  testthat::expect_identical(triomics_main(c("--config", cfg_a, "--stage", "A", "--output", out_a)), 0L)
  testthat::expect_identical(triomics_main(c("--config", cfg_b, "--stage", "A", "--output", out_b)), 0L)

  qc_path_a <- file.path(out_a, "A", "qc-summary.json")
  qc_env_a <- file.path(out_a, "A", "qc-summary.envelope.json")
  qc_path_b <- file.path(out_b, "A", "qc-summary.json")
  testthat::expect_true(file.exists(qc_path_a))
  testthat::expect_true(file.exists(qc_env_a))
  testthat::expect_true(triomics_validate_envelope(qc_env_a))

  # Outcome-blindness proof: permuting outcome column leaves qc-summary.json byte-identical!
  testthat::expect_identical(readLines(qc_path_a, warn = FALSE), readLines(qc_path_b, warn = FALSE))

  qc <- jsonlite::read_json(qc_path_a, simplifyVector = FALSE)
  testthat::expect_true(isTRUE(qc$outcome_blind))
  testthat::expect_true(isTRUE(qc$advisory_only))
  blk <- qc$blocks$prot
  testthat::expect_true(isTRUE(blk$run_order_drift$drift_flag))
  testthat::expect_true(isTRUE(blk$batch_drift$batch_flag))
  testthat::expect_true(length(blk$exogenous_features) >= 1L)
  testthat::expect_true(all(vapply(blk$exogenous_features, function(x) isTRUE(x$advisory_only), logical(1L))))

  # CONTAM_KRT19 is still present in assays.json (exogenous check is advisory-only and never auto-drops!)
  assays <- jsonlite::read_json(file.path(out_a, "A", "assays.json"), simplifyVector = FALSE)
  testthat::expect_equal(length(assays$blocks[[1L]]$feature_keys), 9L)

  # Fold-safe training PCA leverage: modifying held-out S10 does not alter training PC1..PC3 scores
  ing1 <- triomics_ingest_configured_study(triomics_read_config(cfg_a), cfg_a)
  shuffled <- ing1
  shuffled$feature_registry <- ing1$feature_registry[rev(seq_len(nrow(ing1$feature_registry))), ]
  testthat::expect_identical(triomics_compute_advisory_qc(shuffled)$blocks$prot$exogenous_features,
                             triomics_compute_advisory_qc(ing1)$blocks$prot$exogenous_features)
  err <- tryCatch(triomics_compute_advisory_qc(ing1, training_unit_ids = "absent"), triomics_error = identity)
  testthat::expect_identical(err$code, "A_STATE_PARTIAL")
  for (integration in list(list(outcome = "batch"), list(evaluation = list(stratification = "batch")))) {
    cfg <- list(analyses = list(list(integration = list(integration))))
    testthat::expect_null(triomics_compute_advisory_qc(ing1, cfg)$blocks$prot$batch_drift$column)
  }
  ing2 <- ing1
  ing2$assays$prot[, "S10"] <- ing2$assays$prot[, "S10"] + 50
  qc_split1 <- triomics_compute_advisory_qc(ing1, triomics_read_config(cfg_a), training_unit_ids = samples[1:8])
  qc_split2 <- triomics_compute_advisory_qc(ing2, triomics_read_config(cfg_a), training_unit_ids = samples[1:8])
  t_scores1 <- vapply(qc_split1$blocks$prot$samples[1:8], `[[`, numeric(1L), "pc1")
  t_scores2 <- vapply(qc_split2$blocks$prot$samples[1:8], `[[`, numeric(1L), "pc1")
  testthat::expect_equal(t_scores1, t_scores2, tolerance = 1e-12)
  # Held-out S10 gets flagged as leverage outlier (p < 0.001)
  s10_rec <- Filter(function(s) identical(s$sample_id, "S10"), qc_split1$blocks$prot$samples)[[1L]]
  testthat::expect_true(isTRUE(s10_rec$outlier_flag))
  testthat::expect_lt(s10_rec$leverage_p_value, 0.001)

  # Figure 1 vector PDF + 300 dpi PNG + HTML + forbidden package guard
  fig_dir <- file.path(root, "figs")
  res_fig <- triomics_render_figure_qc(qc_split1, fig_dir, audience = "approved_aggregate")
  testthat::expect_false(any(res_fig$sample_labels %in% samples))
  testthat::expect_true(all(grepl("^Sample [0-9]+$", res_fig$sample_labels)))
  testthat::expect_false(any(vapply(samples, grepl, logical(1), x = sub("data:image/png;base64,[^\"]+", "", res_fig$html), fixed = TRUE)))
  testthat::expect_identical(res_fig$status, "available")
  testthat::expect_true(file.exists(res_fig$pdf_path))
  testthat::expect_true(file.exists(res_fig$png_path))
  testthat::expect_identical(rawToChar(readBin(res_fig$pdf_path, "raw", 5L)), "%PDF-")
  testthat::expect_identical(readBin(res_fig$png_path, "raw", 4L), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  testthat::expect_true(grepl("data:image/png;base64,", res_fig$html, fixed = TRUE))
  testthat::expect_false(any(c("ggraph", "tidygraph", "viridis") %in% loadedNamespaces()))

  # End-to-end report rendering embeds Figure 1 and registers PDF + PNG in report_manifest.json
  rep_root <- tempfile("t03-report-e2e-")
  dir.create(file.path(rep_root, "data"), recursive = TRUE)
  dir.create(file.path(rep_root, "tickets"), recursive = TRUE)
  rep_out <- file.path(rep_root, "out")
  on.exit(unlink(rep_root, recursive = TRUE, force = TRUE), add = TRUE)

  e2e_meta <- utils::read.delim(
    file.path(triomics_test_resource("examples", "data", "independent"), "metadata.tsv"),
    check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8"
  )
  e2e_samples <- as.character(e2e_meta$sample_id)
  utils::write.table(e2e_meta, file.path(rep_root, "data", "metadata.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
  mk_assay <- function(prefix, nf) {
    vals <- matrix(rep(10 + seq_len(nf), length(e2e_samples)), nrow = nf, ncol = length(e2e_samples))
    n_half <- floor(length(e2e_samples) / 2L)
    vals[1:2, (n_half + 1L):length(e2e_samples)] <- vals[1:2, (n_half + 1L):length(e2e_samples)] + 2
    vals <- vals + sin(outer(seq_len(nf), seq_along(e2e_samples), "+")) * 0.2
    df <- as.data.frame(round(vals, 4L), stringsAsFactors = FALSE)
    names(df) <- e2e_samples
    cbind(data.frame(feature_id = sprintf("%s_%02d", prefix, seq_len(nf)), stringsAsFactors = FALSE), df)
  }
  utils::write.table(mk_assay("P", 8L), file.path(rep_root, "data", "proteomics.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.table(mk_assay("M", 6L), file.path(rep_root, "data", "metabolomics.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
  tcfg <- yaml::yaml.load_file(triomics_test_resource("examples", "tickets", "D-T09.yaml"),
                               handlers = list(seq = function(v) as.list(v)), eval.expr = FALSE)
  tcfg$study_id <- "triomics_v02_t03_report"
  tcfg$execution$max_fits <- 60L
  tcfg$sources[[1L]]$file <- "../data/metadata.tsv"
  tcfg$metadata$file <- "../data/metadata.tsv"
  tcfg$sources[[2L]]$file <- "../data/proteomics.tsv"
  tcfg$blocks[[1L]]$file <- "../data/proteomics.tsv"
  tcfg$sources[[3L]]$file <- "../data/metabolomics.tsv"
  tcfg$blocks[[2L]]$file <- "../data/metabolomics.tsv"
  tcfg_path <- file.path(rep_root, "tickets", "T03.yaml")
  yaml::write_yaml(tcfg, tcfg_path)

  ns <- asNamespace("triomics")
  if (identical(triomics_source_revision(), "unavailable")) {
    orig_rev <- get("triomics_source_revision", envir = ns, inherits = FALSE)
    unlockBinding("triomics_source_revision", ns)
    on.exit({
      assign("triomics_source_revision", orig_rev, envir = ns)
      lockBinding("triomics_source_revision", ns)
    }, add = TRUE)
    assign("triomics_source_revision", function() paste(rep("b", 40L), collapse = ""), envir = ns)
  }

  testthat::expect_identical(triomics_main(c("--config", tcfg_path, "--stage", "A", "--output", rep_out)), 0L)
  testthat::expect_identical(triomics_main(c("--config", tcfg_path, "--stage", "B", "--output", rep_out)), 0L)
  testthat::expect_identical(triomics_main(c("--config", tcfg_path, "--stage", "C", "--output", rep_out)), 0L)
  testthat::expect_true(triomics_main(c("--config", tcfg_path, "--stage", "D", "--output", rep_out)) %in% c(0L, 4L))
  testthat::expect_identical(triomics_main(c("--config", tcfg_path, "--stage", "report", "--output", rep_out)), 0L)

  rep_html_path <- file.path(rep_out, "report", "report.html")
  rep_man_path <- file.path(rep_out, "report", "report_manifest.json")
  testthat::expect_true(file.exists(rep_html_path))
  testthat::expect_true(file.exists(file.path(rep_out, "report", "figures", "fig1-advisory-qc.pdf")))
  testthat::expect_true(file.exists(file.path(rep_out, "report", "figures", "fig1-advisory-qc.png")))
  rep_html <- paste(readLines(rep_html_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  testthat::expect_true(grepl("Figure 1. Outcome-Blind Advisory Pre-Model QC", rep_html, fixed = TRUE))
  testthat::expect_false(triomics_report_external_reference(rep_html))
  rep_man <- jsonlite::read_json(rep_man_path, simplifyVector = FALSE)
  qc_source <- Filter(function(x) identical(x$path, "A/qc-summary.json"), rep_man$sources)
  testthat::expect_length(qc_source, 1L)
  testthat::expect_identical(qc_source[[1]]$payload_sha256, triomics_sha256(file.path(rep_out, "A", "qc-summary.json")))
  testthat::expect_identical(qc_source[[1]]$envelope_sha256, triomics_sha256(file.path(rep_out, "A", "qc-summary.envelope.json")))
  man_paths <- vapply(rep_man$outputs %||% list(), `[[`, character(1L), "path")
  testthat::expect_true("figures/fig1-advisory-qc.pdf" %in% man_paths)
  testthat::expect_true("figures/fig1-advisory-qc.png" %in% man_paths)
})
