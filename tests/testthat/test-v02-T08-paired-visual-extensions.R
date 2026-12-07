testthat::test_that("Figures 8-13 render paired spotlight, consistency, coverage, visit map, heatmap, and zero patterns with audience privacy", {
  root <- tempfile("t08-paired-figs-")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  # Build synthetic paired Stage-A/B/C/D fixture
  subjects <- sprintf("SUBJ_SECRET_%02d", 1:6)
  sample_ids <- c(paste0(subjects, "_W1"), paste0(subjects, "_W4"))
  meta_path <- file.path(root, "metadata.tsv")
  meta_df <- data.frame(
    sample_id = sample_ids,
    subject_id = rep(subjects, 2L),
    visit = c(rep("first_week", 6L), rep("last_week", 6L)),
    stringsAsFactors = FALSE
  )
  utils::write.table(meta_df, meta_path, sep = "\t", quote = FALSE, row.names = FALSE)
  meta_sha <- triomics_sha256(meta_path)

  cfg_path <- file.path(root, "config.yaml")
  writeLines("study_id: synthetic_paired_figs", cfg_path)
  cfg_sha <- triomics_sha256(cfg_path)

  raw_cfg <- list(
    study_id = "synthetic_paired_figs",
    sources = list(list(
      source_id = "sample_metadata", role = "sample_metadata", format = "tsv",
      file = "metadata.tsv", sha256 = meta_sha,
      selection_history = "full_unselected", selection_evidence = "Synthetic fixture."
    )),
    metadata = list(
      file = "metadata.tsv", sample_id = "sample_id", subject_id = "subject_id",
      column_types = list(sample_id = "string", subject_id = "string", visit = "factor"),
      factor_levels = list(visit = c("first_week", "last_week"))
    ),
    blocks = list(list(block_id = "proteomics", file = "matrix.tsv", source_refs = "matrix_1")),
    analyses = list(list(
      analysis_id = "paired_1",
      design = list(kind = "paired", condition = "visit", condition_type = "factor",
                    subject_id = "subject_id", representation = "levels",
                    reference_level = "first_week", target_level = "last_week")
    ))
  )
  config_priv <- list(path = normalizePath(cfg_path, winslash = "/"), config_sha256 = cfg_sha, audience = "private_research",
                      privacy_class = "synthetic", config = raw_cfg)
  config_agg <- config_priv
  config_agg$audience <- "approved_aggregate"

  fkeys <- paste0("fk_prot_", 1:4)
  orig_ids <- c("METAB_001", "APOA1", "KRT10", "ZERO_PROT")
  vals_mat <- matrix(c(
    5.0, 5.2, 5.1, 4.9, 5.3, 5.0,   6.5, 6.8, 6.4, 6.6, 6.9, 4.8,
    10.0, 9.8, 10.2, 10.1, 9.9, 10.3, 8.0, 8.2, 7.9, 8.1, 8.3, 8.0,
    2.0, 0.0, 2.2, 0.0, 2.1, 0.0,   0.0, 0.0, 2.5, 1.5, 0.0, 0.0,
    0.0, 0.0, 0.0, 1.0, 0.0, 0.0,   0.0, 1.2, 0.0, 0.0, 0.0, 0.0
  ), nrow = 4L, byrow = TRUE, dimnames = list(fkeys, sample_ids))

  reg <- stats::setNames(lapply(seq_along(fkeys), function(i) {
    list(feature_key = fkeys[[i]], original_id = orig_ids[[i]], block_id = "proteomics")
  }), fkeys)
  loaded <- list(
    root = root,
    payloads = list(a = list(blocks = list(list(
      block_id = "proteomics",
      feature_keys = as.list(fkeys),
      sample_ids = as.list(sample_ids),
      values = lapply(seq_len(nrow(vals_mat)), function(i) as.list(as.numeric(vals_mat[i, ])))
    )))),
    envelopes = list(b = list(inputs = list(list(artifact_id = "sample_metadata", sha256 = meta_sha)))),
    d = list(inherited_evidence = list(
      feature_registry = reg,
      integration_evidence = list(integrations = list(list(
        integration_id = "joint_pca", status = "complete",
        common = list(scores = list(
          rows = as.list(subjects), columns = list("PC1", "PC2"),
          values = lapply(seq_along(subjects), function(i) list(as.numeric(i), as.numeric(-i)))
        ))
      )))
    ))
  )
  data <- list(
    block_results = data.frame(
      block_id = rep("proteomics", 4L),
      feature_key = fkeys,
      effect = c(1.29, -1.97, -0.38, 0.03),
      effect_unit = rep("delta_difference", 4L),
      inferential_status = rep("withheld_exploratory_scope", 4L),
      stringsAsFactors = FALSE
    )
  )

  # Private research: all 6 figures + searchable explorer render cleanly & offline-safe
  out_priv <- file.path(root, "figs_priv")
  res_priv <- triomics_render_paired_extensions(data, config_priv, loaded, out_priv)
  testthat::expect_identical(names(res_priv), c("fig8", "fig9", "fig10", "fig11", "fig12", "fig13"))
  for (nm in names(res_priv)) {
    testthat::expect_identical(res_priv[[nm]]$status, "available", info = nm)
    testthat::expect_true(file.exists(res_priv[[nm]]$pdf_path), info = nm)
    testthat::expect_true(file.exists(res_priv[[nm]]$png_path), info = nm)
    testthat::expect_false(triomics_report_external_reference(res_priv[[nm]]$html), info = nm)
    testthat::expect_false(grepl("SUBJ_SECRET_01", res_priv[[nm]]$html, fixed = TRUE), info = nm)
  }
  testthat::expect_true(grepl("paired-feature-explorer", res_priv$fig8$html, fixed = TRUE))
  testthat::expect_true(grepl("METAB_001", res_priv$fig8$html, fixed = TRUE))

  # Approved aggregate: participant-level Figures 8 & 12 withheld; aggregate Figures 9, 10, 11, 13 available
  out_agg <- file.path(root, "figs_agg")
  res_agg <- triomics_render_paired_extensions(data, config_agg, loaded, out_agg)
  testthat::expect_identical(res_agg$fig8$status, "unavailable")
  testthat::expect_identical(res_agg$fig12$status, "unavailable")
  for (nm in c("fig9", "fig10", "fig11", "fig13")) {
    testthat::expect_identical(res_agg[[nm]]$status, "available", info = nm)
    testthat::expect_false(grepl("SUBJ_SECRET_01", res_agg[[nm]]$html, fixed = TRUE), info = nm)
  }
})
