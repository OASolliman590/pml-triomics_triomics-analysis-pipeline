triomics_v02_t06_fixture <- function(audience = "private_research") {
  root <- tempfile("triomics-t06-")
  dir.create(root, recursive = TRUE)
  metadata_path <- file.path(root, "metadata.tsv")
  writeLines(c(
    "sample_id\tcondition\tsubject_id",
    "SAMPLE_PRIVATE_01\tcontrol\tSUBJECT_PRIVATE_01",
    "SAMPLE_PRIVATE_02\ttreated\tSUBJECT_PRIVATE_01",
    "SAMPLE_PRIVATE_03\tcontrol\tSUBJECT_PRIVATE_02",
    "SAMPLE_PRIVATE_04\ttreated\tSUBJECT_PRIVATE_02"
  ), metadata_path)
  config_path <- file.path(root, "config.yaml")
  writeLines("synthetic ticket 06 config bytes", config_path)
  raw_config <- list(
    sources = list(list(
      source_id = "sample_metadata", file = "metadata.tsv", format = "tsv",
      role = "sample_metadata", selection_history = "full_unselected",
      selection_evidence = "Synthetic fixture metadata."
    )),
    metadata = list(
      file = "metadata.tsv", sample_id = "sample_id", subject_id = "subject_id",
      column_types = list(sample_id = "string", condition = "factor", subject_id = "string"),
      factor_levels = list(condition = c("control", "treated"))
    ),
    blocks = list(list(block_id = "block_1", file = "matrix.tsv", source_refs = "matrix_1")),
    analyses = list(list(
      analysis_id = "analysis_1",
      design = list(
        kind = "paired", condition = "condition", condition_type = "factor",
        subject_id = "subject_id", representation = "levels",
        reference_level = "control", target_level = "treated"
      ),
      integration = list(list(
        integration_id = "pca_1", method = "concat_pca", outcome = "outcome",
        evaluation = list(mode = "nested_cv", primary_metric = "rmse")
      ))
    ))
  )
  config <- list(
    config = raw_config, path = normalizePath(config_path, winslash = "/"),
    config_sha256 = triomics_sha256(config_path), analysis_id = "analysis_1",
    audience = audience
  )
  sample_ids <- c("SAMPLE_PRIVATE_01", "SAMPLE_PRIVATE_02", "SAMPLE_PRIVATE_03", "SAMPLE_PRIVATE_04")
  matrix_values <- list(
    list(1, 2, 1.5, 3),
    list(4, 7, 3, 6)
  )
  scores <- list(
    rows = as.list(sample_ids), columns = list("PC1", "PC2"),
    values = list(list(-2, -1), list(-1, 1), list(1, -1), list(2, 1))
  )
  loadings <- list(
    block_1 = list(
      rows = list("feature_a", "feature_b"), columns = list("PC1", "PC2"),
      values = list(list(0.8, 0.2), list(-0.4, 0.7))
    )
  )
  predictions <- list(
    list(fold_id = "fold_1", unit_id = sample_ids[[1]], truth = 1, prediction = 1.2,
         status = "predicted", baseline_prediction = 0.5, training_intercept = 0.5),
    list(fold_id = "fold_1", unit_id = sample_ids[[2]], truth = 2, prediction = 1.8,
         status = "predicted", baseline_prediction = 0.5, training_intercept = 0.5),
    list(fold_id = "fold_2", unit_id = sample_ids[[3]], truth = 3, prediction = 2.7,
         status = "predicted", baseline_prediction = 2.5, training_intercept = 2.5),
    list(fold_id = "fold_2", unit_id = sample_ids[[4]], truth = 4, prediction = 4.2,
         status = "predicted", baseline_prediction = 2.5, training_intercept = 2.5)
  )
  loaded <- list(
    payloads = list(
      a = list(blocks = list(list(
        block_id = "block_1", feature_keys = list("feature_a", "feature_b"),
        sample_ids = as.list(sample_ids), values = matrix_values
      ))),
      c = list(integrations = list(list(
        integration_id = "pca_1", method = "concat_pca", status = "complete",
        evaluation = list(
          mode = "continuous", outer_folds = list(list(fold_id = "fold_1"), list(fold_id = "fold_2")),
          predictions = predictions,
          uncertainty = list(method = "not_estimated", disposition = "not_estimated")
        )
      )))
    ),
    envelopes = list(b = list(inputs = list(list(
      artifact_id = "sample_metadata", sha256 = triomics_sha256(metadata_path)
    )))),
    d = list(inherited_evidence = list(integration_evidence = list(integrations = list(list(
      integration_id = "pca_1", status = "complete", backend = "concat_pca",
      common = list(scores = scores, loadings = loadings)
    )))))
  )
  data <- list(
    block_results = data.frame(
      block_id = "block_1", block_name = "Block 1",
      feature_key = c("feature_a", "feature_b"), effect = c(1.5, -1.25),
      effect_unit = c("group_difference", "group_difference"),
      p = c(0.01, 0.03), q = c(0.02, 0.04),
      inferential_status = c("inferential", "inferential"),
      stringsAsFactors = FALSE
    ),
    integration_variance = data.frame(
      integration_id = "pca_1", method = "concat_pca", block_id = "block_1",
      component_id = c("PC1", "PC2"), variance_value = c(0.65, 0.35),
      variance_metric = "proportion", stringsAsFactors = FALSE
    ),
    extended_sections = list(clinical = list(
      status = "complete",
      tables = list(associations = data.frame(
        objective_id = "objective_glucose", endpoint_id = "pca_score_1",
        clinical_variable = "glucose", effect = 0.4, effect_unit = "score_unit per mmol/L",
        interval_lower = 0.1, interval_upper = 0.7, interval_status = "source_reported",
        status = "estimated", endpoint_lineage_status = "saved_C_endpoint_verified",
        evidence_class = "producer_qualified_independent_B_association",
        stringsAsFactors = FALSE
      ))
    ))
  )
  list(root = root, metadata_path = metadata_path, config = config, loaded = loaded, data = data)
}

triomics_v02_t06_bind_c_metadata <- function(fixture) {
  prepared <- triomics_prepare_sample_metadata(fixture$config$config, fixture$metadata_path)
  normalized <- list(
    sample_metadata = prepared$sample_metadata,
    sample_registry = prepared$sample_registry,
    declared_factor_levels = prepared$declared_factor_levels
  )
  profile_path <- file.path(fixture$root, "D", "stage-handoff-provenance.json")
  dir.create(dirname(profile_path), recursive = TRUE)
  profile <- list(identity = list(entities = list(list(
    scientific_role = "normalized_metadata",
    digest = triomics_b07_prov_value_sha256(normalized)
  ))))
  jsonlite::write_json(profile, profile_path, auto_unbox = TRUE, null = "null", digits = NA,
                       pretty = FALSE, force = TRUE)
  fixture$loaded$root <- fixture$root
  fixture$loaded$d$immutable_inputs <- list(c_profile_sha256 = triomics_sha256(profile_path))
  fixture$loaded$envelopes$b <- NULL
  fixture$config$config$sources[[1L]]$sha256 <- NULL
  fixture
}

testthat::test_that("Ticket 06 renders the available figures from verified source artifacts", {
  fixture <- triomics_v02_t06_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  figures_dir <- file.path(fixture$root, "figures")

  figures <- triomics_render_figure_suite(fixture$data, fixture$config, fixture$loaded, figures_dir)

  testthat::expect_identical(names(figures), c("fig2", "fig3", "fig4", "fig7"))
  testthat::expect_true(all(vapply(figures[c("fig2", "fig3", "fig4", "fig7")], function(figure) {
    identical(figure$status, "available")
  }, logical(1))))
  testthat::expect_true(all(file.exists(file.path(figures_dir, c(
    "fig2-volcano.pdf", "fig2-volcano.png", "fig3-top-hits.pdf", "fig3-top-hits.png",
    "fig4-integration.pdf", "fig4-integration.png", "fig7-clinical-objectives.pdf",
    "fig7-clinical-objectives.png"
  )))))
  testthat::expect_match(figures$fig2$html, "data:image/png;base64,", fixed = TRUE)
  testthat::expect_match(figures$fig3$html, "data:image/png;base64,", fixed = TRUE)
  testthat::expect_match(figures$fig4$html, "data:image/png;base64,", fixed = TRUE)
  testthat::expect_match(figures$fig7$html, "data:image/png;base64,", fixed = TRUE)
  testthat::expect_identical(figures$fig3$metadata_status, "verified")
  testthat::expect_identical(figures$fig3$pairing_mode, "verified_paired_segments")
  testthat::expect_identical(figures$fig4$nested_cv_mode, "observed_outer_fold_ranges")
  testthat::expect_match(figures$fig4$caption, "not confidence intervals")
  testthat::expect_false(grepl("SAMPLE_PRIVATE_01|SUBJECT_PRIVATE_01", figures$fig3$html))
})

testthat::test_that("exploratory Figure 2 ranks effects without inferential axes", {
  fixture <- triomics_v02_t06_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  fixture$data$block_results$inferential_status <- "withheld_exploratory_scope"
  # A malformed upstream projection must not restore p/q display under the withheld scope.
  fixture$data$block_results$p <- c(0.001, 0.002)
  fixture$data$block_results$q <- c(0.001, 0.002)

  figures <- triomics_render_figure_suite(
    fixture$data, fixture$config, fixture$loaded, file.path(fixture$root, "exploratory")
  )

  testthat::expect_identical(figures$fig2$status, "available")
  testthat::expect_identical(figures$fig2$display_mode, "effect_rank")
  testthat::expect_identical(figures$fig2$y_axis, "Effect rank within block and effect unit")
  testthat::expect_false(grepl("p-value|q-value|-log10", figures$fig2$caption, ignore.case = TRUE))

  fixture$data$block_results$inferential_status <- "inferential"
  fixture$data$block_results$q <- c(-0.1, 1.2)
  fixture$data$block_results$p <- c(0.01, 0.03)
  p_fallback <- triomics_figure_suite_figure2(
    fixture$data, file.path(fixture$root, "p-fallback")
  )
  testthat::expect_identical(p_fallback$display_mode, "p_volcano")
  testthat::expect_identical(p_fallback$n_plotted, 2L)

  fixture$data$block_results$q <- c(0, Inf)
  zero_q <- triomics_figure_suite_figure2(
    fixture$data, file.path(fixture$root, "zero-q")
  )
  testthat::expect_identical(zero_q$display_mode, "q_volcano")
  testthat::expect_identical(zero_q$n_plotted, 1L)
})

testthat::test_that("unverified metadata and approved aggregate disclosure fail closed", {
  fixture <- triomics_v02_t06_fixture(audience = "approved_aggregate")
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  figures_dir <- file.path(fixture$root, "aggregate")

  aggregate <- triomics_render_figure_suite(fixture$data, fixture$config, fixture$loaded, figures_dir)
  testthat::expect_identical(aggregate$fig3$status, "available")
  testthat::expect_identical(aggregate$fig3$pairing_mode, "paired_summary_only")
  testthat::expect_false(grepl("SAMPLE_PRIVATE_01|SUBJECT_PRIVATE_01", aggregate$fig3$html))
  testthat::expect_identical(aggregate$fig4$score_mode, "verified_group_means")
  testthat::expect_identical(aggregate$fig7$status, "unavailable")
  testthat::expect_false(file.exists(file.path(figures_dir, "fig7-clinical-objectives.png")))

  unverified <- fixture$loaded
  unverified$envelopes$b$inputs[[1L]]$sha256 <- paste(rep("0", 64L), collapse = "")
  unverified_dir <- file.path(fixture$root, "unverified")
  rejected <- triomics_render_figure_suite(fixture$data, fixture$config, unverified, unverified_dir)
  testthat::expect_identical(rejected$fig3$status, "unavailable")
  testthat::expect_false(file.exists(file.path(unverified_dir, "fig3-top-hits.png")))
  testthat::expect_identical(rejected$fig7$status, "unavailable")
  testthat::expect_false(file.exists(file.path(unverified_dir, "fig7-clinical-objectives.png")))

  conflicting_pin <- fixture$config
  conflicting_pin$config$sources[[1L]]$sha256 <- paste(rep("0", 64L), collapse = "")
  conflict <- triomics_figure_suite_verified_metadata(
    conflicting_pin, fixture$loaded,
    c("SAMPLE_PRIVATE_01", "SAMPLE_PRIVATE_02", "SAMPLE_PRIVATE_03", "SAMPLE_PRIVATE_04")
  )
  testthat::expect_identical(conflict$status, "unavailable")
})

testthat::test_that("Figure 3 uses normalized metadata bound to the immutable C profile", {
  fixture <- triomics_v02_t06_bind_c_metadata(triomics_v02_t06_fixture())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)

  figures <- triomics_render_figure_suite(
    fixture$data, fixture$config, fixture$loaded, file.path(fixture$root, "profile-bound")
  )
  testthat::expect_identical(figures$fig3$status, "available")
  testthat::expect_identical(figures$fig3$metadata_status, "verified")
  testthat::expect_identical(figures$fig3$pairing_mode, "verified_paired_segments")
  testthat::expect_false(grepl("SAMPLE_PRIVATE_01|SUBJECT_PRIVATE_01", figures$fig3$html))

  writeLines(c(
    "sample_id\tcondition\tsubject_id",
    "SAMPLE_PRIVATE_01\ttreated\tSUBJECT_PRIVATE_01",
    "SAMPLE_PRIVATE_02\ttreated\tSUBJECT_PRIVATE_01",
    "SAMPLE_PRIVATE_03\tcontrol\tSUBJECT_PRIVATE_02",
    "SAMPLE_PRIVATE_04\ttreated\tSUBJECT_PRIVATE_02"
  ), fixture$metadata_path)
  changed_metadata <- triomics_render_figure_suite(
    fixture$data, fixture$config, fixture$loaded, file.path(fixture$root, "tampered-metadata")
  )
  testthat::expect_identical(changed_metadata$fig3$status, "unavailable")
  testthat::expect_false(file.exists(file.path(fixture$root, "tampered-metadata", "fig3-top-hits.png")))

  fixture <- triomics_v02_t06_bind_c_metadata(triomics_v02_t06_fixture())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  profile_path <- file.path(fixture$root, "D", "stage-handoff-provenance.json")
  profile <- jsonlite::read_json(profile_path, simplifyVector = FALSE)
  profile$identity$entities[[1L]]$digest <- paste(rep("0", 64L), collapse = "")
  jsonlite::write_json(profile, profile_path, auto_unbox = TRUE, null = "null", digits = NA,
                       pretty = FALSE, force = TRUE)
  changed_profile <- triomics_render_figure_suite(
    fixture$data, fixture$config, fixture$loaded, file.path(fixture$root, "tampered-profile")
  )
  testthat::expect_identical(changed_profile$fig3$status, "unavailable")
  testthat::expect_false(file.exists(file.path(fixture$root, "tampered-profile", "fig3-top-hits.png")))
})
