exported_feature_pca_fixture <- function() {
  block_ids <- c("block_a", "block_b")
  request <- list(
    integration_id = "exploratory_pca",
    method = "concat_pca",
    outcome = NULL,
    keepX = list(),
    keepY = NULL,
    selection = list(method = "none", value = NULL),
    evaluation = list(mode = "exploratory")
  )
  analysis <- list(
    block_ids = as.list(block_ids),
    statistics = list(selection_validity = "descriptive_only"),
    integration = list(request)
  )
  config <- list(
    clinical = list(enabled = FALSE, objectives = list()),
    clinical_prediction = NULL,
    annotation = list(requests = list()),
    target_investigation = list(enabled = FALSE, targets = list())
  )
  ingested <- list(selection = data.frame(
    block_id = block_ids,
    selection_history = c("unknown", "unknown"),
    stringsAsFactors = FALSE
  ))
  list(config = config, analysis = analysis, request = request,
       ingested = ingested, block_ids = block_ids)
}

testthat::test_that("exported-feature PCA is limited to descriptive unsupervised requests with unknown history", {
  fixture <- exported_feature_pca_fixture()

  allowed <- triomics_exported_feature_pca(
    fixture$config, fixture$analysis, fixture$request, fixture$ingested, fixture$block_ids
  )

  testthat::expect_true(allowed)
})

testthat::test_that("exported-feature PCA refuses each inference, selection, and external-request path", {
  fixture <- exported_feature_pca_fixture()
  cases <- list(
    non_descriptive_statistics = function(x) { x$analysis$statistics$selection_validity <- "qualified"; x },
    supervised_sibling = function(x) {
      x$analysis$integration[[2L]] <- list(method = "concat_plsda", outcome = "group")
      x
    },
    non_exploratory_evaluation = function(x) { x$request$evaluation$mode <- "nested_cv"; x },
    supervised_outcome = function(x) { x$request$outcome <- "group"; x },
    feature_selection = function(x) { x$request$selection$method <- "top_k"; x },
    keep_x_selection = function(x) { x$request$keepX <- list(block_a = list(1L)); x },
    clinical_enabled = function(x) { x$config$clinical$enabled <- TRUE; x },
    clinical_objective = function(x) { x$config$clinical$objectives <- list(list(objective_id = "objective")); x },
    annotation_request = function(x) { x$config$annotation$requests <- list(list(request_id = "annotation")); x },
    target_enabled = function(x) { x$config$target_investigation$enabled <- TRUE; x },
    target_request = function(x) { x$config$target_investigation$targets <- list(list(id = "target")); x },
    prediction_configured = function(x) { x$config$clinical_prediction <- list(enabled = TRUE); x },
    non_pca_method = function(x) { x$request$method <- "mixomics_diablo"; x },
    fully_known_history = function(x) { x$ingested$selection$selection_history[] <- "full_unselected"; x },
    outcome_selected_history = function(x) { x$ingested$selection$selection_history[[2L]] <- "outcome_selected"; x },
    missing_block_history = function(x) { x$ingested$selection <- x$ingested$selection[-1L, , drop = FALSE]; x }
  )

  for (case_name in names(cases)) {
    candidate <- cases[[case_name]](fixture)
    candidate$analysis$integration[[1L]] <- candidate$request
    testthat::expect_false(
      triomics_exported_feature_pca(
        candidate$config, candidate$analysis, candidate$request,
        candidate$ingested, candidate$block_ids
      ),
      info = case_name
    )
  }

  full_unselected <- fixture
  full_unselected$ingested$selection$selection_history[[1L]] <- "full_unselected"
  testthat::expect_true(triomics_exported_feature_pca(
    full_unselected$config, full_unselected$analysis, full_unselected$request,
    full_unselected$ingested, full_unselected$block_ids
  ))
  prespecified_panel <- fixture
  prespecified_panel$ingested$selection$selection_history[[2L]] <- "prespecified_panel"
  testthat::expect_true(triomics_exported_feature_pca(
    prespecified_panel$config, prespecified_panel$analysis, prespecified_panel$request,
    prespecified_panel$ingested, prespecified_panel$block_ids
  ))
})

testthat::test_that("report projection records exported scope and the unchanged block history", {
  block_ids <- c("block_a", "block_b")
  payload <- list(integrations = list(list(
    integration_id = "exploratory_pca",
    method = "concat_pca",
    status = "complete",
    claim_scope = "exploratory_exported_features",
    source_selection_history = list(block_a = "unknown", block_b = "unknown"),
    result = list(variance = list(), selected = list(), params = list())
  )))
  config <- list(
    integration_requirements = c(exploratory_pca = TRUE),
    config = list(analyses = list(list(block_ids = as.list(block_ids))))
  )

  rows <- triomics_report_integration_rows(payload, config)

  testthat::expect_identical(rows$claim_scope, "exploratory_exported_features")
  testthat::expect_identical(rows$source_selection_history, "block_a=unknown; block_b=unknown")

  payload$integrations[[1L]]$source_selection_history$block_b <- "prespecified_panel"
  mixed_rows <- triomics_report_integration_rows(payload, config)
  testthat::expect_identical(
    mixed_rows$source_selection_history,
    "block_a=unknown; block_b=prespecified_panel"
  )
})

testthat::test_that("exploratory exported-feature reports withhold p and q values in tables and exports", {
  payload <- list(integrations = list(list(
    claim_scope = "exploratory_exported_features"
  )))
  block_results <- data.frame(
    effect = 1.25, statistic = 2.5, ordinary_df = 8, effective_test_df = 7,
    p = 0.01, q = 0.02, inferential_status = "estimated",
    family_id = "family-1", family_correction_method = "BH",
    stringsAsFactors = FALSE
  )
  projection <- triomics_report_exported_feature_scope_policy(payload, block_results)

  testthat::expect_true(projection$active)
  testthat::expect_match(projection$notice, "exported features")
  testthat::expect_match(projection$notice, "unknown")
  testthat::expect_true(is.na(projection$block_results$p))
  testthat::expect_true(is.na(projection$block_results$q))
  testthat::expect_true(is.na(projection$block_results$statistic))
  testthat::expect_identical(projection$block_results$inferential_status,
                             "withheld_exploratory_scope")
  testthat::expect_identical(projection$block_results$family_id, "family-1")
  testthat::expect_identical(projection$block_results$family_correction_method, "BH")
  records <- triomics_report_data_frame_records(projection$block_results)
  testthat::expect_null(records[[1L]]$p)
  testthat::expect_null(records[[1L]]$q)

  tsv_path <- tempfile("exported-feature-results-", fileext = ".tsv")
  on.exit(unlink(tsv_path), add = TRUE)
  triomics_report_write_tsv(projection$block_results, tsv_path)
  tsv <- paste(readLines(tsv_path, warn = FALSE), collapse = "\n")
  testthat::expect_match(tsv, "effect")
  testthat::expect_false(grepl("0[.]01|0[.]02", tsv))

  render_data <- list(
    sections = list(list(section_id = "run_config_environment", status = "complete",
                         required = TRUE, reason_code = "")),
    source_flow = list(source_count = 2L, block_count = 2L, blocks = data.frame()),
    analysis_context = list(
      design_kind = "not_reported", condition_type = "not_reported",
      representation = "levels", preparation_context_id = "ctx",
      statistics_method = "limma", contrasts = list()
    ),
    stage_statuses = list(A = "complete", B = "complete", C = "complete", D = "complete",
                          clinical = "not_requested", target = "not_requested"),
    audience_notice = "Private local report.",
    exploratory_scope_notice = projection$notice,
    config_sha256 = paste(rep("a", 64L), collapse = ""),
    environment = list(R = "4.6.1", package = "0.1.0", quarto = "1.4.0", platform = "test"),
    unavailable_work = character(), limitations = character(), reproducible_commands = character(),
    block_results = projection$block_results, clinical_results = data.frame(),
    integrations = data.frame(), integration_eligibility = data.frame(),
    integration_variance = data.frame(), routes = data.frame(), enrichment = data.frame(),
    target = data.frame(),
    conditional_capabilities = data.frame(
      status = rep("unavailable", 4L), qualification_status = rep("not_qualified", 4L),
      scope = rep("conditional", 4L), model_execution = rep("not_started", 4L)
    )
  )
  html <- triomics_report_render_content(render_data, "")
  testthat::expect_match(html, "Exploratory exported-feature scope")
  testthat::expect_match(html, "B inference gates remain authoritative")
})

testthat::test_that("exploratory report content is spliced literally only at one marker", {
  splicer <- get0("triomics_report_splice_exploratory_content",
                  envir = asNamespace("triomics"), inherits = FALSE)
  testthat::expect_true(is.function(splicer))
  if (!is.function(splicer)) return(invisible(NULL))

  marker <- "<!-- TRIOMICS_EXPLORATORY_REPORT_CONTENT_7E3A5D92B4C1 -->"
  rows <- paste0("<tr><td>", seq_len(3000L), "</td><td>&amp;</td></tr>", collapse = "")
  content <- paste0("<table><tbody>", rows, "</tbody></table>")
  rendered <- paste0("<html><body>before", marker, "after</body></html>")

  testthat::expect_identical(
    splicer(rendered, content),
    paste0("<html><body>before", content, "after</body></html>")
  )

  for (malformed in c("<html><body>missing</body></html>",
                      paste0("<html><body>", marker, marker, "</body></html>"))) {
    error <- tryCatch(splicer(malformed, content), triomics_error = identity)
    testthat::expect_s3_class(error, "triomics_error")
    testthat::expect_identical(error$code, "D_REPORT_RENDER_FAILED")
  }
})
