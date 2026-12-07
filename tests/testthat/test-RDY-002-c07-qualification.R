# No native models are fitted in these tests. The runner is loaded as the same
# installed resource used by source-checkout and clean-package tests.
rdy002_test_env <- environment()
rdy002_runner_resource <- tryCatch(
  triomics_test_resource("qualification", "run-c07-qualification.R"),
  error = function(error) NULL
)
if (!is.null(rdy002_runner_resource)) {
  sys.source(rdy002_runner_resource, envir = rdy002_test_env)
}

rdy002_api <- function(name) {
  if (!exists(name, envir = rdy002_test_env, mode = "function", inherits = TRUE)) {
    stop("RDY-002 runner behavior is not available: ", name, call. = FALSE)
  }
  get(name, envir = rdy002_test_env, mode = "function", inherits = TRUE)
}

rdy002_protocol_fixture <- function() {
  list(
    document_id = "RDY-002",
    schema_version = "1.0",
    rng = list(dataset_seeds = 51001:51010),
    generator = list(regime_order = c("null", "weak_signal", "strong_signal", "adversarial")),
    exploratory = list(
      pca = list(method = "concat_pca", calls_per_cell = 1L),
      mofa = list(method = "mofa2", calls_per_cell = 2L)
    ),
    predictive = list(
      max_fits_per_evaluation = 15L,
      continuous = list(candidate_method = "mixomics_block_spls", baseline_method = "concat_pls"),
      categorical = list(candidate_method = "mixomics_diablo", baseline_method = "concat_plsda")
    ),
    additional_checks = list(
      leakage_mutations = list(
        seed = 51001L, regime = "strong_signal",
        lanes = c("continuous_candidate", "categorical_candidate"),
        max_fits_per_rerun = 15L
      )
    ),
    budget = list(
      native_fits_maximum = 2550L,
      main_predictive_evaluations = 160L,
      predictive_native_fit_reservation = 2400L,
      exploratory_pca_fit_reservation = 40L,
      exploratory_mofa_fit_reservation = 80L,
      mutation_evaluation_fit_reservation = 30L,
      global_wall_seconds = 21600L,
      evaluation_wall_seconds = 300L,
      mofa_fit_wall_seconds = 180L,
      pca_fit_wall_seconds = 30L,
      automatic_retries = 0L
    )
  )
}

rdy002_request_protocol_fixture <- function() {
  protocol <- rdy002_protocol_fixture()
  protocol$predictive$continuous <- list(
    candidate_method = "mixomics_block_spls", baseline_method = "concat_pls",
    candidate_params = list(
      candidates = list(list(id = "continuous-fixed", ncomp = 1L, keepX = list(alpha = 2L, beta = 2L))),
      block_scaling = "none", mode = "regression", response_block = "beta", keepY = 1L,
      prediction_rule = "max.dist", score_definition = "global", design_order = c("alpha", "beta"),
      design = list(alpha = c(alpha = 0, beta = 0.5), beta = c(alpha = 0.5, beta = 0))
    ),
    baseline_candidates = list(list(id = "continuous-baseline", ncomp = 1L))
  )
  protocol$predictive$categorical <- list(
    candidate_method = "mixomics_diablo", baseline_method = "concat_plsda",
    common = list(prediction_rule = "max.dist"),
    candidate_params = list(
      candidates = list(list(id = "categorical-fixed", ncomp = 1L, keepX = list(alpha = 2L, beta = 2L))),
      score_definition = "weighted", na_capability = "complete_case", tuning_grid_ref = "c07-fixed-grid",
      design_matrix = list(alpha = c(alpha = 1, beta = 0.1), beta = c(alpha = 0.1, beta = 1))
    ),
    baseline_candidates = list(list(id = "categorical-baseline", ncomp = 1L))
  )
  protocol
}

rdy002_expect_error_code <- function(expr, code) {
  error <- testthat::capture_error(force(expr))
  testthat::expect_s3_class(error, "triomics_error")
  testthat::expect_identical(error$code, code)
  error
}

testthat::test_that("synthetic generation is deterministic and regimes keep one matched cohort", {
  generate <- rdy002_api("rdy002_generate_dataset")
  first <- generate(51001L)
  second <- generate(51001L)

  units <- sprintf("unit_%03d", seq_len(64L))
  expect_identical(first, second)
  expect_identical(first$unit_ids, units)
  expect_identical(first$subject_ids, sprintf("subject_%03d", seq_len(64L)))
  expect_equal(first$g[[1L]], -0.074941701389476117, tolerance = 1e-14)
  expect_equal(first$z[[17L]], -0.016201816927070317, tolerance = 1e-14)
  expect_equal(first$y[[64L]], -0.57099514323164557, tolerance = 1e-14)
  expect_identical(as.character(first$class[match("unit_013", units)]), "control")
  expect_identical(as.character(first$class[match("unit_026", units)]), "case")
  expect_identical(names(first$regimes), c("null", "weak_signal", "strong_signal", "adversarial"))

  expected_features <- list(
    alpha = sprintf("alpha_f%02d", seq_len(20L)),
    beta = sprintf("beta_f%02d", seq_len(20L))
  )
  for (regime in names(first$regimes)) {
    expect_identical(names(first$regimes[[regime]]), c("alpha", "beta"))
    for (block in c("alpha", "beta")) {
      assay <- first$regimes[[regime]][[block]]
      expect_identical(dimnames(assay), list(expected_features[[block]], units))
    }
  }
  expect_equal(
    first$regimes$strong_signal$alpha[1L, 1L],
    -0.49108855855266098,
    tolerance = 1e-14
  )
  expect_equal(
    first$regimes$adversarial$beta[20L, 64L],
    -1.1396060938379984,
    tolerance = 1e-14
  )
  expect_length(unique(vapply(first$regimes, function(regime) {
    digest::digest(regime, algo = "sha256", serialize = TRUE)
  }, character(1))), 4L)
  expect_true(all(c("g", "u", "h", "z", "y") %in% names(first)))
  expect_false(any(unlist(expected_features, use.names = FALSE) %in% c("g", "u", "h", "z", "y")))

  make_splits <- rdy002_api("rdy002_make_split_plans")
  splits <- make_splits(first)
  repeated <- make_splits(second)
  expect_identical(names(splits), c("continuous", "categorical"))
  expect_identical(
    lapply(splits, `[[`, "creation_hash"),
    lapply(repeated, `[[`, "creation_hash")
  )
  for (lane in names(splits)) {
    split <- splits[[lane]]
    expect_silent(triomics_validate_split_plan(split, TRUE))
    held_out <- unlist(lapply(split$folds, `[[`, "test_subject_ids"), use.names = FALSE)
    expect_length(held_out, length(first$subject_ids))
    expect_identical(anyDuplicated(held_out), 0L)
    expect_setequal(held_out, first$subject_ids)
    for (outer in split$folds) {
      for (inner in outer$inner) {
        expect_true(all(inner$training_unit_ids %in% outer$training_unit_ids))
        expect_true(all(inner$test_unit_ids %in% outer$training_unit_ids))
        expect_length(intersect(inner$training_subject_ids, inner$test_subject_ids), 0L)
        if (identical(lane, "categorical")) {
          expect_setequal(unique(first$class[match(inner$training_unit_ids, first$unit_ids)]),
                          c("control", "case"))
          expect_setequal(unique(first$class[match(inner$test_unit_ids, first$unit_ids)]),
                          c("control", "case"))
        }
      }
    }
  }
})

testthat::test_that("the frozen plan creates every cell in protocol order within the fit cap", {
  plan <- rdy002_api("rdy002_build_plan")(rdy002_protocol_fixture())
  cells <- plan$cells

  expect_equal(nrow(cells), 282L)
  expect_equal(sum(cells$reserved_fits), 2550L)
  expect_equal(plan$total_reserved_fits, 2550L)
  expect_equal(sum(cells$cell_type == "pca"), 40L)
  expect_equal(sum(cells$cell_type %in% c("mofa_primary", "mofa_secondary")), 80L)
  expect_equal(sum(cells$cell_type %in% c(
    "continuous_candidate", "continuous_baseline", "categorical_candidate", "categorical_baseline"
  )), 160L)
  expect_equal(sum(cells$cell_type %in% c("continuous_mutation", "categorical_mutation")), 2L)

  first_regime <- cells[cells$seed == 51001L & cells$regime == "null", , drop = FALSE]
  expect_identical(first_regime$cell_type, c(
    "pca", "mofa_primary", "mofa_secondary", "continuous_candidate",
    "continuous_baseline", "categorical_candidate", "categorical_baseline"
  ))
  expect_identical(cells$regime[seq_len(28L)], rep(
    c("null", "weak_signal", "strong_signal", "adversarial"), each = 7L
  ))
  expect_identical(tail(cells$cell_type, 2L), c("continuous_mutation", "categorical_mutation"))
  expect_identical(cells$seed[seq_len(28L)], rep(51001L, 28L))
  expect_true(all(cells$reserved_fits[cells$cell_type == "pca"] == 1L))
  expect_true(all(cells$reserved_fits[cells$cell_type %in% c("mofa_primary", "mofa_secondary")] == 1L))
  expect_true(all(cells$reserved_fits[grepl("candidate|baseline|mutation", cells$cell_type)] == 15L))
})

testthat::test_that("reservations are durable before child launch and a crashed cell is never retried", {
  build_plan <- rdy002_api("rdy002_build_plan")
  execute_plan <- rdy002_api("rdy002_execute_plan")
  read_journal <- rdy002_api("rdy002_read_journal")
  plan <- build_plan(rdy002_protocol_fixture())
  output_root <- tempfile("rdy002-journal-")
  dir.create(output_root)
  on.exit(unlink(output_root, recursive = TRUE), add = TRUE)
  launched <- character()

  crashing_child <- function(cell, timeout_seconds, run_id) {
    launched <<- c(launched, cell$cell_id)
    journal <- read_journal(output_root)
    expect_equal(nrow(journal$cells), nrow(plan$cells))
    row <- journal$cells[journal$cells$cell_id == cell$cell_id, , drop = FALSE]
    expect_identical(row$status, "reserved")
    expect_identical(row$reserved_fits, cell$reserved_fits)
    expect_equal(timeout_seconds, 7)
    expect_true(timeout_seconds <= cell$wall_seconds)
    stop("injected worker process crash", call. = FALSE)
  }

  testthat::expect_error(
    execute_plan(
      plan, output_root, execute_cell = crashing_child,
      elapsed_seconds = function() 21593, max_cells = 1L
    ),
    "injected worker process crash"
  )

  # A fresh source environment models a restarted runner process; its only state
  # is the journal written before the injected child was called.
  if (!is.null(rdy002_runner_resource)) {
    sys.source(rdy002_runner_resource, envir = rdy002_test_env)
  }
  resumed_child <- function(cell, timeout_seconds, run_id) {
    launched <<- c(launched, cell$cell_id)
    stop("An ambiguous reserved child must not be launched again.", call. = FALSE)
  }
  expect_error(execute_plan(plan, output_root, execute_cell = resumed_child, max_cells = 1L),
               "no persisted child identity")

  journal <- rdy002_read_journal(output_root)
  first <- journal$cells[journal$cells$cell_id == plan$cells$cell_id[[1L]], , drop = FALSE]
  second <- journal$cells[journal$cells$cell_id == plan$cells$cell_id[[2L]], , drop = FALSE]
  expect_identical(launched, plan$cells$cell_id[[1L]])
  expect_true(first$status %in% c("failed", "interrupted"))
  expect_equal(first$reserved_fits, plan$cells$reserved_fits[[1L]])
  expect_identical(second$status, "not_run")
  expect_equal(second$reserved_fits, plan$cells$reserved_fits[[2L]])
  expect_true(all(journal$cells$status[-1L] == "not_run"))
  expect_true(isTRUE(journal$run_blocked))
  expect_match(journal$run_blocked_reason, "no persisted child identity")
})

testthat::test_that("a known stopped child keeps its reservation and is never retried on resume", {
  plan <- rdy002_api("rdy002_build_plan")(rdy002_protocol_fixture())
  execute_plan <- rdy002_api("rdy002_execute_plan")
  read_journal <- rdy002_api("rdy002_read_journal")
  spawn <- rdy002_api("rdy002_spawn_owned_child")
  snapshot <- rdy002_api("rdy002_process_tree_snapshot")
  persist_identity <- rdy002_api("rdy002_child_identity_to_journal")
  persist_tree <- rdy002_api("rdy002_child_tree_to_journal")
  stop_child <- rdy002_api("rdy002_terminate_owned_child")
  output_root <- tempfile("rdy002-known-stopped-child-"); dir.create(output_root)
  on.exit(unlink(output_root, recursive = TRUE), add = TRUE)
  first_calls <- character()
  first_executor <- function(cell, timeout_seconds, run_id) {
    first_calls <<- c(first_calls, cell$cell_id)
    command <- paste("sleep 30 & wait")
    owned <- spawn(normalizePath(Sys.which("bash")), c("-c", command, "rdy002-child", run_id,
      cell$cell_id, normalizePath(output_root)), run_id = run_id, cell_id = cell$cell_id,
      stdout = "", stderr = "")
    owned$identity$output_root <- normalizePath(output_root, winslash = "/", mustWork = TRUE)
    persist_identity(output_root, cell$cell_id, owned$identity)
    persist_tree(output_root, cell$cell_id, snapshot(owned$identity))
    expect_true(stop_child(owned$process, owned$identity)$verified_stopped)
    journal <- read_journal(output_root)
    index <- match(cell$cell_id, journal$cells$cell_id)
    journal$cells$cleanup_verified[[index]] <- TRUE
    rdy002_api("rdy002_save_atomic")(journal, rdy002_api("rdy002_journal_path")(output_root))
    stop("injected coordinator crash after verified child cleanup", call. = FALSE)
  }
  expect_error(execute_plan(plan, output_root, first_executor, max_cells = 1L),
               "injected coordinator crash")
  before <- read_journal(output_root)
  saved_deadline <- before$deadline_unix
  first <- before$cells[before$cells$cell_id == plan$cells$cell_id[[1L]], , drop = FALSE]
  expect_identical(first$status, "interrupted")
  expect_true(first$cleanup_verified)
  expect_equal(before$total_reserved_fits, 1L)
  expect_equal(first$reserved_fits, plan$cells$reserved_fits[[1L]])

  resumed_calls <- character()
  next_executor <- function(cell, timeout_seconds, run_id) {
    resumed_calls <<- c(resumed_calls, cell$cell_id)
    expect_identical(cell$cell_id, plan$cells$cell_id[[2L]])
    expect_true(timeout_seconds <= cell$wall_seconds)
    list(status = "failed", reason = "injected safe failure", actual_fits = 0L, cleanup_verified = TRUE)
  }
  execute_plan(plan, output_root, next_executor, max_cells = 1L)
  after <- read_journal(output_root)
  expect_identical(resumed_calls, plan$cells$cell_id[[2L]])
  expect_identical(after$deadline_unix, saved_deadline)
  expect_equal(after$total_reserved_fits, 2L)
  expect_identical(after$cells$status[[1L]], "interrupted")
  expect_identical(after$cells$status[[2L]], "failed")
  expect_true(all(after$cells$status[-(1:2)] == "not_run"))
})

testthat::test_that("resume reconciles observed and unknown exits without replay or deadline reset", {
  build_plan <- rdy002_api("rdy002_build_plan")
  execute_plan <- rdy002_api("rdy002_execute_plan")
  read_journal <- rdy002_api("rdy002_read_journal")
  spawn <- rdy002_api("rdy002_spawn_owned_child")
  terminate <- rdy002_api("rdy002_terminate_owned_child")
  write_command <- rdy002_api("rdy002_child_command_to_journal")
  write_receipt <- rdy002_api("rdy002_watchdog_write_receipt")
  write_release <- rdy002_api("rdy002_write_release")
  child_environment <- rdy002_api("rdy002_child_environment")()
  sha256_file <- rdy002_api("rdy002_sha256_file")
  journal_path <- rdy002_api("rdy002_journal_path")
  save_atomic <- rdy002_api("rdy002_save_atomic")
  paths_for <- rdy002_api("rdy002_watchdog_paths")
  process_running <- rdy002_api("rdy002_process_running")
  sleep <- Sys.which("sleep")
  expect_true(nzchar(sleep))

  cases <- list(
    list(name = "observed-42", evidence = list(status = "observed", exit_status = 42L,
      basis = "system2_wait_true", payload_status = "complete"), expected = "observed", exit = 42L,
      basis = "system2_wait_true"),
    list(name = "unknown", evidence = list(status = "unknown", exit_status = NA_integer_,
      basis = "test_exit_unobserved", payload_status = "complete"), expected = "unknown", exit = NA_integer_,
      basis = "test_exit_unobserved")
  )
  roots <- character()
  children <- list()
  on.exit({
    for (owned in children) if (owned$process$is_alive()) {
      try(terminate(owned$process, owned$identity), silent = TRUE)
    }
    if (length(roots)) unlink(roots, recursive = TRUE)
  }, add = TRUE)
  for (case in cases) {
    root <- tempfile(paste0("rdy002-resume-exit-", case$name, "-"))
    dir.create(root)
    roots <- c(roots, root)
    plan <- build_plan(rdy002_request_protocol_fixture())
    plan$cells <- plan$cells[1L, , drop = FALSE]
    execute_plan(plan, root, function(...) stop("setup must not invoke a child"), max_cells = 0L)
    journal <- read_journal(root)
    saved_deadline <- journal$deadline_unix
    cell_id <- journal$cells$cell_id[[1L]]
    run_id <- journal$run_id
    child <- spawn(sleep, "60", run_id = run_id, cell_id = cell_id, stdout = "", stderr = "")
    children[[length(children) + 1L]] <- child
    journal$cells$status[[1L]] <- "reserved"
    journal$cells$launch_started[[1L]] <- TRUE
    journal$cells$cleanup_verified[[1L]] <- FALSE
    journal$cells$reserved_at[[1L]] <- as.numeric(Sys.time())
    journal$cells$actual_fits[[1L]] <- NA_integer_
    journal$total_reserved_fits <- journal$cells$reserved_fits[[1L]]
    journal$child_identities[[1L]] <- child$identity
    journal$child_tree_identities[[1L]] <- list()
    payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
    dir.create(dirname(payload_path), recursive = TRUE)
    saveRDS(list(cell_id = cell_id, no_fit_resume_fixture = TRUE), payload_path, version = 3L)
    journal$payload_hashes[[1L]] <- sha256_file(payload_path)
    save_atomic(journal, journal_path(root))
    write_command(root, cell_id, sleep, "60", child$identity, character())
    write_release(root, run_id, cell_id, child$identity, child_environment)
    expect_true(terminate(child$process, child$identity)$verified_stopped)
    expect_false(process_running(child$identity$pid, child$identity$create_time))
    paths <- paths_for(root, cell_id)
    result_path <- file.path(root, "results", paste0(cell_id, ".rds"))
    dir.create(dirname(result_path), recursive = TRUE)
    saveRDS(list(status = "complete", actual_fits = 0L), result_path, version = 3L)
    receipt <- list(status = "child_finished_cleanup_verified", cleanup_verified = TRUE,
      run_id = run_id, cell_id = cell_id, output_root = normalizePath(root, winslash = "/", mustWork = TRUE),
      child = child$identity, process_group_id = child$identity$process_group_id,
      exit_evidence = case$evidence, exit_status = case$exit,
      payload_status = "complete", actual_fits = 0L, native_fits = 0L,
      native_fit_entries = 0L, payload_sha256 = sha256_file(result_path))
    write_receipt(paths$receipt, receipt)

    calls <- character()
    after <- execute_plan(plan, root, function(cell, timeout, run_id) {
      calls <<- c(calls, cell$cell_id)
      stop("interrupted reservation must never be replayed")
    }, max_cells = 1L)
    command <- after$commands[[cell_id]]
    row <- after$cells[1L, , drop = FALSE]
    expect_length(calls, 0L)
    expect_identical(row$status[[1L]], "interrupted")
    expect_true(row$cleanup_verified[[1L]])
    expect_identical(row$payload_status[[1L]], "complete")
    expect_true(is.na(row$actual_fits[[1L]]))
    expect_identical(row$actual_fit_count_basis[[1L]], "fit_count_unknown")
    expect_true(is.na(row$native_fit_entries[[1L]]))
    expect_identical(row$exit_observation_status[[1L]], case$expected)
    expect_identical(row$exit_status_basis[[1L]], case$basis)
    expect_identical(is.na(row$exit_status[[1L]]), is.na(case$exit))
    if (!is.na(case$exit)) expect_identical(row$exit_status[[1L]], case$exit)
    expect_identical(command$payload_status, "complete")
    expect_identical(command$exit_observation_status, case$expected)
    expect_identical(command$exit_status_basis, case$basis)
    expect_identical(command$exit_evidence$status, case$expected)
    expect_identical(is.na(command$exit_evidence$exit_status), is.na(case$exit))
    if (!is.na(case$exit)) expect_identical(command$exit_evidence$exit_status, case$exit)
    expect_identical(after$deadline_unix, saved_deadline)
    expect_identical(after$total_reserved_fits, 1L)
    expect_identical(row$reserved_fits[[1L]], 1L)
    expect_true(row$launch_started[[1L]])
  }
})

testthat::test_that("summaries retain planned coverage, failed predictions and C-02 uncertainty", {
  summarise <- rdy002_api("rdy002_summarise_predictions")
  bootstrap <- rdy002_api("rdy002_bootstrap_seed_deltas")
  truth <- c(1, 2, 3, 4, rep(NA_real_, 60L))
  prediction <- c(1, NA_real_, 2, NA_real_, rep(NA_real_, 60L))
  status <- c("predicted", "failed", "predicted", "failed", rep("ineligible", 60L))
  rows <- data.frame(
    unit_id = sprintf("unit_%03d", seq_len(64L)),
    truth = truth, prediction = prediction, status = status,
    stringsAsFactors = FALSE
  )
  summary <- summarise(
    rows, mode = "continuous", planned_denominator = 64L,
    training_intercept = 0.5,
    evaluation_uncertainty = list(method = "not_estimated", disposition = "not_estimated")
  )

  expect_equal(summary$coverage$planned_denominator, 64L)
  expect_equal(summary$coverage$eligible, 4L)
  expect_equal(summary$coverage$ineligible, 60L)
  expect_equal(summary$coverage$predicted, 2L)
  expect_equal(summary$coverage$failed, 2L)
  expect_equal(summary$metrics$rmse, sqrt(0.5), tolerance = 1e-12)
  expect_equal(summary$metrics$mae, 0.5, tolerance = 1e-12)
  expect_equal(summary$metrics$r_squared, 1 - 1 / 6.5, tolerance = 1e-12)
  expect_identical(summary$evaluation_uncertainty,
                   list(method = "not_estimated", disposition = "not_estimated"))
  expect_false(inherits(summary, "EvaluationResult"))
  expect_false(any(c("c06_evidence", "evaluation_evidence") %in% names(summary)))

  interval <- bootstrap(1:10)
  expect_equal(interval$valid_pairs, 10L)
  expect_identical(interval$resampling_unit, "synthetic_dataset_seed")
  expect_equal(interval$replicates, 2000L)
  expect_equal(unname(interval$interval), c(3.7, 7.4), tolerance = 1e-12)
  incomplete <- bootstrap(c(1:9, NA_real_))
  expect_equal(incomplete$valid_pairs, 9L)
  expect_null(incomplete$interval)
})

testthat::test_that("paired deltas, factor sign alignment and adversarial subspaces use fixed unit maps", {
  pair_delta <- rdy002_api("rdy002_paired_delta")
  align <- rdy002_api("rdy002_align_factor_scores")
  subspace <- rdy002_api("rdy002_subspace_agreement")

  candidate <- data.frame(
    unit_id = c("unit_001", "unit_002"), truth = c(0, 1),
    prediction = c(0, 1), status = c("predicted", "predicted")
  )
  baseline <- data.frame(
    unit_id = c("unit_002", "unit_001"), truth = c(1, 0),
    prediction = c(1, 1), status = c("predicted", "predicted")
  )
  paired <- pair_delta(candidate, baseline, metric = "rmse")
  expect_identical(paired$status, "matched")
  expect_equal(paired$delta, -sqrt(0.5), tolerance = 1e-12)
  expect_identical(paired$prediction_set, c("unit_001", "unit_002"))
  partial <- baseline[-1L, , drop = FALSE]
  unpaired <- pair_delta(candidate, partial, metric = "rmse")
  expect_true(unpaired$status %in% c("unmatched_prediction_set", "descriptive_partial_coverage"))
  expect_true(is.null(unpaired$delta) || is.na(unpaired$delta))

  truth <- cbind(
    g = c(-2, -1, 0, 1, 2),
    h = c(1, -2, 0, 2, -1)
  )
  scores <- cbind(Factor1 = -truth[, "g"], Factor2 = truth[, "h"])
  alignment <- align(scores, truth)
  expect_identical(unname(alignment$signs), c(-1, 1))
  expect_equal(unname(alignment$aligned_correlations), c(1, 1), tolerance = 1e-12)

  g <- c(-1, -1, 1, 1)
  h <- c(-1, 1, -1, 1)
  orthogonal <- c(1, -1, -1, 1)
  same_space <- subspace(cbind(g, h), cbind(g + h, g - h))
  half_space <- subspace(cbind(g, h), cbind(g, orthogonal))
  rank_one <- subspace(cbind(g, h), cbind(g, rep(0, 4L)))
  expect_equal(same_space$similarity, 1, tolerance = 1e-12)
  expect_equal(half_space$similarity, 0.5, tolerance = 1e-12)
  expect_identical(rank_one$fitted_rank, 1L)
  expect_null(rank_one$similarity)
})

testthat::test_that("evaluation requests bind the saved split, categorical levels and actual mutation inputs", {
  dataset <- rdy002_api("rdy002_generate_dataset")(51001L)
  plans <- rdy002_api("rdy002_make_split_plans")(dataset)
  root <- tempfile("rdy002-evaluation-request-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  dataset_path <- file.path(root, "dataset.rds")
  split_path <- file.path(root, "categorical-split.rds")
  saveRDS(dataset, dataset_path, version = 3L)
  saveRDS(plans$categorical, split_path, version = 3L)
  protocol <- rdy002_request_protocol_fixture()
  request_builder <- rdy002_api("rdy002_evaluation_request")
  cell <- list(seed = 51001L, regime = "strong_signal", lane = "categorical",
               method = "mixomics_diablo", cell_type = "categorical_candidate")
  job <- list(dataset_path = dataset_path, split_path = split_path, root = root,
              protocol = protocol, cell = cell)
  original <- request_builder(job)

  expect_identical(original$analysis$analysis_id, "rdy002-51001-categorical")
  expect_identical(original$analysis$outcome$levels, c("control", "case"))
  expect_identical(levels(original$study_record$outcome), c("control", "case"))
  expect_true(is.list(original$split_plan))
  expect_true(all(c("folds", "creation_hash") %in% names(original$split_plan)))
  expect_identical(original$split_plan, readRDS(split_path))
  expect_identical(original$integration$method, "mixomics_diablo")
  expect_identical(original$integration$max_fits, 15L)
  expect_identical(original$integration$candidates[[1L]]$id, "categorical-fixed")
  expect_identical(dim(original$integration$design_matrix), c(2L, 2L))
  expect_false(file.exists(file.path(root, "models")))

  fold <- original$split_plan$folds[[match("outer_01", vapply(original$split_plan$folds, `[[`, character(1L), "fold_id"))]]
  mutated_job <- job
  mutated_job$mutation <- list(mode = "categorical", test_unit_ids = fold$test_unit_ids)
  mutated <- request_builder(mutated_job)
  training_ids <- setdiff(dataset$unit_ids, fold$test_unit_ids)
  for (block_id in c("alpha", "beta")) {
    expect_identical(mutated$study_record$blocks[[block_id]][, training_ids, drop = FALSE],
                     original$study_record$blocks[[block_id]][, training_ids, drop = FALSE])
    expect_equal(mutated$study_record$blocks[[block_id]][, fold$test_unit_ids, drop = FALSE],
                 original$study_record$blocks[[block_id]][, fold$test_unit_ids, drop = FALSE] + 10)
    expect_false(identical(mutated$study_record$matrix_hashes[[block_id]],
                           original$study_record$matrix_hashes[[block_id]]))
  }
  expect_false(identical(mutated$study_record$outcome_hash, original$study_record$outcome_hash))
  expect_true(all(as.character(mutated$study_record$outcome[match(fold$test_unit_ids, dataset$unit_ids)]) !=
                  as.character(original$study_record$outcome[match(fold$test_unit_ids, dataset$unit_ids)])))
  expect_identical(mutated$split_plan, original$split_plan)
  expect_false(inherits(mutated$study_record$study, "EvaluationResult"))
})

testthat::test_that("a mutation stays unrun unless its original evaluation is qualified", {
  execute_payload <- rdy002_api("rdy002_execute_payload")
  save_atomic <- rdy002_api("rdy002_save_atomic")
  journal_path <- rdy002_api("rdy002_journal_path")
  root <- tempfile("rdy002-mutation-gate-")
  dir.create(file.path(root, "results"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  original_id <- "original-candidate-cell"
  journal <- list(run_id = "rdy002-no-fit-mutation", cells = data.frame(
    cell_id = original_id, status = "failed", stringsAsFactors = FALSE))
  save_atomic(journal, journal_path(root))
  job <- list(root = root, original_cell_id = original_id,
              cell = list(cell_type = "continuous_mutation", lane = "continuous"))

  result <- execute_payload(job)

  expect_identical(result$status, "unavailable")
  expect_identical(result$actual_fits, 0L)
  expect_match(result$reason, "original_evaluation_not_qualified")
  expect_null(result$mutation_check)
  expect_false(file.exists(file.path(root, "results", "mutation-cell.rds")))
  expect_identical(list.files(file.path(root, "results")), character())
})

testthat::test_that("failed and unrun cells yield an incomplete checksummed qualification manifest", {
  plan <- rdy002_api("rdy002_build_plan")(rdy002_protocol_fixture())
  execute_plan <- rdy002_api("rdy002_execute_plan")
  summarize <- rdy002_api("rdy002_compile_qualification_summary")
  publish <- rdy002_api("rdy002_publish_final_manifest")
  validate_manifest <- rdy002_api("rdy002_validate_manifest")
  read_journal <- rdy002_api("rdy002_read_journal")
  root <- tempfile("rdy002-incomplete-manifest-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  execute_plan(plan, root, function(cell, timeout_seconds, run_id) {
    expect_equal(timeout_seconds, cell$wall_seconds)
    list(status = "failed", reason = "injected no-fit cell failure", actual_fits = 0L,
         cleanup_verified = TRUE)
  }, max_cells = 1L)
  journal <- read_journal(root)
  summary <- summarize(root, journal)
  manifest <- publish(root)
  validated <- validate_manifest(manifest$path)

  expect_identical(summary$execution_status, "incomplete")
  expect_identical(summary$qualification_status, "incomplete")
  expect_equal(summary$planned_cells, 282L)
  expect_equal(summary$reserved_fits, 1L)
  expect_equal(as.integer(summary$status_counts$failed), 1L)
  expect_equal(as.integer(summary$status_counts$not_run), 281L)
  expect_equal(summary$strong_signal_recovery$pca$attempted, 0L)
  expect_identical(summary$strong_signal_recovery$pca$engineering_check, "incomplete")
  expect_true(all(vapply(summary$paired_deltas, function(item) {
    item$paired_bootstrap$valid_pairs == 0L && is.null(item$paired_bootstrap$interval)
  }, logical(1L))))
  expect_identical(summary$evaluation_uncertainty$method, "not_estimated")
  expect_equal(nrow(summary$failure_and_unrun_ledger), 282L)
  expect_identical(validated$core$qualification$qualification_status, "incomplete")
  expect_identical(validated$core$qualification$c06_publication,
                   "not_created; synthetic qualification remains separate from C-06 evidence")
  expect_equal(validated$core$actual_fits_known, 0L)
  expect_match(validated$core_sha256, "^[0-9a-f]{64}$")
  expect_identical(trimws(readLines(paste0(manifest$path, ".sha256"), warn = FALSE)[[1L]]),
                   rdy002_api("rdy002_sha256_file")(manifest$path))
  expect_true(file.exists(paste0(manifest$path, ".sha256")))
})

testthat::test_that("input writers refuse concurrent ownership and altered dataset, split or plan bytes", {
  protocol <- rdy002_protocol_fixture()
  attr(protocol, "rdy002_protocol_sha256") <- paste(rep("a", 64L), collapse = "")
  attr(protocol, "rdy002_markdown_sha256") <- paste(rep("b", 64L), collapse = "")
  write_inputs <- rdy002_api("rdy002_write_inputs")
  verify_inputs <- rdy002_api("rdy002_verify_inputs")
  lock_writer <- rdy002_api("rdy002_lock")
  unlock_writer <- rdy002_api("rdy002_unlock")
  hash_file <- rdy002_api("rdy002_sha256_file")
  root <- tempfile("rdy002-input-hash-witness-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  plan <- write_inputs(protocol, root)
  manifest_path <- file.path(root, "input-manifest.json")
  plan_path <- file.path(root, "ordered-plan.rds")
  manifest_hash <- hash_file(manifest_path)
  plan_hash <- hash_file(plan_path)

  lock <- lock_writer(root, "test-writer-held")
  expect_error(write_inputs(protocol, root), "Another runner owns the single-writer lock")
  unlock_writer(lock, "test-writer-held")
  expect_identical(hash_file(manifest_path), manifest_hash)
  expect_identical(hash_file(plan_path), plan_hash)
  expect_equal(plan$total_reserved_fits, 2550L)

  dataset_path <- file.path(root, "datasets", "51001.rds")
  original_dataset <- readRDS(dataset_path)
  changed_dataset <- original_dataset
  changed_dataset$y[[1L]] <- changed_dataset$y[[1L]] + 1
  saveRDS(changed_dataset, dataset_path, version = 3L)
  expect_error(verify_inputs(protocol, root), "Synthetic dataset identity/hash changed")
  expect_error(write_inputs(protocol, root), "Synthetic dataset identity/hash changed")
  saveRDS(original_dataset, dataset_path, version = 3L)

  split_path <- file.path(root, "split-plans", "51001-categorical.rds")
  original_split <- readRDS(split_path)
  changed_split <- original_split
  changed_split$creation_hash <- paste0(changed_split$creation_hash, "changed")
  saveRDS(changed_split, split_path, version = 3L)
  expect_error(verify_inputs(protocol, root), "Split-plan identity/hash changed")
  saveRDS(original_split, split_path, version = 3L)

  original_plan <- readRDS(plan_path)
  changed_plan <- original_plan
  changed_plan$cells$method[[1L]] <- "tampered-method"
  saveRDS(changed_plan, plan_path, version = 3L)
  expect_error(verify_inputs(protocol, root), "ordered-plan hash changed")
  saveRDS(original_plan, plan_path, version = 3L)
  expect_silent(verify_inputs(protocol, root))
  expect_identical(hash_file(manifest_path), manifest_hash)
})

testthat::test_that("worker refuses a payload whose bytes differ from the durable payload hash", {
  worker <- rdy002_api("rdy002_worker_main")
  save_atomic <- rdy002_api("rdy002_save_atomic")
  journal_path <- rdy002_api("rdy002_journal_path")
  release <- rdy002_api("rdy002_write_release")
  hash_file <- rdy002_api("rdy002_sha256_file")
  root <- tempfile("rdy002-payload-tamper-")
  dir.create(file.path(root, "payloads"), recursive = TRUE)
  dir.create(file.path(root, "releases"))
  dir.create(file.path(root, "results"))
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  run_id <- "payload-tamper-run"
  cell_id <- "payload-tamper-cell"
  payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
  saveRDS(list(no_fit_refusal_probe = TRUE, native_fits = 0L), payload_path, version = 3L)
  expected_payload_hash <- hash_file(payload_path)
  thread_names <- c("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS",
                    "VECLIB_MAXIMUM_THREADS", "BLIS_NUM_THREADS")
  withr::local_envvar(as.list(stats::setNames(rep("1", length(thread_names)), thread_names)))
  identity <- rdy002_api("rdy002_current_process_identity")(run_id, cell_id)
  identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  journal <- list(run_id = run_id,
    cells = data.frame(cell_id = cell_id, status = "reserved", stringsAsFactors = FALSE),
    child_identities = list(identity), child_tree_identities = list(list()),
    payload_hashes = list(expected_payload_hash))
  save_atomic(journal, journal_path(root))
  saveRDS(list(no_fit_refusal_probe = TRUE, native_fits = 2550L), payload_path, version = 3L)
  release(root, run_id, cell_id, identity, rdy002_api("rdy002_child_environment")())

  result <- worker(root, run_id, cell_id, wait_seconds = 0.1)

  expect_identical(result$status, "failed")
  expect_identical(result$reason, "payload_hash_mismatch")
  expect_identical(result$native_fits, 0L)
  expect_false(file.exists(file.path(root, "results", paste0(cell_id, ".rds"))))
})

testthat::test_that("protocol and resume identity reject changed protocol, output, runtime or source", {
  load_protocol <- rdy002_api("rdy002_load_protocol")
  validate_runtime <- rdy002_api("rdy002_validate_runtime")
  validate_resume <- rdy002_api("rdy002_validate_resume_identity")
  bad_protocol <- tempfile(fileext = ".json")
  writeLines('{"document_id":"RDY-002","schema_version":"1.0"}', bad_protocol)
  on.exit(unlink(bad_protocol), add = TRUE)
  expect_error(load_protocol(bad_protocol), "protocol")

  pinned_runtime <- list(
    R = "4.6.1", mixOmics = "6.36.0", MOFA2 = "1.22.1", mofapy2 = "0.7.5",
    blas_threads = 1L, openmp_threads = 1L
  )
  expect_silent(validate_runtime(pinned_runtime))
  changed_runtime <- pinned_runtime
  changed_runtime$MOFA2 <- "1.22.0"
  expect_error(validate_runtime(changed_runtime), "MOFA2")

  identity <- list(
    output_root = "/private/tmp/rdy002-run-a",
    protocol_sha256 = paste(rep("a", 64L), collapse = ""),
    source_sha256 = paste(rep("b", 64L), collapse = ""),
    runtime_sha256 = paste(rep("c", 64L), collapse = "")
  )
  expect_silent(validate_resume(identity, identity))
  for (field in names(identity)) {
    changed <- identity
    changed[[field]] <- paste0(identity[[field]], "-changed")
    expect_error(validate_resume(identity, changed), field)
  }
})

testthat::test_that("fresh standalone CLI enters no-fit plan and refuses unverified output volumes", {
  runner <- rdy002_runner_resource
  expect_true(is.character(runner) && length(runner) == 1L && file.exists(runner))
  project_root <- Sys.getenv("TRIOMICS_D_T09_PROJECT_ROOT", unset = "")
  if (!nzchar(project_root)) {
    project_root <- testthat::test_path("..", "..")
  }
  protocol_dir <- file.path(project_root, "docs", "implementation", "readiness")
  protocol_json <- file.path(protocol_dir, "RDY-002-c07-protocol.json")
  protocol_markdown <- file.path(protocol_dir, "RDY-002-c07-qualification-protocol.md")
  protocol_paths <- c(protocol_json, protocol_markdown)
  missing_protocols <- protocol_paths[!file_test("-f", protocol_paths)]
  if (length(missing_protocols)) {
    stop(
      "Missing frozen RDY-002 protocol files (", paste(basename(missing_protocols), collapse = ", "),
      "). Set TRIOMICS_D_T09_PROJECT_ROOT to the immutable source archive for installed package tests.",
      call. = FALSE
    )
  }
  output_root <- tempfile("rdy002-standalone-plan-")
  on.exit(unlink(output_root, recursive = TRUE), add = TRUE)
  command <- file.path(R.home("bin"), "Rscript")
  args <- c(
    "--vanilla", runner, "plan", "--protocol", protocol_json,
    "--protocol-markdown", protocol_markdown, "--output-root", output_root
  )
  output <- suppressWarnings(system2(command, vapply(args, shQuote, character(1L)),
    stdout = TRUE, stderr = TRUE))
  exit_code <- attr(output, "status")
  if (is.null(exit_code)) exit_code <- 0L
  expect_false(file.exists(file.path(output_root, "journal.rds")))
  if (identical(as.integer(exit_code), 0L)) {
    expect_true(file.exists(file.path(output_root, "ordered-plan.rds")))
    expect_equal(readRDS(file.path(output_root, "ordered-plan.rds"))$total_reserved_fits, 2550L)
  } else {
    expect_true(any(grepl("APFS|volume|DiskManagement", output)), info = paste(output, collapse = "\n"))
  }
})

testthat::test_that("a timed-out child is terminated without touching an unrelated process", {
  run_child <- rdy002_api("rdy002_run_child")
  spawn <- rdy002_api("rdy002_spawn_owned_child")
  terminate <- rdy002_api("rdy002_terminate_owned_child")
  running <- rdy002_api("rdy002_process_running")
  sleep <- Sys.which("sleep")
  expect_true(nzchar(sleep))
  shell <- normalizePath(Sys.which("bash"))
  expect_true(nzchar(shell))
  descendant_pid_file <- tempfile("rdy002-descendant-pid-")
  unrelated <- spawn(sleep, "60", run_id = "unrelated-timeout-test", cell_id = "unrelated-sleeper",
    stdout = "", stderr = "")
  on.exit(if (unrelated$process$is_alive()) {
    try(terminate(unrelated$process, unrelated$identity), silent = TRUE)
  }, add = TRUE)

  result <- run_child(
    shell, c("-c", paste("sleep 60 & echo $! >", shQuote(descendant_pid_file), "; wait")),
    per_call_seconds = 5, global_remaining_seconds = 3,
    stdout = "", stderr = ""
  )
  expect_identical(result$status, "timeout")
  expect_equal(result$effective_timeout_seconds, 3, tolerance = 1e-8)
  expect_true(unrelated$process$is_alive())
  expect_true(running(unrelated$identity$pid, unrelated$identity$create_time))
  if (!is.null(result$process)) expect_false(result$process$is_alive())
  expect_true(isTRUE(result$cleanup_verified))
  expect_true(file.exists(descendant_pid_file))
  descendant_pid <- as.integer(readLines(descendant_pid_file, warn = FALSE)[[1L]])
  expect_false(rdy002_api("rdy002_process_running")(descendant_pid))
  unlink(descendant_pid_file)
})

testthat::test_that("a worker without its exact persisted release token cannot invoke payload", {
  worker <- rdy002_api("rdy002_worker_main")
  control_root <- tempfile("rdy002-release-")
  dir.create(control_root)
  on.exit(unlink(control_root, recursive = TRUE), add = TRUE)
  called <- FALSE

  result <- worker(
    control_root, run_id = "run-a", cell_id = "cell-a",
    payload = function() called <<- TRUE, wait_seconds = 0.05
  )
  expect_identical(result$status, "release_missing")
  expect_false(called)

  release <- rdy002_api("rdy002_write_release")
  release(control_root, "run-b", "cell-a", list(pid = 1L, create_time = 1))
  wrong_run <- worker(
    control_root, run_id = "run-a", cell_id = "cell-a",
    payload = function() called <<- TRUE, wait_seconds = 0.05
  )
  expect_identical(wrong_run$status, "release_mismatch")
  expect_false(called)
})

testthat::test_that("PID reuse and failed inspection never authorize signalling", {
  spawn <- rdy002_api("rdy002_spawn_owned_child")
  identity <- rdy002_api("rdy002_process_identity")
  terminate <- rdy002_api("rdy002_terminate_owned_child")
  sleep <- Sys.which("sleep")
  expect_true(nzchar(sleep))

  owned <- tryCatch(spawn(sleep, "5", run_id = "run-identity", cell_id = "cell-identity"), error = function(error) error)
  if (inherits(owned, "error")) {
    expect_match(conditionMessage(owned), "supervis|process|Operation not permitted")
  } else {
    on.exit(if (owned$process$is_alive()) owned$process$kill(), add = TRUE)
    saved <- identity(owned$process, owned$run_id, owned$cell_id)
    reused <- saved
    reused$create_time <- saved$create_time + 60
    expect_error(terminate(owned$process, reused), "identity")
    expect_true(owned$process$is_alive())
    expect_error(
      terminate(owned$process, saved, inspect = function(...) stop("inspection denied")),
      "inspection denied"
    )
    expect_true(owned$process$is_alive())
    termination <- tryCatch(terminate(owned$process, saved), error = function(error) error)
    if (inherits(termination, "error")) {
      expect_match(conditionMessage(termination), "cleanup|Operation not permitted")
      expect_false(owned$process$is_alive())
    } else {
      expect_true(termination$verified_stopped)
      expect_false(owned$process$is_alive())
    }
  }
})

testthat::test_that("parent-death probe publishes complete handoffs and reaps its coordinator on error", {
  probe <- rdy002_api("rdy002_probe_parent_death_cleanup")
  process_running <- rdy002_api("rdy002_process_running")
  fixture <- tempfile("rdy002-probe-publication-")
  dir.create(fixture)
  injected_runner <- file.path(fixture, "injected-runner.R")
  runner_literal <- encodeString(rdy002_runner_resource, quote = '"')
  fixture_literal <- encodeString(fixture, quote = '"')
  writeLines(c(
    "saveRDS <- function(object, file, ...) {",
    "  targets <- c('owned-dummy-tree.launch.rds', 'descendant.rds', 'metadata.rds')",
    "  filename <- basename(file)",
    "  matched <- targets[filename == targets | startsWith(filename, paste0('.', targets, '-'))]",
    "  if (length(matched) == 1L) {",
    "    writeBin(as.raw(c(31L, 139L)), file)",
    "    visible <- file.exists(file.path(dirname(file), matched))",
    paste0("    base::saveRDS(visible, file.path(", fixture_literal, ", matched))"),
    "  }",
    "  base::saveRDS(object, file, ...)",
    "}",
    "assign('saveRDS', saveRDS, envir=globalenv())",
    paste0("sys.source(", runner_literal, ", envir=environment())")
  ), injected_runner)

  metadata <- NULL
  probe_root <- NULL
  removal_attempted <- FALSE
  wait_for_receipt <- function(path) {
    deadline <- Sys.time() + 30
    while (!file.exists(path) && Sys.time() < deadline) Sys.sleep(0.02)
    file.exists(path)
  }
  on.exit({
    # Keep a broken probe from leaving the test-owned coordinator alive.
    if (!is.null(probe_root)) {
      paths <- rdy002_api("rdy002_watchdog_paths")(file.path(probe_root, "run"), "owned-dummy-tree")
      if (file.exists(paths$plan)) {
        saved <- readRDS(paths$plan)$coordinator
        if (process_running(saved$pid, saved$create_time)) {
          created <- as.POSIXct(saved$create_time, origin = "1970-01-01", tz = "UTC")
          ps::ps_kill(ps::ps_handle(saved$pid, created))
          if (file.exists(paths$ready)) wait_for_receipt(paths$receipt)
        }
      }
      unlink(probe_root, recursive = TRUE)
    }
    unlink(fixture, recursive = TRUE)
  }, add = TRUE)

  probe_env <- new.env(parent = environment(probe))
  probe_env$tempfile <- function(...) {
    probe_root <<- base::tempfile(...)
    probe_root
  }
  probe_env$readRDS <- function(path) {
    metadata <<- base::readRDS(path)
    stop("injected metadata reader failure")
  }
  probe_env$unlink <- function(path, ...) {
    removal_attempted <<- TRUE
    invisible(0L)
  }
  environment(probe) <- probe_env

  outcome <- tryCatch(probe(injected_runner), error = identity)
  if (!inherits(outcome, "error")) {
    fail(outcome$reason)
    return(invisible(NULL))
  }
  expect_identical(conditionMessage(outcome), "injected metadata reader failure")
  expect_type(metadata, "list")
  for (handoff in c("owned-dummy-tree.launch.rds", "descendant.rds", "metadata.rds")) {
    expect_identical(readRDS(file.path(fixture, handoff)), FALSE, info = handoff)
  }
  expect_false(removal_attempted)
  coordinator_alive <- process_running(metadata$coordinator$pid, metadata$coordinator$create_time)
  expect_false(coordinator_alive)
  if (coordinator_alive) return(invisible(NULL))

  receipt_exists <- wait_for_receipt(metadata$paths$receipt)
  expect_true(receipt_exists)
  if (!receipt_exists) return(invisible(NULL))
  receipt <- readRDS(metadata$paths$receipt)
  expect_identical(receipt$status, "parent_lost_cleanup_verified")
  expect_identical(receipt$native_fits, 0L)
  expect_false(process_running(metadata$child$pid, metadata$child$create_time))
  expect_false(process_running(metadata$descendant$pid, metadata$descendant$create_time))
})

testthat::test_that("the host supervisor reaps a parent-abandoned dummy process tree", {
  probe <- rdy002_api("rdy002_probe_parent_death_cleanup")
  result <- probe(rdy002_runner_resource)

  expect_identical(result$native_fits, 0L)
  expect_identical(result$status, "qualified", info = result$reason)
  expect_true(result$parent_exited)
  expect_true(result$watchdog_exited)
  expect_identical(result$watchdog_receipt_status, "parent_lost_cleanup_verified")
  expect_true(result$owned_root_stopped)
  expect_true(result$owned_descendants_stopped)
  expect_true(result$unrelated_process_alive)
})

testthat::test_that("the direct no-fit worker clock bounds bootstrap, action and total elapsed time", {
  timeout <- rdy002_api("rdy002_cli_no_fit_timeout")
  expect_null(timeout(59.99))
  expect_identical(timeout(60), "worker CLI exceeded 60 second namespace bootstrap bound")
  expect_null(timeout(31.99, phase_seconds = 2))
  expect_identical(timeout(32, phase_seconds = 2), "worker CLI exceeded 30 second no-fit action bound")
  expect_null(timeout(89, phase_seconds = 59.5))
  expect_identical(timeout(89.5, phase_seconds = 59.5), "worker CLI exceeded 30 second no-fit action bound")
  expect_identical(timeout(90, phase_seconds = 59.5), "worker CLI exceeded 90 second hard no-fit bound")
  expect_identical(timeout(15, phase_seconds = 2, previous_seconds = 16),
    "worker CLI elapsed clock is nonfinite or moved backward")
  expect_identical(timeout(NA_real_), "worker CLI elapsed clock is nonfinite or moved backward")
})

testthat::test_that("standalone worker CLI consumes only the persisted no-fit release handshake", {
  probe <- rdy002_api("rdy002_probe_worker_cli")
  result <- probe(rdy002_runner_resource)
  expect_identical(result$native_fits, 0L)
  expect_identical(result$actual_fits, 0L)
  expect_identical(result$status, "complete", info = paste(result$reason,
    if (is.null(result$probe_root)) "" else result$probe_root,
    if (is.null(result$diagnostic_path)) "" else result$diagnostic_path, sep = " | "))
  expect_identical(result$exit_status, 0L)
  expect_identical(result$split_context_code, "C_EVAL_CONTEXT_MISMATCH")
  expect_identical(result$mofa_code, "C_NA_CAPABILITY")
  expect_identical(result$runtime_environment[["TRIOMICS_MOFA_PYTHON"]], "/rdy002-no-fit-python-sentinel")
  expect_true(all(c("R_LIBS_USER", "TMPDIR") %in% names(result$runtime_environment)))
  expect_true(is.finite(result$timing$bootstrap_seconds))
  expect_true(result$timing$bootstrap_seconds <= result$timing$phase_ready_observed_seconds)
  expect_true(result$timing$phase_ready_observed_seconds < 60)
  expect_true(result$timing$post_release_seconds >= result$timing$phase_ready_observed_seconds)
  expect_true(result$timing$action_seconds_upper_bound < 30)
  expect_true(result$timing$post_release_seconds < 90)
})

testthat::test_that("a source worker obtains durable release while its namespace bind is gated", {
  source_root <- tempfile("rdy002-source-binding-")
  dir.create(file.path(source_root, "R"), recursive = TRUE)
  dir.create(file.path(source_root, "inst", "qualification"), recursive = TRUE)
  on.exit(unlink(source_root, recursive = TRUE), add = TRUE)
  runner <- file.path(source_root, "inst", "qualification", "run-c07-qualification.R")
  stopifnot(file.copy(rdy002_runner_resource, runner))
  writeLines(c("Package: triomics", "Version: 0.0.1", "Title: Source Binding Fixture",
    "Description: Blocks namespace loading until the coordinator releases the worker.",
    "License: GPL-3", "Encoding: UTF-8"), file.path(source_root, "DESCRIPTION"))
  writeLines(character(), file.path(source_root, "NAMESPACE"))
  writeLines(c(
    ".onLoad <- function(libname, pkgname) {",
    "  args <- commandArgs(TRUE)",
    "  release <- file.path(args[[2L]], 'releases', paste0(args[[4L]], '.json'))",
    "  source_root <- getNamespaceInfo(asNamespace(pkgname), 'path')",
    "  saveRDS(file.exists(release), file.path(source_root, 'binding-started.rds'))",
    "  while (!file.exists(file.path(source_root, 'binding-gate'))) Sys.sleep(0.02)",
    "  stop('injected source namespace load refusal')",
    "}"
  ), file.path(source_root, "R", "binding.R"))

  observed <- tryCatch(rdy002_api("rdy002_probe_worker_cli")(runner, root_parent = source_root,
    after_release = function(root, run_id, cell_id, identity) {
      stopifnot(file.exists(file.path(root, "releases", paste0(cell_id, ".json"))))
      file.create(file.path(source_root, "binding-gate"))
    }), error = identity)
  reason <- if (inherits(observed, "error")) conditionMessage(observed) else observed$reason
  expect_identical(observed$exit_status, 1L, info = reason)
  expect_match(reason, "injected source namespace load refusal")
  started <- file.path(source_root, "binding-started.rds")
  expect_true(file.exists(started))
  if (file.exists(started)) expect_true(readRDS(started))
  expect_identical(observed$native_fits, 0L)
})

testthat::test_that("the direct no-fit probe refuses a phase marker from another release", {
  probe <- rdy002_api("rdy002_probe_worker_cli")
  observed <- probe(rdy002_runner_resource,
    root_parent = Sys.getenv("RDY002_TEST_EVIDENCE_DIR", unset = tempdir()),
    release_writer = function(root, run_id, cell_id, identity, child_environment) {
      phase_path <- rdy002_api("rdy002_cli_no_fit_phase_path")(root, cell_id)
      rdy002_api("rdy002_save_atomic")(list(schema = "RDY-002-cli-no-fit-phase-ready-1",
        worker_identity = identity, release_nonce = "different-release", bootstrap_seconds = 0),
        phase_path, overwrite = FALSE)
      rdy002_api("rdy002_write_release")(root, run_id, cell_id, identity, child_environment)
    })
  on.exit(if (isTRUE(observed$cleanup_verified)) unlink(observed$probe_root, recursive = TRUE), add = TRUE)
  expect_identical(observed$status, "blocked_process_inspection")
  expect_match(observed$reason, "phase-ready evidence did not match the verified release and worker")
  expect_true(observed$cleanup_verified, info = observed$reason)
  expect_null(observed$timing$bootstrap_seconds)
  expect_false(rdy002_api("rdy002_process_running")(observed$child_identity$pid,
    observed$child_identity$create_time))
})

testthat::test_that("standalone worker CLI unwinds an injected release failure by exact identity", {
  probe <- rdy002_api("rdy002_probe_worker_cli")
  result <- probe(rdy002_runner_resource,
    release_writer = function(...) stop("injected release writer failure"),
    root_parent = Sys.getenv("RDY002_TEST_EVIDENCE_DIR", unset = tempdir()))
  expect_identical(result$status, "blocked_process_inspection")
  expect_match(result$reason, "injected release writer failure")
  expect_identical(result$native_fits, 0L)
  expect_identical(result$actual_fits, 0L)
  expect_true(result$cleanup_verified, info = result$reason)
  expect_true(file.exists(result$diagnostic_path))
  root <- result$probe_root
  diagnostic <- readRDS(result$diagnostic_path)
  expect_identical(diagnostic$status, "blocked_process_inspection")
  expect_true(diagnostic$cleanup$verified_stopped)
  expect_identical(diagnostic$child_identity$run_id, diagnostic$run_id)
  expect_identical(diagnostic$worker_ready_status, "ready_verified")
  expect_identical(diagnostic$spawn_identity$pid, diagnostic$ready_identity$pid)
  expect_true(rdy002_api("rdy002_same_creation_time")(diagnostic$spawn_identity$create_time,
    diagnostic$ready_identity$create_time))
  expect_identical(diagnostic$current_identity$command_line, diagnostic$ready_identity$command_line)
  expect_true(rdy002_api("rdy002_worker_argv_matches")(diagnostic$ready_identity$command_line,
    rdy002_runner_resource, "worker", root, diagnostic$run_id, diagnostic$cell_id))
  expect_false(rdy002_api("rdy002_process_running")(result$child_identity$pid,
    result$child_identity$create_time))
  if (isTRUE(result$cleanup_verified)) unlink(result$probe_root, recursive = TRUE)
})

testthat::test_that("standalone worker CLI unwinds a post-release exception before deleting evidence", {
  probe <- rdy002_api("rdy002_probe_worker_cli")
  failure <- tryCatch(probe(rdy002_runner_resource,
    root_parent = Sys.getenv("RDY002_TEST_EVIDENCE_DIR", unset = tempdir()),
    after_release = function(root, ...) {
    stop(structure(list(message = "injected post-handoff exception", call = NULL,
      probe_root = root), class = c("rdy002_injected_cli_unwind", "error", "condition")))
  }), error = function(error) error)
  expect_s3_class(failure, "rdy002_injected_cli_unwind")
  root <- failure$probe_root
  diagnostic_path <- file.path(root, "diagnostic.rds")
  expect_true(dir.exists(root))
  expect_true(file.exists(diagnostic_path))
  diagnostic <- readRDS(diagnostic_path)
  expect_match(diagnostic$reason, "unwound before verified completion")
  expect_true(diagnostic$cleanup$verified_stopped, info = diagnostic$cleanup$reason %||% "")
  expect_identical(diagnostic$worker_ready_status, "ready_verified")
  expect_identical(diagnostic$spawn_identity$pid, diagnostic$ready_identity$pid)
  expect_true(rdy002_api("rdy002_same_creation_time")(diagnostic$spawn_identity$create_time,
    diagnostic$ready_identity$create_time))
  expect_identical(diagnostic$current_identity$command_line, diagnostic$ready_identity$command_line)
  expect_true(any(vapply(diagnostic$artifacts, function(item) {
    grepl("/releases/", item$path, fixed = TRUE) && isTRUE(item$exists)
  }, logical(1L))))
  expect_false(rdy002_api("rdy002_process_running")(diagnostic$child_identity$pid,
    diagnostic$child_identity$create_time))
  if (isTRUE(diagnostic$cleanup$verified_stopped)) unlink(root, recursive = TRUE)
})

rdy002_run_cli_log_fault <- function(fail_after_release) {
  runner <- new.env(parent = rdy002_test_env)
  sys.source(rdy002_runner_resource, envir = runner)
  spawn <- runner$rdy002_spawn_owned_child
  save_atomic <- runner$rdy002_save_atomic
  child <- identity <- root <- NULL
  runner$rdy002_spawn_owned_child <- function(...) {
    child <<- spawn(...)
    child
  }
  runner$readLines <- function(con, ...) {
    if (identical(con, file.path(root, "worker.stderr.log"))) stop("injected diagnostic log read failure")
    if (identical(con, file.path(root, "worker.stdout.log"))) warning("injected diagnostic log read warning")
    base::readLines(con, ...)
  }
  runner$rdy002_save_atomic <- function(value, path, ...) {
    if (fail_after_release && identical(value$cleanup$status, "cleanup pending")) {
      stop("injected pending diagnostic write failure")
    }
    save_atomic(value, path, ...)
  }
  on.exit({
    if (!is.null(identity) && child$process$is_alive() &&
        identical(runner$rdy002_process_pid_readback(identity$pid, identity)$state, "exact")) {
      runner$rdy002_terminate_owned_child(child$process, identity)
    }
    if (!is.null(root) && !child$process$is_alive()) unlink(root, recursive = TRUE)
  }, add = TRUE)
  primary <- structure(list(message = "injected primary CLI failure", call = NULL),
    class = c("rdy002_injected_cli_failure", "error", "condition"))
  observed <- tryCatch(runner$rdy002_probe_worker_cli(rdy002_runner_resource,
    root_parent = Sys.getenv("RDY002_TEST_EVIDENCE_DIR", unset = tempdir()),
    release_writer = function(probe_root, run_id, cell_id, ready_identity, child_environment) {
      root <<- probe_root
      identity <<- ready_identity
      stopifnot(identical(runner$rdy002_process_pid_readback(identity$pid, identity)$state, "exact"))
      # Hold the exact no-fit worker past the fault so ordinary exit cannot satisfy the test.
      ps::ps_suspend(ps::ps_handle(identity$pid))
      writeLines("retained stdout evidence", file.path(root, "worker.stdout.log"))
      writeLines("unreadable stderr evidence", file.path(root, "worker.stderr.log"))
      if (!fail_after_release) stop(primary)
      runner$rdy002_write_release(root, run_id, cell_id, identity, child_environment)
    },
    after_release = function(...) stop(primary)), error = function(error) error)
  if (is.null(identity)) {
    if (inherits(observed, "error")) stop(observed)
    stop(observed$reason, call. = FALSE)
  }
  live_after_unwind <- child$process$is_alive()
  pid_state <- runner$rdy002_process_pid_readback(identity$pid, identity)$state
  group <- runner$rdy002_process_group_members(identity$process_group_id)
  diagnostic_path <- file.path(root, "diagnostic.rds")
  diagnostic <- if (file.exists(diagnostic_path)) readRDS(diagnostic_path) else NULL
  list(observed = observed, primary = primary, live_after_unwind = live_after_unwind,
    pid_state = pid_state, group = group, diagnostic = diagnostic)
}

rdy002_expect_cli_log_fault_cleanup <- function(outcome, release_exists) {
  expect_false(outcome$live_after_unwind)
  expect_true(outcome$pid_state %in% c("absent", "exited"))
  expect_equal(nrow(outcome$group), 0L)
  diagnostic <- outcome$diagnostic
  expect_true(is.list(diagnostic))
  expect_true(diagnostic$cleanup$verified_stopped)
  expect_identical(diagnostic$worker_ready_status, "ready_verified")
  expect_identical(diagnostic$stdout, "retained stdout evidence")
  expect_identical(diagnostic$stderr, NA_character_)
  expect_match(paste(diagnostic$log_read_errors[["worker.stderr.log"]], collapse = ""),
    "injected diagnostic log read failure")
  expect_identical(diagnostic$log_read_warnings[["worker.stdout.log"]], "injected diagnostic log read warning")
  release <- Filter(function(item) grepl("/releases/", item$path, fixed = TRUE), diagnostic$artifacts)
  expect_identical(vapply(release, function(item) item$exists, logical(1L)), release_exists)
}

testthat::test_that("diagnostic log failure cannot preempt exact cleanup after release writing fails", {
  outcome <- rdy002_run_cli_log_fault(fail_after_release = FALSE)
  expect_identical(outcome$observed$status, "blocked_process_inspection")
  expect_match(paste(outcome$observed$reason, collapse = ""), "injected primary CLI failure")
  expect_true(outcome$observed$cleanup_verified)
  expect_identical(outcome$observed$actual_fit_count_basis, "no_worker_release")
  rdy002_expect_cli_log_fault_cleanup(outcome, release_exists = FALSE)
})

testthat::test_that("diagnostic log failure cannot preempt exact cleanup after a post-release exception", {
  outcome <- rdy002_run_cli_log_fault(fail_after_release = TRUE)
  expect_identical(outcome$observed, outcome$primary)
  rdy002_expect_cli_log_fault_cleanup(outcome, release_exists = TRUE)
})

testthat::test_that("no-fit refusals preserve typed C-06 and MOFA errors without complete evidence", {
  check_refusals <- rdy002_api("rdy002_run_no_fit_refusals")
  refusals <- check_refusals()

  expect_identical(refusals$split_context$code, "C_EVAL_CONTEXT_MISMATCH")
  expect_identical(refusals$mofa_all_missing_feature$code, "C_NA_CAPABILITY")
  expect_identical(refusals$native_fits, 0L)
  expect_false(any(vapply(refusals, function(item) {
    inherits(item, "EvaluationResult") || inherits(item, "IntegrationResult")
  }, logical(1))))
  expect_false(any(c("evaluation_evidence", "c06_evidence") %in% names(refusals)))
})

testthat::test_that("a persisted cleanup block cannot be cleared by a later resume", {
  plan <- rdy002_api("rdy002_build_plan")(rdy002_protocol_fixture())
  execute_plan <- rdy002_api("rdy002_execute_plan")
  read_journal <- rdy002_api("rdy002_read_journal")
  root <- tempfile("rdy002-resume-cleanup-block-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  first <- execute_plan(plan, root, function(cell, timeout_seconds, run_id) {
    list(status = "cleanup_unverified", reason = "injected unknown child ownership",
         actual_fits = NA_integer_, cleanup_verified = FALSE)
  }, max_cells = 1L)
  expect_true(first$run_blocked)
  expect_identical(first$cells$status[[1L]], "cleanup_unverified")

  later_calls <- character()
  expect_error(execute_plan(plan, root, function(cell, timeout_seconds, run_id) {
    later_calls <<- c(later_calls, cell$cell_id)
    list(status = "failed", reason = "must not launch", actual_fits = 0L, cleanup_verified = TRUE)
  }, max_cells = 1L), "blocked|cleanup")
  after <- read_journal(root)
  expect_length(later_calls, 0L)
  expect_true(after$run_blocked)
  expect_true(all(after$cells$status[-1L] == "not_run"))
  expect_match(after$run_blocked_reason, "cleanup")
})

testthat::test_that("fast fork-and-exit uncertainty refuses, while a live owner proves cleanup", {
  verify_finished <- rdy002_api("rdy002_verify_finished_tree")
  running <- rdy002_api("rdy002_process_running")
  same_creation <- rdy002_api("rdy002_same_creation_time")
  bash <- Sys.which("bash")
  sleep <- Sys.which("sleep")
  expect_true(nzchar(bash))
  expect_true(nzchar(sleep))

  root <- tempfile("rdy002-fast-fork-exit-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  child_pid_file <- file.path(root, "orphan.pid")
  shell <- paste0("sleep 30 & echo $! > ", shQuote(child_pid_file), "; sleep 0.25; exit 0")
  worker <- processx::process$new(bash, c("-c", shell, "rdy002-fast-exit", "run-fast", "cell-fast", root),
    cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE, stdout = "", stderr = "")
  identity <- rdy002_api("rdy002_process_identity")(worker, "run-fast", "cell-fast")
  on.exit(if (worker$is_alive()) try(worker$kill(), silent = TRUE), add = TRUE)
  deadline <- Sys.time() + 3
  while (!file.exists(child_pid_file) && Sys.time() < deadline) Sys.sleep(0.01)
  expect_true(file.exists(child_pid_file))
  worker$wait(3000)
  descendant_pid <- as.integer(readLines(child_pid_file, warn = FALSE)[[1L]])
  descendant_handle <- ps::ps_handle(descendant_pid)
  descendant_time <- as.numeric(ps::ps_create_time(descendant_handle))
  on.exit({
    if (tryCatch(running(descendant_pid, descendant_time), error = function(error) FALSE)) {
      handle <- tryCatch(ps::ps_handle(descendant_pid), error = function(error) NULL)
      if (!is.null(handle) && same_creation(ps::ps_create_time(handle), descendant_time)) {
        try(ps::ps_send_signal(handle, ps::signals()[["SIGKILL"]]), silent = TRUE)
      }
    }
  }, add = TRUE)

  unrelated <- processx::process$new(sleep, "30", cleanup = FALSE,
    cleanup_tree = FALSE, supervise = FALSE, stdout = "", stderr = "")
  unrelated_identity <- rdy002_api("rdy002_process_identity")(unrelated, "run-unrelated", "cell-unrelated")
  on.exit(if (unrelated$is_alive()) try(unrelated$kill(), silent = TRUE), add = TRUE)
  expect_true(running(descendant_pid, descendant_time))

  expect_error(verify_finished(identity, list()), "anchor|descendants")
  expect_true(running(descendant_pid, descendant_time))
  expect_true(unrelated$is_alive())
  expect_false(identical(unrelated_identity$pid, identity$pid))

  probe <- rdy002_api("rdy002_probe_fast_fork_exit_cleanup")
  qualified <- probe(rdy002_runner_resource)
  expect_identical(qualified$status, "qualified", info = qualified$reason)
  expect_identical(qualified$native_fits, 0L)
  expect_true(qualified$anchor_stopped)
  expect_true(qualified$descendant_stopped)
  expect_true(qualified$private_group_empty)
  expect_true(qualified$unrelated_process_alive)
})

testthat::test_that("watchdog tree inspection distinguishes root exit, vanished descendants, and refusal", {
  recover <- rdy002_api("rdy002_watchdog_process_tree_snapshot")
  tree_error <- rdy002_api("rdy002_process_tree_error")
  identity <- list(pid = 101L, create_time = 10, run_id = "run-tree-probe",
    cell_id = "cell-tree-probe", executable = "/fixture/worker",
    command_line = c("worker", "root"), process_group_id = 90L,
    output_root = "/fixture/output")
  watchdog <- list(pid = 90L, create_time = 9, run_id = identity$run_id,
    cell_id = identity$cell_id, process_group_id = 90L)
  observer <- list(pid = 102L, create_time = 11, run_id = identity$run_id,
    cell_id = identity$cell_id, process_group_id = 90L)
  deadline <- as.numeric(Sys.time()) + 5
  records <- list()
  events <- character()
  persist <- function(record) {
    records[[length(records) + 1L]] <<- record
    events <<- c(events, paste0("persist-", record$attempt))
    paste0("diagnostic-", record$attempt)
  }

  missing_descendant <- tree_error("recursive descendant enumeration", identity,
    simpleError("No such process, pid 202, ???"))
  calls <- 0L
  transient <- recover(identity, watchdog, observer,
    list(list(pid = 203L, create_time = 8, run_id = identity$run_id,
      cell_id = identity$cell_id)), deadline,
    snapshot = function(saved) {
      calls <<- calls + 1L
      if (calls == 1L) stop(missing_descendant)
      expect_identical(events, "persist-1")
      list(list(pid = 204L, create_time = 12, run_id = identity$run_id,
        cell_id = identity$cell_id))
    },
    readback = function(pid, expected = NULL) {
      if (identical(as.integer(pid), identity$pid)) list(state = "exact", pid = pid,
        create_time = identity$create_time) else list(state = "absent", pid = pid)
    }, persist = persist)
  expect_identical(transient$status, "ok")
  expect_identical(transient$attempts, 2L)
  expect_identical(calls, 2L)
  expect_identical(transient$diagnostic_paths, "diagnostic-1")
  expect_identical(records[[1L]]$root_readback$state, "exact")
  expect_identical(records[[1L]]$subject_readback$state, "absent")
  expect_identical(records[[1L]]$saved_descendants[[1L]]$pid, 203L)

  records <- list()
  events <- character()
  calls <- 0L
  root_exit <- tree_error("root identity", identity,
    simpleError(paste("No such process, pid", identity$pid)),
    subject_pid = identity$pid, failure_kind = "missing_process")
  exited <- recover(identity, watchdog, observer, list(), deadline,
    snapshot = function(saved) { calls <<- calls + 1L; stop(root_exit) },
    readback = function(pid, expected = NULL) list(state = "absent", pid = pid),
    persist = persist)
  expect_identical(exited$status, "root_exited")
  expect_identical(calls, 1L)
  expect_identical(records[[1L]]$worker_identity$pid, identity$pid)
  expect_identical(records[[1L]]$root_readback$state, "absent")

  records <- list()
  events <- character()
  calls <- 0L
  permission <- tree_error("recursive descendant enumeration", identity,
    simpleError("Permission denied"))
  refused <- recover(identity, watchdog, observer, list(), deadline,
    snapshot = function(saved) { calls <<- calls + 1L; stop(permission) },
    readback = function(pid, expected = NULL) list(state = "exact", pid = pid),
    persist = persist)
  expect_identical(refused$status, "inspection_failed")
  expect_identical(calls, 1L)
  expect_identical(records[[1L]]$failure_kind, "permission_denied")
  expect_match(refused$reason, "Permission denied")

  records <- list()
  events <- character()
  calls <- 0L
  reused <- recover(identity, watchdog, observer, list(), deadline,
    snapshot = function(saved) { calls <<- calls + 1L; stop(missing_descendant) },
    readback = function(pid, expected = NULL) list(state = "changed", pid = pid),
    persist = persist)
  expect_identical(reused$status, "inspection_failed")
  expect_identical(calls, 1L)
  expect_identical(reused$root_readback$state, "changed")
})

testthat::test_that("a childless normal exit remains a valid cleanup result", {
  worker <- processx::process$new(Sys.which("bash"), c("-c", "sleep 0.25; exit 0", "rdy002-childless"),
    cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE, stdout = "", stderr = "")
  identity <- rdy002_api("rdy002_process_identity")(worker, "run-childless", "cell-childless")
  worker$wait(3000)
  cleanup <- rdy002_api("rdy002_verify_finished_tree")(identity, list())
  expect_true(cleanup$verified_stopped)
  expect_identical(cleanup$descendant_pids, integer())
})

testthat::test_that("watchdog startup uncertainty is not mislabeled as verified cleanup", {
  launch <- rdy002_api("rdy002_launch_execute_cell")
  build_plan <- rdy002_api("rdy002_build_plan")
  protocol <- rdy002_request_protocol_fixture()
  plan <- build_plan(protocol)
  cell <- as.list(plan$cells[1L, , drop = FALSE])
  root <- tempfile("rdy002-startup-uncertain-")
  dir.create(file.path(root, "payloads"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  manifest <- list(datasets = stats::setNames(lapply(51001:51010, function(seed) {
    list(path = file.path(root, "datasets", paste0(seed, ".rds")))
  }), as.character(51001:51010)))

  names_to_restore <- c("rdy002_verify_inputs", "rdy002_payload_hash_to_journal",
                        "rdy002_runner_path", "rdy002_spawn_cell_watchdog")
  originals <- lapply(names_to_restore, get, envir = rdy002_test_env, inherits = TRUE)
  names(originals) <- names_to_restore
  on.exit(for (name in names(originals)) assign(name, originals[[name]], envir = rdy002_test_env), add = TRUE)
  assign("rdy002_verify_inputs", function(protocol, output_root) list(plan = plan, manifest = manifest),
         envir = rdy002_test_env)
  assign("rdy002_payload_hash_to_journal", function(...) invisible(TRUE), envir = rdy002_test_env)
  assign("rdy002_runner_path", function() rdy002_runner_resource, envir = rdy002_test_env)
  uncertain <- structure(list(message = "injected live watchdog with unknown identity", call = NULL,
                              cleanup_verified = FALSE), class = c("error", "condition"))
  assign("rdy002_spawn_cell_watchdog", function(...) stop(uncertain), envir = rdy002_test_env)

  outcome <- launch(cell, timeout = 30, run_id = "run-startup-uncertain", root, protocol)

  expect_false(outcome$cleanup_verified)
  expect_identical(outcome$status, "cleanup_unverified")
  expect_true(is.na(outcome$actual_fits) || identical(outcome$actual_fits, 0L))
})

testthat::test_that("pre-call markers do not count as native entry; verified entries retain failures", {
  build_plan <- rdy002_api("rdy002_build_plan")
  execute_plan <- rdy002_api("rdy002_execute_plan")
  read_journal <- rdy002_api("rdy002_read_journal")
  save_atomic <- rdy002_api("rdy002_save_atomic")
  summarize <- rdy002_api("rdy002_compile_qualification_summary")
  marker_path <- rdy002_api("rdy002_native_fit_marker_path")
  sha256_file <- rdy002_api("rdy002_sha256_file")
  current_identity <- rdy002_api("rdy002_current_process_identity")
  write_release <- rdy002_api("rdy002_write_release")
  child_environment <- rdy002_api("rdy002_child_environment")()
  protocol <- rdy002_protocol_fixture()
  plan <- build_plan(protocol)
  root <- tempfile("rdy002-native-entry-accounting-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  execute_plan(plan, root, function(...) stop("no native execution in this test"), max_cells = 0L)
  journal <- read_journal(root)
  target <- journal$cells$cell_type %in% c("pca", "mofa_primary") &
    journal$cells$regime == "strong_signal"
  run_id <- journal$run_id
  indices <- which(target)
  expect_length(indices, 20L)
  for (index in indices) {
    cell_id <- journal$cells$cell_id[[index]]
    method <- as.character(journal$cells$method[[index]])
    journal$cells$status[[index]] <- "reserved"
    journal$cells$reserved_at[[index]] <- as.numeric(Sys.time())
    identity <- current_identity(run_id, cell_id)
    identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    journal$child_identities[[index]] <- identity
    payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
    dir.create(dirname(payload_path), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(root = root, run_id = run_id,
      cell = list(cell_id = cell_id, method = method)), payload_path, version = 3L)
    payload_hash <- sha256_file(payload_path)
    journal$payload_hashes[[index]] <- payload_hash
    save_atomic(journal, rdy002_api("rdy002_journal_path")(root))
    write_release(root, run_id, cell_id, identity, child_environment)

    # The legacy receipt is exactly the old pre-adapter marker. The v2-shaped
    # fixture represents a post-return witness followed by a later cell failure;
    # neither fixture runs an adapter or a native fit.
    marker <- list(
      schema = if (identical(cell_id, journal$cells$cell_id[indices[[1L]]])) {
        "RDY-002-native-fit-entry-2"
      } else "RDY-002-native-fit-entry-1",
      entry = TRUE, run_id = run_id, cell_id = cell_id, method = method,
      payload_sha256 = payload_hash, worker_identity = identity,
      entered_unix = as.numeric(Sys.time()), native_fits = 0L
    )
    if (identical(marker$schema, "RDY-002-native-fit-entry-2")) {
      marker$evidence_basis <- "adapter_fit_returned"
      marker$actual_native_fits <- 1L
    }
    save_atomic(marker, marker_path(root, cell_id), overwrite = FALSE)
    journal$cells$status[[index]] <- "failed"
    journal$cells$reason[[index]] <- "no-fit fixture: later cell stage failed"
    journal$cells$actual_fits[[index]] <- if (identical(marker$schema, "RDY-002-native-fit-entry-2")) 1L else NA_integer_
    journal$cells$native_fit_entries[[index]] <- if (identical(marker$schema, "RDY-002-native-fit-entry-2")) 1L else NA_integer_
    journal$cells$cleanup_verified[[index]] <- TRUE
  }
  journal$total_reserved_fits <- sum(journal$cells$reserved_fits[journal$cells$status != "not_run"])
  save_atomic(journal, rdy002_api("rdy002_journal_path")(root))

  recovery <- summarize(root, read_journal(root))$strong_signal_recovery
  expect_identical(recovery$pca$attempted, 1L)
  expect_identical(recovery$pca$nonrecoveries, 1L)
  expect_identical(recovery$pca$engineering_check, "incomplete")
  expect_null(recovery$pca$exact_binomial_95_percent_interval)
  expect_identical(recovery$mofa_primary$attempted, 0L)
  expect_identical(recovery$mofa_primary$engineering_check, "incomplete")
  expect_null(recovery$mofa_primary$exact_binomial_95_percent_interval)
  expect_equal(read_journal(root)$total_reserved_fits, 20L)
})

testthat::test_that("exploratory entry evidence follows a returned keyed IntegrationResult", {
  build_plan <- rdy002_api("rdy002_build_plan")
  execute_plan <- rdy002_api("rdy002_execute_plan")
  read_journal <- rdy002_api("rdy002_read_journal")
  save_atomic <- rdy002_api("rdy002_save_atomic")
  generate <- rdy002_api("rdy002_generate_dataset")
  write_release <- rdy002_api("rdy002_write_release")
  child_environment <- rdy002_api("rdy002_child_environment")()
  run_exploratory <- rdy002_api("rdy002_run_exploratory")
  record_terminal <- rdy002_api("rdy002_record_native_fit_terminal")
  entry_count <- rdy002_api("rdy002_native_fit_entry_count")
  marker_path <- rdy002_api("rdy002_native_fit_marker_path")
  invocation_path <- rdy002_api("rdy002_native_fit_invocation_path")
  summarize <- rdy002_api("rdy002_compile_qualification_summary")
  protocol <- rdy002_protocol_fixture()
  plan <- build_plan(protocol)
  roots <- c(tempfile("rdy002-adapter-refusal-"), tempfile("rdy002-adapter-return-"),
    tempfile("rdy002-adapter-extract-failure-"), tempfile("rdy002-adapter-invalid-scores-"))
  for (root in roots) dir.create(root)
  on.exit(unlink(roots, recursive = TRUE), add = TRUE)

  make_job <- function(root) {
    execute_plan(plan, root, function(...) stop("no native execution in this fixture"), max_cells = 0L)
    journal <- read_journal(root)
    index <- which(journal$cells$seed == 51001L & journal$cells$regime == "strong_signal" &
      journal$cells$cell_type == "pca")[[1L]]
    cell_id <- journal$cells$cell_id[[index]]
    run_id <- journal$run_id
    dataset <- generate(51001L)
    dataset_path <- file.path(root, "synthetic-dataset.rds")
    saveRDS(dataset, dataset_path, version = 3L)
    payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
    dir.create(dirname(payload_path), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(root = root, run_id = run_id, cell = as.list(journal$cells[index, , drop = FALSE])),
            payload_path, version = 3L)
    identity <- rdy002_api("rdy002_current_process_identity")(run_id, cell_id)
    identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    journal$cells$status[[index]] <- "reserved"
    journal$cells$reserved_at[[index]] <- as.numeric(Sys.time())
    journal$cells$launch_started[[index]] <- TRUE
    journal$cells$actual_fits[[index]] <- NA_integer_
    journal$cells$native_fit_entries[[index]] <- NA_integer_
    journal$cells$cleanup_verified[[index]] <- TRUE
    journal$total_reserved_fits <- as.integer(journal$cells$reserved_fits[[index]])
    journal$child_identities[[index]] <- identity
    journal$payload_hashes[[index]] <- rdy002_api("rdy002_sha256_file")(payload_path)
    save_atomic(journal, rdy002_api("rdy002_journal_path")(root))
    write_release(root, run_id, cell_id, identity, child_environment)
    list(root = root, run_id = run_id, dataset_path = dataset_path,
      cell = as.list(journal$cells[index, , drop = FALSE]), dataset = dataset,
      index = index, cell_id = cell_id)
  }

  active_dataset <- NULL
  fit_mode <- "refuse"
  extract_mode <- "valid"
  fake_fit <- structure(list(no_fit_fixture = TRUE), class = "no_fit_adapter_return")
  fake_adapter <- list(
    validate = function(...) invisible(TRUE),
    fit = function(...) {
      if (identical(fit_mode, "refuse")) stop("injected no-fit adapter refusal before native call")
      fake_fit
    },
    extract = function(fit, study_record, params) {
      if (identical(extract_mode, "error")) stop("injected extraction failure after fit return")
      scores <- matrix(active_dataset$z, ncol = 1L,
        dimnames = list(active_dataset$unit_ids, "factor_1"))
      if (identical(extract_mode, "invalid_scores")) scores <- scores[-nrow(scores), , drop = FALSE]
      list(result = structure(list(scores = scores, variance = c(factor_1 = 1),
        params = list(method = "concat_pca")), class = "IntegrationResult"))
    }
  )
  overrides <- c("rdy002_resolved_full", "triomics_integration_backend")
  originals <- lapply(overrides, get, envir = rdy002_test_env, inherits = TRUE)
  names(originals) <- overrides
  on.exit(for (name in names(originals)) assign(name, originals[[name]], envir = rdy002_test_env), add = TRUE)
  assign("rdy002_resolved_full", function(...) list(no_fit_probe = TRUE), envir = rdy002_test_env)
  assign("triomics_integration_backend", function(method) fake_adapter, envir = rdy002_test_env)

  refused <- make_job(roots[[1L]])
  active_dataset <- refused$dataset
  refusal_job <- list(root = refused$root, run_id = refused$run_id,
    cell = refused$cell, dataset_path = refused$dataset_path)
  refusal <- tryCatch(run_exploratory(refusal_job), error = function(error) error)
  expect_s3_class(refusal, "error")
  expect_match(conditionMessage(refusal), "injected no-fit adapter refusal")
  expect_true(file.exists(invocation_path(refused$root, refused$cell_id)))
  expect_false(file.exists(marker_path(refused$root, refused$cell_id)))
  expect_true(is.na(entry_count(refused$root, refused$run_id, refused$cell_id)))
  refusal_journal <- read_journal(refused$root)
  refusal_journal$cells$status[[refused$index]] <- "failed"
  refusal_journal$cells$reason[[refused$index]] <- "adapter invocation did not return a fitted result"
  save_atomic(refusal_journal, rdy002_api("rdy002_journal_path")(refused$root))
  refusal_summary <- summarize(refused$root, read_journal(refused$root))$strong_signal_recovery$pca
  expect_identical(refusal_summary$attempted, 0L)
  expect_identical(refusal_summary$engineering_check, "incomplete")
  expect_null(refusal_summary$exact_binomial_95_percent_interval)
  expect_equal(read_journal(refused$root)$total_reserved_fits, 1L)

  returned <- make_job(roots[[2L]])
  active_dataset <- returned$dataset
  fit_mode <- "return"
  extract_mode <- "valid"
  result <- run_exploratory(list(root = returned$root, run_id = returned$run_id,
    cell = returned$cell, dataset_path = returned$dataset_path))
  expect_identical(result$status, "complete")
  expect_identical(entry_count(returned$root, returned$run_id, returned$cell_id), 1L)
  witness <- readRDS(marker_path(returned$root, returned$cell_id))
  expect_identical(witness$schema, "RDY-002-native-fit-entry-3")
  expect_identical(witness$evidence_basis, "adapter_fit_returned")
  expect_identical(witness$fit_returned, TRUE)
  expect_true(length(witness$fit_class) > 0L)
  expect_identical(witness$actual_native_fits, 1L)
  expect_match(witness$invocation_sha256, "^[0-9a-f]{64}$")

  for (case in list(list(index = 3L, mode = "error", expected = "injected extraction failure"),
                    list(index = 4L, mode = "invalid_scores", expected = "keyed fitted scores"))) {
    failed <- make_job(roots[[case$index]])
    active_dataset <- failed$dataset
    extract_mode <- case$mode
    failure <- tryCatch(run_exploratory(list(root = failed$root, run_id = failed$run_id,
      cell = failed$cell, dataset_path = failed$dataset_path)), error = function(error) error)
    expect_s3_class(failure, "error")
    expect_match(conditionMessage(failure), case$expected)
    expect_identical(entry_count(failed$root, failed$run_id, failed$cell_id), 1L)
    expect_identical(record_terminal(failed$root, failed$run_id, failed$cell_id,
      read_journal(failed$root)$child_identities[[failed$index]]), 1L)
    failed_journal <- read_journal(failed$root)
    failed_journal$cells$status[[failed$index]] <- "failed"
    failed_journal$cells$reason[[failed$index]] <- conditionMessage(failure)
    failed_journal$cells$actual_fits[[failed$index]] <- 1L
    failed_journal$cells$actual_fit_count_basis[[failed$index]] <- "adapter_fit_returned"
    failed_journal$cells$native_fit_entries[[failed$index]] <- 1L
    failed_journal$cells$cleanup_verified[[failed$index]] <- TRUE
    save_atomic(failed_journal, rdy002_api("rdy002_journal_path")(failed$root))
    recovery <- summarize(failed$root, read_journal(failed$root))$strong_signal_recovery$pca
    expect_identical(recovery$attempted, 1L)
    expect_identical(recovery$nonrecoveries, 1L)
    expect_identical(recovery$engineering_check, "incomplete")
    expect_null(recovery$exact_binomial_95_percent_interval)
    expect_equal(read_journal(failed$root)$cells$actual_fits[[failed$index]], 1L)
    expect_equal(read_journal(failed$root)$total_reserved_fits, 1L)
  }
})

testthat::test_that("Rscript --file production argv binds path, run and cell without a phantom token", {
  argv_matches <- rdy002_api("rdy002_worker_argv_matches")
  command <- file.path(R.home("bin"), "Rscript")
  root <- tempfile("rdy002 argv output with spaces ")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  runner <- file.path(root, "worker runner.R")
  capture_path <- file.path(root, "captured command line.rds")
  run_id <- "argv-run"
  cell_id <- "argv-cell"
  writeLines(c(
    "line <- ps::ps_cmdline(ps::ps_handle(Sys.getpid()))",
    "saveRDS(list(line=line, pid=Sys.getpid(), create_time=as.numeric(ps::ps_create_time(ps::ps_handle(Sys.getpid())))), Sys.getenv('RDY002_ARGV_CAPTURE'))"
  ), runner)
  production_args <- c("--vanilla", runner, "worker", root, run_id, cell_id)
  status <- system2(command, vapply(production_args, shQuote, character(1L)),
    env = paste0("RDY002_ARGV_CAPTURE=", shQuote(capture_path)), stdout = "", stderr = "", wait = TRUE)
  expect_identical(as.integer(status), 0L)
  captured <- readRDS(capture_path)
  command_line <- captured$line
  expect_true(any(startsWith(command_line, "--file=")))
  expect_false(runner %in% command_line)
  expect_true(argv_matches(command_line, runner, "worker", root, run_id, cell_id))

  file_index <- which(startsWith(command_line, "--file="))[[1L]]
  wrong_script <- command_line
  wrong_script[[file_index]] <- "--file=/wrong/runner.R"
  expect_false(argv_matches(wrong_script, runner, "worker", root, run_id, cell_id))
  args_index <- match("--args", command_line)
  expect_true(!is.na(args_index))
  for (offset in 1:4) {
    wrong_identity <- command_line
    wrong_identity[[args_index + offset]] <- paste0("wrong-", offset)
    expect_false(argv_matches(wrong_identity, runner, "worker", root, run_id, cell_id))
  }
  expect_false(rdy002_api("rdy002_process_running")(captured$pid, captured$create_time))
})

testthat::test_that("worker exit evidence stays separate from a successful payload", {
  exit_evidence <- rdy002_api("rdy002_worker_exit_evidence")
  root <- tempfile("rdy002-observed-exit-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  runner <- file.path(root, "worker that exits 42.R")
  result_path <- file.path(root, "result with spaces.rds")
  identity_path <- file.path(root, "worker identity.rds")
  writeLines(c(
    "handle <- ps::ps_handle(Sys.getpid())",
    "saveRDS(list(pid=Sys.getpid(), create_time=as.numeric(ps::ps_create_time(handle))), Sys.getenv('RDY002_EXIT_IDENTITY'))",
    "saveRDS(list(status='complete', actual_fits=0L), Sys.getenv('RDY002_EXIT_RESULT'))",
    "quit(save='no', status=42L)"
  ), runner)
  command <- file.path(R.home("bin"), "Rscript")
  args <- c("--vanilla", runner)
  raw_exit <- system2(command, vapply(args, shQuote, character(1L)),
    env = c(paste0("RDY002_EXIT_RESULT=", shQuote(result_path)),
            paste0("RDY002_EXIT_IDENTITY=", shQuote(identity_path))),
    stdout = "", stderr = "", wait = TRUE)
  payload <- readRDS(result_path)
  identity <- readRDS(identity_path)
  observed <- exit_evidence(raw_exit, payload_status = payload$status)
  expect_identical(payload$status, "complete")
  expect_identical(observed$status, "observed")
  expect_identical(observed$exit_status, 42L)
  expect_identical(observed$payload_status, "complete")
  expect_identical(observed$basis, "system2_wait_true")
  expect_false(rdy002_api("rdy002_process_running")(identity$pid, identity$create_time))

  absent <- exit_evidence(NULL, payload_status = "complete")
  expect_identical(absent$status, "unknown")
  expect_true(is.na(absent$exit_status))
  expect_identical(absent$payload_status, "complete")
})

testthat::test_that("production watchdog receipt records complete payload with actual exit 42", {
  build_plan <- rdy002_api("rdy002_build_plan")
  execute_plan <- rdy002_api("rdy002_execute_plan")
  launch <- rdy002_api("rdy002_launch_execute_cell")
  read_journal <- rdy002_api("rdy002_read_journal")
  watchdog_paths <- rdy002_api("rdy002_watchdog_paths")
  original_runner <- normalizePath(rdy002_runner_resource, winslash = "/", mustWork = TRUE)
  evidence_parent <- Sys.getenv("RDY002_TEST_EVIDENCE_DIR", unset = tempdir())
  root <- tempfile("rdy002 watchdog exit with spaces ", tmpdir = evidence_parent)
  dir.create(root)
  preserve_root <- FALSE
  on.exit(if (!preserve_root) unlink(root, recursive = TRUE), add = TRUE)
  test_runner <- file.path(root, "production argv runner with spaces.R")
  runner_literal <- encodeString(original_runner, quote = "\"")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    paste0("real_runner <- ", runner_literal),
    "env <- new.env(parent=globalenv()); sys.source(real_runner, envir=env)",
    "if (args[[1L]] == 'watchdog') {",
    "  base_snapshot <- env$rdy002_process_tree_snapshot",
    "  env$rdy002_process_tree_snapshot <- local({ base <- base_snapshot; first <- TRUE; function(identity) { if (first) { first <<- FALSE; deadline <- Sys.time() + 5; while (env$rdy002_process_running(identity$pid, identity$create_time) && Sys.time() < deadline) Sys.sleep(0.01); stopped <- env$rdy002_process_pid_readback(identity$pid, identity); if (!stopped$state %in% c('absent','exited')) stop('injected exit-race witness could not confirm exact worker exit') }; base(identity) } })",
    "  env$rdy002_watchdog_main(args[[2L]], args[[3L]], args[[4L]])",
    "  paths <- env$rdy002_watchdog_paths(args[[2L]], args[[4L]])",
    "  receipt <- if (file.exists(paths$receipt)) readRDS(paths$receipt) else NULL",
    "  quit(save='no', status=if (is.list(receipt) && isTRUE(receipt$cleanup_verified)) 0L else 1L)",
    "}",
    "if (args[[1L]] == 'worker-observer') {",
    "  env$rdy002_worker_exit_observer_main(args[[2L]], args[[3L]], args[[4L]])",
    "  quit(save='no', status=0L)",
    "}",
    "if (args[[1L]] == 'worker') {",
    "  root <- normalizePath(args[[2L]], winslash='/', mustWork=TRUE); run_id <- args[[3L]]; cell_id <- args[[4L]]",
    "  result <- env$rdy002_worker_main(root, run_id, cell_id,",
    "    payload=function() list(status='complete', actual_fits=0L, native_fits=0L), wait_seconds=30)",
    "  identity <- env$rdy002_current_process_identity(run_id, cell_id); identity$output_root <- root",
    "  env$rdy002_record_native_fit_terminal(root, run_id, cell_id, identity)",
    "  env$rdy002_save_atomic(result, file.path(root, 'results', paste0(cell_id, '.rds')), overwrite=FALSE)",
    "  quit(save='no', status=42L)",
    "}",
    "stop('unexpected dummy mode')"
  ), test_runner)

  plan <- build_plan(rdy002_request_protocol_fixture())
  names_to_restore <- c("rdy002_verify_inputs", "rdy002_runner_path", "rdy002_spawn_cell_watchdog")
  originals <- lapply(names_to_restore, get, envir = rdy002_test_env, inherits = TRUE)
  names(originals) <- names_to_restore
  active_watchdogs <- list()
  on.exit({
    for (watchdog in active_watchdogs) {
      if (isTRUE(tryCatch(watchdog$process$is_alive(), error = function(error) FALSE))) {
        try(rdy002_api("rdy002_terminate_owned_child")(watchdog$process, watchdog$identity), silent = TRUE)
      }
    }
    for (name in names(originals)) assign(name, originals[[name]], envir = rdy002_test_env)
  }, add = TRUE)
  manifest <- list(datasets = stats::setNames(lapply(51001:51010, function(seed) {
    list(path = file.path(root, paste0("unused-synthetic-", seed, ".rds")))
  }), as.character(51001:51010)))
  assign("rdy002_verify_inputs", function(protocol, output_root) list(plan = plan, manifest = manifest),
         envir = rdy002_test_env)
  assign("rdy002_runner_path", function() test_runner, envir = rdy002_test_env)
  original_spawn <- originals[["rdy002_spawn_cell_watchdog"]]
  assign("rdy002_spawn_cell_watchdog", function(...) {
    watchdog <- original_spawn(...)
    if (identical(watchdog$status, "ready")) active_watchdogs[[length(active_watchdogs) + 1L]] <<- watchdog
    watchdog
  }, envir = rdy002_test_env)

  outcome <- execute_plan(plan, root, function(cell, timeout, run_id) {
    launch(cell, timeout, run_id, root, rdy002_request_protocol_fixture())
  }, max_cells = 1L)
  journal <- read_journal(root)
  row <- journal$cells[1L, , drop = FALSE]
  paths <- watchdog_paths(root, row$cell_id[[1L]])
  receipt <- if (file.exists(paths$receipt)) readRDS(paths$receipt) else NULL
  worker <- journal$child_identities[[1L]]
  watchdog <- journal$watchdog_identities[[1L]]
  expected_exit42 <- identical(row$status[[1L]], "failed") &&
    identical(row$payload_status[[1L]], "complete") && identical(as.integer(row$exit_status[[1L]]), 42L) &&
    identical(row$exit_observation_status[[1L]], "observed") && is.list(receipt) &&
    identical(receipt$exit_evidence$exit_status, 42L)
  if (!expected_exit42) {
    preserve_root <- TRUE
    capture <- list(journal = journal, row = row, receipt = receipt,
      startup_diagnostic = if (file.exists(paths$startup_diagnostic)) readRDS(paths$startup_diagnostic) else NULL,
      logs = stats::setNames(lapply(c(paths$watchdog_stdout, paths$watchdog_stderr,
        paths$observer_stdout, paths$observer_stderr, paths$stdout, paths$stderr), function(path) {
          if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = "\n") else ""
        }), c("watchdog_stdout", "watchdog_stderr", "observer_stdout", "observer_stderr", "worker_stdout", "worker_stderr")),
      observed_unix = as.numeric(Sys.time()))
    saveRDS(capture, file.path(root, "exit42-production-failure-evidence.rds"), version = 3L)
  }

  expect_identical(sum(outcome$cells$status != "not_run"), 1L)
  expect_identical(row$status[[1L]], "failed", info = row$reason[[1L]])
  expect_identical(row$payload_status[[1L]], "complete")
  expect_identical(as.integer(row$exit_status[[1L]]), 42L)
  expect_identical(row$exit_observation_status[[1L]], "observed")
  expect_identical(row$exit_status_basis[[1L]], "system2_wait_true")
  expect_identical(journal$commands[[row$cell_id[[1L]]]]$exit_evidence$status, "observed")
  expect_identical(journal$commands[[row$cell_id[[1L]]]]$exit_evidence$exit_status, 42L)
  expect_identical(journal$commands[[row$cell_id[[1L]]]]$exit_evidence$payload_status, "complete")
  expect_true(is.list(receipt), info = row$reason[[1L]])
  if (is.list(receipt)) {
    expect_identical(receipt$exit_evidence$status, "observed")
    expect_identical(receipt$exit_evidence$exit_status, 42L)
    expect_identical(receipt$payload_status, "complete")
    expect_identical(receipt$actual_fits, 0L)
    expect_true(receipt$cleanup_verified)
    expect_length(receipt$tree_inspection_diagnostics, 1L)
    tree_diagnostic <- readRDS(receipt$tree_inspection_diagnostics[[1L]])
    expect_identical(tree_diagnostic$schema, "RDY-002-process-tree-inspection-1")
    expect_identical(tree_diagnostic$operation, "root identity")
    expect_identical(tree_diagnostic$failure_kind, "missing_process")
    expect_identical(as.integer(tree_diagnostic$subject_pid), as.integer(worker$pid))
    expect_identical(tree_diagnostic$root_readback$state, "absent")
    expect_identical(as.integer(tree_diagnostic$watchdog_identity$pid), as.integer(watchdog$pid))
    expect_identical(as.integer(tree_diagnostic$observer_identity$pid), as.integer(receipt$observer$pid))
  }
  process_running <- rdy002_api("rdy002_process_running")
  expect_true(is.list(worker), info = row$reason[[1L]])
  expect_true(is.list(watchdog), info = row$reason[[1L]])
  if (is.list(worker)) expect_false(process_running(worker$pid, worker$create_time))
  if (is.list(watchdog)) expect_false(process_running(watchdog$pid, watchdog$create_time))
  if (is.list(receipt) && is.list(receipt$observer)) {
    expect_false(process_running(receipt$observer$pid, receipt$observer$create_time))
    expect_true(all(vapply(receipt$descendants, function(child) {
      !process_running(child$pid, child$create_time)
    }, logical(1L))))
  } else {
    expect_true(FALSE, info = "Watchdog receipt has no bound observer identity.")
  }
})

testthat::test_that("returned fit failure stays charged through worker watchdog and journal", {
  build_plan <- rdy002_api("rdy002_build_plan")
  execute_plan <- rdy002_api("rdy002_execute_plan")
  launch <- rdy002_api("rdy002_launch_execute_cell")
  read_journal <- rdy002_api("rdy002_read_journal")
  watchdog_paths <- rdy002_api("rdy002_watchdog_paths")
  compile_summary <- rdy002_api("rdy002_compile_qualification_summary")
  generate <- rdy002_api("rdy002_generate_dataset")
  original_runner <- normalizePath(rdy002_runner_resource, winslash = "/", mustWork = TRUE)
  evidence_parent <- Sys.getenv("RDY002_TEST_EVIDENCE_DIR", unset = tempdir())
  root <- tempfile("rdy002 returned fit failure with spaces ", tmpdir = evidence_parent)
  dir.create(root)
  preserve_root <- TRUE
  on.exit(if (!preserve_root) unlink(root, recursive = TRUE), add = TRUE)
  test_runner <- file.path(root, "returned fit runner with spaces.R")
  runner_literal <- encodeString(original_runner, quote = "\"")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    paste0("real_runner <- ", runner_literal),
    "env <- new.env(parent=globalenv()); sys.source(real_runner, envir=env)",
    "assign('rdy002_package_source_identity', function(...) list(source_sha256='no-fit-worker-probe'), envir=env)",
    "assign('rdy002_runtime_snapshot', function(...) list(), envir=env)",
    "assign('rdy002_validate_resume_identity', function(...) TRUE, envir=env)",
    "assign('rdy002_verify_inputs', function(...) TRUE, envir=env)",
    "assign('rdy002_resolved_full', function(...) list(no_fit_fixture=TRUE), envir=env)",
    "assign('rdy002_evaluation_request', function(...) list(study_record=list(study=NULL), analysis=NULL, integration=NULL, split_plan=NULL), envir=env)",
    "assign('evaluate_pipeline', function(...) stop('injected predictive evaluator failure before result return'), envir=env)",
    "fake_adapter <- list(validate=function(...) invisible(TRUE), fit=function(...) structure(list(no_fit=TRUE), class='no_fit_fit'), extract=function(...) stop('injected extraction failure after fit return'))",
    "assign('triomics_integration_backend', function(method) fake_adapter, envir=env)",
    "if (args[[1L]] == 'watchdog') {",
    "  env$rdy002_process_tree_snapshot <- local({ base <- env$rdy002_process_tree_snapshot; first <- TRUE; function(identity) { if (first) { first <<- FALSE; deadline <- Sys.time() + 5; while (env$rdy002_process_running(identity$pid, identity$create_time) && Sys.time() < deadline) Sys.sleep(0.01); stopped <- env$rdy002_process_pid_readback(identity$pid, identity); if (!stopped$state %in% c('absent','exited')) stop('injected exit-race witness could not confirm saved worker exit') }; base(identity) } })",
    "  env$rdy002_watchdog_main(args[[2L]], args[[3L]], args[[4L]])",
    "  paths <- env$rdy002_watchdog_paths(args[[2L]], args[[4L]])",
    "  receipt <- if (file.exists(paths$receipt)) readRDS(paths$receipt) else NULL",
    "  quit(save='no', status=if (is.list(receipt) && isTRUE(receipt$cleanup_verified)) 0L else 1L)",
    "}",
    "if (args[[1L]] == 'worker-observer') { env$rdy002_worker_exit_observer_main(args[[2L]], args[[3L]], args[[4L]]); quit(save='no', status=0L) }",
    "if (args[[1L]] == 'worker') {",
    "  env$rdy002_bind_package_namespace <- function() env",
    "  env$rdy002_main(args)",
    "  quit(save='no', status=0L)",
    "}",
    "stop('unexpected dummy mode')"
  ), test_runner)

  protocol <- rdy002_request_protocol_fixture()
  protocol$runtime_required$mofa_python <- "/rdy002-no-fit-python-sentinel"
  plan <- build_plan(protocol)
  selected_pca <- which(plan$cells$seed == 51001L & plan$cells$regime == "strong_signal" &
    plan$cells$cell_type == "pca")[[1L]]
  selected_predictive <- which(plan$cells$seed == 51001L & plan$cells$regime == "strong_signal" &
    plan$cells$cell_type == "continuous_candidate")[[1L]]
  plan$cells <- plan$cells[c(selected_pca, selected_predictive), , drop = FALSE]
  dataset <- generate(51001L)
  dataset_path <- file.path(root, "synthetic dataset.rds")
  saveRDS(dataset, dataset_path, version = 3L)
  dir.create(file.path(root, "preflight"), recursive = TRUE)
  saveRDS(list(), file.path(root, "preflight", "identity.rds"))
  manifest <- list(datasets = stats::setNames(lapply(51001:51010, function(seed) {
    list(path = dataset_path)
  }), as.character(51001:51010)))

  names_to_restore <- c("rdy002_verify_inputs", "rdy002_runner_path", "rdy002_spawn_cell_watchdog")
  originals <- lapply(names_to_restore, get, envir = rdy002_test_env, inherits = TRUE)
  names(originals) <- names_to_restore
  active_watchdogs <- list()
  on.exit({
    for (watchdog in active_watchdogs) {
      if (isTRUE(tryCatch(watchdog$process$is_alive(), error = function(error) FALSE))) {
        try(rdy002_api("rdy002_terminate_owned_child")(watchdog$process, watchdog$identity), silent = TRUE)
      }
    }
    for (name in names(originals)) assign(name, originals[[name]], envir = rdy002_test_env)
  }, add = TRUE)
  assign("rdy002_verify_inputs", function(protocol, output_root) list(plan = plan, manifest = manifest),
    envir = rdy002_test_env)
  assign("rdy002_runner_path", function() test_runner, envir = rdy002_test_env)
  original_spawn <- originals[["rdy002_spawn_cell_watchdog"]]
  assign("rdy002_spawn_cell_watchdog", function(...) {
    watchdog <- original_spawn(...)
    if (identical(watchdog$status, "ready")) active_watchdogs[[length(active_watchdogs) + 1L]] <<- watchdog
    watchdog
  }, envir = rdy002_test_env)

  outcome <- execute_plan(plan, root, function(cell, timeout, run_id) {
    launch(cell, timeout, run_id, root, protocol)
  }, max_cells = 2L)
  journal <- read_journal(root)
  row <- journal$cells[1L, , drop = FALSE]
  predictive_row <- journal$cells[2L, , drop = FALSE]
  paths <- watchdog_paths(root, row$cell_id[[1L]])
  receipt <- if (file.exists(paths$receipt)) readRDS(paths$receipt) else NULL
  command <- journal$commands[[row$cell_id[[1L]]]]
  predictive_paths <- watchdog_paths(root, predictive_row$cell_id[[1L]])
  predictive_receipt <- if (file.exists(predictive_paths$receipt)) readRDS(predictive_paths$receipt) else NULL
  predictive_command <- journal$commands[[predictive_row$cell_id[[1L]]]]
  predictive_output <- journal$outputs[[predictive_row$cell_id[[1L]]]]
  predictive_result_path <- if (is.list(predictive_output)) predictive_output$path else NULL
  predictive_result <- if (is.character(predictive_result_path) && length(predictive_result_path) == 1L &&
      file.exists(predictive_result_path)) readRDS(predictive_result_path) else NULL
  expected_worker_witness <- identical(row$status[[1L]], "failed") &&
    identical(row$payload_status[[1L]], "failed") && identical(row$actual_fits[[1L]], 1L) &&
    identical(row$native_fit_entries[[1L]], 1L) && identical(predictive_row$status[[1L]], "failed") &&
    identical(predictive_row$payload_status[[1L]], "failed") &&
    identical(predictive_row$actual_fit_count_basis[[1L]], "fit_count_unknown") &&
    is.na(predictive_row$actual_fits[[1L]]) && is.list(predictive_result)
  preserve_root <- !expected_worker_witness
  if (preserve_root) {
    saveRDS(list(journal = journal, outcome = outcome, receipt = receipt,
      predictive_receipt = predictive_receipt, predictive_result = predictive_result,
      observed_unix = as.numeric(Sys.time())),
      file.path(root, "repair2-failed-worker-witness.rds"), version = 3L)
  }

  expect_identical(outcome$cells$status[[1L]], "failed")
  expect_identical(outcome$cells$status[[2L]], "failed")
  expect_identical(row$status[[1L]], "failed")
  expect_match(row$reason[[1L]], "injected extraction failure")
  expect_identical(row$payload_status[[1L]], "failed")
  expect_identical(row$actual_fits[[1L]], 1L)
  expect_identical(row$actual_fit_count_basis[[1L]], "adapter_fit_returned")
  expect_identical(row$native_fit_entries[[1L]], 1L)
  expect_identical(row$exit_observation_status[[1L]], "observed")
  expect_identical(row$exit_status_basis[[1L]], "system2_wait_true")
  expect_identical(row$exit_status[[1L]], 0L)
  expect_true(is.list(receipt))
  if (is.list(receipt)) {
    expect_identical(receipt$payload_status, "failed")
    expect_identical(receipt$actual_fits, 1L)
    expect_identical(receipt$native_fit_entries, 1L)
    expect_true(receipt$cleanup_verified)
    expect_length(receipt$tree_inspection_diagnostics, 1L)
    root_exit_diagnostic <- readRDS(receipt$tree_inspection_diagnostics[[1L]])
    expect_identical(root_exit_diagnostic$worker_identity$pid, receipt$child$pid)
    expect_identical(root_exit_diagnostic$observer_identity$pid, receipt$observer$pid)
    expect_true(root_exit_diagnostic$root_readback$state %in% c("absent", "exited"))
  }
  expect_identical(command$payload_status, "failed")
  expect_identical(command$exit_evidence$status, "observed")
  expect_identical(command$exit_evidence$exit_status, 0L)
  expect_identical(command$exit_evidence$payload_status, "failed")

  expect_identical(predictive_row$status[[1L]], "failed")
  expect_match(predictive_row$reason[[1L]], "predictive evaluator failure before result return")
  expect_identical(predictive_row$payload_status[[1L]], "failed")
  expect_true(is.na(predictive_row$actual_fits[[1L]]))
  expect_identical(predictive_row$actual_fit_count_basis[[1L]], "fit_count_unknown")
  expect_true(is.na(predictive_row$native_fit_entries[[1L]]))
  expect_identical(predictive_row$exit_observation_status[[1L]], "observed")
  expect_true(is.list(predictive_receipt))
  if (is.list(predictive_receipt)) {
    expect_true(is.na(predictive_receipt$actual_fits))
    expect_true(is.na(predictive_receipt$native_fit_entries))
    expect_true(predictive_receipt$cleanup_verified)
    expect_length(predictive_receipt$tree_inspection_diagnostics, 1L)
    predictive_root_exit <- readRDS(predictive_receipt$tree_inspection_diagnostics[[1L]])
    expect_identical(predictive_root_exit$worker_identity$pid, predictive_receipt$child$pid)
    expect_identical(predictive_root_exit$observer_identity$pid, predictive_receipt$observer$pid)
    expect_true(predictive_root_exit$root_readback$state %in% c("absent", "exited"))
  }
  expect_true(is.list(predictive_result), info = predictive_result_path %||% "predictive output was not written")
  if (is.list(predictive_result)) {
    expect_true(is.na(predictive_result$native_fit_entries))
    expect_false(predictive_result$native_fit_entry_count_known)
  }
  expect_true(is.na(rdy002_api("rdy002_native_fit_entry_count")(root, journal$run_id,
    predictive_row$cell_id[[1L]], journal)))
  expect_identical(predictive_command$payload_status, "failed")
  expect_identical(predictive_command$exit_evidence$status, "observed")
  expect_identical(predictive_command$exit_evidence$payload_status, "failed")

  recovery <- compile_summary(root, journal)$strong_signal_recovery$pca
  expect_identical(recovery$attempted, 1L)
  expect_identical(recovery$nonrecoveries, 1L)
  expect_identical(recovery$engineering_check, "incomplete")
  expect_null(recovery$exact_binomial_95_percent_interval)
  expect_identical(journal$total_reserved_fits, 16L)

  process_running <- rdy002_api("rdy002_process_running")
  worker <- journal$child_identities[[1L]]
  watchdog <- journal$watchdog_identities[[1L]]
  expect_false(process_running(worker$pid, worker$create_time))
  expect_false(process_running(watchdog$pid, watchdog$create_time))
  if (is.list(receipt)) {
    if (is.list(receipt$observer)) expect_false(process_running(receipt$observer$pid, receipt$observer$create_time))
    expect_true(all(vapply(receipt$descendants, function(child) {
      !process_running(child$pid, child$create_time)
    }, logical(1L))))
  }
  predictive_worker <- journal$child_identities[[2L]]
  predictive_watchdog <- journal$watchdog_identities[[2L]]
  expect_false(process_running(predictive_worker$pid, predictive_worker$create_time))
  expect_false(process_running(predictive_watchdog$pid, predictive_watchdog$create_time))
  if (is.list(predictive_receipt) && is.list(predictive_receipt$observer)) {
    expect_false(process_running(predictive_receipt$observer$pid, predictive_receipt$observer$create_time))
  }
})

testthat::test_that("execute CLI exits nonzero when its published manifest is not qualified", {
  runner <- rdy002_runner_resource
  expect_true(is.character(runner) && length(runner) == 1L && file.exists(runner))
  protocol <- rdy002_request_protocol_fixture()
  root <- tempfile("rdy002-main-exit-")
  dir.create(file.path(root, "preflight"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  saveRDS(list(), file.path(root, "preflight", "identity.rds"))
  saveRDS(list(status = "preflight_passed_no_native_fits"),
          file.path(root, "preflight", "report.rds"))
  protocol_path <- file.path(root, "protocol.rds")
  saveRDS(protocol, protocol_path)
  driver <- file.path(root, "no-fit-cli-driver.R")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    "runner <- args[[1L]]; root <- args[[2L]]; protocol_path <- args[[3L]]",
    "env <- new.env(parent=globalenv()); sys.source(runner, envir=env)",
    "protocol <- readRDS(protocol_path)",
    "assign('rdy002_load_protocol', function(...) protocol, envir=env)",
    "assign('rdy002_validate_output_root', function(root) normalizePath(root, winslash='/', mustWork=TRUE), envir=env)",
    "assign('rdy002_package_source_identity', function(...) list(source_sha256='no-fit-cli'), envir=env)",
    "assign('rdy002_runtime_snapshot', function(...) list(), envir=env)",
    "assign('rdy002_validate_resume_identity', function(...) TRUE, envir=env)",
    "assign('rdy002_verify_inputs', function(protocol, output_root) list(plan=env$rdy002_build_plan(protocol)), envir=env)",
    "assign('rdy002_launch_execute_cell', function(...) list(status='failed', reason='mocked no-fit failure', actual_fits=0L, cleanup_verified=TRUE), envir=env)",
    "result <- env$rdy002_main(c('resume','--protocol','mock','--protocol-markdown','mock','--output-root',root))",
    "cat('ACTUAL_FINAL_QUALIFICATION=',result$qualification_status,'\\n')",
    "quit(save='no', status=env$rdy002_cli_exit_status(result))"
  ), driver)
  child <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", driver, runner, root, protocol_path), error_on_status = FALSE,
    timeout = 90, echo = FALSE)
  manifests <- list.files(file.path(root, "manifests"), pattern = "[.]json$", full.names = TRUE)

  expect_identical(child$status, 1L, info = child$stderr)
  expect_length(manifests, 1L)
  manifest <- rdy002_api("rdy002_validate_manifest")(manifests[[1L]])
  expect_identical(manifest$core$qualification$qualification_status, "not_qualified")
  expect_match(child$stdout, "ACTUAL_FINAL_QUALIFICATION= not_qualified")
})
