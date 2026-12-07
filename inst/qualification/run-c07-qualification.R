# RDY-002 synthetic C-07 qualification runner.
# Source-safe: this file defines functions and only runs the CLI when invoked
# directly as the script entry point. It never reads a study or clinical input.

rdy002_protocol_hashes <- list(
  json = "8c32fc99a36beeac54f66138f25178ac5ef765e786953fbdf524e0ec6f3da462",
  markdown = "a03cb1badcd8faf50807fdb9dbebcf13d318f584162337834b6d42f1be36bcc2"
)

rdy002_abort <- function(message, call. = FALSE) stop(message, call. = call.)

rdy002_same_creation_time <- function(left, right) {
  left <- suppressWarnings(as.numeric(left)); right <- suppressWarnings(as.numeric(right))
  length(left) == 1L && length(right) == 1L && is.finite(left) && is.finite(right) &&
    abs(left - right) <= 0.001
}

rdy002_sha256_file <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path)) {
    rdy002_abort("RDY-002 file is missing; no substitution is allowed.")
  }
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

rdy002_sha256_object <- function(value) {
  digest::digest(value, algo = "sha256", serialize = TRUE)
}

rdy002_hash_tree <- function(root, include = function(path) TRUE) {
  if (!is.character(root) || length(root) != 1L || !dir.exists(root)) {
    rdy002_abort("Runtime code directory is unavailable for hashing.")
  }
  files <- list.files(root, full.names = TRUE, recursive = TRUE, all.files = TRUE,
                      no.. = TRUE, include.dirs = FALSE)
  files <- files[file.exists(files) & !dir.exists(files) & vapply(files, include, logical(1))]
  if (!length(files)) rdy002_abort("Runtime code directory contains no hashable files.")
  relative <- substring(files, nchar(normalizePath(root, winslash = "/", mustWork = TRUE)) + 2L)
  hashes <- stats::setNames(vapply(files, rdy002_sha256_file, character(1L)), relative)
  hashes <- hashes[order(names(hashes), method = "radix")]
  list(file_count = length(hashes), content_sha256 = rdy002_sha256_object(hashes))
}

rdy002_child_environment <- function(overrides = character()) {
  allowed <- c("PATH", "HOME", "R_HOME", "R_LIBS", "R_LIBS_USER", "R_LIBS_SITE",
               "TMPDIR", "TMP", "TEMP", "RETICULATE_PYTHON", "TRIOMICS_MOFA_PYTHON",
               "OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS",
               "VECLIB_MAXIMUM_THREADS", "BLIS_NUM_THREADS")
  inherited <- Sys.getenv(allowed, unset = NA_character_)
  inherited <- inherited[!is.na(inherited) & nzchar(inherited)]
  if (length(overrides)) {
    if (is.null(names(overrides)) || any(!nzchar(names(overrides))) ||
        any(!names(overrides) %in% allowed)) {
      rdy002_abort("Child environment overrides must use the explicit runtime whitelist.")
    }
    inherited[names(overrides)] <- as.character(overrides)
  }
  inherited <- inherited[order(names(inherited), method = "radix")]
  inherited
}

rdy002_save_atomic <- function(value, path, overwrite = TRUE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(overwrite) && file.exists(path)) rdy002_abort(paste("Refusing to replace existing evidence:", path))
  temporary <- tempfile(pattern = paste0(".", basename(path), "-"), tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(value, temporary, version = 3L)
  if (!isTRUE(overwrite) && file.exists(path)) rdy002_abort(paste("Refusing to replace existing evidence:", path))
  if (!file.rename(temporary, path)) rdy002_abort(paste("Atomic rename failed for", path))
  invisible(path)
}

rdy002_write_json_atomic <- function(value, path, overwrite = TRUE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(overwrite) && file.exists(path)) rdy002_abort(paste("Refusing to replace existing evidence:", path))
  temporary <- tempfile(pattern = paste0(".", basename(path), "-"), tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  jsonlite::write_json(value, temporary, auto_unbox = TRUE, pretty = TRUE,
                       null = "null", na = "null", dataframe = "rows")
  if (!isTRUE(overwrite) && file.exists(path)) rdy002_abort(paste("Refusing to replace existing evidence:", path))
  if (!file.rename(temporary, path)) rdy002_abort(paste("Atomic rename failed for", path))
  invisible(path)
}

rdy002_preserve_rng <- function(expr) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  force(expr)
}

rdy002_generate_dataset <- function(seed) {
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || seed != as.integer(seed) ||
      !seed %in% 51001:51010) rdy002_abort("Dataset seed is outside the frozen RDY-002 range.")
  rdy002_preserve_rng({
    RNGkind("Mersenne-Twister", "Inversion", "Rejection")
    set.seed(as.integer(seed))
    n <- 64L
    p <- 20L
    unit_ids <- sprintf("unit_%03d", seq_len(n))
    subject_ids <- sprintf("subject_%03d", seq_len(n))
    g <- stats::rnorm(n)
    u <- stats::rnorm(n)
    h <- stats::rnorm(n)
    e_y <- stats::rnorm(n)
    E_alpha <- matrix(stats::rnorm(p * n), nrow = p, ncol = n)
    E_beta <- matrix(stats::rnorm(p * n), nrow = p, ncol = n)
    z <- 0.8 * g + 0.6 * u
    y <- z + 0.5 * e_y
    order_y <- order(y, unit_ids, method = "radix")
    class <- factor(ifelse(seq_len(n) %in% order_y[seq_len(n / 2L)], "control", "case"),
                    levels = c("control", "case"))
    names(class) <- unit_ids
    names(g) <- names(u) <- names(h) <- names(e_y) <- names(z) <- names(y) <- unit_ids
    w <- ifelse(seq_len(p) <= 10L, (-1)^(seq_len(p) - 1L), 0)
    v <- ifelse(seq_len(p) >= 11L, (-1)^(seq_len(p) - 11L), 0)
    feature_ids <- list(alpha = sprintf("alpha_f%02d", seq_len(p)),
                        beta = sprintf("beta_f%02d", seq_len(p)))
    errors <- list(alpha = E_alpha, beta = E_beta)
    regimes <- stats::setNames(lapply(c("null", "weak_signal", "strong_signal", "adversarial"), function(regime) {
      blocks <- lapply(names(errors), function(block) {
        error <- errors[[block]]
        values <- switch(regime,
          null = error,
          weak_signal = 0.15 * tcrossprod(w, z) + error,
          strong_signal = 2 * tcrossprod(w, z) + 0.5 * error,
          adversarial = 2 * tcrossprod(w, g) + 2 * tcrossprod(v, h) + 0.5 * error
        )
        dimnames(values) <- list(feature_ids[[block]], unit_ids)
        values
      })
      names(blocks) <- names(errors)
      blocks
    }), c("null", "weak_signal", "strong_signal", "adversarial"))
    list(
      seed = as.integer(seed), unit_ids = unit_ids, subject_ids = subject_ids,
      g = g, u = u, h = h, e_y = e_y, z = z, y = y, class = class,
      errors = errors, feature_ids = feature_ids, regimes = regimes,
      scenario_hashes = lapply(regimes, rdy002_sha256_object)
    )
  })
}

rdy002_make_split_plans <- function(dataset) {
  if (!is.list(dataset) || !identical(length(dataset$unit_ids), 64L) ||
      !identical(length(dataset$subject_ids), 64L)) rdy002_abort("Split construction requires the frozen 64-unit cohort.")
  continuous <- triomics_nested_split_plan(
    unit_ids = dataset$unit_ids, subject_ids = dataset$subject_ids,
    n_outer = 3L, n_inner = 2L, seed = 44001L,
    stratification = NULL, temporal_order = NULL, target = "outcome"
  )
  categorical <- triomics_nested_split_plan(
    unit_ids = dataset$unit_ids, subject_ids = dataset$subject_ids,
    n_outer = 3L, n_inner = 2L, seed = 44001L,
    stratification = as.character(dataset$class[dataset$unit_ids]),
    temporal_order = NULL, target = "outcome"
  )
  plans <- list(continuous = continuous, categorical = categorical)
  for (plan in plans) triomics_validate_split_plan(plan, TRUE)
  plans
}

rdy002_build_plan <- function(protocol) {
  seeds <- as.integer(unlist(protocol$rng$dataset_seeds, use.names = FALSE))
  regimes <- as.character(unlist(protocol$generator$regime_order, use.names = FALSE))
  if (!identical(seeds, 51001:51010) ||
      !identical(regimes, c("null", "weak_signal", "strong_signal", "adversarial"))) {
    rdy002_abort("Protocol seed or regime order does not match the frozen RDY-002 contract.")
  }
  budget <- protocol$budget
  if (!identical(as.integer(budget$native_fits_maximum), 2550L) ||
      !identical(as.integer(budget$automatic_retries), 0L)) {
    rdy002_abort("Protocol fit budget or retry rule differs from the frozen RDY-002 contract.")
  }
  rows <- list()
  add <- function(seed, regime, type, fits, seconds, lane = "exploratory", method = "") {
    id <- sprintf("%05d-%d-%s-%s", length(rows) + 1L, seed, regime, type)
    rows[[length(rows) + 1L]] <<- data.frame(
      ordinal = length(rows) + 1L, cell_id = id, seed = as.integer(seed),
      regime = regime, cell_type = type, lane = lane, method = method,
      reserved_fits = as.integer(fits), wall_seconds = as.numeric(seconds),
      stringsAsFactors = FALSE
    )
  }
  regime_components <- c(null = 1L, weak_signal = 1L, strong_signal = 1L, adversarial = 2L)
  for (seed in seeds) for (regime in regimes) {
    add(seed, regime, "pca", 1L, as.numeric(budget$pca_fit_wall_seconds), "exploratory", "concat_pca")
    add(seed, regime, "mofa_primary", 1L, as.numeric(budget$mofa_fit_wall_seconds), "exploratory", "mofa2")
    add(seed, regime, "mofa_secondary", 1L, as.numeric(budget$mofa_fit_wall_seconds), "exploratory", "mofa2")
    add(seed, regime, "continuous_candidate", 15L, as.numeric(budget$evaluation_wall_seconds), "continuous", as.character(protocol$predictive$continuous$candidate_method))
    add(seed, regime, "continuous_baseline", 15L, as.numeric(budget$evaluation_wall_seconds), "continuous", as.character(protocol$predictive$continuous$baseline_method))
    add(seed, regime, "categorical_candidate", 15L, as.numeric(budget$evaluation_wall_seconds), "categorical", as.character(protocol$predictive$categorical$candidate_method))
    add(seed, regime, "categorical_baseline", 15L, as.numeric(budget$evaluation_wall_seconds), "categorical", as.character(protocol$predictive$categorical$baseline_method))
  }
  mutation_seed <- as.integer(protocol$additional_checks$leakage_mutations$seed)
  mutation_regime <- as.character(protocol$additional_checks$leakage_mutations$regime)
  add(mutation_seed, mutation_regime, "continuous_mutation", 15L,
      as.numeric(budget$evaluation_wall_seconds), "continuous", "mixomics_block_spls")
  add(mutation_seed, mutation_regime, "categorical_mutation", 15L,
      as.numeric(budget$evaluation_wall_seconds), "categorical", "mixomics_diablo")
  cells <- do.call(rbind, rows)
  rownames(cells) <- NULL
  total <- sum(cells$reserved_fits)
  if (nrow(cells) != 282L || total != as.integer(budget$native_fits_maximum) || total != 2550L) {
    rdy002_abort("Constructed schedule does not match the frozen 282-cell / 2550-fit reservation.")
  }
  structure(list(cells = cells, total_reserved_fits = total,
                 global_wall_seconds = as.numeric(budget$global_wall_seconds),
                 automatic_retries = 0L, protocol_id = protocol$document_id),
            class = "RDY002Plan")
}

rdy002_protocol_validate <- function(protocol) {
  required <- c("document_id", "schema_version", "runtime_required", "rng", "generator",
                "matching_and_splits", "preparation", "exploratory", "predictive",
                "additional_checks", "uncertainty", "budget")
  if (!is.list(protocol) || !all(required %in% names(protocol)) ||
      !identical(as.character(protocol$document_id), "RDY-002") ||
      !identical(as.character(protocol$schema_version), "1.0")) {
    rdy002_abort("RDY-002 protocol is incomplete or has the wrong document identity.")
  }
  expected <- list(
    runtime_required = c(R = "4.6.1", mixOmics = "6.36.0", MOFA2 = "1.22.1", mofapy2 = "0.7.5"),
    rng = list(seeds = 51001:51010, split_seed = 44001L, bootstrap_seed = 909991L),
    budget = c(native_fits_maximum = 2550L, global_wall_seconds = 21600L,
               evaluation_wall_seconds = 300L, mofa_fit_wall_seconds = 180L,
               pca_fit_wall_seconds = 30L, automatic_retries = 0L)
  )
  runtime <- protocol$runtime_required
  for (key in names(expected$runtime_required)) {
    if (!identical(as.character(runtime[[key]]), expected$runtime_required[[key]])) {
      rdy002_abort(paste("Protocol runtime pin changed:", key))
    }
  }
  if (!identical(as.integer(unlist(protocol$rng$dataset_seeds, use.names = FALSE)), expected$rng$seeds) ||
      !identical(as.integer(protocol$rng$split_seed), expected$rng$split_seed) ||
      !identical(as.integer(protocol$uncertainty$seed), expected$rng$bootstrap_seed)) {
    rdy002_abort("Protocol random seeds changed.")
  }
  for (key in names(expected$budget)) {
    if (!identical(as.integer(protocol$budget[[key]]), expected$budget[[key]])) {
      rdy002_abort(paste("Protocol budget changed:", key))
    }
  }
  invisible(protocol)
}

rdy002_load_protocol <- function(json_path, markdown_path = NULL) {
  if (!file.exists(json_path)) rdy002_abort("RDY-002 protocol JSON file is missing.")
  protocol <- tryCatch(jsonlite::fromJSON(json_path, simplifyVector = FALSE), error = function(error) {
    rdy002_abort(paste("Could not parse RDY-002 protocol:", conditionMessage(error)))
  })
  rdy002_protocol_validate(protocol)
  actual_json <- rdy002_sha256_file(json_path)
  if (!identical(actual_json, rdy002_protocol_hashes$json)) {
    rdy002_abort("RDY-002 protocol JSON hash differs from the frozen hash.")
  }
  if (!is.null(markdown_path)) {
    if (!file.exists(markdown_path) ||
        !identical(rdy002_sha256_file(markdown_path), rdy002_protocol_hashes$markdown)) {
      rdy002_abort("RDY-002 protocol Markdown hash differs from the frozen hash.")
    }
  }
  attr(protocol, "rdy002_protocol_sha256") <- actual_json
  attr(protocol, "rdy002_markdown_sha256") <- if (is.null(markdown_path)) NA_character_ else rdy002_sha256_file(markdown_path)
  protocol
}

rdy002_validate_runtime <- function(runtime) {
  expected <- c(R = "4.6.1", mixOmics = "6.36.0", MOFA2 = "1.22.1", mofapy2 = "0.7.5")
  for (name in names(expected)) {
    if (!identical(as.character(runtime[[name]]), expected[[name]])) {
      rdy002_abort(paste("RDY-002 runtime mismatch:", name, "requires", expected[[name]]))
    }
  }
  if (!is.null(runtime$blas_threads) && !identical(as.integer(runtime$blas_threads), 1L)) {
    rdy002_abort("RDY-002 runtime mismatch: BLAS threads must equal 1.")
  }
  if (!is.null(runtime$openmp_threads) && !identical(as.integer(runtime$openmp_threads), 1L)) {
    rdy002_abort("RDY-002 runtime mismatch: OpenMP threads must equal 1.")
  }
  if (!is.null(runtime$processx) && !identical(as.character(runtime$processx), "3.9.0")) {
    rdy002_abort("RDY-002 runtime mismatch: processx requires 3.9.0.")
  }
  if (!is.null(runtime$ps) && !identical(as.character(runtime$ps), "1.9.3")) {
    rdy002_abort("RDY-002 runtime mismatch: ps requires 1.9.3.")
  }
  invisible(runtime)
}

rdy002_runtime_snapshot <- function() {
  if (!identical(getRversion(), package_version("4.6.1"))) {
    rdy002_abort("RDY-002 requires R 4.6.1; source execution is refused.")
  }
  required_packages <- c(mixOmics = "6.36.0", processx = "3.9.0", ps = "1.9.3")
  versions <- lapply(names(required_packages), function(package) {
    if (!requireNamespace(package, quietly = TRUE)) rdy002_abort(paste("Required package unavailable:", package))
    as.character(utils::packageVersion(package))
  })
  names(versions) <- names(required_packages)
  for (package in names(required_packages)) {
    if (!identical(versions[[package]], required_packages[[package]])) {
      rdy002_abort(paste("RDY-002 package runtime mismatch:", package))
    }
  }
  if (!requireNamespace("MOFA2", quietly = TRUE) ||
      !identical(as.character(utils::packageVersion("MOFA2")), "1.22.1")) {
    rdy002_abort("Pinned isolated MOFA2 1.22.1 is unavailable; no fallback is permitted.")
  }
  mofa_status <- triomics_mofa_backend_status()
  if (!isTRUE(mofa_status$available) ||
      !identical(mofa_status$packages$MOFA2$version, "1.22.1") ||
      !identical(mofa_status$packages$mofapy2$version, "0.7.5")) {
    rdy002_abort("Pinned MOFA2/mofapy2 isolated runtime failed its live backend check.")
  }
  python <- Sys.getenv("TRIOMICS_MOFA_PYTHON", unset = "")
  if (!nzchar(python) || !file.exists(python)) rdy002_abort("TRIOMICS_MOFA_PYTHON is not set to the verified Python executable.")
  if (!requireNamespace("reticulate", quietly = TRUE)) rdy002_abort("reticulate is required to verify mofapy2.")
  python_version <- tryCatch(reticulate::py_config()$version_string, error = function(error) "")
  if (!grepl("^3\\.12\\.14(?:$| )", python_version, perl = TRUE)) rdy002_abort("The isolated MOFA Python must be 3.12.14.")
  package_fingerprint <- function(package) {
    location <- find.package(package, quiet = TRUE)
    if (!nzchar(location)) rdy002_abort(paste("Cannot locate installed package for hash:", package))
    code_files <- function(path) {
      relative <- substring(path, nchar(location) + 2L)
      grepl("^(R/.*\\.(?:r|rdb|rdx)|libs/.*\\.(?:so|dylib|dll|bundle))$",
            relative, ignore.case = TRUE, perl = TRUE)
    }
    list(version = as.character(utils::packageVersion(package)),
         code = rdy002_hash_tree(location, code_files))
  }
  direct_dependencies <- tools::package_dependencies(
    "triomics", db = utils::installed.packages(),
    which = c("Depends", "Imports", "LinkingTo", "Suggests"), recursive = FALSE
  )[["triomics"]]
  if (is.null(direct_dependencies)) rdy002_abort("Cannot inspect triomics runtime dependencies.")
  dependencies <- sort(unique(c(direct_dependencies, "triomics", "mixOmics", "MOFA2", "processx", "ps")))
  dependency_versions <- stats::setNames(lapply(dependencies, function(package) {
    if (!requireNamespace(package, quietly = TRUE)) return(NA_character_)
    as.character(utils::packageVersion(package))
  }), dependencies)
  dependency_fingerprints <- stats::setNames(lapply(dependencies, function(package) {
    if (is.na(dependency_versions[[package]])) return(list(version = NA_character_, code = NULL))
    package_fingerprint(package)
  }), dependencies)
  python_package <- tryCatch(as.character(reticulate::py_eval("__import__('mofapy2').__path__[0]")), error = function(error) "")
  if (!nzchar(python_package) || !dir.exists(python_package)) rdy002_abort("Could not locate the active mofapy2 package source.")
  python_code <- rdy002_hash_tree(python_package, function(path) {
    grepl("\\.(?:py|pyi|so|dylib|dll)$", path, ignore.case = TRUE, perl = TRUE)
  })
  triomics_namespace <- asNamespace("triomics")
  namespace_functions <- stats::setNames(lapply(ls(triomics_namespace, all.names = TRUE), function(name) {
    value <- get(name, envir = triomics_namespace, inherits = FALSE)
    if (!is.function(value)) return(NULL)
    list(formals = paste(deparse(formals(value), width.cutoff = 500L), collapse = "\n"),
         body = paste(deparse(body(value), width.cutoff = 500L), collapse = "\n"))
  }), ls(triomics_namespace, all.names = TRUE))
  namespace_functions <- namespace_functions[!vapply(namespace_functions, is.null, logical(1L))]
  namespace_function_sha256 <- rdy002_sha256_object(namespace_functions)
  rscript <- file.path(R.home("bin"), "Rscript")
  blas <- extSoftVersion()[["BLAS"]] %||% NA_character_
  child_environment <- rdy002_child_environment(c(
    OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1",
    VECLIB_MAXIMUM_THREADS = "1", BLIS_NUM_THREADS = "1",
    TRIOMICS_MOFA_PYTHON = python
  ))
  runtime <- list(
    R = as.character(getRversion()), mixOmics = versions$mixOmics,
    MOFA2 = as.character(utils::packageVersion("MOFA2")), mofapy2 = "0.7.5",
    processx = versions$processx, ps = versions$ps, python = python,
    python_version = python_version, python_executable_sha256 = rdy002_sha256_file(python),
    mofapy2_package_sha256 = python_code$content_sha256,
    mofapy2_package_file_count = python_code$file_count,
    package_fingerprints = dependency_fingerprints,
    triomics_loaded_namespace_sha256 = namespace_function_sha256,
    r_executable = rscript, r_executable_sha256 = rdy002_sha256_file(rscript), blas = blas,
    blas_threads = 1L, openmp_threads = 1L,
    child_environment = child_environment,
    os = as.list(Sys.info()[c("sysname", "release", "machine")]),
    logical_cores = parallel::detectCores(logical = TRUE),
    physical_cores = parallel::detectCores(logical = FALSE)
  )
  rdy002_validate_runtime(runtime)
  runtime
}

rdy002_validate_resume_identity <- function(expected, actual) {
  fields <- c("output_root", "protocol_sha256", "source_sha256", "runtime_sha256")
  for (field in fields) {
    if (!identical(expected[[field]], actual[[field]])) {
      rdy002_abort(paste("Resume identity mismatch:", field))
    }
  }
  invisible(TRUE)
}

rdy002_summarise_predictions <- function(rows, mode, planned_denominator,
                                         training_intercept = NULL,
                                         evaluation_uncertainty = list(method = "not_estimated", disposition = "not_estimated"),
                                         levels = c("control", "case")) {
  if (!is.data.frame(rows) || !all(c("truth", "prediction", "status") %in% names(rows))) {
    rdy002_abort("Prediction summary needs keyed truth, prediction and status columns.")
  }
  eligible <- rows$status %in% c("predicted", "failed")
  predicted <- rows$status == "predicted"
  failed <- rows$status == "failed"
  ineligible <- rows$status == "ineligible"
  if (identical(mode, "continuous")) {
    valid <- predicted & is.finite(as.numeric(rows$truth)) & is.finite(as.numeric(rows$prediction))
    y <- as.numeric(rows$truth[valid])
    yhat <- as.numeric(rows$prediction[valid])
    intercept <- if (is.null(training_intercept)) rows$training_intercept else training_intercept
    if (length(intercept) == 1L) intercept <- rep(intercept, nrow(rows))
    intercept <- as.numeric(intercept[valid])
    sse <- sum((y - yhat)^2)
    denominator <- sum((y - intercept)^2)
    metrics <- list(
      rmse = if (length(y)) sqrt(mean((y - yhat)^2)) else NA_real_,
      mae = if (length(y)) mean(abs(y - yhat)) else NA_real_,
      r_squared = if (length(y) && denominator > 0) 1 - sse / denominator else NA_real_,
      r_squared_baseline = "training_intercept", r_squared_denominator = denominator
    )
  } else if (identical(mode, "categorical")) {
    truth <- as.character(rows$truth)
    pred <- as.character(rows$prediction)
    pred[failed | !predicted | is.na(pred) | !pred %in% levels] <- "<failed>"
    confusion <- table(factor(truth[eligible], levels = levels),
                       factor(pred[eligible], levels = c(levels, "<failed>")))
    per_class <- if (sum(confusion)) diag(confusion[, seq_along(levels), drop = FALSE]) / rowSums(confusion) else rep(NA_real_, length(levels))
    metrics <- list(
      balanced_error = if (all(is.finite(per_class))) mean(1 - per_class) else NA_real_,
      accuracy = if (sum(confusion)) sum(diag(confusion[, seq_along(levels), drop = FALSE])) / sum(confusion) else NA_real_,
      confusion = unclass(confusion), per_class_denominators = rowSums(confusion), auroc = NULL
    )
  } else rdy002_abort("Prediction summary mode must be continuous or categorical.")
  list(
    metrics = metrics,
    coverage = list(planned_denominator = as.integer(planned_denominator),
                    eligible = as.integer(sum(eligible)), ineligible = as.integer(sum(ineligible)),
                    predicted = as.integer(sum(predicted)), failed = as.integer(sum(failed)),
                    conditional_coverage = TRUE),
    evaluation_uncertainty = evaluation_uncertainty,
    qualification_complete = sum(predicted) == planned_denominator && !any(failed | ineligible)
  )
}

rdy002_bootstrap_seed_deltas <- function(deltas) {
  deltas <- as.numeric(deltas)
  n <- sum(is.finite(deltas))
  if (length(deltas) != 10L) rdy002_abort("Seed bootstrap requires exactly ten prespecified dataset results.")
  interval <- NULL
  if (all(is.finite(deltas))) {
    interval <- rdy002_preserve_rng({
      RNGkind("Mersenne-Twister", "Inversion", "Rejection")
      set.seed(909991L)
      draws <- replicate(2000L, mean(deltas[sample.int(10L, 10L, replace = TRUE)]))
      unname(stats::quantile(draws, c(0.025, 0.975), names = FALSE, type = 7L))
    })
  }
  list(valid_pairs = as.integer(n), resampling_unit = "synthetic_dataset_seed",
       replicates = 2000L, interval = interval,
       values = if (all(is.finite(deltas))) deltas else deltas)
}

rdy002_paired_delta <- function(candidate, baseline, metric) {
  if (!is.data.frame(candidate) || !is.data.frame(baseline) ||
      !all(c("unit_id", "truth", "prediction", "status") %in% names(candidate)) ||
      !all(c("unit_id", "truth", "prediction", "status") %in% names(baseline))) {
    rdy002_abort("Paired delta inputs must contain one keyed outcome and prediction record per unit.")
  }
  if (anyDuplicated(candidate$unit_id) || anyDuplicated(baseline$unit_id)) rdy002_abort("Paired prediction unit ids must be unique.")
  candidate <- candidate[order(candidate$unit_id, method = "radix"), , drop = FALSE]
  baseline <- baseline[order(baseline$unit_id, method = "radix"), , drop = FALSE]
  candidate_predicted <- candidate$unit_id[candidate$status == "predicted" & !is.na(candidate$prediction)]
  baseline_predicted <- baseline$unit_id[baseline$status == "predicted" & !is.na(baseline$prediction)]
  if (!identical(candidate_predicted, baseline_predicted) || !length(candidate_predicted)) {
    return(list(status = "unmatched_prediction_set", metric = metric,
                delta = NULL, prediction_set = intersect(candidate_predicted, baseline_predicted)))
  }
  common <- candidate_predicted
  cand_rows <- candidate[match(common, candidate$unit_id), , drop = FALSE]
  base_rows <- baseline[match(common, baseline$unit_id), , drop = FALSE]
  if (!identical(as.character(cand_rows$truth), as.character(base_rows$truth))) {
    return(list(status = "unmatched_truth", metric = metric, delta = NULL, prediction_set = common))
  }
  if (metric == "rmse") {
    cand <- sqrt(mean((as.numeric(cand_rows$truth) - as.numeric(cand_rows$prediction))^2))
    base <- sqrt(mean((as.numeric(base_rows$truth) - as.numeric(base_rows$prediction))^2))
  } else if (metric == "balanced_error") {
    levels <- if (is.factor(cand_rows$truth)) levels(cand_rows$truth) else sort(unique(as.character(cand_rows$truth)))
    score <- function(value) {
      y <- as.character(value$truth); pred <- as.character(value$prediction)
      err <- vapply(levels, function(level) {
        rows <- y == level
        if (!any(rows)) NA_real_ else mean(pred[rows] != level | is.na(pred[rows]))
      }, numeric(1))
      mean(err)
    }
    cand <- score(cand_rows); base <- score(base_rows)
  } else rdy002_abort("Paired delta metric must be rmse or balanced_error.")
  status <- if (length(common) == nrow(candidate) && length(common) == nrow(baseline)) {
    "matched"
  } else "descriptive_partial_coverage"
  list(status = status, metric = metric, delta = unname(cand - base),
       prediction_set = common)
}

rdy002_align_factor_scores <- function(scores, truth) {
  scores <- as.matrix(scores); truth <- as.matrix(truth)
  if (nrow(scores) != nrow(truth) || ncol(scores) != ncol(truth) ||
      any(!is.finite(scores)) || any(!is.finite(truth))) rdy002_abort("Factor alignment requires equal finite score/truth matrices.")
  score_names <- colnames(scores) %||% paste0("Factor", seq_len(ncol(scores)))
  truth_names <- colnames(truth) %||% paste0("truth", seq_len(ncol(truth)))
  cors <- stats::cor(scores, truth)
  rownames(cors) <- score_names; colnames(cors) <- truth_names
  permutations <- if (ncol(scores) == 2L) list(c(1L, 2L), c(2L, 1L)) else {
    if (ncol(scores) > 8L) rdy002_abort("Factor assignment exceeds the bounded exact search size.")
    as.matrix(expand.grid(rep(list(seq_len(ncol(scores))), ncol(scores))))
  }
  if (is.list(permutations)) permutations <- do.call(rbind, permutations)
  if (is.vector(permutations)) permutations <- matrix(permutations, nrow = 1L)
  perms <- if (is.matrix(permutations) && nrow(permutations)) {
    unique(permutations[apply(permutations, 1L, function(x) !anyDuplicated(x)), , drop = FALSE])
  } else permutations
  if (is.list(perms)) perms <- do.call(rbind, perms)
  best <- 1L; best_score <- -Inf
  for (i in seq_len(nrow(perms))) {
    score <- sum(abs(cors[cbind(seq_len(ncol(scores)), perms[i, ])]))
    if (score > best_score + 1e-14) { best <- i; best_score <- score }
  }
  assignment <- as.integer(perms[best, ])
  assigned <- cors[cbind(seq_len(ncol(scores)), assignment)]
  signs <- ifelse(assigned < 0, -1, 1)
  list(correlations = cors, assignment = stats::setNames(truth_names[assignment], score_names),
       signs = stats::setNames(as.numeric(signs), score_names),
       aligned_correlations = stats::setNames(abs(assigned), score_names),
       signed_correlations = stats::setNames(assigned, score_names),
       assignment_score = best_score)
}

rdy002_subspace_agreement <- function(truth, fitted, tolerance = 1e-10) {
  orthobasis <- function(x) {
    x <- scale(as.matrix(x), center = TRUE, scale = FALSE)
    decomposition <- qr(x, tol = tolerance)
    rank <- as.integer(decomposition$rank)
    q <- if (rank) qr.Q(decomposition)[, seq_len(rank), drop = FALSE] else matrix(numeric(), nrow(x), 0L)
    list(rank = rank, basis = q)
  }
  q_truth <- orthobasis(truth); q_fit <- orthobasis(fitted)
  similarity <- if (q_truth$rank == 2L && q_fit$rank == 2L) {
    sum((crossprod(q_truth$basis, q_fit$basis))^2) / 2
  } else NULL
  list(similarity = similarity, truth_rank = q_truth$rank, fitted_rank = q_fit$rank,
       tolerance = tolerance,
       principal_angle_squared_cosines = if (is.null(similarity)) NULL else {
         svd(crossprod(q_truth$basis, q_fit$basis), nu = 0L, nv = 0L)$d^2
       })
}

rdy002_safe_correlation <- function(x, y) {
  x <- as.numeric(x); y <- as.numeric(y)
  if (length(x) != length(y) || length(x) < 3L || any(!is.finite(x)) || any(!is.finite(y)) ||
      stats::sd(x) == 0 || stats::sd(y) == 0) return(NA_real_)
  unname(stats::cor(x, y))
}

rdy002_factor_diagnostics <- function(scores, dataset, regime) {
  scores <- as.matrix(scores)
  scores <- scores[dataset$unit_ids, , drop = FALSE]
  factor_names <- colnames(scores) %||% paste0("Factor", seq_len(ncol(scores)))
  score_to_truth <- stats::setNames(lapply(seq_len(ncol(scores)), function(index) {
    value <- as.numeric(scores[, index])
    if (any(!is.finite(value))) return(list(available = FALSE, reason = "nonfinite_factor_score"))
    association <- list(
      factor_id = factor_names[[index]],
      signed_g = rdy002_safe_correlation(value, dataset$g),
      absolute_g = abs(rdy002_safe_correlation(value, dataset$g)),
      signed_z = rdy002_safe_correlation(value, dataset$z),
      absolute_z = abs(rdy002_safe_correlation(value, dataset$z)),
      signed_h = rdy002_safe_correlation(value, dataset$h),
      residualized_z_given_g = NA_real_
    )
    design <- cbind(intercept = 1, g = dataset$g)
    score_residual <- tryCatch(stats::lm.fit(design, value)$residuals, error = function(error) NULL)
    z_residual <- tryCatch(stats::lm.fit(design, dataset$z)$residuals, error = function(error) NULL)
    if (!is.null(score_residual) && !is.null(z_residual)) {
      association$residualized_z_given_g <- rdy002_safe_correlation(score_residual, z_residual)
    }
    association
  }), factor_names)
  truth <- cbind(g = dataset$g, h = dataset$h)
  alignment <- if (ncol(scores) == 2L && all(is.finite(scores))) rdy002_align_factor_scores(scores, truth) else NULL
  adversarial <- if (identical(regime, "adversarial") && ncol(scores) == 2L) {
    rdy002_subspace_agreement(truth, scores, tolerance = 1e-10)
  } else NULL
  strong <- if (identical(regime, "strong_signal") && ncol(scores) >= 1L) {
    list(metric = "absolute_pearson_component_1_z", threshold = 0.9,
         value = abs(rdy002_safe_correlation(scores[, 1L], dataset$z)),
         recovered = is.finite(rdy002_safe_correlation(scores[, 1L], dataset$z)) &&
           abs(rdy002_safe_correlation(scores[, 1L], dataset$z)) >= 0.9)
  } else NULL
  list(retained_factors = as.integer(ncol(scores)),
       score_truth_signed_correlations = if (ncol(scores) == 2L && all(is.finite(scores))) stats::cor(scores, truth) else NULL,
       assignment = alignment,
       associations = score_to_truth,
       adversarial_subspace = adversarial,
       strong_recovery = strong)
}

rdy002_process_identity <- function(process, run_id, cell_id) {
  if (!inherits(process, "process")) rdy002_abort("Owned child identity requires a processx handle.")
  pid <- as.integer(process$get_pid())
  rdy002_process_identity_for_pid(pid, run_id, cell_id)
}

rdy002_process_group_id <- function(pid) {
  ps_command <- Sys.which("ps")
  if (!nzchar(ps_command)) rdy002_abort("Cannot verify an owned process group without the host ps command.")
  result <- tryCatch(processx::run(ps_command, c("-o", "pgid=", "-p", as.character(as.integer(pid))),
    error_on_status = FALSE, timeout = 5000, echo = FALSE), error = function(error) error)
  if (inherits(result, "error") || !identical(as.integer(result$status), 0L)) {
    reason <- if (inherits(result, "error")) conditionMessage(result) else paste(result$stderr, collapse = " ")
    absent <- grepl("no such process|process does not exist|process not found", reason, ignore.case = TRUE) ||
      is.null(tryCatch(ps::ps_handle(as.integer(pid)), error = function(error) NULL))
    if (absent) return(NA_integer_)
    rdy002_abort(paste("Cannot inspect process group for PID", pid, ":", reason))
  }
  fields <- trimws(strsplit(result$stdout %||% "", "\\n", perl = TRUE)[[1L]])
  fields <- fields[nzchar(fields)]
  if (!length(fields)) return(NA_integer_)
  values <- suppressWarnings(as.integer(fields))
  if (length(values) != 1L || is.na(values)) rdy002_abort("Host ps returned an ambiguous process-group identity.")
  values[[1L]]
}

rdy002_process_group_members <- function(group_id) {
  group_id <- as.integer(group_id)
  if (length(group_id) != 1L || is.na(group_id) || group_id <= 0L) {
    rdy002_abort("Private process-group inspection requires one positive group id.")
  }
  ps_command <- Sys.which("ps")
  if (!nzchar(ps_command) || !requireNamespace("processx", quietly = TRUE)) {
    rdy002_abort("Cannot inspect a private process group with the declared host tools.")
  }
  result <- tryCatch(processx::run(ps_command,
    c("-A", "-o", "pid=", "-o", "ppid=", "-o", "pgid=", "-o", "stat="),
    error_on_status = FALSE, timeout = 5000, echo = FALSE), error = function(error) error)
  if (inherits(result, "error") || !identical(as.integer(result$status), 0L)) {
    reason <- if (inherits(result, "error")) conditionMessage(result) else paste(result$stderr, collapse = " ")
    rdy002_abort(paste("Cannot inspect private process-group membership:", reason))
  }
  lines <- strsplit(result$stdout %||% "", "\\n", perl = TRUE)[[1L]]
  lines <- trimws(lines[nzchar(trimws(lines))])
  if (!length(lines)) return(data.frame(pid = integer(), ppid = integer(), pgid = integer(), state = character()))
  fields <- lapply(lines, function(line) strsplit(line, "[[:space:]]+", perl = TRUE)[[1L]])
  if (any(lengths(fields) != 4L)) rdy002_abort("Host ps returned malformed process-group membership rows.")
  matrix <- do.call(rbind, fields)
  numbers <- lapply(seq_len(3L), function(column) suppressWarnings(as.integer(matrix[, column])))
  if (any(vapply(numbers, anyNA, logical(1L)))) rdy002_abort("Host ps returned nonnumeric process-group identity fields.")
  result <- data.frame(pid = numbers[[1L]], ppid = numbers[[2L]], pgid = numbers[[3L]],
                       state = as.character(matrix[, 4L]), stringsAsFactors = FALSE)
  result[result$pgid == group_id, , drop = FALSE]
}

rdy002_process_identity_for_pid <- function(pid, run_id, cell_id) {
  pid <- as.integer(pid)
  handle <- ps::ps_handle(pid)
  create_time <- ps::ps_create_time(handle)
  executable <- as.character(ps::ps_exe(handle))
  command_line <- as.character(ps::ps_cmdline(handle))
  process_group_id <- rdy002_process_group_id(pid)
  if (!nzchar(executable) || !length(command_line) || anyNA(command_line)) {
    rdy002_abort("Cannot capture the owned process executable and command identity.")
  }
  list(pid = pid, create_time = create_time, run_id = as.character(run_id),
       cell_id = as.character(cell_id), executable = executable, command_line = command_line,
       process_group_id = process_group_id)
}

rdy002_spawn_owned_child <- function(command, args = character(), run_id, cell_id,
                                     stdout = "|", stderr = "|", env = character()) {
  if (!requireNamespace("processx", quietly = TRUE) || !requireNamespace("ps", quietly = TRUE)) {
    rdy002_abort("Explicit process supervision requires declared processx and ps dependencies.")
  }
  marker <- c(TRIOMICS_RDY002_RUN_ID = as.character(run_id),
              TRIOMICS_RDY002_CELL_ID = as.character(cell_id))
  if (length(env) && (is.null(names(env)) || any(!nzchar(names(env))))) {
    rdy002_abort("Child environment overrides must be named explicitly.")
  }
  child_env <- rdy002_child_environment(env)
  process <- processx::process$new(
    command = command, args = as.character(args), stdout = stdout, stderr = stderr,
    env = c(child_env, marker), cleanup_tree = TRUE, supervise = TRUE
  )
  attr(process, "rdy002_owner") <- list(run_id = as.character(run_id), cell_id = as.character(cell_id))
  list(process = process, run_id = as.character(run_id), cell_id = as.character(cell_id),
       identity = rdy002_process_identity(process, run_id, cell_id), marker = marker,
       environment = child_env)
}

rdy002_current_process_identity <- function(run_id, cell_id) {
  identity <- rdy002_process_identity_for_pid(Sys.getpid(), run_id, cell_id)
  identity$create_time <- as.numeric(identity$create_time)
  identity
}

rdy002_watchdog_paths <- function(root, cell_id) {
  directory <- file.path(root, "watchdogs")
  prefix <- file.path(directory, as.character(cell_id))
  list(directory = directory,
       plan = paste0(prefix, ".plan.rds"),
       request = paste0(prefix, ".launch.rds"),
       child = paste0(prefix, ".child.rds"),
       worker_ready = paste0(prefix, ".worker-ready.rds"),
       observer_plan = paste0(prefix, ".observer-plan.rds"),
       observer_ready = paste0(prefix, ".observer-ready.rds"),
       worker_exit = paste0(prefix, ".worker-exit.rds"),
       state = paste0(prefix, ".state.rds"),
       ready = paste0(prefix, ".ready.rds"),
       cancel = paste0(prefix, ".cancel"),
       receipt = paste0(prefix, ".receipt.rds"),
       startup_diagnostic = paste0(prefix, ".startup-diagnostic.rds"),
       stdout = paste0(prefix, ".stdout.log"),
       stderr = paste0(prefix, ".stderr.log"),
       observer_stdout = paste0(prefix, ".observer.stdout.log"),
       observer_stderr = paste0(prefix, ".observer.stderr.log"),
       watchdog_stdout = paste0(prefix, ".watchdog.stdout.log"),
       watchdog_stderr = paste0(prefix, ".watchdog.stderr.log"))
}

rdy002_watchdog_identity <- function(process, run_id, cell_id, root) {
  identity <- rdy002_process_identity(process, run_id, cell_id)
  identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  identity
}

rdy002_watchdog_executable_matches <- function(identity) {
  if (!is.list(identity) || !is.character(identity$executable) || length(identity$executable) != 1L) return(FALSE)
  expected <- tryCatch(normalizePath(as.character(ps::ps_exe(ps::ps_handle(Sys.getpid()))),
    winslash = "/", mustWork = TRUE), error = function(error) NA_character_)
  observed <- tryCatch(normalizePath(identity$executable, winslash = "/", mustWork = TRUE),
    error = function(error) NA_character_)
  identical(observed, expected)
}

rdy002_watchdog_identity_matches_request <- function(identity, runner_path, root, run_id, cell_id) {
  is.list(identity) &&
    identical(as.integer(identity$process_group_id), as.integer(identity$pid)) &&
    rdy002_watchdog_executable_matches(identity) &&
    rdy002_worker_argv_matches(identity$command_line, runner_path, "watchdog", root, run_id, cell_id)
}

rdy002_process_matches_saved <- function(identity) {
  alive <- rdy002_process_running(identity$pid, identity$create_time)
  if (!alive) return(FALSE)
  handle <- ps::ps_handle(as.integer(identity$pid))
  rdy002_verify_process_command(handle, identity)
  TRUE
}

rdy002_watchdog_merge_tree <- function(previous, current) {
  all <- c(previous %||% list(), current %||% list())
  if (!length(all)) return(list())
  keys <- vapply(all, function(entry) paste(entry$pid, entry$create_time, sep = ":"), character(1L))
  all[!duplicated(keys)]
}

rdy002_watchdog_write_receipt <- function(path, receipt) {
  receipt$written_unix <- as.numeric(Sys.time())
  rdy002_save_atomic(receipt, path, overwrite = FALSE)
  receipt
}

rdy002_worker_argv_matches <- function(command_line, runner_path, mode, root, run_id, cell_id) {
  tokens <- as.character(command_line)
  if (!length(tokens) || anyNA(tokens) || !file.exists(runner_path) || !dir.exists(root)) return(FALSE)
  runner <- normalizePath(runner_path, winslash = "/", mustWork = TRUE)
  output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  file_values <- character()
  equals <- grep("^--file=", tokens)
  if (length(equals) == 1L) file_values <- substring(tokens[[equals]], nchar("--file=") + 1L)
  separate <- which(tokens == "--file")
  if (!length(file_values) && length(separate) == 1L && separate < length(tokens)) {
    file_values <- tokens[[separate + 1L]]
  }
  if (length(file_values) != 1L) return(FALSE)
  decoded_file <- gsub("~+~", " ", file_values, fixed = TRUE)
  resolved_file <- tryCatch(normalizePath(decoded_file, winslash = "/", mustWork = TRUE),
                            error = function(error) NA_character_)
  if (!identical(resolved_file, runner)) return(FALSE)
  args_markers <- which(tokens == "--args")
  if (length(args_markers) != 1L) return(FALSE)
  start <- args_markers[[1L]] + 1L
  if (start > length(tokens)) return(FALSE)
  actual <- tokens[seq.int(start, length(tokens))]
  if (length(actual) != 4L || !identical(actual[[1L]], as.character(mode)) ||
      !identical(actual[[3L]], as.character(run_id)) ||
      !identical(actual[[4L]], as.character(cell_id))) return(FALSE)
  decoded_root <- gsub("~+~", " ", actual[[2L]], fixed = TRUE)
  actual_root <- tryCatch(normalizePath(decoded_root, winslash = "/", mustWork = TRUE),
                          error = function(error) NA_character_)
  identical(actual_root, output_root)
}

rdy002_worker_request_matches <- function(request, runner_path, mode, root, run_id, cell_id) {
  expected <- c("--vanilla", normalizePath(runner_path, winslash = "/", mustWork = TRUE),
                as.character(mode), normalizePath(root, winslash = "/", mustWork = TRUE),
                as.character(run_id), as.character(cell_id))
  is.list(request) && identical(as.character(request$runner_path), expected[[2L]]) &&
    identical(as.character(request$args), expected)
}

rdy002_worker_exit_evidence <- function(exit_status = NULL, error = NULL, payload_status = NULL) {
  valid_status <- is.null(error) && is.numeric(exit_status) && length(exit_status) == 1L &&
    !is.na(exit_status) && is.finite(exit_status) && exit_status >= 0 && exit_status <= 255 &&
    exit_status == as.integer(exit_status)
  list(status = if (valid_status) "observed" else "unknown",
       exit_status = if (valid_status) as.integer(exit_status) else NA_integer_,
       basis = if (valid_status) "system2_wait_true" else if (inherits(error, "error")) {
         "system2_wait_true_error"
       } else "system2_wait_true_status_absent_or_invalid",
       payload_status = if (is.null(payload_status)) NA_character_ else as.character(payload_status))
}

rdy002_normalize_worker_exit_evidence <- function(evidence, payload_status = NULL) {
  payload_status <- if (is.character(payload_status) && length(payload_status) == 1L && !is.na(payload_status)) {
    payload_status
  } else NA_character_
  valid_basis <- is.list(evidence) && is.character(evidence$basis) &&
    length(evidence$basis) == 1L && !is.na(evidence$basis) && nzchar(evidence$basis)
  if (is.list(evidence) && identical(evidence$status, "observed") && valid_basis &&
      identical(evidence$basis, "system2_wait_true") && is.numeric(evidence$exit_status) &&
      length(evidence$exit_status) == 1L && !is.na(evidence$exit_status) &&
      is.finite(evidence$exit_status) && evidence$exit_status >= 0 && evidence$exit_status <= 255 &&
      evidence$exit_status == as.integer(evidence$exit_status)) {
    return(list(status = "observed", exit_status = as.integer(evidence$exit_status),
      basis = "system2_wait_true", payload_status = payload_status))
  }
  if (is.list(evidence) && identical(evidence$status, "unknown") && valid_basis) {
    return(list(status = "unknown", exit_status = NA_integer_,
      basis = as.character(evidence$basis), payload_status = payload_status))
  }
  list(status = "unknown", exit_status = NA_integer_,
    basis = "worker_exit_evidence_missing_or_invalid", payload_status = payload_status)
}

rdy002_apply_worker_exit_evidence <- function(journal, index, cell_id, evidence,
                                              payload_status = NULL, ended_unix = NULL) {
  evidence_payload <- if (is.null(payload_status) && is.list(evidence)) evidence$payload_status else payload_status
  normalized <- rdy002_normalize_worker_exit_evidence(evidence, evidence_payload)
  journal$cells$exit_status[[index]] <- normalized$exit_status
  journal$cells$exit_observation_status[[index]] <- normalized$status
  journal$cells$exit_status_basis[[index]] <- normalized$basis
  journal$cells$payload_status[[index]] <- normalized$payload_status
  command <- journal$commands[[cell_id]]
  if (!is.null(command)) {
    command$exit_status <- normalized$exit_status
    command$exit_observation_status <- normalized$status
    command$exit_status_basis <- normalized$basis
    command$exit_evidence <- normalized
    command$payload_status <- normalized$payload_status
    command$ended_unix <- if (is.numeric(ended_unix) && length(ended_unix) == 1L &&
      is.finite(ended_unix)) as.numeric(ended_unix) else as.numeric(Sys.time())
    journal$commands[[cell_id]] <- command
  }
  journal
}

rdy002_actual_fit_count_evidence <- function(result, cell_type, method, entry_count,
                                             release_exists) {
  if (!isTRUE(release_exists)) return(list(actual_fits = 0L, basis = "no_worker_release"))
  exploratory_cell <- cell_type %in% c("pca", "mofa_primary", "mofa_secondary") ||
    method %in% c("concat_pca", "mofa2")
  payload_fits <- if (is.list(result) && is.numeric(result$actual_fits) &&
    length(result$actual_fits) == 1L && !is.na(result$actual_fits) &&
    is.finite(result$actual_fits) && result$actual_fits >= 0 &&
    result$actual_fits == as.integer(result$actual_fits)) as.integer(result$actual_fits) else NA_integer_
  if (identical(as.integer(entry_count), 1L)) {
    return(list(actual_fits = 1L, basis = "adapter_fit_returned"))
  }
  verified_evaluation_fits <- if (is.list(result) && inherits(result$evaluation_result, "EvaluationResult")) {
    observed <- result$evaluation_result$inspected_fit_count
    if (is.numeric(observed) && length(observed) == 1L && !is.na(observed) &&
        is.finite(observed) && observed >= 0 && observed == as.integer(observed) &&
        identical(payload_fits, as.integer(observed)) &&
        identical(result$actual_fit_count_basis, "evaluation_result_inspected_fit_count")) {
      as.integer(observed)
    } else NA_integer_
  } else NA_integer_
  if (!is.na(verified_evaluation_fits)) {
    return(list(actual_fits = verified_evaluation_fits,
      basis = "evaluation_result_inspected_fit_count"))
  }
  explicit_no_execution <- is.list(result) && identical(payload_fits, 0L) &&
    identical(result$actual_fit_count_basis, "explicit_no_fit_refusal")
  explicit_mutation_skip <- is.list(result) && identical(payload_fits, 0L) &&
    identical(result$actual_fit_count_basis, "mutation_skipped_before_evaluation")
  if (explicit_no_execution) return(list(actual_fits = 0L, basis = "explicit_no_fit_refusal"))
  if (explicit_mutation_skip) return(list(actual_fits = 0L, basis = "mutation_skipped_before_evaluation"))
  if (exploratory_cell && identical(as.integer(entry_count), 0L)) {
    return(list(actual_fits = 0L, basis = "no_adapter_invocation"))
  }
  list(actual_fits = NA_integer_, basis = "fit_count_unknown")
}

rdy002_system2_worker_exit <- function(command, args, stdout, stderr, environment,
                                       payload_path = NULL) {
  command_environment <- paste0(names(environment), "=",
    vapply(unname(environment), shQuote, character(1L)))
  observed <- tryCatch(suppressWarnings(system2(
    command = command, args = vapply(as.character(args), shQuote, character(1L)),
    stdout = stdout, stderr = stderr, env = command_environment, wait = TRUE)),
    error = function(error) error)
  payload <- if (!is.null(payload_path) && file.exists(payload_path)) {
    tryCatch(readRDS(payload_path), error = function(error) NULL)
  } else NULL
  payload_status <- if (is.list(payload)) payload$status %||% NULL else NULL
  list(exit_evidence = if (inherits(observed, "error")) {
    rdy002_worker_exit_evidence(NULL, error = observed, payload_status = payload_status)
  } else rdy002_worker_exit_evidence(observed, payload_status = payload_status),
       payload = payload, payload_sha256 = if (!is.null(payload_path) && file.exists(payload_path)) {
         rdy002_sha256_file(payload_path)
       } else NULL)
}

rdy002_worker_exit_observer_main <- function(root, run_id, cell_id) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  paths <- rdy002_watchdog_paths(root, cell_id)
  if (!file.exists(paths$observer_plan) || !file.exists(paths$request)) {
    rdy002_abort("Worker exit observer has no durable plan or launch request.")
  }
  plan <- readRDS(paths$observer_plan)
  request <- readRDS(paths$request)
  if (!identical(plan$schema, "RDY-002-worker-observer-1") ||
      !identical(plan$run_id, as.character(run_id)) || !identical(plan$cell_id, as.character(cell_id)) ||
      !identical(normalizePath(plan$output_root, winslash = "/", mustWork = TRUE), root) ||
      !identical(request$run_id, as.character(run_id)) || !identical(request$cell_id, as.character(cell_id)) ||
      !identical(normalizePath(request$output_root, winslash = "/", mustWork = TRUE), root) ||
      !identical(plan$request_sha256, rdy002_sha256_object(request)) ||
      !rdy002_worker_request_matches(request, plan$runner_path, "worker", root, run_id, cell_id)) {
    rdy002_abort("Worker exit observer plan or production argv identity is invalid.")
  }
  self <- rdy002_current_process_identity(run_id, cell_id)
  self$output_root <- root
  watchdog <- plan$watchdog_identity
  if (!rdy002_process_matches_saved(watchdog) ||
      !identical(as.integer(self$process_group_id), as.integer(watchdog$process_group_id)) ||
      !rdy002_worker_argv_matches(self$command_line, plan$runner_path,
        "worker-observer", root, run_id, cell_id)) {
    rdy002_abort("Worker exit observer is outside the owned watchdog process group or argv.")
  }
  ready <- list(schema = "RDY-002-worker-observer-ready-1", status = "ready",
    run_id = as.character(run_id), cell_id = as.character(cell_id), output_root = root,
    request_sha256 = plan$request_sha256, watchdog_identity = watchdog,
    observer_identity = self, ready_unix = as.numeric(Sys.time()))
  rdy002_save_atomic(ready, paths$observer_ready, overwrite = FALSE)

  payload_path <- file.path(root, "results", paste0(cell_id, ".rds"))
  command_result <- rdy002_system2_worker_exit(request$command, request$args,
    stdout = paths$stdout, stderr = paths$stderr, environment = request$environment,
    payload_path = payload_path)
  child <- if (file.exists(paths$child)) tryCatch(readRDS(paths$child), error = function(error) NULL) else NULL
  worker_ready <- if (file.exists(paths$worker_ready)) tryCatch(readRDS(paths$worker_ready), error = function(error) NULL) else NULL
  release <- tryCatch(jsonlite::fromJSON(rdy002_release_path(root, cell_id), simplifyVector = FALSE),
                       error = function(error) NULL)
  worker_identity <- if (is.list(child)) child else NULL
  child_matches_ready <- is.list(worker_identity) && is.list(worker_ready) &&
    identical(worker_ready$status, "ready_before_release") &&
    identical(worker_ready$run_id, as.character(run_id)) &&
    identical(worker_ready$cell_id, as.character(cell_id)) &&
    identical(normalizePath(worker_ready$output_root, winslash = "/", mustWork = TRUE), root) &&
    identical(as.integer(worker_ready$identity$pid), as.integer(worker_identity$pid)) &&
    rdy002_same_creation_time(worker_ready$identity$create_time, worker_identity$create_time) &&
    identical(as.integer(worker_identity$process_group_id), as.integer(watchdog$process_group_id)) &&
    rdy002_worker_argv_matches(worker_identity$command_line, plan$runner_path,
      "worker", root, run_id, cell_id)
  release_matches <- is.list(release) && identical(as.character(release$run_id), as.character(run_id)) &&
    identical(as.character(release$cell_id), as.character(cell_id)) &&
    identical(as.integer(release$pid), as.integer(worker_identity$pid)) &&
    rdy002_same_creation_time(as.numeric(release$create_time), worker_identity$create_time)
  exit_evidence <- command_result$exit_evidence
  if (!child_matches_ready || !release_matches) {
    exit_evidence <- rdy002_worker_exit_evidence(NULL,
      error = simpleError("worker exit was not bound to verified ready and release identities"),
      payload_status = exit_evidence$payload_status)
  }
  receipt <- list(schema = "RDY-002-worker-exit-1", run_id = as.character(run_id),
    cell_id = as.character(cell_id), output_root = root, request_sha256 = plan$request_sha256,
    watchdog_identity = watchdog, observer_identity = self, worker_identity = worker_identity,
    exit_evidence = exit_evidence, payload_status = exit_evidence$payload_status,
    payload_sha256 = command_result$payload_sha256, observed_unix = as.numeric(Sys.time()))
  rdy002_save_atomic(receipt, paths$worker_exit, overwrite = FALSE)
  invisible(receipt)
}

rdy002_watchdog_main <- function(root, run_id, cell_id, poll_seconds = 0.05) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  paths <- rdy002_watchdog_paths(root, cell_id)
  if (!file.exists(paths$plan)) rdy002_abort("Per-cell watchdog has no immutable launch plan.")
  plan <- readRDS(paths$plan)
  if (!identical(plan$run_id, as.character(run_id)) ||
      !identical(plan$cell_id, as.character(cell_id)) ||
      !identical(normalizePath(plan$output_root, winslash = "/", mustWork = TRUE), root) ||
      !identical(as.integer(plan$coordinator$pid), as.integer(plan$coordinator_pid))) {
    rdy002_abort("Per-cell watchdog plan identity is invalid.")
  }
  self <- rdy002_current_process_identity(run_id, cell_id)
  if (!identical(as.integer(self$process_group_id), as.integer(self$pid))) {
    rdy002_abort("The per-cell watchdog did not start as its own processx session leader.")
  }
  self$output_root <- root
  self$session_proof <- "processx-3.9.0-setsid; observer and worker inherit by base system2"
  rdy002_save_atomic(list(status = "ready", run_id = run_id, cell_id = cell_id,
                          output_root = root, watchdog = self, native_fits = 0L),
                     paths$ready, overwrite = FALSE)
  saved_tree <- list()
  child_identity <- NULL
  observer_identity <- NULL
  launch_request <- NULL
  request_sha256 <- NULL
  tree_inspection_diagnostics <- character()
  worker_exit_waiting <- FALSE
  launched <- FALSE
  last_state <- NULL
  update_state <- function(status) {
    last_state <<- list(status = status, run_id = run_id, cell_id = cell_id,
      output_root = root, watchdog = self, child = child_identity,
      observer = observer_identity, descendants = saved_tree,
      tree_inspection_diagnostics = tree_inspection_diagnostics,
      process_group_id = self$process_group_id,
      updated_unix = as.numeric(Sys.time()), native_fits = 0L)
    rdy002_save_atomic(last_state, paths$state, overwrite = TRUE)
  }
  coordinator_alive <- function() rdy002_process_matches_saved(plan$coordinator)
  child_fit_count <- function() {
    rdy002_native_fit_entry_count(root, run_id, cell_id, child_identity)
  }
  payload_result <- function() {
    result_path <- file.path(root, "results", paste0(cell_id, ".rds"))
    if (!file.exists(result_path)) return(NULL)
    tryCatch(readRDS(result_path), error = function(error) NULL)
  }
  actual_fit_count_evidence <- function(result = payload_result()) {
    if (!file.exists(rdy002_release_path(root, cell_id))) {
      return(list(actual_fits = 0L, basis = "no_worker_release"))
    }
    entry_count <- tryCatch(child_fit_count(), error = function(error) NA_integer_)
    cell_metadata <- tryCatch({
      current_journal <- rdy002_read_journal(root)
      index <- match(cell_id, current_journal$cells$cell_id)
      if (is.na(index)) NULL else list(
        cell_type = if ("cell_type" %in% names(current_journal$cells)) {
          as.character(current_journal$cells$cell_type[[index]])
        } else NA_character_,
        method = if ("method" %in% names(current_journal$cells)) {
          as.character(current_journal$cells$method[[index]])
        } else NA_character_)
    }, error = function(error) NULL)
    cell_type <- if (is.list(cell_metadata)) cell_metadata$cell_type else NA_character_
    method <- if (is.list(cell_metadata)) cell_metadata$method else NA_character_
    rdy002_actual_fit_count_evidence(result, cell_type, method, entry_count, TRUE)
  }
  actual_fit_count <- function(result = payload_result()) {
    actual_fit_count_evidence(result)$actual_fits
  }
  unknown_exit <- function(reason = "worker_exit_not_observed", payload_status = NULL) {
    rdy002_worker_exit_evidence(NULL, error = simpleError(as.character(reason)), payload_status = payload_status)
  }
  read_exit_receipt <- function() {
    if (!file.exists(paths$worker_exit)) return(NULL)
    receipt <- readRDS(paths$worker_exit)
    if (!identical(receipt$schema, "RDY-002-worker-exit-1") ||
        !identical(receipt$run_id, run_id) || !identical(receipt$cell_id, cell_id) ||
        !identical(normalizePath(receipt$output_root, winslash = "/", mustWork = TRUE), root) ||
        !identical(receipt$request_sha256, request_sha256) || is.null(observer_identity) ||
        is.null(child_identity) ||
        !identical(as.integer(receipt$observer_identity$pid), as.integer(observer_identity$pid)) ||
        !rdy002_same_creation_time(receipt$observer_identity$create_time, observer_identity$create_time) ||
        !identical(as.integer(receipt$worker_identity$pid), as.integer(child_identity$pid)) ||
        !rdy002_same_creation_time(receipt$worker_identity$create_time, child_identity$create_time) ||
        !identical(as.integer(receipt$worker_identity$process_group_id), as.integer(self$process_group_id))) {
      rdy002_abort("Worker exit receipt is not bound to the persisted request and owned identities.")
    }
    evidence <- receipt$exit_evidence
    if (!is.list(evidence) || !evidence$status %in% c("observed", "unknown") ||
        (identical(evidence$status, "observed") &&
          (!identical(evidence$basis, "system2_wait_true") || length(evidence$exit_status) != 1L ||
           is.na(evidence$exit_status)))) {
      rdy002_abort("Worker exit receipt has malformed observed-exit evidence.")
    }
    result_path <- file.path(root, "results", paste0(cell_id, ".rds"))
    if (!is.null(receipt$payload_sha256) && file.exists(result_path) &&
        !identical(receipt$payload_sha256, rdy002_sha256_file(result_path))) {
      rdy002_abort("Worker exit receipt payload hash changed after observation.")
    }
    receipt
  }
  write_terminal_receipt <- function(status, reason = NULL, exit_evidence = NULL) {
    cleanup <- tryCatch(rdy002_cleanup_anchored_process_group(self, child_identity), error = function(error) error)
    verified <- !inherits(cleanup, "error") && isTRUE(cleanup$verified_stopped)
    if (inherits(cleanup, "error")) reason <- paste(reason %||% "", conditionMessage(cleanup), sep = "; ")
    if (verified) {
      saved_tree <<- rdy002_watchdog_merge_tree(saved_tree, lapply(seq_along(cleanup$descendant_pids), function(i) {
        list(pid = cleanup$descendant_pids[[i]], create_time = cleanup$descendant_create_times[[i]],
             run_id = run_id, cell_id = cell_id)
      }))
    }
    final_status <- if (verified) status else "cleanup_unverified"
    update_state(final_status)
    fit_entries <- tryCatch(child_fit_count(), error = function(error) NA_integer_)
    fits_known <- isTRUE(fit_entries == 0L) || isTRUE(fit_entries > 0L)
    result <- payload_result()
    fit_count_evidence <- actual_fit_count_evidence(result)
    actual_fits <- fit_count_evidence$actual_fits
    exit_evidence <- exit_evidence %||% unknown_exit(reason %||% "worker_exit_not_observed",
      if (is.list(result)) result$status %||% NULL else NULL)
    rdy002_watchdog_write_receipt(paths$receipt, list(
      status = final_status, cleanup_verified = verified,
      reason = reason, run_id = run_id, cell_id = cell_id,
      output_root = root, coordinator = plan$coordinator, child = child_identity,
      observer = observer_identity, request_sha256 = request_sha256,
      descendants = saved_tree, process_group_id = as.integer(self$process_group_id),
      tree_inspection_diagnostics = tree_inspection_diagnostics,
      exit_status = if (identical(exit_evidence$status, "observed")) as.integer(exit_evidence$exit_status) else NA_integer_,
      exit_evidence = exit_evidence,
      payload_status = if (is.list(result)) result$status %||% NA_character_ else NA_character_,
      payload_sha256 = if (file.exists(file.path(root, "results", paste0(cell_id, ".rds"))))
        rdy002_sha256_file(file.path(root, "results", paste0(cell_id, ".rds"))) else NULL,
      native_fit_entries = fit_entries,
      actual_fits = actual_fits, native_fits = actual_fits,
      actual_fit_count_basis = fit_count_evidence$basis,
      fit_count_known = !is.na(actual_fits), native_fit_entry_count_known = fits_known))
    invisible(verified)
  }
  parent_lost_receipt <- function(reason = NULL) {
    evidence <- tryCatch(read_exit_receipt(), error = function(error) NULL)
    write_terminal_receipt("parent_lost_cleanup_verified", reason,
      if (is.null(evidence)) unknown_exit(reason) else evidence$exit_evidence)
  }

  repeat {
    parent_is_alive <- tryCatch(coordinator_alive(), error = function(error) {
      update_state("coordinator_identity_unverifiable")
      stop(error)
    })
    if (!parent_is_alive) {
      parent_lost_receipt("coordinator identity no longer exists")
      return(invisible(last_state))
    }
    if (file.exists(paths$cancel)) {
      evidence <- tryCatch(read_exit_receipt(), error = function(error) NULL)
      write_terminal_receipt("cancelled_cleanup_verified", "coordinator requested cancellation",
        if (is.null(evidence)) unknown_exit("coordinator requested cancellation") else evidence$exit_evidence)
      return(invisible(last_state))
    }
    if (!launched && file.exists(paths$request)) {
      request <- readRDS(paths$request)
      if (!identical(request$run_id, run_id) || !identical(request$cell_id, cell_id) ||
          !identical(normalizePath(request$output_root, winslash = "/", mustWork = TRUE), root) ||
          !is.character(request$command) || length(request$command) != 1L || !file.exists(request$command) ||
          !is.character(request$args) || is.null(names(request$environment)) ||
          !identical(request$environment_sha256, rdy002_sha256_object(as.list(request$environment)))) {
        rdy002_abort("Per-cell watchdog launch request failed identity or environment checks.")
      }
      if (!identical(normalizePath(request$runner_path, winslash = "/", mustWork = TRUE),
                     normalizePath(plan$runner_path, winslash = "/", mustWork = TRUE)) ||
          !rdy002_worker_request_matches(request, plan$runner_path, "worker", root, run_id, cell_id)) {
        rdy002_abort("Worker launch request does not match the exact production Rscript argv.")
      }
      if (!coordinator_alive()) next
      request_sha256 <- rdy002_sha256_object(request)
      launch_request <- request
      observer_plan <- list(schema = "RDY-002-worker-observer-1", run_id = run_id,
        cell_id = cell_id, output_root = root,
        runner_path = normalizePath(plan$runner_path, winslash = "/", mustWork = TRUE),
        watchdog_identity = self, request_sha256 = request_sha256,
        created_unix = as.numeric(Sys.time()))
      rdy002_save_atomic(observer_plan, paths$observer_plan, overwrite = FALSE)
      launched <- TRUE
      command_environment <- paste0(names(request$environment), "=",
        vapply(unname(request$environment), shQuote, character(1L)))
      observer_args <- c("--vanilla", observer_plan$runner_path, "worker-observer", root, run_id, cell_id)
      spawn_status <- tryCatch(suppressWarnings(system2(
        command = request$command,
        args = vapply(observer_args, shQuote, character(1L)),
        stdout = paths$observer_stdout, stderr = paths$observer_stderr,
        env = command_environment, wait = FALSE)),
        error = function(error) error)
      if (inherits(spawn_status, "error") || !identical(as.integer(spawn_status), 0L)) {
        launched <- FALSE
        reason <- if (inherits(spawn_status, "error")) conditionMessage(spawn_status) else "system2 refused worker startup"
        write_terminal_receipt("child_start_failed_no_fit", reason, unknown_exit(reason))
        return(invisible(last_state))
      }
    }
    if (file.exists(paths$observer_ready) && is.null(observer_identity)) {
      observer_ready <- tryCatch(readRDS(paths$observer_ready), error = function(error) error)
      if (inherits(observer_ready, "error") || !identical(observer_ready$schema, "RDY-002-worker-observer-ready-1") ||
          !identical(observer_ready$status, "ready") ||
          !identical(observer_ready$run_id, run_id) || !identical(observer_ready$cell_id, cell_id) ||
          !identical(observer_ready$request_sha256, request_sha256) ||
          !identical(normalizePath(observer_ready$output_root, winslash = "/", mustWork = TRUE), root)) {
        write_terminal_receipt("failed", "worker_observer_ready_identity_invalid", unknown_exit())
        return(invisible(last_state))
      }
      if (is.null(observer_ready$observer_identity)) {
        write_terminal_receipt("failed", "worker_observer_identity_missing", unknown_exit())
        return(invisible(last_state))
      }
      observer_identity <- observer_ready$observer_identity
      observer_identity$output_root <- root
      if (
          !identical(as.integer(observer_identity$process_group_id), as.integer(self$process_group_id)) ||
          !rdy002_process_matches_saved(observer_identity) ||
          !rdy002_worker_argv_matches(observer_identity$command_line, plan$runner_path,
            "worker-observer", root, run_id, cell_id)) {
        write_terminal_receipt("failed", "worker_observer_identity_or_argv_mismatch", unknown_exit())
        return(invisible(last_state))
      }
      rdy002_verify_process_command(ps::ps_handle(observer_identity$pid), observer_identity)
      update_state("exit_observer_ready")
    }
    if (file.exists(paths$worker_ready) && is.null(child_identity)) {
      ready <- tryCatch(readRDS(paths$worker_ready), error = function(error) error)
      if (inherits(ready, "error") || !identical(ready$status, "ready_before_release") ||
          !identical(ready$run_id, run_id) || !identical(ready$cell_id, cell_id) ||
          !identical(normalizePath(ready$output_root, winslash = "/", mustWork = TRUE), root)) {
        write_terminal_receipt("failed", "worker_pre_release_identity_invalid", unknown_exit())
        return(invisible(last_state))
      }
      if (is.null(ready$identity)) {
        write_terminal_receipt("failed", "worker_identity_missing", unknown_exit())
        return(invisible(last_state))
      }
      child_identity <- ready$identity
      child_identity$output_root <- root
      static_identity_matches <-
        identical(as.integer(child_identity$process_group_id), as.integer(self$process_group_id)) &&
        rdy002_worker_argv_matches(child_identity$command_line, plan$runner_path,
          "worker", root, run_id, cell_id)
      if (!static_identity_matches) {
        write_terminal_receipt("failed", "worker_identity_or_production_argv_mismatch", unknown_exit())
        return(invisible(last_state))
      }
      live_identity_check <- tryCatch({
        if (!rdy002_process_matches_saved(child_identity)) FALSE else {
          rdy002_verify_process_command(ps::ps_handle(child_identity$pid), child_identity)
          TRUE
        }
      }, error = function(error) error)
      if (inherits(live_identity_check, "error") || !isTRUE(live_identity_check)) {
        root_readback <- tryCatch(rdy002_process_pid_readback(child_identity$pid, child_identity),
          error = function(error) list(state = "inspection_error", pid = child_identity$pid,
            reason = conditionMessage(error), error_class = class(error)))
        if (root_readback$state %in% c("absent", "exited")) {
          worker_exit_waiting <- TRUE
          update_state("worker_exited_waiting_for_observed_exit")
          Sys.sleep(poll_seconds)
          next
        }
        reason <- if (inherits(live_identity_check, "error")) conditionMessage(live_identity_check) else
          "Saved worker identity no longer matches a live process."
        write_terminal_receipt("failed", paste0("worker_identity_unverifiable: ", reason,
          "; readback=", root_readback$state), unknown_exit("worker_identity_unverifiable"))
        return(invisible(last_state))
      }
      rdy002_save_atomic(child_identity, paths$child, overwrite = FALSE)
      update_state("worker_waiting_for_durable_release")
    }
    if (file.exists(paths$worker_exit)) {
      exit_receipt <- tryCatch(read_exit_receipt(), error = function(error) error)
      if (inherits(exit_receipt, "error")) {
        write_terminal_receipt("failed", paste0("worker_exit_receipt_invalid: ", conditionMessage(exit_receipt)), unknown_exit())
        return(invisible(last_state))
      }
      if (is.null(child_identity)) {
        if (file.exists(rdy002_release_path(root, cell_id))) {
          write_terminal_receipt("cleanup_unverified", "worker_exit_observed_without_owned_ready_identity", unknown_exit())
        } else {
          write_terminal_receipt("child_start_failed_no_fit", "worker exited before a verified ready identity", unknown_exit())
        }
        return(invisible(last_state))
      }
      if (rdy002_process_running(observer_identity$pid, observer_identity$create_time)) {
        update_state("worker_exit_observed_observer_reaping")
        Sys.sleep(poll_seconds)
        next
      }
      if (rdy002_process_running(child_identity$pid, child_identity$create_time)) {
        write_terminal_receipt("cleanup_unverified", "system2 reported worker exit while verified worker remained alive", unknown_exit())
        return(invisible(last_state))
      }
      check <- tryCatch(rdy002_verify_finished_tree(child_identity, saved_tree, anchor = self), error = function(error) error)
      if (inherits(check, "error")) {
        write_terminal_receipt("failed", conditionMessage(check), unknown_exit())
        return(invisible(last_state))
      }
      saved_tree <- rdy002_watchdog_merge_tree(saved_tree, lapply(seq_along(check$descendant_pids), function(i) {
        list(pid = check$descendant_pids[[i]], create_time = check$descendant_create_times[[i]],
             run_id = run_id, cell_id = cell_id)
      }))
      write_terminal_receipt("child_finished_cleanup_verified", NULL, exit_receipt$exit_evidence)
      return(invisible(last_state))
    }
    if (is.null(observer_identity) && !is.null(launch_request) &&
        as.numeric(Sys.time()) - as.numeric(launch_request$created_unix) > 20) {
      write_terminal_receipt("child_start_failed_no_fit", "worker exit observer did not reach pre-release readiness", unknown_exit())
      return(invisible(last_state))
    }
    if (!is.null(child_identity)) {
      if (worker_exit_waiting) {
        update_state("worker_exited_waiting_for_observed_exit")
        Sys.sleep(poll_seconds)
        next
      }
      tree_check <- rdy002_watchdog_process_tree_snapshot(child_identity, self,
        observer_identity, saved_tree,
        launch_request$effective_deadline_unix %||% NA_real_)
      tree_inspection_diagnostics <- unique(c(tree_inspection_diagnostics,
        tree_check$diagnostic_paths %||% character()))
      if (identical(tree_check$status, "root_exited")) {
        worker_exit_waiting <- TRUE
        update_state("worker_exited_waiting_for_observed_exit")
        Sys.sleep(poll_seconds)
        next
      }
      if (!identical(tree_check$status, "ok")) {
        write_terminal_receipt("failed", paste0("worker_tree_inspection_failed: ",
          tree_check$reason %||% conditionMessage(tree_check$error)),
          unknown_exit("worker_tree_inspection_failed"))
        return(invisible(list(status = last_state$status)))
      }
      saved_tree <- rdy002_watchdog_merge_tree(saved_tree, tree_check$tree)
      update_state(if (file.exists(rdy002_release_path(root, cell_id))) "worker_running" else "worker_waiting_for_durable_release")
    } else {
      if (!is.null(observer_identity)) {
        observer_alive <- tryCatch(rdy002_process_matches_saved(observer_identity), error = function(error) {
          update_state("observer_liveness_unverifiable")
          stop(error)
        })
        if (!observer_alive && !file.exists(paths$worker_exit)) {
          write_terminal_receipt("failed", "worker_exit_observer_exited_without_receipt", unknown_exit())
          return(invisible(last_state))
        }
        update_state("worker_exit_observer_running")
      } else {
        update_state("ready")
      }
    }
    Sys.sleep(poll_seconds)
  }
}

rdy002_create_watchdog_plan <- function(root, run_id, cell_id, runner_path) {
  paths <- rdy002_watchdog_paths(root, cell_id)
  dir.create(paths$directory, recursive = TRUE, showWarnings = FALSE)
  if (any(file.exists(unlist(paths[-1L])))) rdy002_abort("Per-cell watchdog evidence already exists; refusing to overwrite it.")
  coordinator <- rdy002_current_process_identity(run_id, cell_id)
  plan <- list(schema = "RDY-002-cell-watchdog-1", run_id = as.character(run_id),
    cell_id = as.character(cell_id), output_root = normalizePath(root, winslash = "/", mustWork = TRUE),
    coordinator = coordinator, coordinator_pid = as.integer(coordinator$pid),
    runner_path = normalizePath(runner_path, winslash = "/", mustWork = TRUE),
    created_unix = as.numeric(Sys.time()))
  rdy002_save_atomic(plan, paths$plan, overwrite = FALSE)
  plan
}

rdy002_spawn_cell_watchdog <- function(root, run_id, cell_id, runner_path) {
  if (!requireNamespace("processx", quietly = TRUE) || !requireNamespace("ps", quietly = TRUE)) {
    return(list(status = "startup_failed", reason = "Per-cell R watchdog requires pinned processx and ps packages.",
                cleanup_verified = TRUE, identity = NULL, paths = rdy002_watchdog_paths(root, cell_id)))
  }
  paths <- rdy002_watchdog_paths(root, cell_id)
  watchdog <- NULL
  identity <- NULL
  spawn_identity <- NULL
  ready_identity <- NULL
  current_identity <- NULL
  environment <- NULL
  spawn_attempted <- FALSE
  attempt <- tryCatch({
    rdy002_create_watchdog_plan(root, run_id, cell_id, runner_path)
    command <- file.path(R.home("bin"), "Rscript")
    args <- c("--vanilla", normalizePath(runner_path, winslash = "/", mustWork = TRUE),
      "watchdog", normalizePath(root, winslash = "/", mustWork = TRUE), run_id, cell_id)
    environment <- rdy002_child_environment(c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1",
      MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1", BLIS_NUM_THREADS = "1"))
    spawn_attempted <- TRUE
    watchdog <- processx::process$new(command, args, stdout = paths$watchdog_stdout, stderr = paths$watchdog_stderr,
      env = environment, cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE)
    spawn_identity <- tryCatch(rdy002_watchdog_identity(watchdog, run_id, cell_id, root), error = function(error) error)
    if (inherits(spawn_identity, "error")) stop(spawn_identity)
    if (!identical(as.integer(spawn_identity$process_group_id), as.integer(spawn_identity$pid))) {
      rdy002_abort("Watchdog is not the processx-created session leader for this cell.")
    }
    deadline <- Sys.time() + 10
    repeat {
      watchdog$poll_io(0L)
      if (file.exists(paths$ready)) break
      if (!watchdog$is_alive()) rdy002_abort("Per-cell R watchdog exited before its ready receipt.")
      if (Sys.time() >= deadline) rdy002_abort("Per-cell R watchdog did not become ready before launch.")
      Sys.sleep(0.02)
    }
    ready <- readRDS(paths$ready)
    ready_identity <- ready$watchdog
    if (is.list(ready_identity)) ready_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    if (!identical(ready$status, "ready") || !identical(ready$run_id, run_id) ||
        !identical(ready$cell_id, cell_id) ||
        !identical(as.integer(ready_identity$pid), as.integer(spawn_identity$pid)) ||
        !rdy002_same_creation_time(ready_identity$create_time, spawn_identity$create_time) ||
        !identical(as.integer(ready_identity$process_group_id), as.integer(spawn_identity$process_group_id))) {
      rdy002_abort("Per-cell R watchdog ready PID, creation time, or private session differs from the processx spawn.")
    }
    current_identity <- tryCatch(rdy002_process_identity_for_pid(spawn_identity$pid, run_id, cell_id),
      error = function(error) error)
    if (inherits(current_identity, "error")) stop(current_identity)
    current_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    stable_identity <- identical(as.integer(current_identity$pid), as.integer(ready_identity$pid)) &&
      rdy002_same_creation_time(current_identity$create_time, ready_identity$create_time) &&
      identical(as.integer(current_identity$process_group_id), as.integer(ready_identity$process_group_id)) &&
      identical(current_identity$executable, ready_identity$executable) &&
      identical(current_identity$command_line, ready_identity$command_line)
    if (!stable_identity || !rdy002_watchdog_identity_matches_request(ready_identity,
        runner_path, root, run_id, cell_id)) {
      rdy002_abort("Per-cell R watchdog ready identity is not stable or does not match the exact watchdog argv.")
    }
    identity <- ready_identity
    rdy002_verify_process_command(ps::ps_handle(identity$pid), identity)
    list(status = "ready", process = watchdog, identity = identity, environment = environment,
      paths = paths, startup_identity = list(spawn = spawn_identity, ready = ready_identity,
        current = current_identity, stable = stable_identity, argv_verified = TRUE))
  }, error = function(error) {
    cleanup_verified <- !spawn_attempted
    reason <- conditionMessage(error)
    if (!is.null(watchdog)) {
      if (is.null(current_identity) || inherits(current_identity, "error")) {
        current_identity <- tryCatch(rdy002_watchdog_identity(watchdog, run_id, cell_id, root), error = function(error) NULL)
      }
      if (is.list(current_identity)) current_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
      session_owned <- is.list(spawn_identity) && is.list(current_identity) &&
        identical(as.integer(spawn_identity$pid), as.integer(current_identity$pid)) &&
        rdy002_same_creation_time(spawn_identity$create_time, current_identity$create_time) &&
        identical(as.integer(spawn_identity$process_group_id), as.integer(current_identity$process_group_id)) &&
        identical(as.integer(spawn_identity$process_group_id), as.integer(spawn_identity$pid))
      if (session_owned && isTRUE(tryCatch(watchdog$is_alive(), error = function(error) TRUE))) {
        tryCatch(watchdog$kill(), error = function(kill_error) {
          reason <<- paste(reason, conditionMessage(kill_error), sep = "; ")
        })
        tryCatch(watchdog$wait(5000), error = function(wait_error) {
          reason <<- paste(reason, conditionMessage(wait_error), sep = "; ")
        })
      }
      stopped <- tryCatch(!watchdog$is_alive(), error = function(check_error) FALSE)
      group_empty <- if (session_owned && stopped) tryCatch({
        members <- rdy002_process_group_members(spawn_identity$process_group_id)
        !any(members$pid != spawn_identity$pid & !grepl("^Z", members$state))
      }, error = function(check_error) FALSE) else FALSE
      cleanup_verified <- stopped && isTRUE(group_empty)
    }
    identity <- if (is.list(ready_identity) && rdy002_watchdog_identity_matches_request(
      ready_identity, runner_path, root, run_id, cell_id)) ready_identity else spawn_identity
    diagnostic <- list(schema = "RDY-002-watchdog-startup-diagnostic-1",
      status = "startup_refused", reason = reason, run_id = as.character(run_id),
      cell_id = as.character(cell_id), output_root = normalizePath(root, winslash = "/", mustWork = TRUE),
      expected = list(runner_path = normalizePath(runner_path, winslash = "/", mustWork = TRUE),
        mode = "watchdog", root = normalizePath(root, winslash = "/", mustWork = TRUE),
        run_id = as.character(run_id), cell_id = as.character(cell_id)),
      spawn_identity = spawn_identity, ready_identity = ready_identity,
      current_identity = current_identity,
      ready_argv_matches = if (is.list(ready_identity)) {
        rdy002_worker_argv_matches(ready_identity$command_line, runner_path, "watchdog", root, run_id, cell_id)
      } else FALSE,
      current_argv_matches = if (is.list(current_identity)) {
        rdy002_worker_argv_matches(current_identity$command_line, runner_path, "watchdog", root, run_id, cell_id)
      } else FALSE,
      cleanup_verified = cleanup_verified, observed_unix = as.numeric(Sys.time()))
    tryCatch(rdy002_save_atomic(diagnostic, paths$startup_diagnostic, overwrite = FALSE),
      error = function(write_error) {
        cleanup_verified <<- FALSE
        reason <<- paste(reason, "startup diagnostic save failed:", conditionMessage(write_error), sep = "; ")
      })
    if (file.exists(paths$plan) && !file.exists(paths$receipt)) {
      group_id <- identity$process_group_id %||% NA_integer_
      receipt <- list(status = if (cleanup_verified) "watchdog_start_failed_cleanup_verified" else "watchdog_start_failed_cleanup_unverified",
        reason = reason, run_id = as.character(run_id), cell_id = as.character(cell_id),
        output_root = normalizePath(root, winslash = "/", mustWork = TRUE), watchdog = identity,
        process_group_id = group_id, child = NULL, descendants = list(), native_fits = 0L,
        actual_fits = 0L, actual_fit_count_basis = "no_worker_release",
        native_fit_entries = 0L, fit_count_known = TRUE,
        native_fit_entry_count_known = TRUE)
      tryCatch(rdy002_watchdog_write_receipt(paths$receipt, receipt), error = function(write_error) {
        cleanup_verified <<- FALSE
        reason <<- paste(reason, conditionMessage(write_error), sep = "; ")
      })
    }
    list(status = "startup_failed", reason = reason, cleanup_verified = cleanup_verified,
         identity = identity, paths = paths, startup_diagnostic = diagnostic,
         native_fits = 0L, actual_fits = 0L, actual_fit_count_basis = "no_worker_release",
         native_fit_entries = 0L)
  })
  attempt
}

rdy002_watchdog_identity_to_journal <- function(root, cell_id, identity) {
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  if (is.na(index) || !identical(journal$cells$status[[index]], "reserved")) {
    rdy002_abort("Cannot persist watchdog identity outside the durable cell reservation.")
  }
  if (is.null(identity$output_root) ||
      !identical(normalizePath(identity$output_root, winslash = "/", mustWork = TRUE),
                 normalizePath(root, winslash = "/", mustWork = TRUE))) {
    rdy002_abort("Watchdog identity is not bound to this output root.")
  }
  rdy002_verify_process_command(ps::ps_handle(as.integer(identity$pid)), identity)
  if (is.null(journal$watchdog_identities)) journal$watchdog_identities <- vector("list", nrow(journal$cells))
  if (!is.null(journal$watchdog_identities[[index]])) rdy002_abort("Watchdog identity is immutable once journaled.")
  journal$watchdog_identities[[index]] <- identity
  rdy002_save_atomic(journal, rdy002_journal_path(root))
  invisible(TRUE)
}

rdy002_write_watchdog_request <- function(root, run_id, cell_id, command, args,
                                         runner_path, environment) {
  paths <- rdy002_watchdog_paths(root, cell_id)
  request <- list(schema = "RDY-002-cell-launch-1", run_id = as.character(run_id),
    cell_id = as.character(cell_id), output_root = normalizePath(root, winslash = "/", mustWork = TRUE),
    command = normalizePath(command, winslash = "/", mustWork = TRUE),
    args = as.character(args), runner_path = normalizePath(runner_path, winslash = "/", mustWork = TRUE),
    environment = environment,
    environment_sha256 = rdy002_sha256_object(as.list(environment)),
    created_unix = as.numeric(Sys.time()))
  rdy002_save_atomic(request, paths$request, overwrite = FALSE)
  request
}

rdy002_write_watchdog_cancel <- function(paths) {
  if (!file.create(paths$cancel)) {
    if (!file.exists(paths$cancel)) rdy002_abort("Could not persist watchdog cancellation request.")
  }
  invisible(paths$cancel)
}

rdy002_verify_process_identity <- function(process, expected, inspect = rdy002_process_identity) {
  owner <- attr(process, "rdy002_owner")
  if (!is.list(owner) || !identical(owner$run_id, expected$run_id) ||
      !identical(owner$cell_id, expected$cell_id)) rdy002_abort("Owned process run identity mismatch.")
  current <- inspect(process, expected$run_id, expected$cell_id)
  if (!identical(as.integer(current$pid), as.integer(expected$pid))) rdy002_abort("Owned process identity mismatch: PID changed.")
  if (!rdy002_same_creation_time(current$create_time, expected$create_time)) {
    rdy002_abort("Owned process identity mismatch: creation time changed.")
  }
  if (!identical(current$executable, expected$executable)) rdy002_abort(paste("Owned process identity mismatch: executable changed from", expected$executable, "to", current$executable))
  if (!identical(current$command_line, expected$command_line)) rdy002_abort("Owned process identity mismatch: command line changed.")
  if (!identical(as.integer(current$process_group_id), as.integer(expected$process_group_id))) {
    rdy002_abort("Owned process identity mismatch: private process group changed.")
  }
  current
}

rdy002_verify_process_command <- function(handle, expected) {
  if (!is.list(expected) || !all(c("executable", "command_line") %in% names(expected))) {
    rdy002_abort("Owned process command identity is missing from the durable record.")
  }
  actual_executable <- tryCatch(as.character(ps::ps_exe(handle)), error = function(error) {
    rdy002_abort(paste0("Cannot inspect owned executable identity: ", conditionMessage(error)))
  })
  actual_command_line <- tryCatch(as.character(ps::ps_cmdline(handle)), error = function(error) {
    rdy002_abort(paste0("Cannot inspect owned command identity: ", conditionMessage(error)))
  })
  if (!identical(actual_executable, expected$executable) ||
      !identical(actual_command_line, expected$command_line)) {
    rdy002_abort("Owned process executable or command line changed; refusing to signal it.")
  }
  if (!is.null(expected$process_group_id)) {
    current_group <- rdy002_process_group_id(ps::ps_pid(handle))
    if (!identical(as.integer(current_group), as.integer(expected$process_group_id))) {
      rdy002_abort("Owned process group changed; refusing to signal it.")
    }
  }
  if (!is.null(expected$output_root)) {
    required_tokens <- c(normalizePath(expected$output_root, winslash = "/", mustWork = TRUE),
                         as.character(expected$run_id), as.character(expected$cell_id))
    decoded_tokens <- gsub("~+~", " ", actual_command_line, fixed = TRUE)
    if (any(!required_tokens %in% decoded_tokens)) {
      rdy002_abort("Worker argv does not bind this output root, run id and cell id.")
    }
  }
  invisible(TRUE)
}

rdy002_process_tree_snapshot <- function(identity) {
  if (!is.list(identity) || !all(c("pid", "create_time", "run_id", "cell_id") %in% names(identity))) {
    rdy002_abort("Owned process tree snapshot needs a complete saved identity.")
  }
  root_state <- rdy002_process_identity_readback(identity)
  if (!identical(root_state$state, "exact")) {
    reason <- switch(root_state$state,
      absent = paste("No such process, pid", as.integer(identity$pid)),
      exited = paste("Saved process exited, pid", as.integer(identity$pid)),
      changed = paste("Saved process identity changed, pid", as.integer(identity$pid)),
      paste("Cannot verify saved process identity, pid", as.integer(identity$pid),
        root_state$reason %||% "unknown inspection failure"))
    kind <- if (root_state$state %in% c("absent", "exited")) "missing_process" else
      if (identical(root_state$state, "changed")) "identity_changed" else "inspection_failure"
    stop(rdy002_process_tree_error("root identity", identity, simpleError(reason),
      subject_pid = identity$pid, failure_kind = kind))
  }
  root <- tryCatch(ps::ps_handle(as.integer(identity$pid)), error = function(error) {
    stop(rdy002_process_tree_error("root identity", identity, error,
      subject_pid = identity$pid))
  })
  children <- tryCatch(ps::ps_children(root, recursive = TRUE), error = function(error) {
    stop(rdy002_process_tree_error("recursive descendant enumeration", identity, error))
  })
  lapply(children, function(handle) {
    child_pid <- tryCatch(as.integer(ps::ps_pid(handle)), error = function(error) NA_integer_)
    tryCatch(list(pid = child_pid,
      create_time = as.numeric(ps::ps_create_time(handle)),
      run_id = identity$run_id, cell_id = identity$cell_id,
      executable = as.character(ps::ps_exe(handle)),
      command_line = as.character(ps::ps_cmdline(handle)),
      parent_pid = as.integer(ps::ps_ppid(handle)),
      process_group_id = rdy002_process_group_id(child_pid)), error = function(error) {
        stop(rdy002_process_tree_error("descendant identity capture", identity, error,
          subject_pid = child_pid))
      })
  })
}

rdy002_process_pid_readback <- function(pid, expected_identity = NULL) {
  pid <- suppressWarnings(as.integer(pid))
  if (length(pid) != 1L || is.na(pid) || pid <= 0L) {
    return(list(state = "inspection_error", pid = pid,
      reason = "PID is not a single positive integer"))
  }
  absent_error <- function(error) grepl("no such process|process does not exist|process not found",
    conditionMessage(error), ignore.case = TRUE)
  handle <- tryCatch(ps::ps_handle(pid), error = function(error) error)
  if (inherits(handle, "error")) {
    if (absent_error(handle)) return(list(state = "absent", pid = pid,
      expected_create_time = expected_identity$create_time %||% NA_real_,
      observed_unix = as.numeric(Sys.time())))
    return(list(state = "inspection_error", pid = pid,
      reason = conditionMessage(handle), error_class = class(handle),
      observed_unix = as.numeric(Sys.time())))
  }
  create_time <- tryCatch(as.numeric(ps::ps_create_time(handle)), error = function(error) error)
  if (inherits(create_time, "error")) {
    if (absent_error(create_time)) return(list(state = "absent", pid = pid,
      expected_create_time = expected_identity$create_time %||% NA_real_,
      observed_unix = as.numeric(Sys.time())))
    return(list(state = "inspection_error", pid = pid,
      reason = conditionMessage(create_time), error_class = class(create_time),
      observed_unix = as.numeric(Sys.time())))
  }
  if (!is.null(expected_identity) && !rdy002_same_creation_time(create_time, expected_identity$create_time)) {
    return(list(state = "changed", pid = pid, create_time = create_time,
      expected_create_time = as.numeric(expected_identity$create_time),
      observed_unix = as.numeric(Sys.time())))
  }
  running <- tryCatch(isTRUE(ps::ps_is_running(handle)), error = function(error) error)
  if (inherits(running, "error")) {
    if (absent_error(running)) return(list(state = "absent", pid = pid,
      expected_create_time = expected_identity$create_time %||% NA_real_,
      observed_unix = as.numeric(Sys.time())))
    return(list(state = "inspection_error", pid = pid,
      create_time = create_time, reason = conditionMessage(running), error_class = class(running),
      observed_unix = as.numeric(Sys.time())))
  }
  if (!running) return(list(state = "exited", pid = pid, create_time = create_time,
    expected_create_time = expected_identity$create_time %||% NA_real_,
    observed_unix = as.numeric(Sys.time())))
  executable <- tryCatch(as.character(ps::ps_exe(handle)), error = function(error) error)
  command_line <- tryCatch(as.character(ps::ps_cmdline(handle)), error = function(error) error)
  if (inherits(executable, "error") || inherits(command_line, "error")) {
    error <- if (inherits(executable, "error")) executable else command_line
    if (absent_error(error)) return(list(state = "absent", pid = pid,
      expected_create_time = expected_identity$create_time %||% NA_real_,
      observed_unix = as.numeric(Sys.time())))
    return(list(state = "inspection_error", pid = pid, create_time = create_time,
      reason = conditionMessage(error), error_class = class(error),
      observed_unix = as.numeric(Sys.time())))
  }
  if (!is.null(expected_identity) &&
      (!identical(executable, expected_identity$executable) ||
       !identical(command_line, expected_identity$command_line))) {
    return(list(state = "changed", pid = pid, create_time = create_time,
      executable = executable, command_line = command_line,
      expected_create_time = as.numeric(expected_identity$create_time),
      observed_unix = as.numeric(Sys.time())))
  }
  group_id <- if (!is.null(expected_identity) && !is.null(expected_identity$process_group_id) &&
      !is.na(as.integer(expected_identity$process_group_id))) {
    tryCatch(as.integer(rdy002_process_group_id(pid)), error = function(error) error)
  } else NULL
  if (inherits(group_id, "error")) {
    if (absent_error(group_id)) return(list(state = "absent", pid = pid,
      expected_create_time = expected_identity$create_time %||% NA_real_,
      observed_unix = as.numeric(Sys.time())))
    return(list(state = "inspection_error", pid = pid, create_time = create_time,
      executable = executable, command_line = command_line,
      reason = conditionMessage(group_id), error_class = class(group_id),
      observed_unix = as.numeric(Sys.time())))
  }
  if (!is.null(group_id) && (is.na(group_id) ||
      !identical(group_id, as.integer(expected_identity$process_group_id)))) {
    return(list(state = if (is.na(group_id)) "inspection_error" else "changed",
      pid = pid, create_time = create_time, executable = executable,
      command_line = command_line, process_group_id = group_id,
      expected_process_group_id = as.integer(expected_identity$process_group_id),
      reason = if (is.na(group_id)) "process group is unavailable" else "process group changed",
      observed_unix = as.numeric(Sys.time())))
  }
  list(state = if (is.null(expected_identity)) "present" else "exact", pid = pid,
    create_time = create_time, executable = executable, command_line = command_line,
    process_group_id = group_id, observed_unix = as.numeric(Sys.time()))
}

rdy002_process_identity_readback <- function(identity) {
  if (!is.list(identity) || !all(c("pid", "create_time", "executable", "command_line") %in% names(identity))) {
    pid <- if (is.list(identity)) identity$pid %||% NA_integer_ else NA_integer_
    return(list(state = "inspection_error", pid = pid,
      reason = "saved process identity is incomplete", observed_unix = as.numeric(Sys.time())))
  }
  rdy002_process_pid_readback(identity$pid, identity)
}

rdy002_process_tree_error <- function(operation, identity, error,
                                      subject_pid = NULL, failure_kind = NULL) {
  message <- conditionMessage(error)
  if (is.null(subject_pid) || length(subject_pid) != 1L || is.na(subject_pid)) {
    pid_field <- tryCatch(error$pid, error = function(ignored) NULL)
    if (length(pid_field) == 1L && !is.na(pid_field)) subject_pid <- as.integer(pid_field)
    if (is.null(subject_pid) || length(subject_pid) != 1L || is.na(subject_pid)) {
      match <- regmatches(message, regexec("pid[[:space:]]+([0-9]+)", message, ignore.case = TRUE))[[1L]]
      if (length(match) > 1L) subject_pid <- suppressWarnings(as.integer(match[[2L]]))
    }
  }
  if (is.null(failure_kind)) {
    failure_kind <- if (grepl("no such process|process does not exist|process not found",
        message, ignore.case = TRUE)) "missing_process" else
      if (grepl("permission denied|access denied|operation not permitted", message, ignore.case = TRUE)) {
        "permission_denied"
      } else "inspection_failure"
  }
  structure(list(message = paste0("Cannot inspect owned ", operation, ": ", message),
    call = NULL, operation = as.character(operation), root_pid = as.integer(identity$pid),
    subject_pid = if (length(subject_pid) == 1L) as.integer(subject_pid) else NA_integer_,
    failure_kind = as.character(failure_kind), cause_class = class(error),
    cause_message = message, observed_unix = as.numeric(Sys.time())),
    class = c("rdy002_process_tree_error", "error", "condition"))
}

rdy002_persist_process_tree_diagnostic <- function(record) {
  identity <- record$worker_identity
  root <- identity$output_root
  paths <- rdy002_watchdog_paths(root, identity$cell_id)
  dir.create(paths$directory, recursive = TRUE, showWarnings = FALSE)
  stamp <- gsub("[^0-9]", "", sprintf("%.6f", as.numeric(record$observed_unix)))
  path <- file.path(paths$directory, paste0(identity$cell_id, ".tree-inspection-",
    Sys.getpid(), "-", stamp, "-", record$attempt, ".rds"))
  rdy002_save_atomic(record, path, overwrite = FALSE)
  path
}

rdy002_watchdog_process_tree_snapshot <- function(identity, watchdog_identity,
    observer_identity, saved_tree, deadline_unix, snapshot = rdy002_process_tree_snapshot,
    readback = rdy002_process_pid_readback, persist = rdy002_persist_process_tree_diagnostic) {
  diagnostic_paths <- character()
  for (attempt in seq_len(2L)) {
    inspection_started_unix <- as.numeric(Sys.time())
    tree <- tryCatch(snapshot(identity), error = function(error) error)
    if (!inherits(tree, "error")) {
      return(list(status = "ok", tree = tree, attempts = attempt,
        diagnostic_paths = diagnostic_paths))
    }
    root_readback <- tryCatch(readback(identity$pid, identity), error = function(error) list(
      state = "inspection_error", pid = identity$pid, reason = conditionMessage(error)))
    subject_pid <- if (inherits(tree, "rdy002_process_tree_error")) tree$subject_pid else NA_integer_
    subject_readback <- if (length(subject_pid) == 1L && !is.na(subject_pid)) {
      if (identical(as.integer(subject_pid), as.integer(identity$pid))) root_readback else
        tryCatch(readback(as.integer(subject_pid), NULL), error = function(error) list(
          state = "inspection_error", pid = as.integer(subject_pid), reason = conditionMessage(error)))
    } else list(state = "unknown", pid = NA_integer_, reason = "inspection error did not identify a PID")
    record <- list(schema = "RDY-002-process-tree-inspection-1", attempt = attempt,
      run_id = identity$run_id, cell_id = identity$cell_id,
      output_root = identity$output_root, operation = tree$operation %||% "unknown",
      failure_kind = tree$failure_kind %||% "untyped_inspection_failure",
      error_class = class(tree), error_message = conditionMessage(tree),
      underlying_error_class = tree$cause_class %||% class(tree),
      underlying_error_message = tree$cause_message %||% conditionMessage(tree),
      subject_pid = subject_pid, inspection_started_unix = inspection_started_unix,
      inspection_failed_unix = as.numeric(Sys.time()), observed_unix = as.numeric(Sys.time()),
      worker_identity = identity, watchdog_identity = watchdog_identity,
      observer_identity = observer_identity, saved_descendants = saved_tree %||% list(),
      root_readback = root_readback, subject_readback = subject_readback,
      deadline_unix = as.numeric(deadline_unix))
    persisted <- tryCatch(persist(record), error = function(error) error)
    if (inherits(persisted, "error")) {
      return(list(status = "inspection_failed", error = tree,
        reason = paste0(conditionMessage(tree), "; diagnostic persistence failed: ", conditionMessage(persisted)),
        attempts = attempt, diagnostic_paths = diagnostic_paths,
        diagnostic_persist_error = conditionMessage(persisted)))
    }
    if (is.character(persisted) && length(persisted) == 1L) diagnostic_paths <- c(diagnostic_paths, persisted)
    if (root_readback$state %in% c("absent", "exited")) {
      return(list(status = "root_exited", error = tree, root_readback = root_readback,
        attempts = attempt, diagnostic_paths = diagnostic_paths))
    }
    recoverable <- attempt == 1L && inherits(tree, "rdy002_process_tree_error") &&
      tree$operation %in% c("recursive descendant enumeration", "descendant identity capture") &&
      identical(tree$failure_kind, "missing_process") &&
      length(subject_pid) == 1L && !is.na(subject_pid) &&
      !identical(as.integer(subject_pid), as.integer(identity$pid)) &&
      identical(root_readback$state, "exact") && identical(subject_readback$state, "absent") &&
      length(deadline_unix) == 1L && is.finite(as.numeric(deadline_unix)) &&
      as.numeric(deadline_unix) - as.numeric(Sys.time()) > 0.02
    if (!recoverable) {
      return(list(status = "inspection_failed", error = tree,
        reason = conditionMessage(tree), attempts = attempt, diagnostic_paths = diagnostic_paths,
        root_readback = root_readback, subject_readback = subject_readback))
    }
    Sys.sleep(min(0.01, max(0, as.numeric(deadline_unix) - as.numeric(Sys.time()))))
  }
  list(status = "inspection_failed", reason = "bounded descendant reinspection exhausted",
    attempts = 2L, diagnostic_paths = diagnostic_paths)
}

rdy002_safe_stop_owned_tree <- function(process, expected_identity) {
  rdy002_verify_process_identity(process, expected_identity)
  root_pid <- as.integer(expected_identity$pid)
  root_handle <- ps::ps_handle(root_pid)
  rdy002_verify_process_command(root_handle, expected_identity)
  owned <- list()
  root_key <- paste(root_pid, as.numeric(expected_identity$create_time), sep = ":")
  owned[[root_key]] <- list(handle = root_handle, pid = root_pid,
                            create_time = as.numeric(expected_identity$create_time), root = TRUE)
  suspended_keys <- root_key
  failed <- TRUE
  on.exit(if (failed && process$is_alive()) {
    root_still_owned <- tryCatch({
      rdy002_verify_process_identity(process, expected_identity)
      rdy002_verify_process_command(root_handle, expected_identity)
      TRUE
    }, error = function(error) FALSE)
    if (root_still_owned) try(process$kill(), silent = TRUE)
  }, add = TRUE)
  ps::ps_suspend(root_handle)
  previous_keys <- NULL
  stable <- FALSE
  for (iteration in seq_len(12L)) {
    handles <- tryCatch(ps::ps_children(root_handle, recursive = TRUE), error = function(error) {
      rdy002_abort(paste0("Cannot enumerate owned descendants: ", conditionMessage(error)))
    })
    current <- list()
    for (handle in handles) {
      pid <- as.integer(ps::ps_pid(handle))
      create_time <- as.numeric(ps::ps_create_time(handle))
      key <- paste(pid, create_time, sep = ":")
      entry <- list(handle = handle, pid = pid, create_time = create_time,
                    parent_pid = as.integer(ps::ps_ppid(handle)), root = FALSE,
                    executable = as.character(ps::ps_exe(handle)),
                    command_line = as.character(ps::ps_cmdline(handle)),
                    run_id = expected_identity$run_id, cell_id = expected_identity$cell_id)
      current[[key]] <- entry
      owned[[key]] <- entry
      if (!key %in% suspended_keys) {
        ps::ps_suspend(handle)
        suspended_keys <- c(suspended_keys, key)
      }
    }
    current_keys <- sort(names(current) %||% character(), method = "radix")
    if (identical(current_keys, previous_keys)) {
      stable <- TRUE
      break
    }
    previous_keys <- current_keys
  }
  if (!stable) rdy002_abort("Owned descendant set did not stabilize after suspension; refusing uncertain cleanup.")

  # All verified members are suspended, so none can create an unrecorded child.
  # Signal only saved PID+creation-time identities with this run/cell marker.
  descendant_keys <- setdiff(names(owned), root_key)
  for (key in rev(descendant_keys)) {
    entry <- owned[[key]]
    if (rdy002_process_running(entry$pid, entry$create_time)) {
      handle <- ps::ps_handle(entry$pid)
      if (!rdy002_same_creation_time(ps::ps_create_time(handle), entry$create_time)) {
        rdy002_abort("A saved descendant PID was reused before cleanup; refusing to signal it.")
      }
      rdy002_verify_process_command(handle, entry)
      ps::ps_send_signal(handle, ps::signals()[["SIGKILL"]])
    }
  }
  if (process$is_alive()) {
    rdy002_verify_process_identity(process, expected_identity)
    rdy002_verify_process_command(root_handle, expected_identity)
    process$kill()
  }
  process$wait(5000)
  deadline <- Sys.time() + 2
  repeat {
    remaining <- vapply(owned[descendant_keys], function(entry) {
      rdy002_process_running(entry$pid, entry$create_time)
    }, logical(1L))
    if (!any(remaining)) break
    if (Sys.time() >= deadline) rdy002_abort("At least one verified run-owned descendant remained alive after termination.")
    Sys.sleep(0.02)
  }
  if (process$is_alive()) rdy002_abort("Owned process root remained alive after termination.")
  failed <- FALSE
  list(verified_stopped = TRUE, root_pid = root_pid,
       descendant_pids = vapply(owned[descendant_keys], `[[`, integer(1L), "pid"),
       descendant_create_times = vapply(owned[descendant_keys], `[[`, numeric(1L), "create_time"))
}

rdy002_terminate_owned_child <- function(process, expected_identity,
                                         inspect = rdy002_process_identity) {
  if (!inherits(process, "process")) rdy002_abort("Safe termination requires the original processx handle.")
  rdy002_verify_process_identity(process, expected_identity, inspect)
  rdy002_safe_stop_owned_tree(process, expected_identity)
}

rdy002_run_child <- function(command, args = character(), per_call_seconds,
                             global_remaining_seconds, stdout = "|", stderr = "|",
                             run_id = paste0("run-", Sys.getpid()), cell_id = "dummy-child") {
  timeout <- min(as.numeric(per_call_seconds), as.numeric(global_remaining_seconds))
  if (!is.finite(timeout) || timeout <= 0) return(list(status = "global_timeout", effective_timeout_seconds = max(0, timeout)))
  owned <- tryCatch(rdy002_spawn_owned_child(command, args, run_id, cell_id, stdout, stderr), error = function(error) {
    list(status = "supervision_unavailable", effective_timeout_seconds = timeout,
         cleanup_verified = FALSE, reason = conditionMessage(error), process = NULL)
  })
  if (is.null(owned$process)) return(owned)
  start <- proc.time()[["elapsed"]]
  repeat {
    owned$process$poll_io(0L)
    if (!owned$process$is_alive()) break
    if (proc.time()[["elapsed"]] - start >= timeout) {
      termination <- tryCatch(rdy002_terminate_owned_child(owned$process, owned$identity), error = function(error) error)
      if (inherits(termination, "error")) {
        return(list(status = "cleanup_unverified", effective_timeout_seconds = timeout,
                    process = owned$process, identity = owned$identity,
                    cleanup_verified = FALSE, reason = conditionMessage(termination),
                    stdout = tryCatch(owned$process$read_all_output(), error = function(error) ""),
                    stderr = tryCatch(owned$process$read_all_error(), error = function(error) "")))
      }
      return(list(status = "timeout", effective_timeout_seconds = timeout,
                  process = owned$process, identity = owned$identity,
                  termination = termination, cleanup_verified = TRUE,
                  stdout = tryCatch(owned$process$read_all_output(), error = function(error) ""),
                  stderr = tryCatch(owned$process$read_all_error(), error = function(error) "")))
    }
    Sys.sleep(min(0.02, timeout / 20))
  }
  owned$process$wait(1000)
  exit_status <- owned$process$get_exit_status()
  list(status = if (identical(exit_status, 0L)) "complete" else "failed",
       effective_timeout_seconds = timeout, process = owned$process,
       identity = owned$identity, exit_status = exit_status,
       stdout = tryCatch(owned$process$read_all_output(), error = function(error) ""),
       stderr = tryCatch(owned$process$read_all_error(), error = function(error) ""))
}

rdy002_release_path <- function(root, cell_id) file.path(root, "releases", paste0(cell_id, ".json"))

rdy002_cli_no_fit_phase_path <- function(root, cell_id) {
  file.path(root, "watchdogs", paste0(cell_id, ".no-fit-phase-ready.rds"))
}

rdy002_write_release <- function(root, run_id, cell_id, identity, child_environment = rdy002_child_environment()) {
  release <- list(run_id = as.character(run_id), cell_id = as.character(cell_id),
                  pid = as.integer(identity$pid), create_time = as.numeric(identity$create_time),
                  child_environment_sha256 = rdy002_sha256_object(as.list(child_environment)),
                  nonce = paste0(Sys.getpid(), "-", format(Sys.time(), "%Y%m%d%H%M%OS6"), "-", sample.int(1e9, 1L)))
  rdy002_write_json_atomic(release, rdy002_release_path(root, cell_id), overwrite = FALSE)
  release
}

rdy002_worker_main <- function(root, run_id, cell_id, payload = NULL, wait_seconds = 1,
                               bind_package = NULL) {
  # This pre-release record establishes process ownership, not readiness to fit.
  ready_paths <- rdy002_watchdog_paths(root, cell_id)
  dir.create(ready_paths$directory, recursive = TRUE, showWarnings = FALSE)
  ready_identity <- rdy002_current_process_identity(run_id, cell_id)
  ready_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  ready_record <- list(status = "ready_before_release", run_id = as.character(run_id),
    cell_id = as.character(cell_id), output_root = ready_identity$output_root,
    identity = ready_identity, native_fits = 0L)
  if (file.exists(ready_paths$worker_ready)) {
    existing_ready <- tryCatch(readRDS(ready_paths$worker_ready), error = function(error) NULL)
    if (is.null(existing_ready) || !identical(existing_ready$status, ready_record$status) ||
        !identical(existing_ready$run_id, ready_record$run_id) ||
        !identical(existing_ready$cell_id, ready_record$cell_id) ||
        !identical(as.integer(existing_ready$identity$pid), ready_identity$pid) ||
        !rdy002_same_creation_time(existing_ready$identity$create_time, ready_identity$create_time) ||
        !identical(existing_ready$identity$executable, ready_identity$executable) ||
        !identical(existing_ready$identity$command_line, ready_identity$command_line)) {
      return(list(status = "release_mismatch", reason = "worker_ready_identity_conflict", native_fits = 0L))
    }
  } else {
    rdy002_save_atomic(ready_record, ready_paths$worker_ready, overwrite = FALSE)
  }
  release_path <- rdy002_release_path(root, cell_id)
  deadline <- Sys.time() + as.numeric(wait_seconds)
  repeat {
    if (file.exists(release_path)) break
    if (Sys.time() >= deadline) return(list(status = "release_missing", native_fits = 0L))
    Sys.sleep(0.01)
  }
  release_observed_at <- proc.time()[["elapsed"]]
  release <- tryCatch(jsonlite::fromJSON(release_path, simplifyVector = FALSE), error = function(error) NULL)
  if (is.null(release) || !identical(as.character(release$run_id), as.character(run_id)) ||
      !identical(as.character(release$cell_id), as.character(cell_id))) {
    return(list(status = "release_mismatch", reason = "release_run_or_cell_id_mismatch", native_fits = 0L))
  }
  current <- list(pid = as.integer(Sys.getpid()), create_time = as.numeric(ps::ps_create_time(ps::ps_handle(Sys.getpid()))))
  if (!identical(current$pid, as.integer(release$pid)) ||
      !rdy002_same_creation_time(current$create_time, release$create_time)) {
    return(list(status = "release_mismatch", reason = paste0("release_pid_or_creation_time_mismatch; pid ",
      current$pid, "/", as.integer(release$pid), "; creation time ",
      format(current$create_time, digits = 17), "/", format(as.numeric(release$create_time), digits = 17)), native_fits = 0L))
  }
  expected_threads <- c("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS",
                        "VECLIB_MAXIMUM_THREADS", "BLIS_NUM_THREADS")
  if (any(Sys.getenv(expected_threads, unset = "") != "1")) {
    return(list(status = "failed", reason = "child_thread_limit_mismatch", native_fits = 0L))
  }
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  row <- if (is.na(index)) journal$cells[FALSE, , drop = FALSE] else journal$cells[index, , drop = FALSE]
  saved_identity <- if (is.na(index)) NULL else journal$child_identities[[index]]
  if (nrow(row) != 1L || !identical(row$status, "reserved") || is.null(saved_identity) ||
      !identical(as.integer(saved_identity$pid), current$pid) ||
      !rdy002_same_creation_time(saved_identity$create_time, current$create_time) ||
      !identical(saved_identity$run_id, as.character(run_id)) ||
      !identical(saved_identity$cell_id, as.character(cell_id))) {
    return(list(status = "release_mismatch", reason = "journal_cell_or_saved_identity_mismatch", native_fits = 0L))
  }
  if (is.function(payload)) return(payload())
  payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
  if (!file.exists(payload_path)) return(list(status = "failed", reason = "payload_missing", native_fits = 0L))
  expected_payload_hash <- journal$payload_hashes[[index]]
  if (!is.character(expected_payload_hash) || length(expected_payload_hash) != 1L ||
      !identical(rdy002_sha256_file(payload_path), expected_payload_hash)) {
    return(list(status = "failed", reason = "payload_hash_mismatch", native_fits = 0L))
  }
  job <- readRDS(payload_path)
  job$payload_sha256 <- expected_payload_hash
  # Source namespace loading runs under the released worker's supervision and deadline.
  run_job <- if (is.null(bind_package)) rdy002_worker_run_job else bind_package()$rdy002_worker_run_job
  run_job(root, run_id, cell_id, job, release, release_observed_at)
}

rdy002_worker_run_job <- function(root, run_id, cell_id, job, release, release_observed_at) {
  worker_identity <- rdy002_current_process_identity(run_id, cell_id)
  worker_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  job$worker_identity <- worker_identity
  current_environment <- rdy002_child_environment()
  if (!identical(release$child_environment_sha256, rdy002_sha256_object(as.list(current_environment)))) {
    result <- list(status = "failed", reason = "child_runtime_environment_mismatch",
                   native_fits = 0L, runtime_environment = current_environment)
    rdy002_save_atomic(result, file.path(root, "results", paste0(cell_id, ".rds")), overwrite = FALSE)
    return(result)
  }
  if (!isTRUE(job$no_fit_refusal_probe)) {
    if (!identical(job$protocol_sha256, attr(job$protocol, "rdy002_protocol_sha256"))) {
      return(list(status = "failed", reason = "payload_protocol_hash_mismatch", native_fits = 0L))
    }
    identity_check <- tryCatch({
      preflight_identity <- readRDS(file.path(root, "preflight", "identity.rds"))
      source_identity <- rdy002_package_source_identity(rdy002_runner_path())
      runtime <- rdy002_runtime_snapshot()
      current_identity <- list(output_root = normalizePath(root, winslash = "/", mustWork = TRUE),
        protocol_sha256 = job$protocol_sha256, source_sha256 = source_identity$source_sha256,
        runtime_sha256 = rdy002_sha256_object(runtime))
      rdy002_validate_resume_identity(preflight_identity, current_identity)
      rdy002_verify_inputs(job$protocol, root)
      TRUE
    }, error = identity)
    if (inherits(identity_check, "error")) {
      return(list(status = "failed", reason = paste0("worker_identity_refusal: ", conditionMessage(identity_check)), native_fits = 0L))
    }
  }
  if (isTRUE(job$no_fit_refusal_probe) && isTRUE(job$no_fit_cli_probe)) {
    phase_ready <- list(schema = "RDY-002-cli-no-fit-phase-ready-1",
      worker_identity = worker_identity, release_nonce = release$nonce,
      bootstrap_seconds = proc.time()[["elapsed"]] - release_observed_at)
    rdy002_save_atomic(phase_ready, rdy002_cli_no_fit_phase_path(root, cell_id), overwrite = FALSE)
  }
  result <- tryCatch(rdy002_execute_payload(job), error = function(error) {
    list(status = "failed", reason = conditionMessage(error), error_class = class(error), native_fits = NA_integer_)
  })
  entry_count <- tryCatch(rdy002_record_native_fit_terminal(root, run_id, cell_id, worker_identity),
    error = function(error) NA_integer_)
  result$native_fit_entries <- entry_count
  result$native_fit_entry_count_known <- !is.na(entry_count)
  if (identical(as.integer(entry_count), 1L) &&
      (!is.numeric(result$actual_fits) || length(result$actual_fits) != 1L ||
       is.na(result$actual_fits) || !is.finite(result$actual_fits) || result$actual_fits < 1)) {
    result$actual_fits <- 1L
    result$actual_fit_count_basis <- "adapter_fit_returned"
  }
  rdy002_save_atomic(result, file.path(root, "results", paste0(cell_id, ".rds")), overwrite = FALSE)
  result
}

rdy002_journal_path <- function(root) file.path(root, "journal.rds")

rdy002_read_journal <- function(root) {
  path <- rdy002_journal_path(root)
  if (!file.exists(path)) rdy002_abort("RDY-002 journal does not exist.")
  readRDS(path)
}

rdy002_lock <- function(root, run_id) {
  lock <- file.path(root, ".writer-lock")
  if (!dir.create(lock, showWarnings = FALSE)) rdy002_abort("Another runner owns the single-writer lock; stale locks require review.")
  owner <- list(pid = Sys.getpid(), create_time = as.numeric(ps::ps_create_time(ps::ps_handle(Sys.getpid()))), run_id = run_id)
  rdy002_save_atomic(owner, file.path(lock, "owner.rds"))
  lock
}

rdy002_unlock <- function(lock, run_id) {
  owner_path <- file.path(lock, "owner.rds")
  if (!file.exists(owner_path)) rdy002_abort("Writer lock owner evidence disappeared; refusing automatic unlock.")
  owner <- readRDS(owner_path)
  same_process <- identical(as.integer(owner$pid), as.integer(Sys.getpid())) &&
    rdy002_same_creation_time(owner$create_time, ps::ps_create_time(ps::ps_handle(Sys.getpid()))) &&
    identical(owner$run_id, run_id)
  if (!same_process) rdy002_abort("Writer lock ownership changed; refusing to remove it.")
  unlink(lock, recursive = TRUE)
  invisible(TRUE)
}

rdy002_execute_plan <- function(plan, output_root, execute_cell,
                                elapsed_seconds = NULL, max_cells = Inf) {
  if (!inherits(plan, "RDY002Plan") || !is.function(execute_cell)) rdy002_abort("Execute requires a frozen plan and one child executor.")
  if (!dir.exists(output_root)) dir.create(output_root, recursive = TRUE)
  writer_id <- paste0("runner-", Sys.getpid(), "-", format(Sys.time(), "%Y%m%d%H%M%OS6"))
  lock <- rdy002_lock(output_root, writer_id)
  on.exit(rdy002_unlock(lock, writer_id), add = TRUE)
  journal_path <- rdy002_journal_path(output_root)
  observed <- if (file.exists(journal_path)) rdy002_read_journal(output_root) else NULL
  run_id <- if (is.null(observed)) {
    paste0("rdy002-", Sys.getpid(), "-", format(Sys.time(), "%Y%m%d%H%M%OS6"))
  } else observed$run_id
  # Recheck under the exclusive directory lock. No runner may create a journal
  # or reserve a cell based on a pre-lock observation.
  if (!file.exists(journal_path)) {
    journal <- list(
      schema = "RDY-002-journal-1", run_id = run_id,
      started_unix = as.numeric(Sys.time()), deadline_unix = as.numeric(Sys.time()) + plan$global_wall_seconds,
      total_reserved_fits = 0L, automatic_retries = 0L,
      cells = transform(plan$cells, status = "not_run", reason = NA_character_, actual_fits = NA_integer_,
                        actual_fit_count_basis = NA_character_,
                        native_fit_entries = NA_integer_,
                        reserved_at = NA_real_, completed_at = NA_real_,
                        launch_started = FALSE, cleanup_verified = FALSE,
                        result_sha256 = NA_character_, exit_status = NA_integer_,
                        payload_status = NA_character_, exit_observation_status = NA_character_,
                        exit_status_basis = NA_character_),
      child_identities = vector("list", nrow(plan$cells)),
      child_tree_identities = vector("list", nrow(plan$cells)),
      watchdog_identities = vector("list", nrow(plan$cells)),
      payload_hashes = vector("list", nrow(plan$cells)), outputs = list(), commands = list()
    )
    rdy002_save_atomic(journal, journal_path)
  } else {
    journal <- rdy002_read_journal(output_root)
    if (!identical(journal$run_id, run_id)) rdy002_abort("Run identity changed while acquiring the writer lock.")
    if (!identical(journal$cells$cell_id, plan$cells$cell_id) ||
        !identical(as.integer(journal$cells$reserved_fits), as.integer(plan$cells$reserved_fits))) {
      rdy002_abort("Resume plan differs from the durable journal.")
    }
  }
  if (!"actual_fit_count_basis" %in% names(journal$cells)) {
    journal$cells$actual_fit_count_basis <- NA_character_
    rdy002_save_atomic(journal, journal_path)
  }
  if (isTRUE(journal$run_blocked)) {
    rdy002_abort(paste("Run remains blocked by durable cleanup uncertainty:",
      journal$run_blocked_reason %||% "explicit review is required"))
  }
  processed <- 0L
  tryCatch(rdy002_reconcile_pending_children(output_root), error = function(error) {
    current <- rdy002_read_journal(output_root)
    current$run_blocked <- TRUE
    current$run_blocked_reason <- conditionMessage(error)
    current$cells$reason[current$cells$status == "not_run"] <- "resume_blocked_by_uncertain_prior_child_ownership"
    rdy002_save_atomic(current, journal_path)
    stop(error)
  })
  for (i in seq_len(nrow(journal$cells))) {
    journal <- rdy002_read_journal(output_root)
    if (!identical(journal$cells$status[[i]], "not_run")) next
    elapsed <- if (is.function(elapsed_seconds)) elapsed_seconds() else max(0, as.numeric(Sys.time()) - journal$started_unix)
    remaining <- min(plan$global_wall_seconds - elapsed, journal$deadline_unix - as.numeric(Sys.time()))
    if (!is.finite(remaining) || remaining <= 0) {
      journal$cells$reason[journal$cells$status == "not_run"] <- "global_wall_clock_exhausted"
      rdy002_save_atomic(journal, journal_path)
      break
    }
    if (processed >= max_cells) break
    timeout <- min(journal$cells$wall_seconds[[i]], remaining)
    journal$cells$status[[i]] <- "reserved"
    journal$cells$reserved_at[[i]] <- as.numeric(Sys.time())
    journal$cells$launch_started[[i]] <- TRUE
    journal$total_reserved_fits <- sum(journal$cells$reserved_fits[journal$cells$status != "not_run"])
    if (journal$total_reserved_fits > 2550L) rdy002_abort("Durable reservations exceed the frozen total fit cap.")
    rdy002_save_atomic(journal, journal_path)
    cell <- as.list(journal$cells[i, , drop = FALSE])
    outcome <- tryCatch(execute_cell(cell, timeout, run_id), error = function(error) {
      current <- rdy002_read_journal(output_root)
      current$cells$status[[i]] <- "interrupted"
      current$cells$reason[[i]] <- paste0("child_or_coordinator_failure: ", conditionMessage(error))
      current$cells$completed_at[[i]] <- as.numeric(Sys.time())
      exploratory_cell <- cell$cell_type %in% c("pca", "mofa_primary", "mofa_secondary") ||
        cell$method %in% c("concat_pca", "mofa2")
      entry_count <- if (exploratory_cell) tryCatch(
        rdy002_native_fit_entry_count(output_root, run_id, cell$cell_id, current),
        error = function(entry_error) NA_integer_) else NA_integer_
      if ("native_fit_entries" %in% names(current$cells)) {
        current$cells$native_fit_entries[[i]] <- entry_count
      }
      fit_evidence <- rdy002_actual_fit_count_evidence(NULL, as.character(cell$cell_type),
        as.character(cell$method), entry_count,
        file.exists(rdy002_release_path(output_root, cell$cell_id)))
      current$cells$actual_fits[[i]] <- fit_evidence$actual_fits
      current$cells$actual_fit_count_basis[[i]] <- fit_evidence$basis
      rdy002_save_atomic(current, journal_path)
      stop(error)
    })
    journal <- rdy002_read_journal(output_root)
    status <- if (is.list(outcome) && !is.null(outcome$status)) as.character(outcome$status) else "failed"
    if (!status %in% c("complete", "failed", "unavailable", "timeout", "interrupted", "cleanup_unverified")) status <- "failed"
    journal$cells$status[[i]] <- if (identical(status, "timeout")) "failed" else status
    journal$cells$reason[[i]] <- if (is.null(outcome$reason)) NA_character_ else as.character(outcome$reason)
    reported_entries <- outcome$native_fit_entries
    exploratory_cell <- cell$cell_type %in% c("pca", "mofa_primary", "mofa_secondary") ||
      cell$method %in% c("concat_pca", "mofa2")
    reported_entries_valid <- is.numeric(reported_entries) && length(reported_entries) == 1L &&
      !is.na(reported_entries) && is.finite(reported_entries) && reported_entries %in% c(0, 1)
    entry_count <- if (!exploratory_cell) NA_integer_ else if (reported_entries_valid) as.integer(reported_entries) else
      tryCatch(rdy002_native_fit_entry_count(output_root, run_id, cell$cell_id, journal),
        error = function(entry_error) NA_integer_)
    reported_fits <- outcome$actual_fits
    reported_fits_valid <- is.numeric(reported_fits) && length(reported_fits) == 1L &&
      !is.na(reported_fits) && is.finite(reported_fits) && reported_fits >= 0 &&
      reported_fits == as.integer(reported_fits)
    journal$cells$actual_fits[[i]] <- if (reported_fits_valid) as.integer(reported_fits) else
      if (exploratory_cell && identical(as.integer(entry_count), 1L)) 1L else NA_integer_
    reported_basis <- outcome$actual_fit_count_basis
    journal$cells$actual_fit_count_basis[[i]] <- if (is.character(reported_basis) &&
      length(reported_basis) == 1L && !is.na(reported_basis) && nzchar(reported_basis)) {
        as.character(reported_basis)
      } else NA_character_
    if ("native_fit_entries" %in% names(journal$cells)) journal$cells$native_fit_entries[[i]] <- entry_count
    journal$cells$cleanup_verified[[i]] <- isTRUE(outcome$cleanup_verified)
    journal$cells$completed_at[[i]] <- as.numeric(Sys.time())
    if (!is.null(outcome$output) && file.exists(outcome$output)) {
      journal$cells$result_sha256[[i]] <- rdy002_sha256_file(outcome$output)
      journal$outputs[[cell$cell_id]] <- list(path = outcome$output, sha256 = journal$cells$result_sha256[[i]])
    }
    journal <- rdy002_apply_worker_exit_evidence(journal, i, cell$cell_id,
      outcome$exit_evidence, payload_status = outcome$payload_status)
    if (!is.null(journal$commands[[cell$cell_id]])) {
      journal$commands[[cell$cell_id]]$stdout <- outcome$stdout %||% NULL
      journal$commands[[cell$cell_id]]$stderr <- outcome$stderr %||% NULL
    }
    rdy002_save_atomic(journal, journal_path)
    if (!isTRUE(outcome$cleanup_verified)) {
      journal <- rdy002_read_journal(output_root)
      journal$run_blocked <- TRUE
      journal$run_blocked_reason <- "cell_cleanup_unverified; remaining cells not started"
      journal$cells$reason[journal$cells$status == "not_run"] <- "blocked_after_unverified_child_cleanup"
      rdy002_save_atomic(journal, journal_path)
      break
    }
    if (identical(status, "complete") || identical(status, "failed") ||
        identical(status, "unavailable") || identical(status, "timeout")) {
      processed <- processed + 1L
    }
  }
  rdy002_read_journal(output_root)
}

rdy002_process_running <- function(pid, create_time = NULL) {
  handle <- tryCatch(ps::ps_handle(as.integer(pid)), error = function(error) {
    if (grepl("no such process|process does not exist|process not found", conditionMessage(error), ignore.case = TRUE)) return(NULL)
    stop(error)
  })
  if (is.null(handle)) return(FALSE)
  running <- tryCatch(ps::ps_is_running(handle), error = function(error) stop(error))
  if (!isTRUE(running)) return(FALSE)
  if (is.null(create_time)) return(TRUE)
  current <- tryCatch(ps::ps_create_time(handle), error = function(error) {
    if (grepl("no such process|process does not exist|process not found", conditionMessage(error), ignore.case = TRUE)) return(NA_real_)
    stop(error)
  })
  if (is.na(current)) return(FALSE)
  rdy002_same_creation_time(current, create_time)
}

rdy002_pid_absent_conservative <- function(pid) {
  kill <- Sys.which("kill")
  if (!nzchar(kill)) rdy002_abort("Cannot verify a watchdog PID without the host kill probe.")
  output <- suppressWarnings(system2(kill, c("-0", as.character(as.integer(pid))), stdout = TRUE, stderr = TRUE))
  status <- attr(output, "status")
  if (is.null(status)) status <- 0L
  if (identical(as.integer(status), 0L)) return(FALSE)
  message <- paste(output, collapse = " ")
  if (grepl("no such process|process does not exist|process not found", message, ignore.case = TRUE)) return(TRUE)
  rdy002_abort(paste("Cannot prove watchdog PID stopped:", message))
}

rdy002_verify_finished_tree <- function(identity, saved_tree, anchor = NULL) {
  root_state <- rdy002_process_pid_readback(identity$pid, identity)
  if (identical(root_state$state, "exact")) {
    rdy002_abort("Owned worker root remained alive after its reported exit.")
  }
  if (!root_state$state %in% c("absent", "exited")) {
    rdy002_abort(paste0("Owned worker root identity is not confirmed exited: ",
      root_state$state, "; refusing finished-tree cleanup."))
  }
  if (is.null(identity$process_group_id) || is.na(as.integer(identity$process_group_id))) {
    rdy002_abort("Finished worker has no persisted process-group identity; cleanup is unverified.")
  }
  group_id <- as.integer(identity$process_group_id)
  group_cleanup <- NULL
  if (is.null(anchor)) {
    members <- rdy002_process_group_members(group_id)
    live_members <- members[members$pid != as.integer(identity$pid) & !grepl("^Z", members$state), , drop = FALSE]
    if (nrow(live_members)) {
      rdy002_abort("Finished worker still has private-group descendants but no live verified anchor.")
    }
  } else {
    group_cleanup <- rdy002_cleanup_anchored_process_group(anchor, identity)
  }
  if (length(saved_tree)) {
    for (entry in saved_tree) {
      if (!rdy002_process_running(entry$pid, entry$create_time)) next
      handle <- ps::ps_handle(as.integer(entry$pid))
      if (!rdy002_same_creation_time(ps::ps_create_time(handle), entry$create_time)) {
        rdy002_abort("Saved descendant PID was reused; refusing to signal it.")
      }
      rdy002_verify_process_command(handle, entry)
      ps::ps_suspend(handle)
      ps::ps_send_signal(handle, ps::signals()[["SIGKILL"]])
    }
  }
  deadline <- Sys.time() + 3
  repeat {
    alive <- if (length(saved_tree)) vapply(saved_tree, function(entry) {
      rdy002_process_running(entry$pid, entry$create_time)
    }, logical(1L)) else logical()
    if (!any(alive)) break
    if (Sys.time() >= deadline) rdy002_abort("Saved run-owned descendants remained alive after worker exit.")
    Sys.sleep(0.02)
  }
  descendants <- rdy002_watchdog_merge_tree(saved_tree, if (is.null(group_cleanup)) list() else
    lapply(seq_along(group_cleanup$descendant_pids), function(i) list(
      pid = group_cleanup$descendant_pids[[i]],
      create_time = group_cleanup$descendant_create_times[[i]])))
  list(verified_stopped = TRUE, root_pid = as.integer(identity$pid),
       descendant_pids = if (length(descendants)) vapply(descendants, `[[`, integer(1L), "pid") else integer(),
       descendant_create_times = if (length(descendants)) vapply(descendants, `[[`, numeric(1L), "create_time") else numeric(),
       process_group_id = group_id)
}

rdy002_cleanup_anchored_process_group <- function(anchor, target_identity = NULL,
                                                  timeout_seconds = 5) {
  if (!is.list(anchor) || !all(c("pid", "create_time", "run_id", "cell_id", "process_group_id") %in% names(anchor)) ||
      !identical(as.integer(anchor$pid), as.integer(anchor$process_group_id)) ||
      !identical(as.integer(Sys.getpid()), as.integer(anchor$pid))) {
    rdy002_abort("Owned-group cleanup requires the live processx session leader as its anchor.")
  }
  current_anchor <- rdy002_current_process_identity(anchor$run_id, anchor$cell_id)
  if (!rdy002_same_creation_time(current_anchor$create_time, anchor$create_time) ||
      !identical(current_anchor$executable, anchor$executable) ||
      !identical(current_anchor$command_line, anchor$command_line) ||
      !identical(as.integer(current_anchor$process_group_id), as.integer(anchor$process_group_id))) {
    rdy002_abort("Private group anchor identity is no longer exact; refusing descendant signalling.")
  }
  group_id <- as.integer(anchor$process_group_id)
  if (!is.null(target_identity) &&
      (!identical(as.character(target_identity$run_id), as.character(anchor$run_id)) ||
       !identical(as.character(target_identity$cell_id), as.character(anchor$cell_id)) ||
       !identical(as.integer(target_identity$process_group_id), group_id))) {
    rdy002_abort("Worker is not bound to the active private watchdog group.")
  }
  seen <- list()
  deadline <- Sys.time() + as.numeric(timeout_seconds)
  repeat {
    members <- rdy002_process_group_members(group_id)
    members <- members[members$pid != as.integer(anchor$pid) & !grepl("^Z", members$state), , drop = FALSE]
    if (!nrow(members)) break
    for (pid in members$pid) {
      handle <- tryCatch(ps::ps_handle(as.integer(pid)), error = function(error) {
        if (grepl("no such process|process does not exist|process not found", conditionMessage(error), ignore.case = TRUE)) return(NULL)
        stop(error)
      })
      if (is.null(handle)) next
      create_time <- as.numeric(ps::ps_create_time(handle))
      observed_group <- rdy002_process_group_id(pid)
      if (!identical(as.integer(observed_group), group_id)) {
        rdy002_abort("A process left the private run group during cleanup; refusing to signal it.")
      }
      executable <- as.character(ps::ps_exe(handle))
      command_line <- as.character(ps::ps_cmdline(handle))
      if (!nzchar(executable) || !length(command_line) || anyNA(command_line)) {
        rdy002_abort("Cannot establish exact identity for a private-group descendant.")
      }
      key <- paste(as.integer(pid), format(create_time, digits = 17), sep = ":")
      seen[[key]] <- list(pid = as.integer(pid), create_time = create_time,
        executable = executable, command_line = command_line,
        run_id = anchor$run_id, cell_id = anchor$cell_id,
        process_group_id = group_id)
      fresh <- ps::ps_handle(as.integer(pid))
      if (!rdy002_same_creation_time(ps::ps_create_time(fresh), create_time) ||
          !identical(as.integer(rdy002_process_group_id(pid)), group_id) ||
          !identical(as.character(ps::ps_exe(fresh)), executable) ||
          !identical(as.character(ps::ps_cmdline(fresh)), command_line)) {
        rdy002_abort("Private-group descendant identity changed before its exact-PID signal.")
      }
      ps::ps_send_signal(fresh, ps::signals()[["SIGKILL"]])
    }
    if (Sys.time() >= deadline) rdy002_abort("Owned private-group descendants remained alive after exact-identity termination.")
    Sys.sleep(0.02)
  }
  members <- rdy002_process_group_members(group_id)
  members <- members[members$pid != as.integer(anchor$pid) & !grepl("^Z", members$state), , drop = FALSE]
  if (nrow(members)) rdy002_abort("Private-group descendant set was not empty after termination.")
  list(verified_stopped = TRUE,
       root_pid = if (is.null(target_identity)) NA_integer_ else as.integer(target_identity$pid),
       descendant_pids = if (length(seen)) vapply(seen, `[[`, integer(1L), "pid") else integer(),
       descendant_create_times = if (length(seen)) vapply(seen, `[[`, numeric(1L), "create_time") else numeric(),
       process_group_id = group_id, group_anchor_pid = as.integer(anchor$pid))
}

rdy002_stop_saved_process_tree <- function(identity, saved_tree = list(),
                                          expected_run_id, expected_cell_id,
                                          qualified_parent_death = FALSE) {
  if (!is.list(identity) || !all(c("pid", "create_time", "run_id", "cell_id") %in% names(identity)) ||
      !identical(as.character(identity$run_id), as.character(expected_run_id)) ||
      !identical(as.character(identity$cell_id), as.character(expected_cell_id))) {
    rdy002_abort("Cannot reconcile a child without a complete persisted run identity.")
  }
  root_alive <- rdy002_process_running(identity$pid, identity$create_time)
  if (!root_alive && !length(saved_tree) && !isTRUE(qualified_parent_death)) {
    rdy002_abort("Worker root is gone without descendant evidence or a qualified parent-death supervisor.")
  }
  entries <- list()
  if (root_alive) {
    root <- ps::ps_handle(as.integer(identity$pid))
    if (!rdy002_same_creation_time(ps::ps_create_time(root), identity$create_time)) {
      rdy002_abort("Persisted root PID was reused; refusing orphan cleanup.")
    }
    rdy002_verify_process_command(root, identity)
    ps::ps_suspend(root)
    current <- rdy002_process_tree_snapshot(identity)
    for (entry in current) {
      handle <- ps::ps_handle(as.integer(entry$pid))
      ps::ps_suspend(handle)
      entries[[paste(entry$pid, entry$create_time, sep = ":")]] <- entry
    }
  }
  for (entry in saved_tree) {
    if (!rdy002_process_running(entry$pid, entry$create_time)) next
    handle <- ps::ps_handle(as.integer(entry$pid))
    if (!rdy002_same_creation_time(ps::ps_create_time(handle), entry$create_time)) {
      rdy002_abort("Saved descendant PID was reused; refusing orphan cleanup.")
    }
    rdy002_verify_process_command(handle, entry)
    ps::ps_suspend(handle)
    entries[[paste(entry$pid, entry$create_time, sep = ":")]] <- entry
  }
  for (entry in entries) {
    handle <- ps::ps_handle(as.integer(entry$pid))
    if (rdy002_process_running(entry$pid, entry$create_time)) {
      if (!rdy002_same_creation_time(ps::ps_create_time(handle), entry$create_time)) {
        rdy002_abort("Owned descendant identity changed during resume cleanup.")
      }
      rdy002_verify_process_command(handle, entry)
      ps::ps_send_signal(handle, ps::signals()[["SIGKILL"]])
    }
  }
  if (root_alive && rdy002_process_running(identity$pid, identity$create_time)) {
    root <- ps::ps_handle(as.integer(identity$pid))
    rdy002_verify_process_command(root, identity)
    ps::ps_send_signal(root, ps::signals()[["SIGKILL"]])
  }
  deadline <- Sys.time() + 3
  repeat {
    live <- c(root = rdy002_process_running(identity$pid, identity$create_time),
      if (length(entries)) vapply(entries, function(entry) rdy002_process_running(entry$pid, entry$create_time), logical(1L)))
    if (!any(live)) break
    if (Sys.time() >= deadline) rdy002_abort("Run-owned orphan remained alive after resume cleanup.")
    Sys.sleep(0.02)
  }
  list(verified_stopped = TRUE, root_was_live = root_alive,
       stopped_descendants = names(entries))
}

rdy002_reconcile_pending_children <- function(root) {
  journal <- rdy002_read_journal(root)
  unresolved_status <- journal$cells$status %in% c("reserved", "interrupted", "cleanup_unverified", "failed", "unavailable")
  launched <- journal$cells$launch_started %in% TRUE
  cleanup_verified <- journal$cells$cleanup_verified %in% TRUE
  pending <- which(unresolved_status & launched & !cleanup_verified)
  if (length(pending) && isTRUE(journal$run_blocked)) {
    rdy002_abort(paste("Run remains blocked by durable cleanup uncertainty:",
      journal$run_blocked_reason %||% "explicit review is required"))
  }
  for (index in pending) {
    identity <- journal$child_identities[[index]]
    cell_id <- journal$cells$cell_id[[index]]
    paths <- rdy002_watchdog_paths(root, cell_id)
    receipt <- NULL
    if (file.exists(paths$receipt)) {
      receipt <- tryCatch(readRDS(paths$receipt), error = function(error) NULL)
      if (is.null(receipt) || !identical(receipt$run_id, journal$run_id) ||
          !identical(receipt$cell_id, cell_id) ||
          !identical(normalizePath(receipt$output_root, winslash = "/", mustWork = TRUE),
                     normalizePath(root, winslash = "/", mustWork = TRUE))) {
        rdy002_abort(paste("Cannot resume:", cell_id, "has invalid watchdog receipt identity."))
      }
      if (!identical(receipt$status, "parent_lost_cleanup_verified") &&
          !identical(receipt$status, "child_finished_cleanup_verified") &&
          !identical(receipt$status, "cancelled_cleanup_verified")) {
        rdy002_abort(paste("Cannot resume:", cell_id, "watchdog did not verify owned-child cleanup."))
      }
      watchdog_identity <- journal$watchdog_identities[[index]]
      if (!is.null(watchdog_identity) && rdy002_process_matches_saved(watchdog_identity)) {
        rdy002_abort(paste("Cannot resume:", cell_id, "verified watchdog is still alive."))
      }
      group_id <- receipt$process_group_id %||% watchdog_identity$process_group_id %||% NULL
      if (is.null(group_id) || is.na(as.integer(group_id))) {
        rdy002_abort(paste("Cannot resume:", cell_id, "has no durable private-group identity."))
      }
      members <- rdy002_process_group_members(as.integer(group_id))
      if (nrow(members) && any(!grepl("^Z", members$state))) {
        rdy002_abort(paste("Cannot resume:", cell_id, "private process group still contains a live member."))
      }
      if (!is.null(identity) && !is.null(receipt$child) &&
          (!identical(as.integer(identity$pid), as.integer(receipt$child$pid)) ||
           !rdy002_same_creation_time(identity$create_time, receipt$child$create_time))) {
        rdy002_abort(paste("Cannot resume:", cell_id, "journal child and watchdog identities disagree."))
      }
      if (is.null(identity) && !is.null(receipt$child)) {
        journal$child_identities[[index]] <- receipt$child
        identity <- receipt$child
      }
    } else if (!isTRUE(journal$cells$launch_started[[index]])) {
      # A reservation without a launch marker is a consumed reservation with no
      # child; it remains interrupted and is never replayed.
      receipt <- list(status = "parent_lost_cleanup_verified", native_fits = 0L)
    } else {
      watchdog_identity <- journal$watchdog_identities[[index]]
      if (is.null(watchdog_identity)) {
        rdy002_abort(paste("Cannot resume:", cell_id, "has no persisted child identity or watchdog identity/cleanup receipt."))
      }
      if (rdy002_process_matches_saved(watchdog_identity)) {
        rdy002_abort(paste("Cannot resume:", cell_id, "watchdog is still active without a terminal receipt."))
      }
      rdy002_abort(paste("Cannot resume:", cell_id, "watchdog exited without a durable cleanup receipt."))
    }
    cleanup <- list(verified_stopped = TRUE)
    journal$cells$status[[index]] <- "interrupted"
    journal$cells$reason[[index]] <- paste0("reconciled_after_runner_exit; reserved call retained and never retried; watchdog=", receipt$status)
    journal$cells$cleanup_verified[[index]] <- isTRUE(cleanup$verified_stopped)
    receipt_child <- receipt$child %||% identity
    cell_type <- if ("cell_type" %in% names(journal$cells)) as.character(journal$cells$cell_type[[index]]) else NA_character_
    method <- if ("method" %in% names(journal$cells)) as.character(journal$cells$method[[index]]) else NA_character_
    exploratory_cell <- cell_type %in% c("pca", "mofa_primary", "mofa_secondary") ||
      method %in% c("concat_pca", "mofa2")
    entry_count <- if (exploratory_cell) tryCatch(
      rdy002_native_fit_entry_count(root, journal$run_id, cell_id, receipt_child),
      error = function(error) NA_integer_) else NA_integer_
    journal$cells$native_fit_entries[[index]] <- if (exploratory_cell) as.integer(entry_count) else NA_integer_
    result_path <- file.path(root, "results", paste0(cell_id, ".rds"))
    result_payload <- NULL
    if (file.exists(result_path) && is.character(receipt$payload_sha256) &&
        length(receipt$payload_sha256) == 1L && !is.na(receipt$payload_sha256)) {
      if (!identical(receipt$payload_sha256, rdy002_sha256_file(result_path))) {
        rdy002_abort(paste("Cannot resume:", cell_id, "result payload hash differs from its watchdog receipt."))
      }
      result_payload <- tryCatch(readRDS(result_path), error = function(error) NULL)
    }
    fit_evidence <- rdy002_actual_fit_count_evidence(result_payload, cell_type, method,
      entry_count, file.exists(rdy002_release_path(root, cell_id)))
    journal$cells$actual_fits[[index]] <- fit_evidence$actual_fits
    journal$cells$actual_fit_count_basis[[index]] <- fit_evidence$basis
    journal <- rdy002_apply_worker_exit_evidence(journal, index, cell_id,
      receipt$exit_evidence, payload_status = receipt$payload_status,
      ended_unix = receipt$written_unix %||% receipt$observed_unix)
    journal$cells$completed_at[[index]] <- receipt$written_unix %||% as.numeric(Sys.time())
    journal <- journal
    rdy002_save_atomic(journal, rdy002_journal_path(root))
    journal <- rdy002_read_journal(root)
  }
  invisible(journal)
}

rdy002_group_cleanup_probe_main <- function(root, run_id, cell_id, result_path) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  anchor <- rdy002_current_process_identity(run_id, cell_id)
  if (!identical(as.integer(anchor$pid), as.integer(anchor$process_group_id))) {
    rdy002_abort("Fast-fork cleanup probe did not start in a dedicated processx session.")
  }
  on.exit(try(rdy002_cleanup_anchored_process_group(anchor), silent = TRUE), add = TRUE)
  sleep <- Sys.which("sleep")
  bash <- Sys.which("bash")
  if (!nzchar(sleep) || !nzchar(bash)) rdy002_abort("Fast-fork cleanup probe requires host bash and sleep commands.")
  unrelated <- processx::process$new(sleep, "30", stdout = "", stderr = "",
    cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE)
  on.exit(if (isTRUE(tryCatch(unrelated$is_alive(), error = function(error) FALSE))) {
    try(unrelated$kill(), silent = TRUE); try(unrelated$wait(1000), silent = TRUE)
  }, add = TRUE)
  root_pid_path <- file.path(root, "fast-root.pid")
  child_pid_path <- file.path(root, "fast-descendant.pid")
  shell_script <- file.path(root, "fast-fork.sh")
  writeLines(c("#!/bin/bash", "echo $$ > \"$1\"", "sleep 0.25",
    paste0(shQuote(sleep), " 30 &"), "echo $! > \"$2\"", "exit 0"), shell_script, useBytes = TRUE)
  spawn <- tryCatch(suppressWarnings(system2(bash, c(shell_script, root_pid_path, child_pid_path),
    stdout = file.path(root, "fast-shell.stdout"), stderr = file.path(root, "fast-shell.stderr"), wait = FALSE)),
    error = function(error) error)
  if (inherits(spawn, "error")) rdy002_abort(paste("Could not create fast-fork dummy:", conditionMessage(spawn)))
  deadline <- Sys.time() + 5
  repeat {
    if (file.exists(root_pid_path)) break
    if (Sys.time() >= deadline) rdy002_abort("Fast-fork dummy did not publish its root PID.")
    Sys.sleep(0.01)
  }
  root_pid <- as.integer(readLines(root_pid_path, warn = FALSE)[[1L]])
  root_identity <- rdy002_process_identity_for_pid(root_pid, run_id, cell_id)
  root_identity$output_root <- root
  repeat {
    if (file.exists(child_pid_path) && !rdy002_process_running(root_pid, root_identity$create_time)) break
    if (Sys.time() >= deadline + 5) rdy002_abort("Fast-fork root did not exit after publishing its descendant.")
    Sys.sleep(0.01)
  }
  child_pid <- as.integer(readLines(child_pid_path, warn = FALSE)[[1L]])
  child_identity <- rdy002_process_identity_for_pid(child_pid, run_id, cell_id)
  child_identity$output_root <- root
  if (!identical(as.integer(root_identity$process_group_id), as.integer(anchor$process_group_id)) ||
      !identical(as.integer(child_identity$process_group_id), as.integer(anchor$process_group_id)) ||
      !rdy002_process_running(child_pid, child_identity$create_time)) {
    rdy002_abort("Fast-fork dummy escaped the anchor's private process group or exited too early.")
  }
  cleanup <- rdy002_verify_finished_tree(root_identity, list(), anchor = anchor)
  child_stopped <- !rdy002_process_running(child_pid, child_identity$create_time)
  unrelated_alive <- unrelated$is_alive()
  group_members <- rdy002_process_group_members(anchor$process_group_id)
  private_group_empty <- !any(group_members$pid != anchor$pid & !grepl("^Z", group_members$state))
  result <- list(status = if (cleanup$verified_stopped && child_stopped && unrelated_alive && private_group_empty) "qualified" else "blocked_process_inspection",
    reason = if (cleanup$verified_stopped && child_stopped && unrelated_alive && private_group_empty) NULL else "fast-fork cleanup witness incomplete",
    native_fits = 0L, anchor = anchor, root = root_identity, descendant = child_identity,
    descendant_stopped = child_stopped, unrelated_process_alive = unrelated_alive,
    private_group_empty = private_group_empty)
  rdy002_save_atomic(result, result_path, overwrite = FALSE)
  result
}

rdy002_probe_fast_fork_exit_cleanup <- function(runner_path = NULL) {
  runner <- runner_path %||% rdy002_runner_path()
  if (!nzchar(runner) || !file.exists(runner)) rdy002_abort("Fast-fork probe cannot bind the executing runner bytes.")
  base <- tempfile("rdy002-fast-group-"); dir.create(base)
  preserve_probe <- FALSE
  on.exit(if (!preserve_probe) unlink(base, recursive = TRUE), add = TRUE)
  root <- file.path(base, "run"); dir.create(root)
  run_id <- paste0("fast-group-", Sys.getpid(), "-", format(Sys.time(), "%OS6"))
  cell_id <- "fast-fork-exit"
  result_path <- file.path(base, "result.rds")
  process <- processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", runner, "group-probe", root, run_id, cell_id, result_path),
    env = rdy002_child_environment(c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1",
      MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1", BLIS_NUM_THREADS = "1")),
    stdout = file.path(base, "stdout.log"), stderr = file.path(base, "stderr.log"),
    cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE)
  deadline <- Sys.time() + 20
  while (process$is_alive() && Sys.time() < deadline) {
    process$poll_io(0L)
    Sys.sleep(0.02)
  }
  if (process$is_alive()) {
    try(process$kill(), silent = TRUE); try(process$wait(1000), silent = TRUE)
    preserve_probe <- TRUE
    return(list(status = "blocked_process_inspection", reason = "fast-fork anchor probe timed out", native_fits = 0L, probe_root = base))
  }
  if (!file.exists(result_path)) {
    stderr <- if (file.exists(file.path(base, "stderr.log"))) paste(readLines(file.path(base, "stderr.log"), warn = FALSE), collapse = " | ") else ""
    preserve_probe <- TRUE
    return(list(status = "blocked_process_inspection", reason = paste0("fast-fork anchor produced no result: ", stderr), native_fits = 0L, probe_root = base))
  }
  result <- readRDS(result_path)
  anchor_stopped <- !rdy002_process_running(result$anchor$pid, result$anchor$create_time)
  members <- tryCatch(rdy002_process_group_members(result$anchor$process_group_id), error = function(error) NULL)
  group_empty <- !is.null(members) && !any(members$pid != result$anchor$pid & !grepl("^Z", members$state))
  qualified <- identical(result$status, "qualified") && anchor_stopped && group_empty &&
    isTRUE(result$descendant_stopped) && isTRUE(result$unrelated_process_alive) &&
    isTRUE(result$private_group_empty) && identical(result$native_fits, 0L)
  if (!qualified) preserve_probe <- TRUE
  list(status = if (qualified) "qualified" else "blocked_process_inspection",
    reason = if (qualified) NULL else result$reason %||% "anchor or process-group cleanup could not be independently verified",
    native_fits = 0L, anchor_stopped = anchor_stopped, descendant_stopped = result$descendant_stopped,
    unrelated_process_alive = result$unrelated_process_alive, private_group_empty = group_empty,
    probe_root = if (preserve_probe) base else NULL)
}

rdy002_probe_parent_death_cleanup <- function(runner_path = NULL) {
  if (!requireNamespace("processx", quietly = TRUE) || !requireNamespace("ps", quietly = TRUE)) {
    rdy002_abort("The process supervisor probe requires processx and ps.")
  }
  base <- tempfile("rdy002 parent death with spaces ")
  dir.create(base)
  preserve_probe <- FALSE
  coordinator <- NULL
  on.exit({
    if (inherits(coordinator, "process") &&
        !identical(try(coordinator$is_alive(), silent = TRUE), FALSE)) {
      try(coordinator$kill(), silent = TRUE)
      try(coordinator$wait(5000), silent = TRUE)
    }
    if (!preserve_probe) unlink(base, recursive = TRUE)
  }, add = TRUE)
  cell_id <- "owned-dummy-tree"
  runner <- runner_path %||% rdy002_runner_path()
  if (!nzchar(runner) || !file.exists(runner)) rdy002_abort("Parent-death probe cannot bind the executing runner bytes.")
  wrapper_runner <- file.path(base, "production probe runner with spaces.R")
  coordinator_script <- file.path(base, "coordinator.R")
  metadata_path <- file.path(base, "metadata.rds")
  runner_literal <- encodeString(normalizePath(runner, winslash = "/", mustWork = TRUE), quote = "\"")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    paste0("source_path <- ", runner_literal),
    "runner_env <- new.env(parent=globalenv()); sys.source(source_path, envir=runner_env)",
    "if (args[[1L]] == 'watchdog') {",
    "  runner_env$rdy002_watchdog_main(args[[2L]], args[[3L]], args[[4L]])",
    "  paths <- runner_env$rdy002_watchdog_paths(args[[2L]], args[[4L]])",
    "  receipt <- if (file.exists(paths$receipt)) readRDS(paths$receipt) else NULL",
    "  quit(save='no', status=if (is.list(receipt) && isTRUE(receipt$cleanup_verified)) 0L else 1L)",
    "}",
    "if (args[[1L]] == 'worker-observer') {",
    "  runner_env$rdy002_worker_exit_observer_main(args[[2L]], args[[3L]], args[[4L]])",
    "  quit(save='no', status=0L)",
    "}",
    "if (args[[1L]] == 'worker') {",
    "  root <- normalizePath(args[[2L]], winslash='/', mustWork=TRUE); run_id <- args[[3L]]; cell_id <- args[[4L]]",
    "  identity <- runner_env$rdy002_current_process_identity(run_id, cell_id); identity$output_root <- root",
    "  paths <- runner_env$rdy002_watchdog_paths(root, cell_id)",
    "  runner_env$rdy002_save_atomic(list(status='ready_before_release', run_id=run_id, cell_id=cell_id, output_root=root, identity=identity, native_fits=0L), paths$worker_ready, overwrite=FALSE)",
    "  release_path <- runner_env$rdy002_release_path(root, cell_id); deadline <- Sys.time()+10",
    "  repeat { if (file.exists(release_path)) break; if (Sys.time()>deadline) stop('dummy worker timed out before durable release'); Sys.sleep(0.01) }",
    "  release <- jsonlite::fromJSON(release_path, simplifyVector=FALSE); journal <- runner_env$rdy002_read_journal(root); index <- match(cell_id, journal$cells$cell_id)",
    "  if (is.na(index) || !identical(journal$cells$status[[index]], 'reserved') || is.null(journal$child_identities[[index]]) || !identical(as.integer(journal$child_identities[[index]]$pid), as.integer(identity$pid)) || !runner_env$rdy002_same_creation_time(journal$child_identities[[index]]$create_time, identity$create_time) || !identical(as.integer(release$pid), as.integer(identity$pid)) || !runner_env$rdy002_same_creation_time(release$create_time, identity$create_time) || !identical(release$child_environment_sha256, runner_env$rdy002_sha256_object(as.list(runner_env$rdy002_child_environment()))) || !identical(as.character(release$run_id), run_id) || !identical(as.character(release$cell_id), cell_id)) stop('dummy worker durable release or journal binding failed')",
    "  runner_env$rdy002_record_native_fit_terminal(root, run_id, cell_id, identity)",
    "  base <- dirname(root); descendant_pid_path <- file.path(base, 'descendant.pid'); shell_script <- file.path(base, 'dummy-descendant.sh')",
    "  writeLines(c('#!/bin/bash', paste0(shQuote(Sys.which('sleep')), ' 30 &'), 'echo $! > \"$1.tmp\" && mv \"$1.tmp\" \"$1\"'), shell_script, useBytes=TRUE)",
    "  suppressWarnings(system2(Sys.which('bash'), vapply(c(shell_script, descendant_pid_path), shQuote, character(1L)), stdout='', stderr='', wait=FALSE))",
    "  deadline <- Sys.time()+5; while (!file.exists(descendant_pid_path) && Sys.time()<deadline) Sys.sleep(0.01); if (!file.exists(descendant_pid_path)) stop('dummy descendant PID was not published')",
    "  descendant <- runner_env$rdy002_process_identity_for_pid(as.integer(readLines(descendant_pid_path, warn=FALSE)[[1L]]), run_id, cell_id); runner_env$rdy002_save_atomic(descendant, file.path(base, 'descendant.rds'), overwrite=FALSE)",
    "  repeat Sys.sleep(0.05)",
    "}",
    "stop('unexpected production probe runner mode')"
  ), wrapper_runner, useBytes = TRUE)
  code <- c(
    "args <- commandArgs(TRUE)",
    "base <- normalizePath(args[[1L]], winslash='/', mustWork=TRUE); runner <- normalizePath(args[[2L]], winslash='/', mustWork=TRUE); wrapper_runner <- normalizePath(args[[3L]], winslash='/', mustWork=TRUE)",
    "runner_env <- new.env(parent=globalenv()); sys.source(runner, envir=runner_env)",
    "root <- normalizePath(file.path(base, 'run'), winslash='/', mustWork=FALSE); dir.create(root, recursive=TRUE)",
    "run_id <- paste0('probe-', Sys.getpid(), '-', as.integer(Sys.time())); cell_id <- 'owned-dummy-tree'",
    "dir.create(file.path(root, 'payloads'), recursive=TRUE); payload_path <- file.path(root, 'payloads', paste0(cell_id, '.rds')); saveRDS(list(no_fit_refusal_probe=TRUE, no_fit_runtime_probe=TRUE), payload_path, version=3L)",
    "payload_hash <- runner_env$rdy002_sha256_file(payload_path)",
    "journal <- list(schema='RDY-002-journal-1', run_id=run_id, started_unix=as.numeric(Sys.time()), deadline_unix=as.numeric(Sys.time())+60, total_reserved_fits=1L, automatic_retries=0L, cells=data.frame(cell_id=cell_id, method='concat_pca', status='reserved', reason=NA_character_, reserved_fits=1L, actual_fits=NA_integer_, native_fit_entries=NA_integer_, reserved_at=as.numeric(Sys.time()), completed_at=NA_real_, launch_started=TRUE, cleanup_verified=FALSE), child_identities=list(NULL), child_tree_identities=list(list()), watchdog_identities=list(NULL), payload_hashes=list(payload_hash), outputs=list(), commands=list()); saveRDS(journal, file.path(root, 'journal.rds'), version=3L)",
    "directory <- file.path(root, 'watchdogs'); dir.create(directory, recursive=TRUE)",
    "prefix <- file.path(directory, cell_id)",
    "paths <- list(plan=paste0(prefix,'.plan.rds'), request=paste0(prefix,'.launch.rds'), child=paste0(prefix,'.child.rds'), worker_ready=paste0(prefix,'.worker-ready.rds'), state=paste0(prefix,'.state.rds'), ready=paste0(prefix,'.ready.rds'), receipt=paste0(prefix,'.receipt.rds'), stdout=paste0(prefix,'.stdout.log'), stderr=paste0(prefix,'.stderr.log'), watchdog_stdout=paste0(prefix,'.watchdog.stdout.log'), watchdog_stderr=paste0(prefix,'.watchdog.stderr.log'))",
    "coordinator_handle <- ps::ps_handle(Sys.getpid())",
    "coordinator <- list(pid=as.integer(Sys.getpid()), create_time=as.numeric(ps::ps_create_time(coordinator_handle)), run_id=run_id, cell_id=cell_id, executable=as.character(ps::ps_exe(coordinator_handle)), command_line=as.character(ps::ps_cmdline(coordinator_handle)))",
    "plan <- list(schema='RDY-002-cell-watchdog-1', run_id=run_id, cell_id=cell_id, output_root=normalizePath(root, winslash='/'), coordinator=coordinator, coordinator_pid=coordinator$pid, runner_path=wrapper_runner)",
    "saveRDS(plan, paths$plan, version=3L)",
    "environment <- runner_env$rdy002_child_environment(c(OPENBLAS_NUM_THREADS='1', OMP_NUM_THREADS='1', MKL_NUM_THREADS='1', VECLIB_MAXIMUM_THREADS='1', BLIS_NUM_THREADS='1'))",
    "rscript <- file.path(R.home('bin'), 'Rscript')",
    "watchdog <- processx::process$new(rscript, c('--vanilla', wrapper_runner, 'watchdog', normalizePath(root,winslash='/'), run_id, cell_id), stdout=paths$watchdog_stdout, stderr=paths$watchdog_stderr, env=environment, cleanup=FALSE, cleanup_tree=FALSE, supervise=FALSE)",
    "deadline <- Sys.time()+10; while (!file.exists(paths$ready) && watchdog$is_alive() && Sys.time()<deadline) Sys.sleep(0.02)",
    "if (!file.exists(paths$ready)) stop(paste('watchdog failed to become ready; exit=', watchdog$get_exit_status(), '; stderr=', paste(readLines(paths$watchdog_stderr, warn=FALSE), collapse=' | ')))",
    "runner_env$rdy002_watchdog_identity_to_journal(root, cell_id, readRDS(paths$ready)$watchdog)",
    "worker_args <- c('--vanilla', wrapper_runner, 'worker', normalizePath(root,winslash='/'), run_id, cell_id)",
    "request_environment <- environment; request <- list(schema='RDY-002-cell-launch-1', run_id=run_id, cell_id=cell_id, output_root=normalizePath(root,winslash='/'), command=normalizePath(rscript,winslash='/',mustWork=TRUE), args=worker_args, runner_path=wrapper_runner, environment=request_environment, environment_sha256=runner_env$rdy002_sha256_object(as.list(request_environment)), created_unix=as.numeric(Sys.time()))",
    "runner_env$rdy002_save_atomic(request, paths$request, overwrite=FALSE)",
    "deadline <- Sys.time()+10; repeat { if (file.exists(paths$child)) break; if (!watchdog$is_alive() || Sys.time()>deadline) stop('watchdog/worker did not publish production-shaped worker identity'); Sys.sleep(0.02) }",
    "child <- readRDS(paths$child); runner_env$rdy002_child_identity_to_journal(root, cell_id, child); runner_env$rdy002_child_command_to_journal(root, cell_id, rscript, worker_args, child, request_environment); runner_env$rdy002_write_release(root, run_id, cell_id, child, request_environment)",
    "deadline <- Sys.time()+10; while (!file.exists(file.path(base,'descendant.rds')) && Sys.time()<deadline) Sys.sleep(0.02); if (!file.exists(file.path(base,'descendant.rds'))) stop('dummy descendant did not start after durable release')",
    "descendant <- readRDS(file.path(base,'descendant.rds'))",
    "watchdog_identity <- readRDS(paths$ready)$watchdog",
    "runner_env$rdy002_save_atomic(list(root=root,run_id=run_id,cell_id=cell_id,coordinator=coordinator,watchdog=watchdog_identity,child=child,descendant=descendant,paths=paths), file.path(base,'metadata.rds'), overwrite=FALSE)",
    "repeat Sys.sleep(0.05)"
  )
  writeLines(code, coordinator_script, useBytes = TRUE)
  rscript <- file.path(R.home("bin"), "Rscript")
  # Keep the watchdog's files available after a coordinator or probe-parent failure.
  preserve_probe <- TRUE
  coordinator <- tryCatch(processx::process$new(rscript,
    c("--vanilla", coordinator_script, base, normalizePath(runner, winslash = "/", mustWork = TRUE), wrapper_runner), stdout = file.path(base, "coordinator.stdout"),
    stderr = file.path(base, "coordinator.stderr"), cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE),
    error = function(error) error)
  if (inherits(coordinator, "error")) return(list(status = "blocked_process_inspection", reason = conditionMessage(coordinator),
    parent_exited = FALSE, owned_root_stopped = FALSE, owned_descendants_stopped = FALSE,
    unrelated_process_alive = NA, native_fits = 0L, probe_root = base))
  unrelated <- tryCatch(processx::process$new(Sys.which("sleep"), "30", stdout = "", stderr = "",
    cleanup = FALSE, cleanup_tree = FALSE, supervise = FALSE), error = function(error) error)
  if (inherits(unrelated, "error")) return(list(status = "blocked_process_inspection", reason = conditionMessage(unrelated),
    parent_exited = FALSE, owned_root_stopped = FALSE, owned_descendants_stopped = FALSE,
    unrelated_process_alive = NA, native_fits = 0L, probe_root = base))
  on.exit(if (unrelated$is_alive()) unrelated$kill(), add = TRUE)
  deadline <- Sys.time() + 15
  while (!file.exists(metadata_path) && coordinator$is_alive() && Sys.time() < deadline) {
    coordinator$poll_io(0L)
    Sys.sleep(0.03)
  }
  if (!file.exists(metadata_path)) {
    if (coordinator$is_alive()) coordinator$kill()
    log_paths <- c(file.path(base, "coordinator.stdout"), file.path(base, "coordinator.stderr"),
      file.path(base, "run", "watchdogs", paste0(cell_id, ".watchdog.stdout.log")),
      file.path(base, "run", "watchdogs", paste0(cell_id, ".watchdog.stderr.log")),
      file.path(base, "run", "watchdogs", paste0(cell_id, ".stdout.log")),
      file.path(base, "run", "watchdogs", paste0(cell_id, ".stderr.log")))
    log <- paste(unlist(lapply(log_paths[file.exists(log_paths)], readLines, warn = FALSE)), collapse = "\n")
    return(list(status = "blocked_process_inspection", reason = paste("watchdog probe setup failed:", log),
      parent_exited = !coordinator$is_alive(), owned_root_stopped = FALSE,
      owned_descendants_stopped = FALSE, unrelated_process_alive = unrelated$is_alive(), native_fits = 0L,
      probe_root = base))
  }
  metadata <- readRDS(metadata_path)
  coordinator_identity <- metadata$coordinator
  watchdog_identity <- metadata$watchdog
  root_identity <- metadata$child
  descendant_identity <- metadata$descendant
  root_pid <- as.integer(root_identity$pid)
  descendant_pid <- as.integer(descendant_identity$pid)
  ancestry <- tryCatch({
    coordinator_children <- vapply(ps::ps_children(ps::ps_handle(coordinator$get_pid()), recursive = TRUE), ps::ps_pid, integer(1L))
    watchdog_identity$pid %in% coordinator_children &&
      identical(as.integer(watchdog_identity$process_group_id), as.integer(watchdog_identity$pid)) &&
      identical(as.integer(root_identity$process_group_id), as.integer(watchdog_identity$process_group_id)) &&
      identical(as.integer(descendant_identity$process_group_id), as.integer(watchdog_identity$process_group_id))
  }, error = function(error) FALSE)
  tryCatch(coordinator$kill(), error = function(error) NULL)
  coordinator$wait(5000)
  receipt_path <- metadata$paths$receipt
  cleanup_deadline <- Sys.time() + 30
  while (!file.exists(receipt_path) && Sys.time() < cleanup_deadline) Sys.sleep(0.03)
  receipt <- if (file.exists(receipt_path)) tryCatch(readRDS(receipt_path), error = function(error) NULL) else NULL
  watcher_stopped <- tryCatch(rdy002_pid_absent_conservative(watchdog_identity$pid), error = function(error) FALSE)
  root_stopped <- !rdy002_process_running(root_identity$pid, root_identity$create_time)
  descendant_stopped <- !rdy002_process_running(descendant_identity$pid, descendant_identity$create_time)
  parent_exited <- !coordinator$is_alive() && !rdy002_process_running(coordinator_identity$pid, coordinator_identity$create_time)
  unrelated_alive <- unrelated$is_alive()
  qualified <- ancestry && parent_exited && watcher_stopped && root_stopped && descendant_stopped && unrelated_alive &&
    !is.null(receipt) && identical(receipt$status, "parent_lost_cleanup_verified") && identical(receipt$native_fits, 0L)
  if (!watcher_stopped && Sys.time() < cleanup_deadline) {
    repeat {
      watcher_stopped <- tryCatch(rdy002_pid_absent_conservative(watchdog_identity$pid), error = function(error) FALSE)
      if (watcher_stopped || Sys.time() >= cleanup_deadline) break
      Sys.sleep(0.05)
    }
  }
  qualified <- ancestry && parent_exited && watcher_stopped && root_stopped && descendant_stopped && unrelated_alive &&
    !is.null(receipt) && identical(receipt$status, "parent_lost_cleanup_verified") && identical(receipt$native_fits, 0L)
  cleanup_verified <- root_stopped && descendant_stopped
  if (!cleanup_verified) {
    cleanup <- tryCatch(rdy002_stop_saved_process_tree(root_identity, list(descendant_identity),
      expected_run_id = root_identity$run_id, expected_cell_id = root_identity$cell_id,
      qualified_parent_death = TRUE), error = function(error) error)
    cleanup_verified <- !inherits(cleanup, "error") &&
      !rdy002_process_running(root_identity$pid, root_identity$create_time) &&
      !rdy002_process_running(descendant_identity$pid, descendant_identity$create_time)
  }
  preserve_probe <- !qualified
  list(status = if (qualified) "qualified" else "blocked_process_inspection",
       reason = if (qualified) NULL else if (is.null(receipt)) "watchdog did not write a parent-death cleanup receipt" else receipt$reason %||% receipt$status,
       parent_exited = parent_exited, watchdog_exited = watcher_stopped,
       watchdog_receipt_status = receipt$status %||% NULL,
       owned_root_stopped = root_stopped, owned_descendants_stopped = descendant_stopped,
       ancestry_verified = ancestry, probe_cleanup_verified = cleanup_verified,
       unrelated_process_alive = unrelated_alive, native_fits = 0L,
       probe_root = if (preserve_probe) base else NULL)
}

rdy002_run_no_fit_refusals <- function() {
  sample_ids <- sprintf("unit_%03d", seq_len(64L))
  features <- list(alpha = sprintf("alpha_f%02d", 1:20), beta = sprintf("beta_f%02d", 1:20))
  context <- function(split_hash) list(
    sample_ids = sample_ids, feature_keys = features,
    preparation_context_id = "rdy002-predictive-no-fit",
    representation_id = "fold_prepared", split_plan_sha256 = split_hash
  )
  controls <- lapply(c("null", "weak_signal", "strong_signal", "adversarial"), function(name) {
    hash_a <- paste(rep("a", 64L), collapse = "")
    hash_b <- paste(rep("b", 64L), collapse = "")
    list(control = name,
         candidate = list(method = "mixomics_diablo", status = "not_run", artifact_ref = NULL,
                          metrics = NULL, reason = "no-fit context refusal check",
                          match_context = context(hash_a)),
         baseline = list(method = "matched_concat_plsda", status = "not_run", artifact_ref = NULL,
                         metrics = NULL, reason = "no-fit context refusal check",
                         match_context = context(if (identical(name, "null")) hash_b else hash_a)))
  })
  split_error <- tryCatch({ triomics_c06_evaluation_evidence(controls); NULL }, error = identity)
  if (is.null(split_error) || !inherits(split_error, "triomics_error") ||
      !identical(split_error$code, "C_EVAL_CONTEXT_MISMATCH")) rdy002_abort("C-06 split-hash refusal did not return the expected typed error.")
  dataset <- rdy002_generate_dataset(51001L)
  all_missing <- matrix(NA_real_, 20L, 64L,
                        dimnames = list(dataset$feature_ids$alpha, dataset$unit_ids))
  observed <- dataset$regimes$strong_signal$beta
  resolved <- list(
    study_id = "rdy002-no-fit", analysis_id = "rdy002-no-fit",
    preparation_context_id = "rdy002-descriptive-no-fit", representation_id = "fold_prepared",
    unit_ids = dataset$unit_ids,
    blocks = list(
      alpha = list(block_id = "alpha", study_id = "rdy002-no-fit", preparation_context_id = "rdy002-descriptive-no-fit",
                   representation_id = "fold_prepared", assay = all_missing,
                   sample_ids = dataset$unit_ids, feature_keys = rownames(all_missing)),
      beta = list(block_id = "beta", study_id = "rdy002-no-fit", preparation_context_id = "rdy002-descriptive-no-fit",
                  representation_id = "fold_prepared", assay = observed,
                  sample_ids = dataset$unit_ids, feature_keys = rownames(observed))
    )
  )
  mofa_error <- tryCatch(triomics_mofa_validate(
    resolved, list(method = "mofa2", block_ids = c("alpha", "beta"), n_components = 1L)
  ), error = identity)
  if (is.null(mofa_error) || !inherits(mofa_error, "triomics_error") ||
      !identical(mofa_error$code, "C_NA_CAPABILITY")) rdy002_abort("MOFA all-missing refusal did not return C_NA_CAPABILITY.")
  list(split_context = list(code = split_error$code, message = conditionMessage(split_error)),
       mofa_all_missing_feature = list(code = mofa_error$code, message = conditionMessage(mofa_error)),
       native_fits = 0L)
}

rdy002_noop_operations <- function() {
  lapply(c("validate", "filter", "derive", "transform", "normalise", "impute"), function(stage) {
    list(stage = stage, method = "none")
  })
}

rdy002_feature_rows <- function(study_id, block_id, keys) {
  n <- length(keys)
  data.frame(
    study_id = rep(study_id, n), block_id = rep(block_id, n), feature_key = keys,
    original_id = keys, id_namespace = rep("synthetic", n), source_id = rep(block_id, n),
    source_row = as.character(seq_len(n)), measured_or_derived = rep("measured", n),
    quantity = rep("intensity", n), scale = rep("linear", n),
    units = rep("synthetic_arbitrary_units", n), structural_resolution = rep("unknown", n),
    alias_refs = rep("", n), parent_refs = rep("", n), annotation_route = rep("none", n),
    stringsAsFactors = FALSE
  )
}

rdy002_make_study <- function(dataset, regime, root, mutation = NULL, mode = "continuous") {
  blocks <- dataset$regimes[[regime]]
  if (!mode %in% c("continuous", "categorical")) rdy002_abort("Study response mode must be frozen continuous or categorical.")
  outcome <- if (identical(mode, "continuous")) dataset$y else dataset$class
  registry <- data.frame(
    sample_id = dataset$unit_ids, subject_id = dataset$subject_ids,
    outcome = outcome, sample_role = rep("undeclared", length(dataset$unit_ids)),
    stringsAsFactors = FALSE
  )
  if (!is.null(mutation)) {
    ids <- mutation$test_unit_ids
    for (block_id in names(blocks)) blocks[[block_id]][, ids] <- blocks[[block_id]][, ids, drop = FALSE] + 10
    outcome_rows <- match(ids, registry$sample_id)
    if (identical(mode, "continuous")) {
      registry$outcome[outcome_rows] <- registry$outcome[outcome_rows] + 100
    } else {
      flipped <- ifelse(as.character(registry$outcome[outcome_rows]) == "control", "case", "control")
      registry$outcome <- factor(as.character(registry$outcome), levels = c("control", "case"))
      registry$outcome[outcome_rows] <- flipped
    }
  }
  masks <- lapply(blocks, function(x) {
    mask <- matrix("known_observed", nrow(x), ncol(x), dimnames = dimnames(x))
    mask[is.na(x)] <- "known_missing"
    mask
  })
  study_id <- sprintf("rdy002-synthetic-%d", dataset$seed)
  raw <- list(
    study_id = study_id, sample_registry = registry,
    feature_registry = do.call(rbind, lapply(names(blocks), function(id) rdy002_feature_rows(study_id, id, rownames(blocks[[id]])))),
    sample_maps = stats::setNames(lapply(names(blocks), function(id) {
      data.frame(block_id = id, assay_column = dataset$unit_ids, sample_id = dataset$unit_ids,
                 source_column = dataset$unit_ids, stringsAsFactors = FALSE)
    }), names(blocks)),
    assays = blocks, original_masks = masks,
    availability = do.call(rbind, lapply(names(blocks), function(id) data.frame(
      study_id = study_id, block_id = id, sample_id = dataset$unit_ids,
      presence = "present", cell_imputation_eligible = TRUE, stringsAsFactors = FALSE
    ))),
    source_manifests = list(), selection = data.frame(), column_accounting = data.frame(),
    clinical_observations = list(),
    upstream_steps = stats::setNames(replicate(length(blocks), character(), simplify = FALSE), names(blocks))
  )
  triomics_reset_profiles()
  triomics_register_profile("baseline", triomics_baseline_profile())
  study <- triomics_assemble_study(raw, alignment = "strict")
  list(study = study, blocks = blocks, study_id = study_id,
       outcome = registry$outcome, outcome_hash = rdy002_sha256_object(registry$outcome),
       matrix_hashes = lapply(blocks, rdy002_sha256_object))
}

rdy002_analysis_spec <- function(dataset, study_id, mode, root) {
  outcome <- if (identical(mode, "continuous")) {
    list(column = "outcome", type = "continuous")
  } else list(column = "outcome", type = "categorical", levels = c("control", "case"))
  context <- sprintf("rdy002-predictive-%d-%s", dataset$seed, mode)
  descriptive_context <- sprintf("rdy002-descriptive-%d-%s", dataset$seed, mode)
  block_specs <- lapply(c("alpha", "beta"), function(block_id) {
    list(block_id = block_id, profile_id = "baseline", operations = rdy002_noop_operations())
  })
  list(
    study_id = study_id,
    analysis_id = sprintf("rdy002-%d-%s", dataset$seed, mode),
    outcome = outcome,
    predictive_spec = list(preparation_context_id = context, seed = 44001L,
                           state_dir = file.path(root, "states", as.character(dataset$seed)),
                           blocks = block_specs),
    descriptive_spec = list(preparation_context_id = descriptive_context,
                            training_unit_ids = dataset$unit_ids, seed = 44001L,
                            state_dir = file.path(root, "descriptive-states", as.character(dataset$seed)),
                            blocks = block_specs)
  )
}

rdy002_resolved_full <- function(dataset, study_id, regime, outcome = NULL) {
  blocks <- dataset$regimes[[regime]]
  structure(list(
    study_id = study_id, analysis_id = sprintf("rdy002-%d-exploratory", dataset$seed),
    preparation_context_id = sprintf("rdy002-descriptive-%d", dataset$seed),
    representation_id = "fold_prepared", unit_ids = dataset$unit_ids, outcome = outcome,
    blocks = stats::setNames(lapply(names(blocks), function(block_id) list(
      block_id = block_id, study_id = study_id,
      preparation_context_id = sprintf("rdy002-descriptive-%d", dataset$seed),
      representation_id = "fold_prepared", assay = blocks[[block_id]],
      sample_ids = colnames(blocks[[block_id]]), feature_keys = rownames(blocks[[block_id]])
    )), names(blocks))
  ), class = "ResolvedAnalysis")
}

rdy002_predictive_integration_spec <- function(protocol, mode, method) {
  section <- protocol$predictive[[mode]]
  candidate_route <- identical(method, as.character(section$candidate_method))
  spec <- list(method = method, block_ids = c("alpha", "beta"), scale_features = TRUE,
               max_fits = as.integer(protocol$predictive$max_fits_per_evaluation))
  if (identical(mode, "continuous")) {
    candidates <- if (candidate_route) section$candidate_params$candidates else section$baseline_candidates
    spec$candidates <- lapply(candidates, function(item) {
      row <- list(id = as.character(item$id), ncomp = as.integer(item$ncomp))
      if (!is.null(item$keepX)) row$keepX <- lapply(item$keepX, function(x) as.integer(unlist(x, use.names = FALSE)))
      row
    })
    if (candidate_route) {
      spec$block_scaling <- as.character(section$candidate_params$block_scaling)
      spec$mode <- as.character(section$candidate_params$mode)
      spec$response_block <- as.character(section$candidate_params$response_block)
      spec$keepY <- as.integer(section$candidate_params$keepY)
      spec$prediction_rule <- as.character(section$candidate_params$prediction_rule)
      spec$score_definition <- as.character(section$candidate_params$score_definition)
      design <- as.matrix(do.call(rbind, lapply(section$candidate_params$design, unlist)))
      dimnames(design) <- list(unlist(section$candidate_params$design_order), unlist(section$candidate_params$design_order))
      spec$design <- design
    }
  } else {
    candidates <- if (candidate_route) section$candidate_params$candidates else section$baseline_candidates
    spec$candidates <- lapply(candidates, function(item) {
      row <- list(id = as.character(item$id), ncomp = as.integer(item$ncomp))
      if (!is.null(item$keepX)) row$keepX <- lapply(item$keepX, function(x) as.integer(unlist(x, use.names = FALSE)))
      row
    })
    spec$prediction_rule <- as.character(section$common$prediction_rule)
    if (candidate_route) {
      spec$score_definition <- as.character(section$candidate_params$score_definition)
      spec$na_capability <- as.character(section$candidate_params$na_capability)
      spec$tuning_grid_ref <- as.character(section$candidate_params$tuning_grid_ref)
      design <- as.matrix(do.call(rbind, lapply(section$candidate_params$design_matrix, unlist)))
      dimnames(design) <- list(c("alpha", "beta"), c("alpha", "beta"))
      spec$design_matrix <- design
    }
  }
  spec
}

rdy002_preflight_adapter <- function(protocol, dataset, regime, mode, method) {
  study <- rdy002_make_study(dataset, regime, tempdir())
  resolved <- rdy002_resolved_full(dataset, study$study_id, regime,
                                    if (identical(mode, "continuous")) dataset$y else dataset$class)
  spec <- rdy002_predictive_integration_spec(protocol, mode, method)
  adapter <- triomics_integration_backend(method)
  for (candidate in spec$candidates) {
    params <- triomics_evaluation_candidate_params(spec, candidate,
      if (identical(mode, "categorical")) c("control", "case") else NULL)
    params$task_mode <- mode
    adapter$validate(resolved, params)
  }
  list(method = method, candidate_ids = vapply(spec$candidates, `[[`, character(1), "id"),
       resolved_hash = rdy002_sha256_object(resolved), spec_hash = rdy002_sha256_object(spec))
}

rdy002_evaluation_request <- function(job) {
  dataset <- readRDS(job$dataset_path)
  splits <- readRDS(job$split_path)
  lane <- job$cell$lane
  mode <- lane
  study_record <- rdy002_make_study(dataset, job$cell$regime, job$root,
                                    mutation = job$mutation, mode = mode)
  analysis <- rdy002_analysis_spec(dataset, study_record$study_id, mode, job$root)
  method <- as.character(job$cell$method)
  analysis$predictive_spec$state_dir <- file.path(job$root, "states", as.character(dataset$seed),
    job$cell$regime, mode, method)
  analysis$descriptive_spec$state_dir <- file.path(job$root, "descriptive-states", as.character(dataset$seed),
    job$cell$regime, mode, method)
  dir.create(analysis$predictive_spec$state_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(analysis$descriptive_spec$state_dir, recursive = TRUE, showWarnings = FALSE)
  integration <- rdy002_predictive_integration_spec(job$protocol, mode, method)
  list(dataset = dataset, study_record = study_record, analysis = analysis,
       integration = integration, split_plan = splits, mode = mode)
}

rdy002_native_fit_marker_path <- function(root, cell_id) {
  file.path(root, "receipts", "native-fit-entry", paste0(cell_id, ".rds"))
}

rdy002_native_fit_invocation_path <- function(root, cell_id) {
  file.path(root, "receipts", "adapter-invocation", paste0(cell_id, ".rds"))
}

rdy002_native_fit_terminal_path <- function(root, cell_id) {
  file.path(root, "receipts", "native-fit-terminal", paste0(cell_id, ".rds"))
}

rdy002_native_fit_entry_count <- function(root, run_id, cell_id, identity_or_journal = NULL) {
  journal <- if (is.list(identity_or_journal) && !is.null(identity_or_journal$cells)) {
    identity_or_journal
  } else rdy002_read_journal(root)
  index <- match(as.character(cell_id), journal$cells$cell_id)
  if (is.na(index)) return(NA_integer_)
  marker_path <- rdy002_native_fit_marker_path(root, cell_id)
  invocation_path <- rdy002_native_fit_invocation_path(root, cell_id)
  terminal_path <- rdy002_native_fit_terminal_path(root, cell_id)
  expected_method <- as.character(journal$cells$method[[index]])
  if (!file.exists(rdy002_release_path(root, cell_id))) {
    if (!file.exists(marker_path) && !file.exists(invocation_path) && !file.exists(terminal_path)) return(0L)
    return(NA_integer_)
  }
  payload_hash <- journal$payload_hashes[[index]]
  if (!is.character(payload_hash) || length(payload_hash) != 1L ||
      !grepl("^[0-9a-f]{64}$", payload_hash)) return(NA_integer_)
  saved_identity <- journal$child_identities[[index]]
  expected_identity <- if (is.list(identity_or_journal) && !is.null(identity_or_journal$pid)) {
    identity_or_journal
  } else saved_identity
  identity_matches <- function(candidate) {
    is.list(candidate) && is.list(saved_identity) &&
      identical(as.character(candidate$run_id), as.character(run_id)) &&
      identical(as.character(candidate$cell_id), as.character(cell_id)) &&
      identical(as.integer(candidate$pid), as.integer(saved_identity$pid)) &&
      rdy002_same_creation_time(candidate$create_time, saved_identity$create_time) &&
      identical(as.integer(candidate$process_group_id), as.integer(saved_identity$process_group_id)) &&
      identical(as.character(candidate$executable), as.character(saved_identity$executable)) &&
      identical(as.character(candidate$command_line), as.character(saved_identity$command_line))
  }
  if (!is.null(expected_identity) && !identity_matches(expected_identity)) return(NA_integer_)
  if (file.exists(marker_path)) {
    marker <- tryCatch(readRDS(marker_path), error = function(error) NULL)
    common_match <- is.list(marker) && identical(marker$run_id, as.character(run_id)) &&
      identical(marker$cell_id, as.character(cell_id)) &&
      identical(marker$payload_sha256, payload_hash) &&
      identical(marker$method, expected_method) &&
      identical(marker$entry, TRUE) &&
      identical(marker$evidence_basis, "adapter_fit_returned") &&
      identical(as.integer(marker$actual_native_fits), 1L) &&
      identity_matches(marker$worker_identity)
    version_two_match <- isTRUE(common_match) &&
      identical(marker$schema, "RDY-002-native-fit-entry-2")
    invocation <- if (file.exists(invocation_path)) {
      tryCatch(readRDS(invocation_path), error = function(error) NULL)
    } else NULL
    invocation_matches <- is.list(invocation) &&
      identical(invocation$schema, "RDY-002-adapter-invocation-1") &&
      identical(invocation$invocation, TRUE) &&
      identical(invocation$run_id, as.character(run_id)) &&
      identical(invocation$cell_id, as.character(cell_id)) &&
      identical(invocation$payload_sha256, payload_hash) &&
      identical(invocation$method, expected_method) &&
      identity_matches(invocation$worker_identity)
    version_three_match <- isTRUE(common_match) &&
      identical(marker$schema, "RDY-002-native-fit-entry-3") &&
      identical(marker$fit_returned, TRUE) &&
      is.character(marker$fit_class) && length(marker$fit_class) > 0L &&
      isTRUE(invocation_matches) &&
      identical(marker$invocation_sha256, rdy002_sha256_object(invocation))
    if (!version_two_match && !version_three_match) return(NA_integer_)
    return(1L)
  }
  if (file.exists(invocation_path)) {
    invocation <- tryCatch(readRDS(invocation_path), error = function(error) NULL)
    if (is.null(invocation) || !identical(invocation$schema, "RDY-002-adapter-invocation-1") ||
        !identical(invocation$invocation, TRUE) ||
        !identical(invocation$run_id, as.character(run_id)) ||
        !identical(invocation$cell_id, as.character(cell_id)) ||
        !identical(invocation$payload_sha256, payload_hash) ||
        !identical(invocation$method, expected_method) ||
        !identity_matches(invocation$worker_identity)) return(NA_integer_)
    return(NA_integer_)
  }
  if (file.exists(terminal_path)) {
    terminal <- tryCatch(readRDS(terminal_path), error = function(error) NULL)
    if (is.null(terminal) || !identical(terminal$run_id, as.character(run_id)) ||
        !identical(terminal$cell_id, as.character(cell_id)) ||
        !identical(terminal$payload_sha256, payload_hash) ||
        !identity_matches(terminal$worker_identity) ||
        !identical(as.integer(terminal$entry_count), 0L) ||
        !identical(terminal$terminal, TRUE)) return(NA_integer_)
    return(0L)
  }
  NA_integer_
}

rdy002_native_fit_job_binding <- function(job) {
  root <- normalizePath(job$root, winslash = "/", mustWork = TRUE)
  run_id <- as.character(job$run_id)
  cell_id <- as.character(job$cell$cell_id)
  method <- as.character(job$cell$method)
  if (length(run_id) != 1L || length(cell_id) != 1L ||
      !method %in% c("concat_pca", "mofa2")) {
    rdy002_abort("Native fit entry must identify one frozen PCA or MOFA cell.")
  }
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
  if (is.na(index) || !identical(journal$run_id, run_id) ||
      !identical(journal$cells$status[[index]], "reserved") || !file.exists(payload_path)) {
    rdy002_abort("Native fit entry is not bound to a durable reserved cell and payload.")
  }
  payload_sha256 <- journal$payload_hashes[[index]]
  if (!is.character(payload_sha256) || length(payload_sha256) != 1L ||
      !identical(rdy002_sha256_file(payload_path), payload_sha256)) {
    rdy002_abort("Native fit entry payload hash does not match the durable journal.")
  }
  worker_identity <- rdy002_current_process_identity(run_id, cell_id)
  worker_identity$output_root <- root
  saved_identity <- journal$child_identities[[index]]
  if (is.null(saved_identity) ||
      !identical(as.integer(worker_identity$pid), as.integer(saved_identity$pid)) ||
      !rdy002_same_creation_time(worker_identity$create_time, saved_identity$create_time) ||
      !identical(as.integer(worker_identity$process_group_id), as.integer(saved_identity$process_group_id)) ||
      !identical(worker_identity$executable, saved_identity$executable) ||
      !identical(worker_identity$command_line, saved_identity$command_line)) {
    rdy002_abort("Native fit entry worker identity differs from the durable child identity.")
  }
  release <- tryCatch(jsonlite::fromJSON(rdy002_release_path(root, cell_id), simplifyVector = FALSE),
                      error = function(error) NULL)
  if (is.null(release) || !identical(as.character(release$run_id), run_id) ||
      !identical(as.character(release$cell_id), cell_id) ||
      !identical(as.integer(release$pid), as.integer(worker_identity$pid)) ||
      !rdy002_same_creation_time(as.numeric(release$create_time), worker_identity$create_time)) {
    rdy002_abort("Adapter evidence has no matching durable worker release.")
  }
  list(root = root, run_id = run_id, cell_id = cell_id, method = method,
       payload_sha256 = payload_sha256, worker_identity = worker_identity)
}

rdy002_record_adapter_invocation <- function(job) {
  binding <- rdy002_native_fit_job_binding(job)
  path <- rdy002_native_fit_invocation_path(binding$root, binding$cell_id)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  rdy002_save_atomic(list(schema = "RDY-002-adapter-invocation-1", invocation = TRUE,
    run_id = binding$run_id, cell_id = binding$cell_id, method = binding$method,
    payload_sha256 = binding$payload_sha256, worker_identity = binding$worker_identity,
    invoked_unix = as.numeric(Sys.time()), native_entry = "unknown"), path, overwrite = FALSE)
  invisible(path)
}

rdy002_record_native_fit_entry <- function(job, fit) {
  if (missing(fit) || is.null(fit)) rdy002_abort("Native-fit entry evidence requires a returned fitted object.")
  binding <- rdy002_native_fit_job_binding(job)
  invocation_path <- rdy002_native_fit_invocation_path(binding$root, binding$cell_id)
  invocation <- tryCatch(readRDS(invocation_path), error = function(error) NULL)
  if (is.null(invocation) || !identical(invocation$schema, "RDY-002-adapter-invocation-1") ||
      !identical(invocation$invocation, TRUE) ||
      !identical(invocation$run_id, binding$run_id) ||
      !identical(invocation$cell_id, binding$cell_id) ||
      !identical(invocation$payload_sha256, binding$payload_sha256) ||
      !identical(as.integer(invocation$worker_identity$pid), as.integer(binding$worker_identity$pid)) ||
      !rdy002_same_creation_time(invocation$worker_identity$create_time, binding$worker_identity$create_time) ||
      !identical(as.integer(invocation$worker_identity$process_group_id), as.integer(binding$worker_identity$process_group_id)) ||
      !identical(invocation$worker_identity$executable, binding$worker_identity$executable) ||
      !identical(invocation$worker_identity$command_line, binding$worker_identity$command_line)) {
    rdy002_abort("Returned fitted object has no matching durable adapter-invocation receipt.")
  }
  marker_path <- rdy002_native_fit_marker_path(binding$root, binding$cell_id)
  dir.create(dirname(marker_path), recursive = TRUE, showWarnings = FALSE)
  rdy002_save_atomic(list(schema = "RDY-002-native-fit-entry-3", entry = TRUE,
    evidence_basis = "adapter_fit_returned", fit_returned = TRUE,
    invocation_sha256 = rdy002_sha256_object(invocation), run_id = binding$run_id,
    cell_id = binding$cell_id, method = binding$method,
    payload_sha256 = binding$payload_sha256, worker_identity = binding$worker_identity,
    entered_unix = as.numeric(Sys.time()), fit_class = as.character(class(fit)),
    actual_native_fits = 1L, native_fits = 1L), marker_path, overwrite = FALSE)
  invisible(marker_path)
}

rdy002_validate_exploratory_result <- function(result, dataset) {
  if (!inherits(result, "IntegrationResult")) {
    rdy002_abort("Exploratory adapter returned no actual IntegrationResult.")
  }
  scores <- result$scores
  score_ids <- if (is.matrix(scores) || is.data.frame(scores)) rownames(scores) else NULL
  if (is.null(score_ids) || anyDuplicated(score_ids) ||
      length(score_ids) != length(dataset$unit_ids) ||
      !setequal(as.character(score_ids), as.character(dataset$unit_ids)) ||
      ncol(scores) < 1L) {
    rdy002_abort("Returned IntegrationResult does not contain keyed fitted scores for the synthetic cohort.")
  }
  invisible(TRUE)
}

rdy002_record_native_fit_terminal <- function(root, run_id, cell_id, worker_identity) {
  journal <- rdy002_read_journal(root)
  index <- match(as.character(cell_id), journal$cells$cell_id)
  if (is.na(index)) rdy002_abort("Native fit terminal accounting has no journal cell.")
  payload_sha256 <- journal$payload_hashes[[index]]
  marker_path <- rdy002_native_fit_marker_path(root, cell_id)
  invocation_path <- rdy002_native_fit_invocation_path(root, cell_id)
  cell_type <- if ("cell_type" %in% names(journal$cells)) as.character(journal$cells$cell_type[[index]]) else NA_character_
  method <- if ("method" %in% names(journal$cells)) as.character(journal$cells$method[[index]]) else NA_character_
  exploratory_cell <- cell_type %in% c("pca", "mofa_primary", "mofa_secondary") ||
    method %in% c("concat_pca", "mofa2")
  payload_path <- file.path(root, "payloads", paste0(cell_id, ".rds"))
  explicit_no_fit <- file.exists(payload_path) && is.character(payload_sha256) &&
    length(payload_sha256) == 1L && identical(rdy002_sha256_file(payload_path), payload_sha256) &&
    isTRUE(tryCatch(readRDS(payload_path)$no_fit_refusal_probe, error = function(error) FALSE))
  count <- if (file.exists(marker_path)) {
    rdy002_native_fit_entry_count(root, run_id, cell_id, worker_identity)
  } else if (file.exists(invocation_path)) {
    NA_integer_
  } else if (exploratory_cell || explicit_no_fit) 0L else NA_integer_
  if (is.na(count)) return(NA_integer_)
  if (count == 0L && (exploratory_cell || explicit_no_fit)) {
    path <- rdy002_native_fit_terminal_path(root, cell_id)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    rdy002_save_atomic(list(schema = "RDY-002-native-fit-terminal-1", terminal = TRUE,
      run_id = as.character(run_id), cell_id = as.character(cell_id),
      payload_sha256 = payload_sha256, worker_identity = worker_identity,
      entry_count = 0L, entry_status = if (explicit_no_fit) "explicit_no_fit_refusal" else "no_adapter_invocation",
      actual_native_fits = 0L, finished_unix = as.numeric(Sys.time())), path, overwrite = FALSE)
  }
  count
}

rdy002_run_predictive <- function(job, evaluator = evaluate_pipeline) {
  request <- rdy002_evaluation_request(job)
  result <- evaluator(request$study_record$study, request$analysis,
                      request$integration, request$split_plan)
  if (!inherits(result, "EvaluationResult")) rdy002_abort("Registered evaluator returned no actual EvaluationResult.")
  pred <- result$predictions
  summary <- rdy002_summarise_predictions(
    pred, request$mode, planned_denominator = 64L,
    evaluation_uncertainty = result$uncertainty,
    levels = c("control", "case")
  )
  inner_complete <- all(vapply(result$outer_folds, function(fold) {
    length(fold$inner_results) == 4L &&
      all(vapply(fold$inner_results, function(item) identical(item$status, "complete"), logical(1)))
  }, logical(1)))
  summary$qualification_complete <- isTRUE(summary$qualification_complete && inner_complete)
  list(status = if (summary$qualification_complete) "complete" else "failed",
       reason = if (summary$qualification_complete) NULL else "incomplete_outer_or_inner_predictions",
       actual_fits = result$inspected_fit_count,
       actual_fit_count_basis = "evaluation_result_inspected_fit_count", evaluation_result = result,
       summary = summary, matrix_hashes = request$study_record$matrix_hashes,
       outcome_sha256 = request$study_record$outcome_hash,
       split_plan_hash = result$split_plan_hash,
       source_artifact_hash = rdy002_sha256_object(list(
         dataset = request$study_record$matrix_hashes, outcome = request$study_record$outcome_hash,
         split = request$split_plan$creation_hash,
         method = as.character(job$cell$method), result = result$predictions
       )))
}

rdy002_run_exploratory <- function(job) {
  dataset <- readRDS(job$dataset_path)
  study_id <- sprintf("rdy002-synthetic-%d", dataset$seed)
  resolved <- rdy002_resolved_full(dataset, study_id, job$cell$regime)
  method <- as.character(job$cell$method)
  adapter <- triomics_integration_backend(method)
  ncomp <- if (identical(job$cell$regime, "adversarial")) 2L else 1L
  if (identical(method, "concat_pca")) {
    params <- list(method = "concat_pca", block_ids = c("alpha", "beta"),
                   n_components = ncomp, scale_features = TRUE,
                   block_scaling = "none", selection = list(rule = "none"))
    adapter$validate(resolved, params)
    rdy002_record_adapter_invocation(job)
    fit <- adapter$fit(resolved, params)
    rdy002_record_native_fit_entry(job, fit)
    extracted <- adapter$extract(fit, list(study_id = study_id), params)
    result <- extracted$result
  } else {
    seed <- dataset$seed + if (identical(job$cell$cell_type, "mofa_primary")) 100000L else 200000L
    path <- file.path(job$root, "models", paste0(job$cell$cell_id, ".hdf5"))
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    params <- list(method = "mofa2", block_ids = c("alpha", "beta"), n_components = ncomp,
                   scale_features = TRUE, seed = seed, mofa_convergence = "medium",
                   mofa_seed_repeats = 1L,
                   mofa_training_options = list(maxiter = 1000L, stochastic = FALSE, gpu_mode = FALSE),
                   model_path = path)
    eligibility <- triomics_mofa_validate(resolved, params)
    model <- MOFA2::create_mofa(eligibility$data)
    options <- triomics_mofa_prepare_options(model, eligibility, params)
    expected_options <- readRDS(file.path(job$root, "preflight", "mofa-default-options.rds"))
    compare <- options
    compare$training$seed <- expected_options$options$training$seed
    compare$model$num_factors <- expected_options$options$model$num_factors
    if (!identical(compare, expected_options$options)) rdy002_abort("MOFA options changed after no-fit preflight; native call refused.")
    rdy002_record_adapter_invocation(job)
    fit <- adapter$fit(resolved, params)
    rdy002_record_native_fit_entry(job, fit)
    extracted <- adapter$extract(fit, list(study_id = study_id), params)
    result <- extracted$result
    saveRDS(fit, file.path(job$root, "models", paste0(job$cell$cell_id, "-native-state.rds")), version = 3L)
    convergence <- "unknown"
  }
  rdy002_validate_exploratory_result(result, dataset)
  scores <- result$scores[dataset$unit_ids, , drop = FALSE]
  diagnostics <- rdy002_factor_diagnostics(scores, dataset, job$cell$regime)
  correlation <- if (ncol(scores) >= 1L) rdy002_safe_correlation(scores[, 1L], dataset$z) else NA_real_
  list(status = "complete", actual_fits = 1L,
       actual_fit_count_basis = "adapter_fit_returned", integration_result = result,
       scores = scores, correlation_with_z = correlation, diagnostics = diagnostics,
       variance = result$variance, variance_definition = result$params$variance %||% result$params$variance_semantics,
       effective_params = result$params,
       convergence = if (identical(method, "mofa2")) convergence else "not_applicable",
       native_model_sha256 = if (identical(method, "mofa2")) fit$native_state$native_model_sha256 else NULL,
       model_path = if (identical(method, "mofa2")) path else NULL,
       save_reload = if (identical(method, "mofa2")) result$params$save_reload else NULL)
}

rdy002_execute_payload <- function(job) {
  if (isTRUE(job$no_fit_refusal_probe)) {
    refusals <- rdy002_run_no_fit_refusals()
    return(list(status = "complete", reason = NULL, native_fits = refusals$native_fits,
                actual_fits = as.integer(refusals$native_fits),
                actual_fit_count_basis = "explicit_no_fit_refusal",
                no_fit_refusals = refusals,
                runtime_environment = if (isTRUE(job$no_fit_runtime_probe)) {
                  current <- rdy002_child_environment()
                  current[intersect(names(current), c("R_LIBS_USER", "R_LIBS", "R_LIBS_SITE",
                    "TMPDIR", "TMP", "TEMP", "RETICULATE_PYTHON", "TRIOMICS_MOFA_PYTHON",
                    "OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS",
                    "VECLIB_MAXIMUM_THREADS", "BLIS_NUM_THREADS"))]
                } else NULL))
  }
  cell_type <- job$cell$cell_type
  if (cell_type %in% c("pca", "mofa_primary", "mofa_secondary")) return(rdy002_run_exploratory(job))
  if (grepl("mutation$", cell_type)) {
    original_path <- file.path(job$root, "results", paste0(job$original_cell_id, ".rds"))
    journal <- rdy002_read_journal(job$root)
    original_index <- match(job$original_cell_id, journal$cells$cell_id)
    if (is.na(original_index) || !identical(journal$cells$status[[original_index]], "complete") ||
        !file.exists(original_path)) {
      return(list(status = "unavailable", reason = "original_evaluation_not_qualified; mutation left unrun",
        actual_fits = 0L, actual_fit_count_basis = "mutation_skipped_before_evaluation"))
    }
    original_result <- readRDS(original_path)
    original <- original_result$evaluation_result
    if (!identical(original_result$status, "complete") ||
        !isTRUE(original_result$summary$qualification_complete) ||
        !inherits(original, "EvaluationResult")) {
      return(list(status = "unavailable", reason = "original_evaluation_not_qualified; mutation left unrun",
        actual_fits = 0L, actual_fit_count_basis = "mutation_skipped_before_evaluation"))
    }
    original_split <- readRDS(job$split_path)
    target_fold <- original_split$folds[[match("outer_01", vapply(original_split$folds, `[[`, character(1L), "fold_id"))]]
    mutated_job <- job
    mutated_job$mutation <- list(mode = job$cell$lane, test_unit_ids = target_fold$test_unit_ids)
    result <- rdy002_run_predictive(mutated_job)
    mutated <- result$evaluation_result
    left <- original$outer_folds[[target_fold$fold_id]]
    right <- mutated$outer_folds[[target_fold$fold_id]]
    left_state <- if (is.list(left$backend_fit$metadata)) left$backend_fit$metadata$state_hash else NULL
    right_state <- if (is.list(right$backend_fit$metadata)) right$backend_fit$metadata$state_hash else NULL
    left_prep <- left$preprocessing_state_hashes
    right_prep <- right$preprocessing_state_hashes
    has_real_hashes <- is.character(left_prep) && length(left_prep) > 0L &&
      all(vapply(left_prep, triomics_sha256_text, logical(1L))) &&
      is.character(right_prep) && length(right_prep) > 0L &&
      all(vapply(right_prep, triomics_sha256_text, logical(1L))) &&
      is.character(left_state) && length(left_state) == 1L && triomics_sha256_text(left_state) &&
      is.character(right_state) && length(right_state) == 1L && triomics_sha256_text(right_state) &&
      is.list(left$chosen_candidate) && is.character(left$chosen_candidate$id) && length(left$chosen_candidate$id) == 1L &&
      is.list(right$chosen_candidate) && is.character(right$chosen_candidate$id) && length(right$chosen_candidate$id) == 1L
    pass <- isTRUE(has_real_hashes) &&
      identical(left_prep, right_prep) &&
      identical(left$chosen_candidate$id, right$chosen_candidate$id) &&
      identical(left_state, right_state)
    result$mutation_check <- list(status = if (isTRUE(pass)) "pass" else "fail",
                                  outer_fold = target_fold$fold_id,
                                  original_split_sha256 = rdy002_sha256_file(job$split_path),
                                  original_matrix_sha256 = original_result$matrix_hashes,
                                  mutated_matrix_sha256 = result$matrix_hashes,
                                  original_outcome_sha256 = original_result$outcome_sha256,
                                  mutated_outcome_sha256 = result$outcome_sha256,
                                  state_hashes_available = isTRUE(has_real_hashes),
                                  training_state_hashes_match = isTRUE(has_real_hashes) && identical(left_prep, right_prep),
                                  chosen_candidate_match = isTRUE(has_real_hashes) && identical(left$chosen_candidate$id, right$chosen_candidate$id),
                                  model_state_hash_match = isTRUE(has_real_hashes) && identical(left_state, right_state))
    result$status <- if (isTRUE(pass) && identical(result$status, "complete")) "complete" else "failed"
    result$reason <- if (identical(result$status, "complete")) NULL else "mutation_check_failed_or_evaluation_incomplete"
    return(result)
  }
  rdy002_run_predictive(job)
}

rdy002_package_source_identity <- function(script_path = NULL) {
  revision <- tryCatch(triomics_source_revision(), error = function(error) "unavailable")
  if (!is.character(revision) || length(revision) != 1L ||
      !grepl("^(?:[0-9a-f]{40}|[0-9a-f]{64})$", revision)) {
    rdy002_abort("Package source revision is unavailable; execution cannot be bound to an immutable source.")
  }
  if (is.null(script_path)) script_path <- rdy002_runner_path()
  if (!nzchar(script_path) || !file.exists(script_path)) rdy002_abort("Runner source path is unavailable for hashing.")
  list(revision = revision, runner_sha256 = rdy002_sha256_file(script_path),
       source_sha256 = rdy002_sha256_object(list(revision = revision,
                                                runner = rdy002_sha256_file(script_path))))
}

rdy002_validate_output_root <- function(root) {
  if (!is.character(root) || length(root) != 1L || is.na(root) || !grepl("^/", root)) {
    rdy002_abort("An absolute output root on local APFS outside the checkout is required.")
  }
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  normalized <- normalizePath(root, winslash = "/", mustWork = TRUE)
  package_root <- tryCatch(normalizePath(getNamespaceInfo(asNamespace("triomics"), "path"), winslash = "/", mustWork = TRUE), error = function(error) "")
  if (nzchar(package_root) && startsWith(paste0(normalized, "/"), paste0(package_root, "/"))) {
    rdy002_abort("RDY-002 output root must remain outside the package checkout.")
  }
  system <- Sys.info()
  if (!identical(unname(system[["sysname"]]), "Darwin")) rdy002_abort("RDY-002 output root/runtime host is not the verified macOS APFS host.")
  diskutil <- Sys.which("diskutil")
  df <- Sys.which("df")
  if (!nzchar(diskutil) || !nzchar(df)) rdy002_abort("Cannot verify the output volume as local APFS; plan/preflight/execution is refused.")
  mount_info <- tryCatch(system2(df, c("-P", normalized), stdout = TRUE, stderr = TRUE),
                         error = function(error) character())
  if (length(mount_info) < 2L) rdy002_abort("Could not resolve the output root's mounted device.")
  fields <- strsplit(trimws(mount_info[[length(mount_info)]]), "[[:space:]]+", perl = TRUE)[[1L]]
  if (length(fields) < 6L) rdy002_abort("Could not parse the output root's mounted device.")
  mount_point <- paste(fields[6:length(fields)], collapse = " ")
  volume_info <- tryCatch(system2(diskutil, c("info", mount_point), stdout = TRUE, stderr = TRUE),
                          error = function(error) character())
  apfs <- any(grepl("File System Personality:[[:space:]]*APFS", volume_info, perl = TRUE))
  internal <- any(grepl("Device Location:[[:space:]]*Internal", volume_info, perl = TRUE))
  fixed <- any(grepl("Removable Media:[[:space:]]*Fixed", volume_info, perl = TRUE))
  if (!apfs || !internal || !fixed) rdy002_abort("Output root is not on a verified internal, fixed APFS volume.")
  normalized
}

rdy002_verify_inputs <- function(protocol, output_root) {
  manifest_path <- file.path(output_root, "input-manifest.json")
  plan_path <- file.path(output_root, "ordered-plan.rds")
  if (!file.exists(manifest_path) || !file.exists(plan_path)) rdy002_abort("RDY-002 input manifest or ordered plan is missing.")
  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = FALSE)
  if (!identical(manifest$protocol_sha256, attr(protocol, "rdy002_protocol_sha256")) ||
      !identical(manifest$markdown_sha256, attr(protocol, "rdy002_markdown_sha256")) ||
      !identical(manifest$ordered_plan_sha256, rdy002_sha256_file(plan_path))) {
    rdy002_abort("Input manifest protocol or ordered-plan hash changed.")
  }
  plan <- readRDS(plan_path)
  expected_plan <- rdy002_build_plan(protocol)
  if (!identical(plan, expected_plan)) rdy002_abort("Persisted ordered plan differs from the frozen protocol.")
  for (seed in 51001:51010) {
    key <- as.character(seed)
    record <- manifest$datasets[[key]]
    expected_dataset_path <- normalizePath(file.path(output_root, "datasets", paste0(seed, ".rds")),
                                            winslash = "/", mustWork = TRUE)
    dataset_path <- normalizePath(record$path, winslash = "/", mustWork = TRUE)
    if (!identical(dataset_path, expected_dataset_path) ||
        !identical(record$sha256, rdy002_sha256_file(dataset_path))) {
      rdy002_abort(paste("Synthetic dataset identity/hash changed for seed", seed))
    }
    dataset <- readRDS(dataset_path)
    scenario_hashes <- lapply(dataset$regimes, rdy002_sha256_object)
    if (!identical(dataset$seed, as.integer(seed)) ||
        !identical(scenario_hashes, dataset$scenario_hashes) ||
        !identical(unlist(record$scenario_hashes, use.names = TRUE), unlist(scenario_hashes, use.names = TRUE)) ||
        !identical(record$outcome_sha256, rdy002_sha256_object(list(y = dataset$y, class = dataset$class)))) {
      rdy002_abort(paste("Synthetic dataset content changed for seed", seed))
    }
    for (lane in c("continuous", "categorical")) {
      split_record <- manifest$split_plans[[key]][[lane]]
      split_path_expected <- normalizePath(file.path(output_root, "split-plans", sprintf("%d-%s.rds", seed, lane)),
                                           winslash = "/", mustWork = TRUE)
      split_path <- normalizePath(split_record$path, winslash = "/", mustWork = TRUE)
      if (!identical(split_path, split_path_expected) ||
          !identical(split_record$sha256, rdy002_sha256_file(split_path))) {
        rdy002_abort(paste("Split-plan identity/hash changed for seed", seed, lane))
      }
      split_plan <- readRDS(split_path)
      triomics_validate_split_plan(split_plan, TRUE)
      if (!identical(split_record$creation_hash, split_plan$creation_hash)) {
        rdy002_abort(paste("Split-plan creation hash changed for seed", seed, lane))
      }
    }
  }
  invisible(list(plan = plan, manifest = manifest))
}

rdy002_write_inputs <- function(protocol, output_root, lock_held = FALSE) {
  output_root <- rdy002_validate_output_root(output_root)
  if (!isTRUE(lock_held)) {
    writer_id <- paste0("plan-", Sys.getpid(), "-", format(Sys.time(), "%Y%m%d%H%M%OS6"))
    lock <- rdy002_lock(output_root, writer_id)
    on.exit(rdy002_unlock(lock, writer_id), add = TRUE)
  }
  manifest_path <- file.path(output_root, "input-manifest.json")
  plan_path <- file.path(output_root, "ordered-plan.rds")
  if (file.exists(manifest_path) || file.exists(plan_path)) {
    if (!file.exists(manifest_path) || !file.exists(plan_path)) rdy002_abort("Partial RDY-002 input evidence exists; refusing to replace it.")
    return(rdy002_verify_inputs(protocol, output_root)$plan)
  }
  plan <- rdy002_build_plan(protocol)
  dataset_dir <- file.path(output_root, "datasets")
  split_dir <- file.path(output_root, "split-plans")
  dir.create(dataset_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(split_dir, recursive = TRUE, showWarnings = FALSE)
  datasets <- stats::setNames(vector("list", 10L), as.character(51001:51010))
  splits <- list()
  for (seed in 51001:51010) {
    dataset <- rdy002_generate_dataset(seed)
    path <- file.path(dataset_dir, paste0(seed, ".rds"))
    rdy002_save_atomic(dataset, path, overwrite = FALSE)
    datasets[[as.character(seed)]] <- list(path = path, sha256 = rdy002_sha256_file(path),
      scenario_hashes = dataset$scenario_hashes,
      outcome_sha256 = rdy002_sha256_object(list(y = dataset$y, class = dataset$class)))
    splits[[as.character(seed)]] <- list()
    plans <- rdy002_make_split_plans(dataset)
    for (lane in names(plans)) {
      split_path <- file.path(split_dir, sprintf("%d-%s.rds", seed, lane))
      rdy002_save_atomic(plans[[lane]], split_path, overwrite = FALSE)
      splits[[as.character(seed)]][[lane]] <- list(path = split_path,
        sha256 = rdy002_sha256_file(split_path), creation_hash = plans[[lane]]$creation_hash)
    }
  }
  rdy002_save_atomic(plan, plan_path, overwrite = FALSE)
  rdy002_write_json_atomic(list(
    schema = "RDY-002-input-manifest-1", protocol_sha256 = attr(protocol, "rdy002_protocol_sha256"),
    markdown_sha256 = attr(protocol, "rdy002_markdown_sha256"), datasets = datasets, split_plans = splits,
    ordered_plan_sha256 = rdy002_sha256_file(file.path(output_root, "ordered-plan.rds")),
    planned_cells = nrow(plan$cells), reserved_fits = plan$total_reserved_fits
  ), manifest_path, overwrite = FALSE)
  rdy002_verify_inputs(protocol, output_root)
  plan
}

rdy002_preflight <- function(protocol, output_root, script_path = NULL, lock_held = FALSE) {
  output_root <- rdy002_validate_output_root(output_root)
  if (!isTRUE(lock_held)) {
    writer_id <- paste0("preflight-", Sys.getpid(), "-", format(Sys.time(), "%Y%m%d%H%M%OS6"))
    lock <- rdy002_lock(output_root, writer_id)
    on.exit(rdy002_unlock(lock, writer_id), add = TRUE)
  }
  runtime <- rdy002_runtime_snapshot()
  source <- rdy002_package_source_identity(script_path)
  runtime_hash <- rdy002_sha256_object(runtime)
  protocol_hash <- attr(protocol, "rdy002_protocol_sha256")
  identity <- list(output_root = output_root, protocol_sha256 = protocol_hash,
                   source_sha256 = source$source_sha256, runtime_sha256 = runtime_hash)
  existing <- file.path(output_root, "preflight", "identity.rds")
  report_path <- file.path(output_root, "preflight", "report.rds")
  if (file.exists(existing) || file.exists(report_path)) {
    if (!file.exists(existing) || !file.exists(report_path)) rdy002_abort("Partial preflight evidence exists; refusing to replace it.")
    rdy002_validate_resume_identity(readRDS(existing), identity)
    rdy002_verify_inputs(protocol, output_root)
    saved_report <- readRDS(report_path)
    if (!identical(saved_report$status, "preflight_passed_no_native_fits") ||
        !identical(saved_report$identity, identity)) rdy002_abort("Persisted preflight evidence does not match this runtime.")
    return(saved_report)
  }
  if (!file.exists(file.path(output_root, "input-manifest.json"))) {
    rdy002_write_inputs(protocol, output_root, lock_held = TRUE)
  }
  verified_inputs <- rdy002_verify_inputs(protocol, output_root)
  manifest <- verified_inputs$manifest
  preflight_dir <- file.path(output_root, "preflight")
  dir.create(preflight_dir, recursive = TRUE, showWarnings = FALSE)
  mofa_defaults_path <- file.path(preflight_dir, "mofa-default-options.rds")
  mofa_defaults <- NULL
  for (seed in 51001:51010) {
    dataset_record <- manifest$datasets[[as.character(seed)]]
    dataset <- readRDS(dataset_record$path)
    for (regime in names(dataset$regimes)) {
      for (mode in c("continuous", "categorical")) {
        section <- protocol$predictive[[mode]]
        for (method in c(as.character(section$candidate_method), as.character(section$baseline_method))) {
          check <- rdy002_preflight_adapter(protocol, dataset, regime, mode, method)
          check_path <- file.path(preflight_dir, sprintf("%d-%s-%s-%s.rds", seed, regime, mode, method))
          if (file.exists(check_path)) {
            if (!identical(readRDS(check_path), check)) rdy002_abort("A preflight adapter check changed; refusing to replace evidence.")
          } else rdy002_save_atomic(check, check_path, overwrite = FALSE)
        }
      }
      resolved <- rdy002_resolved_full(dataset, sprintf("rdy002-synthetic-%d", seed), regime)
      params <- list(method = "mofa2", block_ids = c("alpha", "beta"),
                     n_components = if (identical(regime, "adversarial")) 2L else 1L,
                     scale_features = TRUE, seed = seed + 100000L, mofa_convergence = "medium",
                     mofa_seed_repeats = 1L,
                     mofa_training_options = list(maxiter = 1000L, stochastic = FALSE, gpu_mode = FALSE))
      eligibility <- triomics_mofa_validate(resolved, params)
      model <- MOFA2::create_mofa(eligibility$data)
      options <- triomics_mofa_prepare_options(model, eligibility, params)
      if (is.null(mofa_defaults)) {
        mofa_defaults <- list(options = options,
          runtime = list(MOFA2 = as.character(utils::packageVersion("MOFA2")), mofapy2 = runtime$mofapy2),
          input = rdy002_sha256_object(eligibility$data))
        rdy002_save_atomic(mofa_defaults, mofa_defaults_path, overwrite = FALSE)
      } else {
        compare <- options
        compare$training$seed <- mofa_defaults$options$training$seed
        compare$model$num_factors <- mofa_defaults$options$model$num_factors
        if (!identical(compare, mofa_defaults$options)) rdy002_abort("Pinned MOFA defaults differ across preflighted scenarios.")
      }
    }
  }
  supervisor <- rdy002_probe_parent_death_cleanup()
  if (!identical(supervisor$status, "qualified") ||
      !all(unlist(supervisor[c("parent_exited", "owned_root_stopped", "owned_descendants_stopped", "unrelated_process_alive")])) ||
      supervisor$native_fits != 0L) rdy002_abort("Host process-supervision/cleanup probe failed; native execution is refused.")
  report <- list(schema = "RDY-002-preflight-1", identity = identity, source = source,
                 runtime = runtime, runtime_sha256 = runtime_hash,
                 protocol_sha256 = protocol_hash, supervisor = supervisor,
                 no_fit_refusals = rdy002_run_no_fit_refusals(), native_fits = 0L,
                 status = "preflight_passed_no_native_fits")
  rdy002_save_atomic(identity, existing, overwrite = FALSE)
  rdy002_save_atomic(report, report_path, overwrite = FALSE)
  report
}

rdy002_child_identity_to_journal <- function(root, cell_id, identity) {
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  if (is.na(index) || !identical(journal$cells$status[[index]], "reserved")) rdy002_abort("Cannot persist child identity before a durable reservation.")
  if (is.null(identity$output_root) ||
      !identical(normalizePath(identity$output_root, winslash = "/", mustWork = TRUE),
                 normalizePath(root, winslash = "/", mustWork = TRUE))) {
    rdy002_abort("Worker identity is not bound to this output root.")
  }
  rdy002_verify_process_command(ps::ps_handle(as.integer(identity$pid)), identity)
  journal$child_identities[[index]] <- identity
  journal$child_tree_identities[[index]] <- list()
  journal$cells$launch_started[[index]] <- TRUE
  rdy002_save_atomic(journal, rdy002_journal_path(root))
  invisible(TRUE)
}

rdy002_payload_hash_to_journal <- function(root, cell_id, payload_hash) {
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  if (is.na(index) || !identical(journal$cells$status[[index]], "reserved") ||
      !is.character(payload_hash) || length(payload_hash) != 1L || !grepl("^[0-9a-f]{64}$", payload_hash)) {
    rdy002_abort("Cannot bind payload hash to the durable reserved cell.")
  }
  journal$payload_hashes[[index]] <- payload_hash
  rdy002_save_atomic(journal, rdy002_journal_path(root))
  invisible(TRUE)
}

rdy002_child_tree_to_journal <- function(root, cell_id, tree) {
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  if (is.na(index) || !identical(journal$cells$status[[index]], "reserved")) {
    rdy002_abort("Cannot persist an owned descendant snapshot outside its durable reservation.")
  }
  existing <- journal$child_tree_identities[[index]] %||% list()
  all_entries <- c(existing, tree)
  keys <- vapply(all_entries, function(entry) paste(entry$pid, entry$create_time, sep = ":"), character(1L))
  updated <- all_entries[!duplicated(keys)]
  old_keys <- sort(vapply(existing, function(entry) paste(entry$pid, entry$create_time, sep = ":"), character(1L)), method = "radix")
  new_keys <- sort(vapply(updated, function(entry) paste(entry$pid, entry$create_time, sep = ":"), character(1L)), method = "radix")
  if (identical(old_keys, new_keys)) return(invisible(TRUE))
  journal$child_tree_identities[[index]] <- updated
  rdy002_save_atomic(journal, rdy002_journal_path(root))
  invisible(TRUE)
}

rdy002_child_command_to_journal <- function(root, cell_id, command, args, identity, environment) {
  journal <- rdy002_read_journal(root)
  index <- match(cell_id, journal$cells$cell_id)
  if (is.na(index) || !identical(journal$cells$status[[index]], "reserved") ||
      is.null(journal$child_identities[[index]])) {
    rdy002_abort("Cannot record a child command before its durable identity.")
  }
  journal$commands[[cell_id]] <- list(
    command = as.character(command), args = as.character(args),
    pid = as.integer(identity$pid), create_time = as.numeric(identity$create_time),
    run_id = identity$run_id, cell_id = identity$cell_id,
    environment_sha256 = rdy002_sha256_object(as.list(environment)),
    started_unix = as.numeric(Sys.time()), exit_status = NA_integer_,
    exit_observation_status = NA_character_, exit_status_basis = NA_character_,
    exit_evidence = NULL, payload_status = NA_character_, ended_unix = NA_real_,
    stdout = NULL, stderr = NULL
  )
  rdy002_save_atomic(journal, rdy002_journal_path(root))
  invisible(TRUE)
}

rdy002_stop_watchdog_before_request <- function(watchdog, reason) {
  paths <- watchdog$paths
  identity <- watchdog$identity
  if (file.exists(paths$request)) {
    return(list(status = "cleanup_unverified", reason = paste0(reason,
      "; launch request exists, so startup-only cleanup is no longer safe"),
      cleanup_verified = FALSE, actual_fits = NA_integer_, native_fit_entries = NA_integer_))
  }
  process <- watchdog$process
  if (isTRUE(tryCatch(process$is_alive(), error = function(error) TRUE))) {
    tryCatch(process$kill(), error = function(error) NULL)
    tryCatch(process$wait(5000), error = function(error) NULL)
  }
  stopped <- !isTRUE(tryCatch(process$is_alive(), error = function(error) TRUE)) &&
    !rdy002_process_running(identity$pid, identity$create_time)
  group_empty <- if (stopped) tryCatch({
    members <- rdy002_process_group_members(identity$process_group_id)
    !any(members$pid != identity$pid & !grepl("^Z", members$state))
  }, error = function(error) FALSE) else FALSE
  verified <- stopped && isTRUE(group_empty)
  if (!file.exists(paths$receipt)) {
    rdy002_watchdog_write_receipt(paths$receipt, list(
      status = if (verified) "watchdog_start_failed_cleanup_verified" else "watchdog_start_failed_cleanup_unverified",
      reason = reason, run_id = identity$run_id, cell_id = identity$cell_id,
      output_root = identity$output_root, watchdog = identity,
      process_group_id = identity$process_group_id, child = NULL, descendants = list(),
      native_fits = if (verified) 0L else NA_integer_, actual_fits = if (verified) 0L else NA_integer_,
      actual_fit_count_basis = if (verified) "no_worker_release" else "fit_count_unknown",
      native_fit_entries = 0L, fit_count_known = verified, native_fit_entry_count_known = verified))
  }
  list(status = if (verified) "unavailable" else "cleanup_unverified", reason = reason,
       cleanup_verified = verified, actual_fits = if (verified) 0L else NA_integer_,
       actual_fit_count_basis = if (verified) "no_worker_release" else "fit_count_unknown",
       native_fit_entries = if (verified) 0L else NA_integer_, receipt = paths$receipt)
}

rdy002_launch_execute_cell <- function(cell, timeout, run_id, root, protocol) {
  verified_inputs <- rdy002_verify_inputs(protocol, root)
  manifest <- verified_inputs$manifest
  seed <- as.character(cell$seed)
  payload <- list(
    root = root, run_id = as.character(run_id), protocol = protocol,
    protocol_sha256 = attr(protocol, "rdy002_protocol_sha256"), cell = cell,
    dataset_path = manifest$datasets[[seed]]$path,
    split_path = if (cell$lane %in% c("continuous", "categorical")) manifest$split_plans[[seed]][[cell$lane]]$path else NULL
  )
  if (grepl("mutation$", cell$cell_type)) {
    stored_plan <- rdy002_verify_inputs(protocol, root)$plan
    original_type <- paste0(cell$lane, "_candidate")
    original <- which(stored_plan$cells$seed == cell$seed & stored_plan$cells$regime == cell$regime &
                     stored_plan$cells$cell_type == original_type)
    if (length(original) != 1L) rdy002_abort("Frozen mutation original cannot be resolved uniquely.")
    original_id <- stored_plan$cells$cell_id[original[[1L]]]
    payload$original_cell_id <- original_id
  }
  payload_path <- file.path(root, "payloads", paste0(cell$cell_id, ".rds"))
  rdy002_save_atomic(payload, payload_path, overwrite = FALSE)
  rdy002_payload_hash_to_journal(root, cell$cell_id, rdy002_sha256_file(payload_path))
  script_path <- rdy002_runner_path()
  if (!nzchar(script_path) || !file.exists(script_path)) rdy002_abort("Installed runner resource is unavailable to the child process.")
  script_path <- normalizePath(script_path, winslash = "/", mustWork = TRUE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  command <- file.path(R.home("bin"), "Rscript")
  args <- c("--vanilla", script_path, "worker", root, run_id, cell$cell_id)
  env <- c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1",
           VECLIB_MAXIMUM_THREADS = "1", BLIS_NUM_THREADS = "1",
           TRIOMICS_MOFA_PYTHON = protocol$runtime_required$mofa_python %||% Sys.getenv("TRIOMICS_MOFA_PYTHON"))
  child_environment <- rdy002_child_environment(env)
  started <- proc.time()[["elapsed"]]
  watchdog <- tryCatch(rdy002_spawn_cell_watchdog(root, run_id, cell$cell_id, script_path),
    error = function(error) list(status = "startup_failed", reason = conditionMessage(error),
      cleanup_verified = isTRUE(error$cleanup_verified), identity = error$identity %||% NULL,
      paths = error$paths %||% NULL, actual_fits = NA_integer_,
      actual_fit_count_basis = "fit_count_unknown", native_fit_entries = 0L))
  if (!is.list(watchdog) || !identical(watchdog$status, "ready")) {
    cleanup_verified <- isTRUE(watchdog$cleanup_verified)
    return(list(status = if (cleanup_verified) "unavailable" else "cleanup_unverified",
      reason = paste0("watchdog_start_refused: ", watchdog$reason %||% "no verified startup receipt"),
      actual_fits = if (cleanup_verified) 0L else NA_integer_, native_fit_entries = 0L,
      actual_fit_count_basis = if (cleanup_verified) "no_worker_release" else "fit_count_unknown",
      cleanup_verified = cleanup_verified, receipt = watchdog$paths$receipt %||% NULL))
  }
  paths <- watchdog$paths
  identity_error <- tryCatch({
    rdy002_watchdog_identity_to_journal(root, cell$cell_id, watchdog$identity)
    NULL
  }, error = function(error) error)
  if (inherits(identity_error, "error")) {
    return(rdy002_stop_watchdog_before_request(watchdog, conditionMessage(identity_error)))
  }
  request_created_unix <- as.numeric(Sys.time())
  request <- list(schema = "RDY-002-cell-launch-1", run_id = run_id,
    cell_id = cell$cell_id, output_root = normalizePath(root, winslash = "/", mustWork = TRUE),
    command = normalizePath(command, winslash = "/", mustWork = TRUE), args = args,
    runner_path = normalizePath(script_path, winslash = "/", mustWork = TRUE),
    environment = child_environment,
    environment_sha256 = rdy002_sha256_object(as.list(child_environment)),
    created_unix = request_created_unix,
    effective_deadline_unix = request_created_unix + as.numeric(timeout))
  request_error <- tryCatch({ rdy002_save_atomic(request, paths$request, overwrite = FALSE); NULL },
    error = function(error) error)
  if (inherits(request_error, "error") && !file.exists(paths$request)) {
    return(rdy002_stop_watchdog_before_request(watchdog, conditionMessage(request_error)))
  }

  receipt <- NULL
  child_identity <- NULL
  timed_out <- FALSE
  repeat {
    watchdog$process$poll_io(0L)
    if (file.exists(paths$child) && is.null(child_identity)) {
      child_identity <- tryCatch(readRDS(paths$child), error = function(error) error)
      if (inherits(child_identity, "error")) {
        return(list(status = "cleanup_unverified", reason = paste0("watchdog_identity_read_error: ", conditionMessage(child_identity)),
                    actual_fits = NA_integer_, cleanup_verified = FALSE))
      }
      child_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
      if (!identical(child_identity$run_id, run_id) || !identical(child_identity$cell_id, cell$cell_id) ||
          !rdy002_process_matches_saved(child_identity)) {
        return(list(status = "cleanup_unverified", reason = "watchdog_child_identity_mismatch",
                    actual_fits = NA_integer_, cleanup_verified = FALSE))
      }
      rdy002_child_identity_to_journal(root, cell$cell_id, child_identity)
      rdy002_child_command_to_journal(root, cell$cell_id, command, args, child_identity, child_environment)
      rdy002_write_release(root, run_id, cell$cell_id, child_identity, child_environment)
    }
    if (file.exists(paths$receipt)) {
      receipt <- tryCatch(readRDS(paths$receipt), error = function(error) error)
      if (inherits(receipt, "error")) {
        return(list(status = "cleanup_unverified", reason = paste0("watchdog_receipt_read_error: ", conditionMessage(receipt)),
                    actual_fits = NA_integer_, cleanup_verified = FALSE))
      }
      break
    }
    elapsed <- proc.time()[["elapsed"]] - started
    if (elapsed >= timeout && !timed_out) {
      timed_out <- TRUE
      tryCatch(rdy002_write_watchdog_cancel(paths), error = function(error) NULL)
    }
    if (!watchdog$process$is_alive() && !file.exists(paths$receipt)) {
      return(list(status = "cleanup_unverified", reason = "watchdog_exited_without_cleanup_receipt",
                  actual_fits = NA_integer_, cleanup_verified = FALSE,
                  exit_status = tryCatch(watchdog$process$get_exit_status(), error = function(error) NA_integer_)))
    }
    if (timed_out && elapsed >= timeout + 15) {
      return(list(status = "cleanup_unverified", reason = "watchdog_cleanup_receipt_timeout",
                  actual_fits = NA_integer_, cleanup_verified = FALSE))
    }
    Sys.sleep(0.02)
  }
  if (!identical(receipt$run_id, run_id) || !identical(receipt$cell_id, cell$cell_id) ||
      !identical(normalizePath(receipt$output_root, winslash = "/", mustWork = TRUE),
                 normalizePath(root, winslash = "/", mustWork = TRUE))) {
    return(list(status = "cleanup_unverified", reason = "watchdog_receipt_identity_mismatch",
                actual_fits = NA_integer_, cleanup_verified = FALSE))
  }
  if (identical(receipt$status, "child_start_failed_no_fit")) {
    startup_wait_deadline <- Sys.time() + 10
    while (watchdog$process$is_alive() && Sys.time() < startup_wait_deadline) {
      watchdog$process$poll_io(0L)
      Sys.sleep(0.02)
    }
    watcher_stopped <- !watchdog$process$is_alive() &&
      !rdy002_process_running(watchdog$identity$pid, watchdog$identity$create_time)
    group_empty <- tryCatch({
      members <- rdy002_process_group_members(watchdog$identity$process_group_id)
      !any(members$pid != watchdog$identity$pid & !grepl("^Z", members$state))
    }, error = function(error) FALSE)
    verified <- watcher_stopped && isTRUE(group_empty) && isTRUE(receipt$cleanup_verified)
    return(list(status = if (verified) "unavailable" else "cleanup_unverified",
      reason = receipt$reason %||% receipt$status, actual_fits = if (verified) 0L else NA_integer_,
      actual_fit_count_basis = receipt$actual_fit_count_basis %||% if (verified) "no_worker_release" else "fit_count_unknown",
      native_fit_entries = receipt$native_fit_entries %||% 0L, cleanup_verified = verified,
      exit_status = receipt$exit_status %||% NA_integer_,
      exit_evidence = receipt$exit_evidence %||% rdy002_worker_exit_evidence(NULL,
        error = simpleError("worker_start_failed")),
      payload_status = receipt$payload_status %||% NA_character_))
  }
  tree <- receipt$descendants %||% list()
  rdy002_child_tree_to_journal(root, cell$cell_id, tree)
  watchdog_wait_deadline <- Sys.time() + 30
  while (watchdog$process$is_alive() && Sys.time() < watchdog_wait_deadline) {
    watchdog$process$poll_io(0L)
    Sys.sleep(0.02)
  }
  watcher_stopped <- !watchdog$process$is_alive()
  group_empty <- tryCatch({
    members <- rdy002_process_group_members(watchdog$identity$process_group_id)
    !any(members$pid != watchdog$identity$pid & !grepl("^Z", members$state))
  }, error = function(error) FALSE)
  cleanup_verified <- watcher_stopped && receipt$status %in% c(
    "child_finished_cleanup_verified", "cancelled_cleanup_verified", "parent_lost_cleanup_verified") &&
    isTRUE(group_empty) &&
    if (is.null(child_identity)) {
      identical(receipt$status, "cancelled_cleanup_verified") && is.null(receipt$child) && identical(receipt$native_fits, 0L)
    } else {
      !rdy002_process_running(child_identity$pid, child_identity$create_time) &&
        !any(vapply(tree, function(entry) rdy002_process_running(entry$pid, entry$create_time), logical(1L)))
    }
  if (!cleanup_verified) {
    return(list(status = "cleanup_unverified", reason = receipt$reason %||% receipt$status,
                actual_fits = NA_integer_, cleanup_verified = FALSE,
                exit_status = receipt$exit_status %||% NA_integer_))
  }
  actual_native_entries <- receipt$native_fit_entries %||% NA_integer_
  exit_evidence <- receipt$exit_evidence %||% rdy002_worker_exit_evidence(NULL,
    error = simpleError("watchdog receipt has no observed worker exit"),
    payload_status = receipt$payload_status %||% NULL)
  stdout <- if (file.exists(paths$stdout)) paste(readLines(paths$stdout, warn = FALSE), collapse = "\n") else ""
  stderr <- if (file.exists(paths$stderr)) paste(readLines(paths$stderr, warn = FALSE), collapse = "\n") else ""
  if (timed_out || identical(receipt$status, "cancelled_cleanup_verified")) {
    return(list(status = "timeout", reason = "per_call_or_global_deadline",
                actual_fits = receipt$actual_fits %||% NA_integer_, cleanup_verified = TRUE,
                actual_fit_count_basis = receipt$actual_fit_count_basis %||% "fit_count_unknown",
                native_fit_entries = actual_native_entries,
                exit_status = receipt$exit_status %||% NA_integer_, exit_evidence = exit_evidence,
                payload_status = receipt$payload_status %||% NA_character_, stdout = stdout, stderr = stderr))
  }
  result_path <- file.path(root, "results", paste0(cell$cell_id, ".rds"))
  if (file.exists(result_path)) {
    if (!is.character(receipt$payload_sha256) || length(receipt$payload_sha256) != 1L ||
        is.na(receipt$payload_sha256) || !identical(receipt$payload_sha256, rdy002_sha256_file(result_path))) {
      return(list(status = "failed", reason = "worker_result_payload_hash_missing_or_changed",
        payload_status = "unknown",
        actual_fits = if (identical(as.integer(actual_native_entries), 1L)) 1L else NA_integer_,
        actual_fit_count_basis = if (identical(as.integer(actual_native_entries), 1L)) {
          "adapter_fit_returned"
        } else "fit_count_unknown",
        cleanup_verified = TRUE, native_fit_entries = actual_native_entries,
        exit_status = if (identical(exit_evidence$status, "observed")) as.integer(exit_evidence$exit_status) else NA_integer_,
        exit_evidence = exit_evidence, stdout = stdout, stderr = stderr))
    }
    result <- readRDS(result_path)
    payload_status <- as.character(result$status %||% "unknown")
    exit_observed <- identical(exit_evidence$status, "observed")
    worker_exit_ok <- exit_observed && identical(as.integer(exit_evidence$exit_status), 0L)
    accepted <- identical(payload_status, "complete") && worker_exit_ok
    reason <- if (accepted) NULL else if (!exit_observed) {
      "worker_exit_unknown_after_payload"
    } else if (!worker_exit_ok) {
      paste0("worker_exit_nonzero_after_payload_", payload_status, ":", exit_evidence$exit_status)
    } else {
      result$reason %||% "worker_payload_not_complete"
    }
    remainder <- result[setdiff(names(result), c("status", "reason", "evaluation_result", "actual_fits",
      "actual_fit_count_basis"))]
    receipt_fits <- receipt$actual_fits
    receipt_fits_valid <- is.numeric(receipt_fits) && length(receipt_fits) == 1L &&
      !is.na(receipt_fits) && is.finite(receipt_fits) && receipt_fits >= 0 &&
      receipt_fits == as.integer(receipt_fits)
    if (!receipt_fits_valid && identical(as.integer(actual_native_entries), 1L)) receipt_fits <- 1L
    return(c(list(status = if (accepted) "complete" else "failed", reason = reason,
                  payload_status = payload_status, actual_fits = if (receipt_fits_valid ||
                    identical(as.integer(actual_native_entries), 1L)) as.integer(receipt_fits) else NA_integer_,
                  actual_fit_count_basis = receipt$actual_fit_count_basis %||% result$actual_fit_count_basis %||% "fit_count_unknown"), remainder,
      list(output = result_path, evaluation_result = result$evaluation_result,
           cleanup_verified = TRUE, exit_status = if (exit_observed) as.integer(exit_evidence$exit_status) else NA_integer_,
           exit_evidence = exit_evidence, native_fit_entries = actual_native_entries,
           stdout = stdout, stderr = stderr)))
  }
  list(status = "failed", reason = paste0("child_exit_", if (identical(exit_evidence$status, "observed")) exit_evidence$exit_status else "unknown"),
       payload_status = receipt$payload_status %||% NA_character_,
       actual_fits = if (is.numeric(receipt$actual_fits) && length(receipt$actual_fits) == 1L &&
         !is.na(receipt$actual_fits)) as.integer(receipt$actual_fits) else
         if (identical(as.integer(actual_native_entries), 1L)) 1L else NA_integer_, cleanup_verified = TRUE,
       actual_fit_count_basis = receipt$actual_fit_count_basis %||% "fit_count_unknown",
       native_fit_entries = actual_native_entries,
       exit_status = if (identical(exit_evidence$status, "observed")) exit_evidence$exit_status else NA_integer_,
       exit_evidence = exit_evidence, stdout = stdout, stderr = stderr)
}

rdy002_cli_no_fit_timeout <- function(elapsed, phase_seconds = NULL, previous_seconds = 0) {
  if (!is.finite(elapsed) || elapsed < previous_seconds) {
    return("worker CLI elapsed clock is nonfinite or moved backward")
  }
  if (elapsed >= 90) return("worker CLI exceeded 90 second hard no-fit bound")
  if (is.null(phase_seconds) && elapsed >= 60) {
    return("worker CLI exceeded 60 second namespace bootstrap bound")
  }
  if (!is.null(phase_seconds) && elapsed >= phase_seconds + 30) {
    return("worker CLI exceeded 30 second no-fit action bound")
  }
  NULL
}

rdy002_probe_worker_cli <- function(runner_path = NULL,
                                    release_writer = rdy002_write_release,
                                    after_release = function(...) invisible(NULL),
                                    root_parent = tempdir()) {
  runner_path <- runner_path %||% rdy002_runner_path()
  if (!nzchar(runner_path) || !file.exists(runner_path)) rdy002_abort("Worker CLI probe cannot locate the runner script.")
  runner_path <- normalizePath(runner_path, winslash = "/", mustWork = TRUE)
  if (!is.character(root_parent) || length(root_parent) != 1L || is.na(root_parent) || !nzchar(root_parent)) {
    rdy002_abort("Worker CLI probe root parent must be one explicit directory.")
  }
  if (!dir.exists(root_parent)) dir.create(root_parent, recursive = TRUE, showWarnings = FALSE)
  root_parent <- normalizePath(root_parent, winslash = "/", mustWork = TRUE)
  root <- tempfile("rdy002-worker-cli-", tmpdir = root_parent); dir.create(root)
  preserve_root <- FALSE
  child <- NULL
  probe_complete <- FALSE
  run_id <- paste0("rdy002-worker-probe-", Sys.getpid())
  cell_id <- "worker-no-fit-refusal-probe"
  spawn_identity <- NULL
  ready_identity <- NULL
  current_identity <- NULL
  worker_ready_status <- "not_started"
  phase_path <- rdy002_cli_no_fit_phase_path(root, cell_id)
  phase_seconds <- phase_observed_seconds <- elapsed <- NULL
  timing <- function() list(bootstrap_seconds = phase_seconds,
    phase_ready_observed_seconds = phase_observed_seconds, post_release_seconds = elapsed,
    action_seconds_upper_bound = if (!is.null(phase_seconds)) elapsed - phase_seconds else NULL)
  stdout_path <- file.path(root, "worker.stdout.log")
  stderr_path <- file.path(root, "worker.stderr.log")
  diagnostic_path <- file.path(root, "diagnostic.rds")
  dir.create(file.path(root, "payloads")); dir.create(file.path(root, "releases")); dir.create(file.path(root, "results"))
  rdy002_save_atomic(list(no_fit_refusal_probe = TRUE, no_fit_runtime_probe = TRUE,
                         no_fit_cli_probe = TRUE), file.path(root, "payloads", paste0(cell_id, ".rds")),
                     overwrite = FALSE)
  journal <- list(
    schema = "RDY-002-journal-1", run_id = run_id,
    cells = data.frame(cell_id = cell_id, status = "reserved", stringsAsFactors = FALSE),
    child_identities = list(NULL), child_tree_identities = list(list()),
    payload_hashes = list(rdy002_sha256_file(file.path(root, "payloads", paste0(cell_id, ".rds"))))
  )
  rdy002_save_atomic(journal, rdy002_journal_path(root))
  env <- rdy002_child_environment(c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1",
    MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1", BLIS_NUM_THREADS = "1",
    TRIOMICS_MOFA_PYTHON = "/rdy002-no-fit-python-sentinel"))
  diagnostic_header <- function(reason, status, cleanup) {
    list(schema = "RDY-002-worker-cli-diagnostic-1", status = status,
      reason = reason, run_id = run_id, cell_id = cell_id, root = root,
      runner_path = runner_path, child_identity = if (is.list(child)) child$identity else NULL,
      spawn_identity = spawn_identity, ready_identity = ready_identity,
      current_identity = current_identity, worker_ready_status = worker_ready_status,
      cleanup = cleanup, timing = timing(), observed_unix = as.numeric(Sys.time()))
  }
  diagnostic <- function(reason, status, exit_status = NA_integer_, cleanup = NULL,
                         tree_snapshot = NULL, overwrite = FALSE) {
    preserve_root <<- TRUE
    log_read_errors <- list()
    log_read_warnings <- list()
    log_text <- function(path) tryCatch(withCallingHandlers({
      if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = "\n") else ""
    }, warning = function(warning) {
      name <- basename(path)
      log_read_warnings[[name]] <<- c(log_read_warnings[[name]], conditionMessage(warning))
      invokeRestart("muffleWarning")
    }), error = function(error) {
      log_read_errors[[basename(path)]] <<- conditionMessage(error)
      NA_character_
    })
    journal_state <- tryCatch(readRDS(rdy002_journal_path(root)), error = function(error) NULL)
    artifact_inventory_error <- NULL
    artifact_inventory <- tryCatch({
      paths <- rdy002_watchdog_paths(root, cell_id)
      artifact_paths <- c(rdy002_journal_path(root), paths$worker_ready, phase_path,
        rdy002_release_path(root, cell_id), paths$receipt, paths$state,
        stdout_path, stderr_path, file.path(root, "results", paste0(cell_id, ".rds")))
      lapply(artifact_paths, function(path) {
        exists <- file.exists(path)
        list(path = path, exists = exists, size = if (exists) file.info(path)$size else NA_real_)
      })
    }, error = function(error) {
      artifact_inventory_error <<- conditionMessage(error)
      list()
    })
    child_alive <- if (is.list(child)) {
      tryCatch(child$process$is_alive(), error = function(error) NA)
    } else FALSE
    tree <- tree_snapshot %||% if (isTRUE(child_alive)) {
      tryCatch(rdy002_process_tree_snapshot(child$identity),
        error = function(error) list(error = conditionMessage(error)))
    } else list()
    stdout <- log_text(stdout_path)
    stderr <- log_text(stderr_path)
    record <- c(diagnostic_header(reason, status, cleanup), list(
      child_exit_status = exit_status, child_alive = child_alive,
      child_tree = tree, journal = journal_state,
      artifacts = artifact_inventory, artifact_inventory_error = artifact_inventory_error,
      stdout = stdout, stderr = stderr, log_read_errors = log_read_errors,
      log_read_warnings = log_read_warnings))
    tryCatch(rdy002_save_atomic(record, diagnostic_path, overwrite = overwrite), error = function(error) NULL)
    record
  }
  capture_current_identity <- function() {
    tryCatch({
      observed <- rdy002_process_identity_for_pid(spawn_identity$pid, run_id, cell_id)
      observed$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
      observed
    }, error = function(error) error)
  }
  current_identity_is_request_bound <- function(observed) {
    if (!is.list(observed) || !is.list(spawn_identity) ||
        !identical(as.integer(observed$pid), as.integer(spawn_identity$pid)) ||
        !rdy002_same_creation_time(observed$create_time, spawn_identity$create_time) ||
        !identical(as.integer(observed$process_group_id), as.integer(spawn_identity$process_group_id)) ||
        !identical(as.integer(observed$process_group_id), as.integer(observed$pid)) ||
        !identical(observed$run_id, run_id) || !identical(observed$cell_id, cell_id) ||
        !identical(normalizePath(observed$output_root, winslash = "/", mustWork = TRUE), root) ||
        !rdy002_worker_argv_matches(observed$command_line, runner_path, "worker", root, run_id, cell_id)) {
      return(FALSE)
    }
    expected_exe <- tryCatch(normalizePath(as.character(ps::ps_exe(ps::ps_handle(Sys.getpid()))),
      winslash = "/", mustWork = TRUE), error = function(error) NA_character_)
    observed_exe <- tryCatch(normalizePath(observed$executable, winslash = "/", mustWork = TRUE),
      error = function(error) NA_character_)
    identical(observed_exe, expected_exe)
  }
  adopt_current_identity_for_cleanup <- function() {
    observed <- capture_current_identity()
    if (inherits(observed, "error")) return(FALSE)
    current_identity <<- observed
    if (!current_identity_is_request_bound(observed)) return(FALSE)
    child$identity <<- observed
    TRUE
  }
  cleanup_bound_cli_child <- function(identity_state) {
    observations <- list()
    append_observation <- function(alive, readback) {
      observations[[length(observations) + 1L]] <<- list(
        observed_unix = as.numeric(Sys.time()), process_handle_alive = alive,
        identity_readback = readback)
    }
    result <- function(readback, cleanup, exit_status = NA_integer_) {
      list(identity_state = readback, cleanup = cleanup, exit_status = exit_status,
        observations = observations)
    }
    finish_from_handle <- function(readback) {
      waited <- tryCatch(child$process$wait(1000L), error = function(error) error)
      exit_status <- tryCatch(child$process$get_exit_status(), error = function(error) error)
      final_readback <- rdy002_process_pid_readback(child$identity$pid, child$identity)
      append_observation(FALSE, final_readback)
      if (inherits(waited, "error")) return(result(final_readback, waited,
        if (inherits(exit_status, "error")) NA_integer_ else exit_status))
      if (inherits(exit_status, "error") || !is.numeric(exit_status) || length(exit_status) != 1L ||
          is.na(exit_status) || !is.finite(exit_status)) {
        return(result(final_readback,
          simpleError("Original process handle did not provide an observed worker exit status."), NA_integer_))
      }
      if (!final_readback$state %in% c("absent", "exited")) {
        return(result(final_readback,
          simpleError(paste0("Worker exit was observed but saved process identity is not confirmed exited: ",
            final_readback$state, "; refusing finished-tree cleanup.")), as.integer(exit_status)))
      }
      cleanup <- tryCatch(rdy002_verify_finished_tree(child$identity, list()), error = function(error) error)
      result(final_readback, cleanup, as.integer(exit_status))
    }
    deadline <- proc.time()[["elapsed"]] + 5
    last_readback <- identity_state
    last_error <- NULL
    termination_attempted <- FALSE
    repeat {
      alive <- tryCatch(child$process$is_alive(), error = function(error) error)
      if (inherits(alive, "error")) return(result(last_readback, alive,
        tryCatch(child$process$get_exit_status(), error = function(error) NA_integer_)))
      readback <- rdy002_process_pid_readback(child$identity$pid, child$identity)
      last_readback <- readback
      append_observation(alive, readback)
      if (identical(alive, FALSE)) return(finish_from_handle(readback))
      if (identical(readback$state, "changed")) {
        return(result(readback, simpleError("Worker identity changed during CLI unwind; refusing cleanup."),
          tryCatch(child$process$get_exit_status(), error = function(error) NA_integer_)))
      }
      if (identical(readback$state, "exact") && !termination_attempted) {
        termination_attempted <- TRUE
        cleanup <- tryCatch(rdy002_terminate_owned_child(child$process, child$identity), error = function(error) error)
        if (!inherits(cleanup, "error")) {
          final_readback <- rdy002_process_pid_readback(child$identity$pid, child$identity)
          append_observation(tryCatch(child$process$is_alive(), error = function(error) error), final_readback)
          return(result(final_readback, cleanup,
            tryCatch(child$process$get_exit_status(), error = function(error) NA_integer_)))
        }
        last_error <- cleanup
      }
      if (proc.time()[["elapsed"]] >= deadline) {
        reason <- if (inherits(last_error, "error")) conditionMessage(last_error) else
          paste0("Exact child identity was not re-established during the bounded CLI unwind observation: ",
            readback$state, "; ", readback$reason %||% "no diagnostic")
        return(result(readback, simpleError(reason),
          tryCatch(child$process$get_exit_status(), error = function(error) NA_integer_)))
      }
      Sys.sleep(0.05)
    }
  }
  cleanup_cli_failure <- function(reason, refresh_identity = FALSE) {
    preserve_root <<- TRUE
    identity_state <- tryCatch({
      readback <- rdy002_process_pid_readback(child$identity$pid, child$identity)
      if (refresh_identity && readback$state %in% c("changed", "inspection_error") &&
          adopt_current_identity_for_cleanup()) {
        readback <- rdy002_process_pid_readback(child$identity$pid, child$identity)
      }
      readback
    }, error = function(error) list(state = "inspection_error", pid = child$identity$pid,
      reason = conditionMessage(error)))
    tree_before <- if (identical(identity_state$state, "exact")) {
      tryCatch(rdy002_process_tree_snapshot(child$identity), error = function(error) list(
        error_class = class(error), error = conditionMessage(error)))
    } else list()
    # The pending receipt is best effort. Collect logs only after the cleanup attempt.
    tryCatch({
      pending <- diagnostic_header(reason, "blocked_process_inspection",
        list(status = "cleanup pending", identity_readback = identity_state))
      rdy002_save_atomic(pending, diagnostic_path, overwrite = FALSE)
    }, error = function(error) NULL)
    cleanup_result <- tryCatch(cleanup_bound_cli_child(identity_state),
      error = function(error) list(identity_state = identity_state, cleanup = error,
        exit_status = NA_integer_, observations = list()))
    cleanup_record <- if (inherits(cleanup_result$cleanup, "error")) list(verified_stopped = FALSE,
      reason = conditionMessage(cleanup_result$cleanup), identity_readback = cleanup_result$identity_state,
      readback_observations = cleanup_result$observations) else c(cleanup_result$cleanup,
        list(readback_observations = cleanup_result$observations))
    diagnostic(reason, "blocked_process_inspection",
      exit_status = cleanup_result$exit_status,
      cleanup = cleanup_record, tree_snapshot = tree_before, overwrite = TRUE)
  }
  on.exit({
    if (!probe_complete && is.list(child) && inherits(child$process, "process")) {
      try(cleanup_cli_failure("worker CLI probe unwound before verified completion",
        refresh_identity = TRUE), silent = TRUE)
    }
    if (!preserve_root) unlink(root, recursive = TRUE)
  }, add = TRUE)
  child <- tryCatch(rdy002_spawn_owned_child(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", runner_path, "worker", root, run_id, cell_id), run_id, cell_id,
    stdout = stdout_path, stderr = stderr_path, env = env), error = function(error) error)
  if (inherits(child, "error")) {
    diagnostic(conditionMessage(child), "blocked_process_inspection")
    return(list(status = "blocked_process_inspection", reason = conditionMessage(child), native_fits = 0L,
      probe_root = root, diagnostic_path = diagnostic_path))
  }
  child$identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  spawn_identity <- child$identity
  spawn_identity$output_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  child$identity <- spawn_identity
  worker_ready_path <- rdy002_watchdog_paths(root, cell_id)$worker_ready
  ready_deadline <- proc.time()[["elapsed"]] + 10
  repeat {
    child$process$poll_io(0L)
    if (file.exists(worker_ready_path)) break
    if (!child$process$is_alive() || proc.time()[["elapsed"]] >= ready_deadline) break
    Sys.sleep(0.02)
  }
  if (!file.exists(worker_ready_path)) {
    worker_ready_status <- if (child$process$is_alive()) "timed_out" else "worker_exited_before_ready"
    adopt_current_identity_for_cleanup()
    rdy002_abort("Worker CLI did not persist a ready identity before durable handoff.")
  }
  ready_record <- tryCatch(readRDS(worker_ready_path), error = function(error) error)
  if (inherits(ready_record, "error")) {
    worker_ready_status <- "unreadable"
    adopt_current_identity_for_cleanup()
    rdy002_abort(paste0("Worker CLI ready identity could not be read: ", conditionMessage(ready_record)))
  }
  worker_ready_status <- "recorded"
  if (!identical(ready_record$status, "ready_before_release") ||
      !identical(ready_record$run_id, run_id) || !identical(ready_record$cell_id, cell_id) ||
      !identical(normalizePath(ready_record$output_root, winslash = "/", mustWork = TRUE), root) ||
      !is.list(ready_record$identity)) {
    adopt_current_identity_for_cleanup()
    rdy002_abort("Worker CLI ready record does not match this no-fit probe request.")
  }
  ready_identity <- ready_record$identity
  ready_identity$output_root <- root
  current_identity <- capture_current_identity()
  spawn_binding_valid <- identical(as.integer(ready_identity$pid), as.integer(spawn_identity$pid)) &&
    rdy002_same_creation_time(ready_identity$create_time, spawn_identity$create_time) &&
    identical(as.integer(ready_identity$process_group_id), as.integer(spawn_identity$process_group_id)) &&
    identical(as.integer(ready_identity$process_group_id), as.integer(spawn_identity$pid))
  current_binding_valid <- !inherits(current_identity, "error") &&
    identical(as.integer(current_identity$pid), as.integer(ready_identity$pid)) &&
    rdy002_same_creation_time(current_identity$create_time, ready_identity$create_time) &&
    identical(as.integer(current_identity$process_group_id), as.integer(ready_identity$process_group_id)) &&
    identical(current_identity$executable, ready_identity$executable) &&
    identical(current_identity$command_line, ready_identity$command_line)
  ready_argv_valid <- rdy002_worker_argv_matches(ready_identity$command_line,
    runner_path, "worker", root, run_id, cell_id)
  current_argv_valid <- !inherits(current_identity, "error") &&
    current_identity_is_request_bound(current_identity)
  if (!spawn_binding_valid || !current_binding_valid || !ready_argv_valid || !current_argv_valid) {
    if (!inherits(current_identity, "error") && current_identity_is_request_bound(current_identity)) {
      child$identity <- current_identity
    }
    worker_ready_status <- "identity_mismatch"
    rdy002_abort("Worker CLI ready/current identity does not match the saved spawn and exact production argv.")
  }
  rdy002_verify_process_command(ps::ps_handle(ready_identity$pid), ready_identity)
  child$identity <- ready_identity
  worker_ready_status <- "ready_verified"
  journal$child_identities[[1L]] <- child$identity
  release <- tryCatch({
    rdy002_save_atomic(journal, rdy002_journal_path(root))
    # R's elapsed clock can follow system time on Unix. Refuse sampled regressions.
    released_at <- proc.time()[["elapsed"]]
    release_writer(root, run_id, cell_id, child$identity, child$environment)
    persisted <- jsonlite::fromJSON(rdy002_release_path(root, cell_id), simplifyVector = FALSE)
    nonce <- persisted[["nonce"]]
    if (!is.character(nonce) || length(nonce) != 1L || is.na(nonce) || !nzchar(nonce)) {
      rdy002_abort("Worker CLI release has no nonce for the no-fit phase.")
    }
    persisted
  }, error = identity)
  if (inherits(release, "error")) {
    reason <- paste0("worker CLI durable handoff failed: ", conditionMessage(release))
    record <- cleanup_cli_failure(reason)
    release_exists <- file.exists(rdy002_release_path(root, cell_id))
    probe_complete <- TRUE
    return(list(status = "blocked_process_inspection", reason = reason,
      native_fits = 0L, actual_fits = 0L,
      actual_fit_count_basis = if (release_exists) "no_fit_refusal_probe" else "no_worker_release",
      cleanup_verified = isTRUE(record$cleanup$verified_stopped), probe_root = root,
      diagnostic_path = diagnostic_path, stdout = record$stdout, stderr = record$stderr,
      child_identity = child$identity, child_tree = record$child_tree,
      artifacts = record$artifacts))
  }
  after_release(root, run_id, cell_id, child$identity)
  repeat {
    child_alive <- child$process$is_alive()
    sample_seconds <- proc.time()[["elapsed"]] - released_at
    reason <- rdy002_cli_no_fit_timeout(sample_seconds, phase_seconds, previous_seconds = elapsed %||% 0)
    elapsed <- sample_seconds
    if (is.null(reason) && is.null(phase_seconds) && file.exists(phase_path)) {
      phase <- tryCatch(readRDS(phase_path), error = function(error) NULL)
      phase_observed_seconds <- proc.time()[["elapsed"]] - released_at
      reason <- rdy002_cli_no_fit_timeout(phase_observed_seconds, previous_seconds = elapsed)
      elapsed <- phase_observed_seconds
      if (is.null(reason)) {
        seconds <- if (is.list(phase)) phase[["bootstrap_seconds"]] else NULL
        if (!is.list(phase) || !identical(phase[["schema"]], "RDY-002-cli-no-fit-phase-ready-1") ||
            !identical(phase[["worker_identity"]], child$identity) ||
            !identical(phase[["release_nonce"]], release[["nonce"]]) ||
            !is.numeric(seconds) || length(seconds) != 1L || !is.finite(seconds) ||
            seconds < 0 || seconds > elapsed) {
          reason <- "worker CLI no-fit phase-ready evidence did not match the verified release and worker"
        } else {
          # The worker observes release after the coordinator starts the elapsed clock.
          # Its reported interval gives a lower bound for action start, even if this read was delayed.
          phase_seconds <- seconds
          reason <- rdy002_cli_no_fit_timeout(elapsed, phase_seconds)
        }
      }
    }
    if (!is.null(reason)) {
      record <- cleanup_cli_failure(reason)
      probe_complete <- TRUE
      return(list(status = "blocked_process_inspection", reason = reason, native_fits = 0L,
        cleanup_verified = isTRUE(record$cleanup$verified_stopped), probe_root = root,
        diagnostic_path = diagnostic_path, stdout = record$stdout, stderr = record$stderr,
        child_identity = child$identity, child_tree = record$child_tree, artifacts = record$artifacts,
        timing = timing()))
    }
    if (!child_alive) break
    Sys.sleep(0.02)
  }
  child$process$wait(1000)
  exit_status <- child$process$get_exit_status()
  finished_cleanup <- tryCatch(rdy002_verify_finished_tree(child$identity, list()),
    error = function(error) error)
  if (inherits(finished_cleanup, "error")) {
    reason <- paste0("worker CLI exit cleanup could not be verified: ", conditionMessage(finished_cleanup))
    record <- diagnostic(reason, "blocked_process_inspection", exit_status,
      cleanup = list(verified_stopped = FALSE, reason = conditionMessage(finished_cleanup)))
    probe_complete <- TRUE
    return(list(status = "blocked_process_inspection", reason = reason, native_fits = 0L,
      cleanup_verified = FALSE, exit_status = exit_status, probe_root = root,
      diagnostic_path = diagnostic_path, stdout = record$stdout, stderr = record$stderr,
      child_identity = child$identity, artifacts = record$artifacts))
  }
  result_path <- file.path(root, "results", paste0(cell_id, ".rds"))
  if (!file.exists(result_path)) {
    reason <- paste0("worker CLI exit ", exit_status, ": ",
      if (file.exists(stderr_path)) paste(readLines(stderr_path, warn = FALSE), collapse = " | ") else "no result payload")
    record <- diagnostic(reason, "blocked_process_inspection", exit_status)
    probe_complete <- TRUE
    return(list(status = "blocked_process_inspection", reason = reason, native_fits = 0L,
      exit_status = exit_status, probe_root = root, diagnostic_path = diagnostic_path,
      stdout = record$stdout, stderr = record$stderr, child_identity = child$identity,
      artifacts = record$artifacts, timing = timing()))
  }
  result <- readRDS(result_path)
  pass <- !is.null(phase_seconds) && identical(exit_status, 0L) &&
    identical(result$status, "complete") && identical(result$native_fits, 0L) &&
    identical(result$no_fit_refusals$split_context$code, "C_EVAL_CONTEXT_MISMATCH") &&
    identical(result$no_fit_refusals$mofa_all_missing_feature$code, "C_NA_CAPABILITY") &&
    identical(result$runtime_environment, env[names(result$runtime_environment)])
  reason <- if (pass) NULL else result$reason %||% if (is.null(phase_seconds)) {
    "worker CLI completed without verified no-fit phase-ready evidence"
  } else "worker_cli_no_fit_contract_mismatch"
  if (!pass) diagnostic(reason, "failed", exit_status)
  probe_complete <- TRUE
  list(status = if (pass) "complete" else "failed",
       reason = reason,
       native_fits = result$native_fits, actual_fits = result$actual_fits,
       exit_status = child$process$get_exit_status(),
       probe_root = if (preserve_root) root else NULL,
       diagnostic_path = if (preserve_root) diagnostic_path else NULL,
       split_context_code = result$no_fit_refusals$split_context$code,
       mofa_code = result$no_fit_refusals$mofa_all_missing_feature$code,
       runtime_environment = result$runtime_environment %||% NULL,
       expected_environment = child$environment[intersect(names(child$environment),
         names(result$runtime_environment %||% character()))], timing = timing())
}

rdy002_status_summary <- function(root) {
  journal <- rdy002_read_journal(root)
  counts <- as.data.frame(table(factor(journal$cells$status,
    levels = c("not_run", "reserved", "complete", "failed", "unavailable", "interrupted", "cleanup_unverified"))),
    stringsAsFactors = FALSE)
  names(counts) <- c("status", "cells")
  list(run_id = journal$run_id, deadline_unix = journal$deadline_unix,
       reserved_fits = journal$total_reserved_fits, cells = counts,
       run_blocked = isTRUE(journal$run_blocked),
       run_blocked_reason = journal$run_blocked_reason %||% NULL,
       completed_cells = journal$cells[journal$cells$status != "not_run", , drop = FALSE])
}

rdy002_result_for_cell <- function(root, journal, cell_id) {
  record <- journal$outputs[[cell_id]]
  if (is.null(record)) return(NULL)
  path <- if (is.list(record)) record$path else as.character(record)
  expected <- if (is.list(record)) record$sha256 else NA_character_
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    rdy002_abort(paste("Recorded cell result is missing:", cell_id))
  }
  expected_path <- normalizePath(file.path(root, "results", paste0(cell_id, ".rds")), winslash = "/", mustWork = TRUE)
  if (!identical(normalizePath(path, winslash = "/", mustWork = TRUE), expected_path) ||
      !identical(expected, rdy002_sha256_file(path))) {
    rdy002_abort(paste("Recorded cell result identity/hash changed:", cell_id))
  }
  readRDS(path)
}

rdy002_metric_summary <- function(values) {
  values <- as.numeric(values)
  finite <- values[is.finite(values)]
  list(values = values, valid_count = as.integer(length(finite)),
       planned_count = as.integer(length(values)),
       median = if (length(finite)) stats::median(finite) else NA_real_,
       range = if (length(finite)) range(finite) else c(NA_real_, NA_real_))
}

rdy002_compile_qualification_summary <- function(root, journal = rdy002_read_journal(root)) {
  cells <- journal$cells
  result_by_cell <- stats::setNames(lapply(cells$cell_id, function(cell_id) {
    rdy002_result_for_cell(root, journal, cell_id)
  }), cells$cell_id)
  metric_names <- c("rmse", "mae", "r_squared", "balanced_error", "accuracy")
  seedwise <- vector("list", nrow(cells))
  exploratory <- list()
  for (index in seq_len(nrow(cells))) {
    cell <- cells[index, , drop = FALSE]
    result <- result_by_cell[[cell$cell_id]]
    metrics <- if (is.list(result) && is.list(result$summary)) result$summary$metrics else list()
    row <- list(
      cell_id = cell$cell_id, ordinal = cell$ordinal, seed = as.integer(cell$seed),
      regime = cell$regime, cell_type = cell$cell_type, lane = cell$lane,
      method = cell$method, status = cell$status, reason = cell$reason,
      reserved_fits = as.integer(cell$reserved_fits), actual_fits = as.integer(cell$actual_fits),
      actual_fit_count_basis = cell$actual_fit_count_basis %||% NA_character_,
      planned_denominator = if (cell$lane %in% c("continuous", "categorical")) 64L else NA_integer_,
      eligible = if (is.list(result) && is.list(result$summary)) result$summary$coverage$eligible else NA_integer_,
      ineligible = if (is.list(result) && is.list(result$summary)) result$summary$coverage$ineligible else NA_integer_,
      predicted = if (is.list(result) && is.list(result$summary)) result$summary$coverage$predicted else NA_integer_,
      failed = if (is.list(result) && is.list(result$summary)) result$summary$coverage$failed else NA_integer_,
      evaluation_uncertainty = if (is.list(result) && is.list(result$evaluation_result)) result$evaluation_result$uncertainty else NULL
    )
    for (metric in metric_names) row[[metric]] <- metrics[[metric]] %||% NA_real_
    seedwise[[index]] <- row
    if (cell$cell_type %in% c("pca", "mofa_primary", "mofa_secondary")) {
      exploratory[[cell$cell_id]] <- if (is.list(result)) list(
        cell_id = cell$cell_id, seed = as.integer(cell$seed), regime = cell$regime,
        method = cell$method, status = cell$status, reason = cell$reason,
        diagnostics = result$diagnostics %||% NULL, correlation_with_z = result$correlation_with_z %||% NA_real_,
        variance = result$variance %||% NULL, variance_definition = result$variance_definition %||% NULL,
        retained_factors = result$diagnostics$retained_factors %||% NA_integer_,
        convergence = result$convergence %||% "unknown", save_reload = result$save_reload %||% NULL,
        native_model_sha256 = result$native_model_sha256 %||% NULL
      ) else list(cell_id = cell$cell_id, seed = as.integer(cell$seed), regime = cell$regime,
                  method = cell$method, status = cell$status, reason = cell$reason,
                  diagnostics = NULL, correlation_with_z = NA_real_, variance = NULL,
                  variance_definition = NULL, retained_factors = NA_integer_, convergence = "unknown")
    }
  }
  names(seedwise) <- cells$cell_id

  predictive_aggregates <- list()
  paired_rows <- list()
  groups <- unique(cells[cells$cell_type %in% c("continuous_candidate", "continuous_baseline",
    "categorical_candidate", "categorical_baseline"), c("regime", "lane"), drop = FALSE])
  for (group_index in seq_len(nrow(groups))) {
    regime <- groups$regime[[group_index]]
    lane <- groups$lane[[group_index]]
    methods <- if (lane == "continuous") c("continuous_candidate", "continuous_baseline") else c("categorical_candidate", "categorical_baseline")
    for (cell_type in methods) {
      for (metric in if (lane == "continuous") c("rmse", "mae", "r_squared") else c("balanced_error", "accuracy")) {
        values <- rep(NA_real_, length(51001:51010))
        method_name <- unique(cells$method[cells$cell_type == cell_type & cells$lane == lane])
        for (seed_index in seq_along(51001:51010)) {
          cell_index <- which(cells$seed == (51000L + seed_index) & cells$regime == regime & cells$cell_type == cell_type)
          if (length(cell_index) == 1L) {
            row <- seedwise[[cells$cell_id[[cell_index]]]]
            values[[seed_index]] <- as.numeric(row[[metric]])
          }
        }
        predictive_aggregates[[paste(regime, lane, cell_type, metric, sep = "/")]] <- list(
          regime = regime, lane = lane, method = if (length(method_name)) method_name[[1L]] else NA_character_,
          metric = metric, summary = rdy002_metric_summary(values)
        )
      }
    }
    paired_metric <- if (lane == "continuous") "rmse" else "balanced_error"
    deltas <- rep(NA_real_, 10L)
    pair_status <- rep("unrun", 10L)
    pair_sets <- vector("list", 10L)
    for (seed_index in seq_along(51001:51010)) {
      seed <- 51000L + seed_index
      candidate_type <- methods[[1L]]; baseline_type <- methods[[2L]]
      candidate_index <- which(cells$seed == seed & cells$regime == regime & cells$cell_type == candidate_type)
      baseline_index <- which(cells$seed == seed & cells$regime == regime & cells$cell_type == baseline_type)
      if (length(candidate_index) != 1L || length(baseline_index) != 1L) next
      candidate_id <- cells$cell_id[[candidate_index]]; baseline_id <- cells$cell_id[[baseline_index]]
      if (!identical(cells$status[[candidate_index]], "complete") || !identical(cells$status[[baseline_index]], "complete")) {
        pair_status[[seed_index]] <- "method_failed_or_unrun"
        next
      }
      candidate <- result_by_cell[[candidate_id]]$evaluation_result$predictions
      baseline <- result_by_cell[[baseline_id]]$evaluation_result$predictions
      paired <- rdy002_paired_delta(candidate, baseline, paired_metric)
      pair_status[[seed_index]] <- paired$status
      if (identical(paired$status, "matched")) deltas[[seed_index]] <- paired$delta
      pair_sets[[seed_index]] <- paired$prediction_set
    }
    bootstrap <- rdy002_bootstrap_seed_deltas(deltas)
    paired_rows[[paste(regime, lane, paired_metric, sep = "/")]] <- list(
      regime = regime, lane = lane, metric = paired_metric,
      definition = "candidate_model_minus_concatenation_model; lower is better",
      seedwise_status = pair_status, seedwise_deltas = deltas,
      prediction_sets = pair_sets, summary = rdy002_metric_summary(deltas),
      paired_bootstrap = bootstrap,
      uncertainty_limitation = "Descriptive Monte Carlo interval only when all ten fixed seed pairs are valid; EvaluationResult uncertainty remains not_estimated."
    )
  }

  strong_recovery <- list()
  for (cell_type in c("pca", "mofa_primary")) {
    cells_strong <- cells[cells$cell_type == cell_type & cells$regime == "strong_signal", , drop = FALSE]
    values <- rep(NA_real_, 10L); attempted <- rep(FALSE, 10L); successes <- rep(FALSE, 10L)
    statuses <- rep("not_run", 10L); entry_status <- rep("not_entered", 10L)
    for (seed_index in seq_along(51001:51010)) {
      seed <- 51000L + seed_index
      row_index <- which(cells_strong$seed == seed)
      if (length(row_index) != 1L) next
      row <- cells_strong[row_index, , drop = FALSE]
      statuses[[seed_index]] <- as.character(row$status)
      entry_count <- tryCatch(rdy002_native_fit_entry_count(root, journal$run_id, row$cell_id[[1L]], journal),
        error = function(error) NA_integer_)
      attempted[[seed_index]] <- identical(as.integer(entry_count), 1L)
      entry_status[[seed_index]] <- if (is.na(entry_count)) "entry_unknown" else if (entry_count > 0L) "entry_proven" else "no_entry_proven"
      result <- result_by_cell[[row$cell_id]]
      value <- result$diagnostics$strong_recovery$value %||% NA_real_
      if (length(value) == 1L && is.finite(as.numeric(value))) values[[seed_index]] <- as.numeric(value)
      successes[[seed_index]] <- attempted[[seed_index]] && identical(row$status, "complete") &&
        is.finite(values[[seed_index]]) && values[[seed_index]] >= 0.9
    }
    attempted_count <- sum(attempted)
    successes_count <- sum(successes)
    binomial <- if (attempted_count == 10L) stats::binom.test(successes_count, 10L, conf.level = 0.95)$conf.int else NULL
    strong_recovery[[cell_type]] <- list(
      method = if (cell_type == "pca") "concat_pca" else "mofa2_primary",
      metric = "absolute Pearson correlation of component 1 and z on all 64 synthetic units",
      threshold = 0.9, minimum_successes = 9L, denominator = 10L,
      values_by_seed = values, cell_status_by_seed = statuses,
      native_entry_status_by_seed = entry_status,
      attempted_by_seed = attempted, attempted = as.integer(attempted_count),
      successes = as.integer(successes_count), nonrecoveries = as.integer(attempted_count - successes_count),
      engineering_check = if (attempted_count < 10L) "incomplete" else if (successes_count >= 9L) "passes_threshold" else "does_not_pass_threshold",
      exact_binomial_95_percent_interval = if (is.null(binomial)) NULL else as.numeric(binomial),
      interval_label = if (is.null(binomial)) NULL else "very imprecise model-based simulation interval; not a population or FDR guarantee"
    )
  }

  initialization_sensitivity <- list()
  for (seed in 51001:51010) for (regime in c("null", "weak_signal", "strong_signal", "adversarial")) {
    ids <- vapply(c("mofa_primary", "mofa_secondary"), function(type) {
      match <- which(cells$seed == seed & cells$regime == regime & cells$cell_type == type)
      if (length(match) == 1L) cells$cell_id[[match]] else NA_character_
    }, character(1L))
    primary_index <- which(cells$cell_id == ids[[1L]])
    secondary_index <- which(cells$cell_id == ids[[2L]])
    sensitivity <- list(seed = seed, regime = regime, status = "unavailable")
    if (!anyNA(ids) && identical(cells$status[[primary_index]], "complete") &&
        identical(cells$status[[secondary_index]], "complete")) {
      primary_scores <- result_by_cell[[ids[[1L]]]]$scores
      secondary_scores <- result_by_cell[[ids[[2L]]]]$scores
      if (identical(regime, "adversarial")) {
        sensitivity <- list(seed = seed, regime = regime, status = "complete",
          comparison = "within_dataset_adversarial_subspace_agreement",
          result = rdy002_subspace_agreement(primary_scores, secondary_scores, tolerance = 1e-10))
      } else {
        aligned <- rdy002_align_factor_scores(primary_scores, secondary_scores)
        sensitivity <- list(seed = seed, regime = regime, status = "complete",
          comparison = "within_dataset_absolute_score_correlations_after_one_to_one_alignment",
          assignment = aligned$assignment, signed_correlations = aligned$signed_correlations,
          aligned_absolute_correlations = aligned$aligned_correlations)
      }
    }
    initialization_sensitivity[[paste(seed, regime, sep = "/")]] <- sensitivity
  }

  statuses <- as.character(cells$status)
  all_cells_terminal <- all(statuses %in% c("complete", "failed", "unavailable", "interrupted", "cleanup_unverified"))
  all_cells_complete <- nrow(cells) == 282L && all(statuses == "complete")
  strong_pass <- all(vapply(strong_recovery, function(item) identical(item$engineering_check, "passes_threshold"), logical(1L)))
  list(
    schema = "RDY-002-qualification-summary-1",
    execution_status = if (!all_cells_terminal) "incomplete" else if (all_cells_complete) "execution_complete" else "execution_complete_with_failures_or_unrun_cells",
    qualification_status = if (all_cells_complete && strong_pass) "qualified" else if (!all_cells_terminal) "incomplete" else "not_qualified",
    planned_cells = as.integer(nrow(cells)), planned_fit_reservations = as.integer(sum(cells$reserved_fits)),
    reserved_fits = as.integer(journal$total_reserved_fits),
    status_counts = as.list(table(factor(statuses, levels = c("not_run", "reserved", "complete", "failed", "unavailable", "interrupted", "cleanup_unverified")))),
    seedwise_predictive_results = seedwise,
    predictive_seedwise_aggregates = predictive_aggregates,
    paired_deltas = paired_rows,
    exploratory_seedwise_results = exploratory,
    strong_signal_recovery = strong_recovery,
    initialization_sensitivity = initialization_sensitivity,
    evaluation_uncertainty = list(method = "not_estimated", source = "actual EvaluationResult$uncertainty",
      qualification_seed_bootstrap_is_separate = TRUE,
      limitations = c("Ten fixed synthetic datasets are not independent patients or studies.",
        "Overlapping training folds are dependent.",
        "No result establishes FDR control, clinical coverage, or broad robustness.")),
    failure_and_unrun_ledger = cells[statuses != "complete", , drop = FALSE],
    c06_publication = "not_created; synthetic qualification remains separate from C-06 evidence"
  )
}

rdy002_publish_final_manifest <- function(root) {
  writer_id <- paste0("manifest-", Sys.getpid(), "-", format(Sys.time(), "%Y%m%d%H%M%OS6"))
  lock <- rdy002_lock(root, writer_id)
  on.exit(rdy002_unlock(lock, writer_id), add = TRUE)
  journal <- rdy002_read_journal(root)
  summary <- rdy002_compile_qualification_summary(root, journal)
  files <- list.files(root, full.names = TRUE, recursive = TRUE, all.files = TRUE,
                      no.. = TRUE, include.dirs = FALSE)
  files <- files[file.exists(files) & !dir.exists(files)]
  files <- files[!grepl("(^|/)(\\.writer-lock|manifests)(/|$)", files)]
  normalized_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  artifacts <- lapply(files, function(path) list(
    path = substring(normalizePath(path, winslash = "/", mustWork = TRUE), nchar(normalized_root) + 2L),
    sha256 = rdy002_sha256_file(path), size_bytes = as.numeric(file.info(path)$size)
  ))
  names(artifacts) <- vapply(artifacts, `[[`, character(1L), "path")
  preflight_path <- file.path(root, "preflight", "report.rds")
  preflight <- if (file.exists(preflight_path)) readRDS(preflight_path) else NULL
  core <- list(
    schema = "RDY-002-final-manifest-1", run_id = journal$run_id,
    protocol_sha256 = preflight$identity$protocol_sha256 %||% NA_character_,
    source_sha256 = preflight$identity$source_sha256 %||% NA_character_,
    runtime_sha256 = preflight$identity$runtime_sha256 %||% NA_character_,
    started_unix = journal$started_unix, deadline_unix = journal$deadline_unix,
    native_fit_reservation_cap = 2550L, native_fit_reserved = journal$total_reserved_fits,
    actual_fits_known = sum(ifelse(is.na(journal$cells$actual_fits), 0L, journal$cells$actual_fits)),
    actual_fits_unknown_cells = sum(is.na(journal$cells$actual_fits) & journal$cells$status != "not_run"),
    automatic_retries = journal$automatic_retries,
    qualification = summary,
    supervisor = preflight$supervisor %||% NULL,
    privacy = "synthetic public data only; no real study inputs or C-06 evidence are included",
    artifacts = artifacts
  )
  core_hash <- rdy002_sha256_object(core)
  manifest <- list(core = core, core_sha256 = core_hash)
  dir.create(file.path(root, "manifests"), recursive = TRUE, showWarnings = FALSE)
  path <- file.path(root, "manifests", paste0("final-", core_hash, ".json"))
  if (!file.exists(path)) rdy002_write_json_atomic(manifest, path, overwrite = FALSE)
  checksum <- rdy002_sha256_file(path)
  checksum_path <- paste0(path, ".sha256")
  if (file.exists(checksum_path)) {
    if (!identical(trimws(readLines(checksum_path, warn = FALSE)[[1L]]), checksum)) {
      rdy002_abort("Existing final-manifest checksum does not match its JSON bytes.")
    }
  } else {
    temporary <- tempfile(pattern = ".manifest-sha256-", tmpdir = dirname(path))
    on.exit(unlink(temporary), add = TRUE)
    writeLines(checksum, temporary, useBytes = TRUE)
    if (!file.rename(temporary, checksum_path)) rdy002_abort("Could not publish final-manifest checksum.")
  }
  list(path = path, sha256 = checksum, qualification_status = summary$qualification_status,
       summary = summary)
}

rdy002_validate_manifest <- function(path) {
  if (!file.exists(path) || !file.exists(paste0(path, ".sha256"))) rdy002_abort("Checksummed RDY-002 manifest is incomplete.")
  expected <- trimws(readLines(paste0(path, ".sha256"), warn = FALSE)[[1L]])
  actual <- rdy002_sha256_file(path)
  if (!identical(expected, actual)) rdy002_abort("Final-manifest JSON checksum mismatch.")
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

rdy002_runner_path <- function() {
  script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(script_arg) == 1L) {
    raw <- sub("^--file=", "", script_arg[[1L]])
    candidates <- unique(c(raw, gsub("~+~", " ", raw, fixed = TRUE)))
    for (candidate in candidates) {
      candidate <- tryCatch(normalizePath(candidate, winslash = "/", mustWork = TRUE),
                            error = function(error) "")
      if (nzchar(candidate)) return(candidate)
    }
  }
  for (frame in rev(sys.frames())) {
    candidate <- tryCatch(normalizePath(frame$ofile, winslash = "/", mustWork = TRUE),
                          error = function(error) "")
    if (nzchar(candidate) && basename(candidate) == "run-c07-qualification.R") return(candidate)
  }
  installed <- system.file("qualification", "run-c07-qualification.R", package = "triomics")
  if (nzchar(installed) && file.exists(installed)) return(normalizePath(installed, winslash = "/"))
  ""
}

rdy002_bind_package_namespace <- function() {
  runner <- rdy002_runner_path()
  source_root <- if (nzchar(runner)) {
    tryCatch(normalizePath(file.path(dirname(runner), "..", ".."), winslash = "/", mustWork = TRUE),
             error = function(error) "")
  } else ""
  source_files <- if (nzchar(source_root) && dir.exists(file.path(source_root, "R"))) {
    list.files(file.path(source_root, "R"), pattern = "\\.R$", full.names = TRUE)
  } else character()
  ns <- NULL
  if (length(source_files)) {
    if (!requireNamespace("pkgload", quietly = TRUE)) {
      rdy002_abort("Source-tree runner requires pkgload to bind the exact checked-out triomics namespace.")
    }
    pkgload::load_all(source_root, quiet = TRUE)
    ns <- asNamespace("triomics")
  } else {
    ns <- tryCatch(loadNamespace("triomics"), error = function(error) NULL)
  }
  if (is.null(ns)) {
    if (!nzchar(source_root) || !dir.exists(file.path(source_root, "R")) || !requireNamespace("pkgload", quietly = TRUE)) {
      rdy002_abort("The installed triomics namespace is unavailable to the standalone runner.")
    }
    pkgload::load_all(source_root, quiet = TRUE)
    ns <- asNamespace("triomics")
  }
  env <- new.env(parent = ns)
  names <- ls(envir = .GlobalEnv, pattern = "^rdy002_")
  for (name in names) assign(name, get(name, envir = .GlobalEnv, inherits = FALSE), envir = env)
  for (name in names) {
    value <- get(name, envir = env, inherits = FALSE)
    if (is.function(value)) environment(value) <- env
    assign(name, value, envir = env)
  }
  invisible(env)
}

rdy002_parse_cli <- function(args) {
  if (!length(args)) rdy002_abort("Usage: run-c07-qualification.R <plan|preflight|execute|resume|status> --protocol FILE --protocol-markdown FILE --output-root DIR")
  command <- args[[1L]]
  rest <- args[-1L]
  options <- list()
  while (length(rest)) {
    key <- rest[[1L]]
    if (!startsWith(key, "--") || length(rest) < 2L) rdy002_abort("CLI arguments must be explicit --name value pairs.")
    options[[substring(key, 3L)]] <- rest[[2L]]
    rest <- rest[-c(1L, 2L)]
  }
  list(command = command, options = options)
}

rdy002_cli_exit_status <- function(result) {
  if (!is.list(result) || is.null(result$qualification_status)) return(0L)
  if (identical(result$qualification_status, "qualified")) 0L else 1L
}

rdy002_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) && identical(args[[1L]], "group-probe")) {
    if (length(args) != 5L) rdy002_abort("Internal group probe requires output root, run id, cell id and result path.")
    return(rdy002_group_cleanup_probe_main(args[[2L]], args[[3L]], args[[4L]], args[[5L]]))
  }
  if (length(args) && identical(args[[1L]], "watchdog")) {
    if (length(args) != 4L) rdy002_abort("Internal watchdog requires output root, run id and cell id.")
    return(rdy002_watchdog_main(args[[2L]], args[[3L]], args[[4L]]))
  }
  if (length(args) && identical(args[[1L]], "worker-observer")) {
    if (length(args) != 4L) rdy002_abort("Internal worker exit observer requires output root, run id and cell id.")
    return(rdy002_worker_exit_observer_main(args[[2L]], args[[3L]], args[[4L]]))
  }
  if (length(args) && identical(args[[1L]], "worker")) {
    if (length(args) != 4L) rdy002_abort("Internal worker requires output root, run id and cell id.")
    return(invisible(rdy002_worker_main(args[[2L]], args[[3L]], args[[4L]],
      wait_seconds = 60, bind_package = rdy002_bind_package_namespace)))
  }
  parsed <- rdy002_parse_cli(args)
  options <- parsed$options
  if (!parsed$command %in% c("plan", "preflight", "execute", "resume", "status")) {
    rdy002_abort("Unknown RDY-002 command.")
  }
  required <- c("protocol", "protocol-markdown", "output-root")
  if (!all(required %in% names(options))) rdy002_abort("Protocol JSON, protocol Markdown and output root are explicit required arguments.")
  protocol <- rdy002_load_protocol(options$protocol, options$`protocol-markdown`)
  root <- rdy002_validate_output_root(options$`output-root`)
  if (parsed$command %in% c("plan", "preflight")) {
    if (identical(parsed$command, "preflight")) {
      report <- rdy002_preflight(protocol, root)
      cat("RDY-002 preflight:", report$status, "\n")
    } else {
      rdy002_write_inputs(protocol, root)
      cat("RDY-002 plan written; zero native fits were run.\n")
    }
    return(invisible(TRUE))
  }
  if (identical(parsed$command, "status")) {
    print(rdy002_status_summary(root))
    return(invisible(TRUE))
  }
  if (!file.exists(file.path(root, "preflight", "report.rds"))) rdy002_abort("A passing no-fit preflight is required before execution.")
  expected <- readRDS(file.path(root, "preflight", "identity.rds"))
  current_source <- rdy002_package_source_identity()
  current_runtime <- rdy002_runtime_snapshot()
  current <- list(output_root = root, protocol_sha256 = attr(protocol, "rdy002_protocol_sha256"),
                  source_sha256 = current_source$source_sha256,
                  runtime_sha256 = rdy002_sha256_object(current_runtime))
  rdy002_validate_resume_identity(expected, current)
  verified_inputs <- rdy002_verify_inputs(protocol, root)
  plan <- verified_inputs$plan
  if (parsed$command == "execute" && file.exists(rdy002_journal_path(root))) rdy002_abort("Initial execute refuses an existing journal; use resume.")
  outcome <- rdy002_execute_plan(plan, root,
    execute_cell = function(cell, timeout, run_id) rdy002_launch_execute_cell(cell, timeout, run_id, root, protocol))
  manifest <- rdy002_publish_final_manifest(root)
  cat("RDY-002 evidence snapshot:", manifest$path, "\n")
  print(rdy002_status_summary(root))
  invisible(list(outcome = outcome, qualification_status = manifest$qualification_status,
    manifest_path = manifest$path, manifest_sha256 = manifest$sha256))
}

if (sys.nframe() == 0L) {
  tryCatch({
    cli_args <- commandArgs(trailingOnly = TRUE)
    if (length(cli_args) && identical(cli_args[[1L]], "watchdog")) {
      result <- rdy002_main(cli_args)
      watchdog_paths <- rdy002_watchdog_paths(cli_args[[2L]], cli_args[[4L]])
      receipt <- if (file.exists(watchdog_paths$receipt)) tryCatch(readRDS(watchdog_paths$receipt), error = function(error) NULL) else NULL
      qualified <- !is.null(receipt) && receipt$status %in% c(
        "parent_lost_cleanup_verified", "child_finished_cleanup_verified", "cancelled_cleanup_verified")
      quit(save = "no", status = if (qualified) 0L else 1L)
    }
    if (length(cli_args) && identical(cli_args[[1L]], "worker-observer")) {
      result <- rdy002_main(cli_args)
      quit(save = "no", status = if (is.list(result)) 0L else 1L)
    }
    if (length(cli_args) && identical(cli_args[[1L]], "group-probe")) {
      result <- rdy002_main(cli_args)
      quit(save = "no", status = if (identical(result$status, "qualified")) 0L else 1L)
    }
    if (length(cli_args) && identical(cli_args[[1L]], "worker")) {
      result <- rdy002_main(cli_args)
      if (!identical(result$status, "complete")) {
        message("RDY-002 worker refusal: ", result$status, ": ", result$reason %||% "no reason supplied")
      }
      quit(save = "no", status = if (identical(result$status, "complete")) 0L else 1L)
    }
    runner_env <- rdy002_bind_package_namespace()
    result <- get("rdy002_main", envir = runner_env, mode = "function")(cli_args)
    if (length(cli_args) && cli_args[[1L]] %in% c("execute", "resume")) {
      quit(save = "no", status = rdy002_cli_exit_status(result))
    }
    result
  }, error = function(error) {
    message("RDY-002 refusal: ", conditionMessage(error))
    quit(save = "no", status = 1L)
  })
}
