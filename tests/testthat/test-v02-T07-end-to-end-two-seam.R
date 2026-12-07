t07_protein_ids <- c("P04637", "Q00987", "P00533", "P24941", "P31749",
                     "P28482", "P15056", "P01116", "P01112", "P01308")

t07_write_tsv <- function(x, path) {
  utils::write.table(x, path, sep = "\t", quote = FALSE, row.names = FALSE)
}

t07_two_seam_fixture <- function(full = FALSE, parent = tempdir()) {
  root <- tempfile("triomics v02 ticket 07 ", tmpdir = parent)
  dir.create(root, recursive = TRUE)
  source_data <- triomics_test_resource("examples", "data", "independent")
  source_metadata <- utils::read.delim(
    file.path(source_data, "metadata.tsv"), check.names = FALSE,
    stringsAsFactors = FALSE
  )
  source_metadata$subject_id <- paste0("T07_SUBJECT_", source_metadata$sample_id)
  metadata_path <- file.path(root, "metadata.tsv")
  utils::write.table(source_metadata, metadata_path, sep = "\t", quote = FALSE,
                     row.names = FALSE, col.names = TRUE)

  sample_ids <- as.character(source_metadata$sample_id)
  sample_map_path <- file.path(root, "sample-map.tsv")
  utils::write.table(
    data.frame(source_column = sample_ids, sample_id = sample_ids,
               stringsAsFactors = FALSE),
    sample_map_path, sep = "\t", quote = FALSE, row.names = FALSE,
    col.names = TRUE
  )
  assay_paths <- stats::setNames(vector("list", 2L), c("block_1", "block_2"))
  mask_paths <- assay_paths
  block_files <- list(
    block_1 = "proteomics.tsv",
    block_2 = "metabolomics.tsv"
  )
  for (block_id in names(block_files)) {
    assay_path <- file.path(root, block_files[[block_id]])
    stopifnot(file.copy(file.path(source_data, block_files[[block_id]]), assay_path))
    assay <- utils::read.delim(assay_path, check.names = FALSE,
                               stringsAsFactors = FALSE)
    if (full && identical(block_id, "block_1")) {
      assay[[1L]] <- t07_protein_ids
      treated <- source_metadata$sample_id[source_metadata$group == "treatment"]
      assay[1:2, treated] <- assay[1:2, treated] * 8
      assay[3:4, treated] <- assay[3:4, treated] / 8
      assay[10L, sample_ids[1:7]] <- NA_real_
      t07_write_tsv(assay, assay_path)
    }
    cell_values <- as.matrix(assay[, -1L, drop = FALSE])
    mask <- matrix("observed", nrow = nrow(assay), ncol = ncol(cell_values),
                   dimnames = list(NULL, colnames(cell_values)))
    mask[is.na(cell_values)] <- "missing"
    mask[1L, 2L] <- "imputed"
    mask_data <- data.frame(feature_id = assay[[1L]], mask,
                            check.names = FALSE, stringsAsFactors = FALSE)
    mask_path <- file.path(root, paste0(block_id, "-cell-mask.tsv"))
    utils::write.table(mask_data, mask_path, sep = "\t", quote = FALSE,
                       row.names = FALSE, col.names = TRUE)
    assay_paths[[block_id]] <- assay_path
    mask_paths[[block_id]] <- mask_path
  }

  intake <- list(
    schema_version = "1.0",
    study_id = if (full) "triomics_c_08_fixture" else "triomics_v02_t07_two_seam",
    sample_map = list(
      file = basename(sample_map_path), source_column = "source_column",
      sample_id_column = "sample_id"
    ),
    blocks = lapply(names(assay_paths), function(block_id) list(
      block_id = block_id,
      file = basename(assay_paths[[block_id]]),
      feature_id_column = "feature_id",
      formula_derived = FALSE,
      cell_mask = list(file = basename(mask_paths[[block_id]]))
    ))
  )
  intake_path <- file.path(root, "intake.yaml")
  yaml::write_yaml(intake, intake_path)

  bundle_dir <- file.path(root, "onboarded bundle")
  onboard_code <- triomics_main(c(
    "--stage", "onboard", "--intake", intake_path, "--output", bundle_dir
  ))

  config <- yaml::read_yaml(triomics_test_resource("examples", "tickets", "C-08.yaml"))
  config$study_id <- intake$study_id
  config$sources <- list(
    list(source_id = "sample_metadata", file = "metadata.tsv", format = "tsv",
         role = "sample_metadata", selection_history = "full_unselected",
         selection_evidence = "Synthetic Ticket 07 fixture metadata."),
    list(source_id = "block_1", file = "onboarded bundle/block_1.tsv", format = "tsv",
         role = "measurement_matrix", selection_history = "full_unselected",
         selection_evidence = "Synthetic Ticket 07 proteomics from native onboarding.",
         conversion_manifest = "onboarded bundle/block_1.conversion-manifest.json"),
    list(source_id = "block_2", file = "onboarded bundle/block_2.tsv", format = "tsv",
         role = "measurement_matrix", selection_history = "full_unselected",
         selection_evidence = "Synthetic Ticket 07 metabolomics from native onboarding.",
         conversion_manifest = "onboarded bundle/block_2.conversion-manifest.json")
  )
  config$metadata$file <- "metadata.tsv"
  config$metadata$column_types <- list(
    sample_id = "string", group = "factor", subject_id = "string"
  )
  config$metadata$factor_levels <- list(group = list("control", "treatment"))
  for (index in seq_along(config$blocks)) {
    block_id <- config$blocks[[index]]$block_id
    config$blocks[[index]]$source_refs <- as.list(config$blocks[[index]]$source_refs)
    config$blocks[[index]]$file <- paste0("onboarded bundle/", block_id, ".tsv")
    config$blocks[[index]]$sample_map <- "onboarded bundle/sample_map.tsv"
    config$blocks[[index]]$cell_mask <- paste0("onboarded bundle/", block_id, ".cell_mask.tsv")
    config$blocks[[index]]$measurement$original_mask_status <- "partly_known"
    config$blocks[[index]]$preprocessing$context_id <- "t07_shared_ctx"
  }
  for (index in seq_along(config$blocks)) {
    config$blocks[[index]]$preprocessing$transform <- list(
      method = "clr", zero_policy = "error", zero_value = NULL,
      reference_set = "all_retained", log_base = 2L
    )
  }
  config$analyses[[1L]]$preparation_context_id <- "t07_shared_ctx"
  config$analyses[[1L]]$statistics$effect_unit <- "clr_contrast"
  if (full) {
    config <- t07_add_clinical_and_annotation(config, root)
  } else {
    config$clinical <- list(enabled = FALSE, dictionary_file = NULL, observations_file = NULL,
                            links_file = NULL, objectives = list())
    config$execution$network_policy <- "offline"
  }

  config_path <- file.path(root, "two seam config.yaml")
  yaml::write_yaml(config, config_path)
  output_root <- file.path(root, "run output")
  dir.create(output_root, recursive = TRUE)
  writeLines("synthetic AppleDouble sidecar", file.path(root, "._fixture-sidecar"))
  writeLines("synthetic Desktop Services Store", file.path(root, ".DS_Store"))
  writeLines("synthetic AppleDouble sidecar", file.path(output_root, "._run-sidecar"))
  writeLines("synthetic Desktop Services Store", file.path(output_root, ".DS_Store"))

  list(
    root = root, onboard_code = onboard_code, config_path = config_path,
    bundle_dir = bundle_dir, output_root = output_root
  )
}

t07_add_clinical_and_annotation <- function(config, root) {
  clinical_dir <- triomics_test_resource("examples", "data", "c08")
  for (kind in c("observations", "links", "dictionary")) {
    filename <- paste0(kind, ".tsv")
    table <- utils::read.delim(file.path(clinical_dir, filename), check.names = FALSE,
                               colClasses = "character", na.strings = NULL)
    if (kind != "dictionary") {
      table$subject_id <- paste0("T07_SUBJECT_", table$sample_id)
      table$visit_id <- "V1"
      if (kind == "links") {
        table$link_id <- paste0("LINK_", table$sample_id)
        table$reference_time <- "2020-01-31"
      } else {
        table$time <- "2020-01-31"
      }
    }
    t07_write_tsv(table, file.path(root, filename))
    config$clinical[[paste0(kind, "_file")]] <- filename
  }
  objective <- config$clinical$objectives[[1L]]
  objective$mode <- "between_person"
  objective$time_window_ref <- "V1"
  for (key in c("baseline_visit_ref", "later_visit_ref", "horizon_days",
                "baseline_adjustment", "outcome_estimand")) objective[[key]] <- NULL
  config$clinical$objectives[[1L]] <- objective

  spec <- yaml::read_yaml(triomics_test_resource("examples", "tickets", "D-T04.yaml"))$annotation
  ora_dir <- triomics_test_resource("examples", "data", "d-ora")
  meta <- utils::read.delim(file.path(ora_dir, "gene-feature-metadata.tsv"), colClasses = "character")
  meta$feature_id <- t07_protein_ids
  t07_write_tsv(meta, file.path(root, "gene-feature-metadata.tsv"))
  config$blocks[[1L]]$feature_metadata <- "gene-feature-metadata.tsv"
  config$blocks[[1L]]$id_namespace <- "uniprot"
  mapping <- utils::read.delim(file.path(ora_dir, "gene-mapping.tsv"), colClasses = "character")
  mapping$source_id <- t07_protein_ids[match(mapping$source_id, sprintf("SYN_1_%03d", 1:10))]
  mapping$source_namespace <- "uniprot"
  t07_write_tsv(mapping, file.path(root, "gene-mapping.tsv"))
  protocol <- jsonlite::read_json(file.path(ora_dir, "ora-protocol.json"), simplifyVector = FALSE)
  claim <- protocol$claims[[1L]]
  claim$analysis_id <- config$analyses[[1L]]$analysis_id
  claim$source_branch <- "primary_statistics"
  claim$claim_id <- "target_minus_reference"
  claim$integration_id <- NULL
  claim$source_namespace <- "uniprot"
  protocol$claims <- list(claim)
  triomics_write_json_atomic(protocol, file.path(root, "ora-protocol.json"))
  for (i in seq_along(spec$resources)) {
    filename <- basename(spec$resources[[i]]$local_file)
    spec$resources[[i]]$local_file <- filename
    spec$resources[[i]]$sha256 <- triomics_sha256(file.path(root, filename))
    spec$resources[[i]]$permitted_operation <- as.list(spec$resources[[i]]$permitted_operation)
  }
  request <- spec$requests[[1L]]
  request$analysis_id <- claim$analysis_id
  request$resource_ids <- as.list(request$resource_ids)
  spec$requests <- list(request, list(request_id = "gene_mapping", analysis_id = claim$analysis_id,
                                      route = "gene_reaction", resource_ids = list("d-ora-gene-map"),
                                      required = TRUE, protocol_ref = "synthetic-local-mapping"))
  config$annotation <- spec
  config$execution$network_policy <- "approved_reference_fetch_only"
  config
}

t07_read_assay_payload <- function(path, block_id) {
  payload <- jsonlite::read_json(path, simplifyVector = FALSE)
  blocks <- Filter(function(block) identical(as.character(block$block_id), block_id), payload$blocks)
  if (length(blocks) != 1L) stop("Expected one Stage A assay block.", call. = FALSE)
  block <- blocks[[1L]]
  rows <- lapply(block$values, function(row) as.numeric(unlist(row, use.names = FALSE)))
  matrix(unlist(rows, use.names = FALSE), nrow = length(rows), byrow = TRUE,
         dimnames = list(unlist(block$feature_keys, use.names = FALSE),
                         unlist(block$sample_ids, use.names = FALSE)))
}

t07_expected_log2_clr <- function(path) {
  table <- utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE)
  raw <- as.matrix(table[, -1L, drop = FALSE])
  storage.mode(raw) <- "double"
  logged <- log2(raw)
  expected <- sweep(logged, 2L, colMeans(logged), FUN = "-")
  rownames(expected) <- as.character(table[[1L]])
  expected
}

testthat::test_that("native onboarding preserves raw A assays, cell masks, and QC alongside the prepared CLR assay", {
  fixture <- t07_two_seam_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE, force = TRUE), add = TRUE)

  testthat::expect_identical(fixture$onboard_code, 0L)
  for (path in c(
    "block_1.tsv", "block_1.cell_mask.tsv", "block_2.tsv", "block_2.cell_mask.tsv",
    "sample_map.tsv", "conversion_manifest.json"
  )) {
    testthat::expect_true(file.exists(file.path(fixture$bundle_dir, path)),
                          info = paste("Onboarding did not emit", path))
  }
  a_code <- triomics_main(c(
    "--config", fixture$config_path, "--stage", "A", "--output", fixture$output_root
  ))
  testthat::expect_identical(a_code, 0L)

  config <- triomics_read_config(fixture$config_path)
  ingested <- triomics_ingest_configured_study(config, fixture$config_path)
  feature_key <- ingested$feature_registry$feature_key[[which(
    ingested$feature_registry$block_id == "block_2" &
      ingested$feature_registry$original_id == "SYN_3_001"
  )[[1L]]]]
  testthat::expect_identical(
    unname(ingested$original_masks$block_2[feature_key, "SYN_02"]), "known_imputed"
  )
  testthat::expect_true(file.exists(file.path(fixture$output_root, "A", "qc-summary.json")))
  testthat::expect_true(triomics_validate_envelope(
    file.path(fixture$output_root, "A", "qc-summary.envelope.json")
  ))

  observed <- t07_read_assay_payload(
    file.path(fixture$output_root, "A", "assays.json"), "block_2"
  )
  raw <- utils::read.delim(
    file.path(fixture$bundle_dir, "block_2.tsv"), check.names = FALSE,
    stringsAsFactors = FALSE
  )
  raw_matrix <- as.matrix(raw[, -1L, drop = FALSE])
  storage.mode(raw_matrix) <- "double"
  expected <- t07_expected_log2_clr(file.path(fixture$bundle_dir, "block_2.tsv"))
  testthat::expect_equal(unname(observed), unname(raw_matrix), tolerance = 1e-8,
                         info = "The legacy Stage A assay artifact remains the raw ingested matrix.")
  testthat::expect_false(isTRUE(all.equal(unname(observed), unname(expected), tolerance = 1e-8)),
                         info = "A raw matrix is not evidence of the declared CLR representation.")
})

testthat::test_that("B refuses a missing, changed or stale prepared CLR handoff", {
  fixture <- t07_two_seam_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  root <- fixture$output_root
  run_stage <- function(stage) triomics_main(c("--config", fixture$config_path, "--stage", stage,
                                             "--output", root))
  testthat::expect_identical(run_stage("A"), 0L)
  config <- triomics_read_config(fixture$config_path)
  ingested <- triomics_ingest_configured_study(config, fixture$config_path)
  verified <- triomics_read_prepared_clr(root, config, ingested, config_path = fixture$config_path)
  receipt <- jsonlite::read_json(file.path(root, "registries", "prepared-clr.json"),
                                 simplifyVector = FALSE)
  testthat::expect_identical(receipt$prepared_clr$payload_sha256,
                             triomics_sha256(file.path(root, "A", "prepared-clr.json")))
  testthat::expect_identical(receipt$raw_assays$payload_sha256,
                             triomics_sha256(file.path(root, "A", "assays.json")))
  for (id in c("block_1", "block_2")) {
    expected <- t07_expected_log2_clr(file.path(fixture$bundle_dir, paste0(id, ".tsv")))
    testthat::expect_equal(unname(verified$blocks[[id]]$assay), unname(expected), tolerance = 1e-8)
    testthat::expect_identical(verified$blocks[[id]]$scale, "clr_log2")
  }

  payload <- file.path(root, "A", "prepared-clr.json")
  envelope <- file.path(root, "A", "prepared-clr.envelope.json")
  refuse <- function() {
    testthat::expect_identical(run_stage("B"), 2L)
    testthat::expect_false(file.exists(file.path(root, "B", "block-results.json")))
  }
  saved <- paste0(payload, ".saved")
  stopifnot(file.rename(payload, saved))
  refuse()
  stopifnot(file.rename(saved, payload))
  for (path in c(payload, envelope, file.path(root, "A", "assays.json"),
                 file.path(fixture$bundle_dir, "block_2.cell_mask.tsv"))) {
    original <- readBin(path, "raw", n = file.size(path))
    if (identical(path, envelope)) {
      swapped <- jsonlite::read_json(path, simplifyVector = FALSE)
      swapped$study_id <- "different_synthetic_study"
      jsonlite::write_json(swapped, path, auto_unbox = TRUE, null = "null", digits = NA)
    } else if (endsWith(path, ".tsv")) {
      mask <- utils::read.delim(path, check.names = FALSE, colClasses = "character")
      mask[1L, "SYN_02"] <- "observed"
      t07_write_tsv(mask, path)
    } else {
      writeBin(c(original, charToRaw(" ")), path)
    }
    refuse()
    writeBin(original, path)
  }
  original_payload <- readBin(payload, "raw", n = file.size(payload))
  original_envelope <- readBin(envelope, "raw", n = file.size(envelope))
  altered <- jsonlite::read_json(payload, simplifyVector = FALSE)
  altered$blocks$block_1$values[[1L]][[1L]] <- 999
  jsonlite::write_json(altered, payload, auto_unbox = TRUE, null = "null", digits = NA)
  rehashed <- jsonlite::read_json(envelope, simplifyVector = FALSE)
  rehashed$payload_sha256 <- triomics_sha256(payload)
  jsonlite::write_json(rehashed, envelope, auto_unbox = TRUE, null = "null", digits = NA)
  refuse()
  writeBin(original_payload, payload)
  writeBin(original_envelope, envelope)
  sibling <- file.path(fixture$root, "foreign-prepared.json")
  stopifnot(file.rename(payload, sibling), file.symlink(sibling, payload))
  refuse()
  unlink(payload)
  stopifnot(file.rename(sibling, payload))
})

testthat::test_that("Stage B accepts the same native Stage A CLR representation", {
  fixture <- t07_two_seam_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE, force = TRUE), add = TRUE)
  testthat::expect_identical(fixture$onboard_code, 0L)
  a_code <- triomics_main(c(
    "--config", fixture$config_path, "--stage", "A", "--output", fixture$output_root
  ))
  testthat::expect_identical(a_code, 0L)

  config <- triomics_read_config(fixture$config_path)
  ingested <- triomics_ingest_configured_study(config, fixture$config_path)
  groups <- stats::setNames(as.character(ingested$sample_metadata$group),
                            ingested$sample_metadata$sample_id)
  block_ids <- unlist(config$analyses[[1L]]$block_ids, use.names = FALSE)
  expected_effects <- lapply(block_ids, function(block_id) {
    clr <- t07_expected_log2_clr(file.path(fixture$bundle_dir, paste0(block_id, ".tsv")))
    group <- groups[colnames(clr)]
    stopifnot(!anyNA(group), all(c("treatment", "control") %in% group))
    delta <- rowMeans(clr[, group == "treatment", drop = FALSE]) -
      rowMeans(clr[, group == "control", drop = FALSE])
    registry <- ingested$feature_registry[ingested$feature_registry$block_id == block_id, , drop = FALSE]
    keys <- registry$feature_key[match(rownames(clr), registry$original_id)]
    stopifnot(!anyNA(keys), !anyDuplicated(keys))
    stats::setNames(delta, keys)
  })
  names(expected_effects) <- block_ids
  testthat::expect_true(all(vapply(expected_effects, function(x) all(is.finite(x)), logical(1L))))

  b_code <- triomics_main(c(
    "--config", fixture$config_path, "--stage", "B", "--output", fixture$output_root
  ))
  if (identical(b_code, 0L)) {
    observed <- jsonlite::read_json(
      file.path(fixture$output_root, "B", "block-results.json"),
      simplifyVector = FALSE
    )
    for (block_id in block_ids) {
      observed_rows <- observed$blocks[[block_id]]$contrasts$target_minus_reference$rows
      expected_effect <- expected_effects[[block_id]]
      observed_effect <- stats::setNames(
        vapply(observed_rows, function(row) as.numeric(row$effect), numeric(1L)),
        vapply(observed_rows, function(row) as.character(row$feature_key), character(1L))
      )
      testthat::expect_equal(
        observed_effect[sort(names(observed_effect))],
        expected_effect[sort(names(expected_effect))], tolerance = 1e-8,
        info = paste("Stage B effects must be computed from prepared CLR values for", block_id)
      )
    }
  }
  testthat::expect_identical(
    b_code, 0L,
    info = "Stage B must consume a verified prepared CLR representation; an exit code alone is not acceptance."
  )
})

testthat::test_that("figure compendium fallback records unavailable without leaving compiler debris", {
  staging <- tempfile("triomics v02 T07 compendium fallback ")
  dir.create(file.path(staging, "figures"), recursive = TRUE)
  on.exit(unlink(staging, recursive = TRUE, force = TRUE), add = TRUE)
  pdf_path <- file.path(staging, "figures", "fig1-advisory-qc.pdf")
  grDevices::pdf(pdf_path, width = 4, height = 3)
  graphics::plot(c(1, 2), c(2, 1), main = "Synthetic QC fixture")
  grDevices::dev.off()

  result <- triomics_report_write_compendium(staging, pdflatex = "")
  testthat::expect_identical(result$status, "unavailable")
  testthat::expect_identical(result$reason, "pdflatex_unavailable")
  testthat::expect_identical(result$figures, list("figures/fig1-advisory-qc.pdf"))
  testthat::expect_true(file.exists(file.path(staging, "figures-compendium.tex")))
  testthat::expect_false(file.exists(file.path(staging, "figures-compendium.pdf")))
  testthat::expect_false(file.exists(file.path(staging, "figures-compendium.aux")))
  testthat::expect_false(file.exists(file.path(staging, "figures-compendium.log")))
  testthat::expect_identical(
    triomics_report_optional_asset_paths(staging),
    c("figures-compendium.tex", "figures/fig1-advisory-qc.pdf")
  )
})

testthat::test_that("figure compendium compiles the available synthetic figure", {
  staging <- tempfile("triomics v02 T07 compendium compile ")
  dir.create(file.path(staging, "figures"), recursive = TRUE)
  on.exit(unlink(staging, recursive = TRUE, force = TRUE), add = TRUE)
  pdf_path <- file.path(staging, "figures", "fig1-advisory-qc.pdf")
  grDevices::pdf(pdf_path, width = 4, height = 3)
  graphics::plot(c(1, 2), c(2, 1), main = "Synthetic QC fixture")
  grDevices::dev.off()

  result <- triomics_report_write_compendium(staging)
  if (nzchar(triomics_report_pdflatex())) {
    testthat::expect_identical(result$status, "available")
    compiled <- file.path(staging, "figures-compendium.pdf")
    testthat::expect_true(file.exists(compiled))
    testthat::expect_identical(readBin(compiled, what = "raw", n = 5L), charToRaw("%PDF-"))
    testthat::expect_false(file.exists(file.path(staging, "figures-compendium.aux")))
    testthat::expect_false(file.exists(file.path(staging, "figures-compendium.log")))
    testthat::expect_setequal(
      triomics_report_optional_asset_paths(staging),
      c("figures-compendium.tex", "figures-compendium.pdf", "figures/fig1-advisory-qc.pdf")
    )
  } else {
    testthat::expect_identical(result$status, "unavailable")
    testthat::expect_identical(result$reason, "pdflatex_unavailable")
    testthat::expect_true(file.exists(file.path(staging, "figures-compendium.tex")))
    testthat::expect_false(file.exists(file.path(staging, "figures-compendium.pdf")))
    testthat::expect_setequal(
      triomics_report_optional_asset_paths(staging),
      c("figures-compendium.tex", "figures/fig1-advisory-qc.pdf")
    )
  }
})

t07_string_mock <- function(url, parameters) {
  stopifnot(identical(url, triomics_string_endpoints()[[1L]]),
            identical(parameters$species, "9606"),
            identical(parameters$required_score, "700"),
            all(strsplit(parameters$identifiers, "\r", fixed = TRUE)[[1L]] %in% t07_protein_ids))
  list(status_code = 200L, body = paste(
    "stringId_A\tstringId_B\tpreferredName_A\tpreferredName_B\tncbiTaxonId\tscore",
    "9606.ENSP00000354587\t9606.ENSP00000355109\tTP53\tMDM2\t9606\t0.95", sep = "\n"
  ))
}

testthat::test_that("onboarded CLR assays produce a native seven-figure report and PDF compendium", {
  calls <- 0L
  testthat::local_mocked_bindings(triomics_string_http_client = function(url, parameters) {
    calls <<- calls + 1L
    t07_string_mock(url, parameters)
  }, .package = "triomics")
  evidence_root <- Sys.getenv("TRIOMICS_PACKET_EVIDENCE_ROOT", unset = "")
  fixture <- t07_two_seam_fixture(full = TRUE, parent = if (nzchar(evidence_root)) evidence_root else tempdir())
  if (!nzchar(evidence_root)) on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  root <- fixture$output_root
  testthat::expect_identical(fixture$onboard_code, 0L)
  # The first C invocation schedules a score endpoint for B. The second publishes its verified results.
  for (stage in c("A", "C", "B", "C", "D", "report")) {
    code <- triomics_main(c("--config", fixture$config_path, "--stage", stage, "--output", root))
    testthat::expect_identical(code, 0L, info = paste("Native stage", stage))
    if (code != 0L) stop("Stage ", stage, " did not complete", call. = FALSE)
  }
  testthat::expect_identical(calls, 1L)
  b <- jsonlite::read_json(file.path(root, "B", "block-results.json"), simplifyVector = FALSE)
  preparation <- b$preparation_summary$blocks$block_1
  testthat::expect_identical(as.integer(preparation$n_input_features), 10L)
  testthat::expect_identical(as.integer(preparation$n_fitted_features), 9L)
  testthat::expect_true(preparation$filter_applied)
  current <- triomics_d_validate_current_pointer(root, file.path(root, "registries", "current-D.json"))
  routes <- current$generation$payload$routes
  testthat::expect_identical(routes$gene_reaction$string_ppi$status, "available")
  primary <- Filter(function(x) identical(x$source_branch, "primary_statistics"),
                    routes$gene_reaction$nominations)
  testthat::expect_gt(length(primary), 0L)
  for (item in primary) {
    testthat::expect_identical(item$evidence$tested_row$feature_key, item$feature_key)
    testthat::expect_identical(as.integer(item$evidence$claim_ref$n_tested), 9L)
    testthat::expect_null(item$evidence$tested_rows)
  }
  claim <- routes$ora$claims[[1L]]
  testthat::expect_identical(claim$status, "complete")
  testthat::expect_identical(claim$set_family$result$directional$status, "available")
  testthat::expect_identical(claim$set_family$result$cameraPR$status, "available")

  report <- file.path(root, "report")
  manifest <- jsonlite::read_json(file.path(report, "report_manifest.json"), simplifyVector = FALSE)
  hashes <- stats::setNames(vapply(manifest$outputs, `[[`, character(1), "digest"),
                            vapply(manifest$outputs, `[[`, character(1), "path"))
  pdfs <- unlist(manifest$figure_compendium$figures, use.names = FALSE)
  testthat::expect_identical(manifest$figure_compendium$status, "available")
  fig_nums <- sub("^figures/fig([0-9]+)-.*", "\\1", pdfs)
  testthat::expect_true(all(as.character(1:7) %in% fig_nums))
  testthat::expect_true("figures/fig10-study-coverage.pdf" %in% pdfs)
  pngs <- sub("[.]pdf$", ".png", pdfs)
  tex <- readLines(file.path(report, "figures-compendium.tex"), warn = FALSE)
  html <- paste(readLines(file.path(report, "report.html"), warn = FALSE), collapse = "\n")
  for (path in c(pdfs, pngs, "figures-compendium.tex", "figures-compendium.pdf")) {
    testthat::expect_identical(hashes[[path]], triomics_sha256(file.path(report, path)))
  }
  for (i in seq_along(pdfs)) {
    testthat::expect_true(any(grepl(pdfs[[i]], tex, fixed = TRUE)))
    testthat::expect_true(grepl(triomics_figure_data_uri(file.path(report, pngs[[i]]), "image/png"),
                                html, fixed = TRUE))
  }
  testthat::expect_false(triomics_report_external_reference(html))
  testthat::expect_false(any(grepl("[.](aux|log)$|(^|/)[.]_", names(hashes))))
})

testthat::test_that("saved C matrix identity survives a CLR double round trip", {
  matrix <- matrix(c(log2(15.0358511) - log2(26.8453), 1 + 2^-52, -0, NA_real_),
                   nrow = 2L, dimnames = list(c("f1", "f2"), c("u1", "u2")))
  file <- tempfile(fileext = ".json")
  on.exit(unlink(file), add = TRUE)
  triomics_write_json_atomic(triomics_cnh_encode_r_value(matrix), file)
  node <- jsonlite::read_json(file, simplifyVector = FALSE)
  restored <- triomics_cnh_decode_r_value(node)
  testthat::expect_identical(digest::digest(restored, algo = "sha256"),
                             digest::digest(matrix, algo = "sha256"))
  node$values$values <- as.list(c(0.5, 0.25, 0, 0))
  testthat::expect_equal(as.vector(triomics_cnh_decode_r_value(node)), c(0.5, 0.25, 0, NA_real_))
})
