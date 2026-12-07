triomics_prepared_clr_abort <- function(stage, code, message, key = "prepared_clr") {
  if (identical(stage, "B")) {
    triomics_b_abort(
      code, message, key,
      "Rerun Stage A from the current configuration and source bytes, then rerun Stage B."
    )
  }
  triomics_abort(
    code, message, key, module = "prepared_clr", stage = "A",
    remediation = "Correct the declared CLR preparation inputs before writing the Stage A handoff."
  )
}

triomics_prepared_clr_block_ids <- function(config) {
  blocks <- config$blocks
  if (!is.list(blocks) || !length(blocks)) return(character())
  ids <- vapply(blocks, function(block) as.character(block$block_id), character(1L))
  methods <- vapply(blocks, function(block) {
    method <- block$preprocessing$transform$method
    if (!is.character(method) || length(method) != 1L || is.na(method)) "" else method
  }, character(1L))
  ids[methods == "clr"]
}

triomics_prepared_clr_add_input <- function(inputs, artifact_id, path, stage = "A") {
  if (!triomics_nonempty_string(artifact_id) || !file.exists(path) || dir.exists(path)) {
    triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_SCALE_INPUT",
      "A prepared CLR input file is missing or invalid.", artifact_id
    )
  }
  if (triomics_is_symlink(path)) {
    triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_SOURCE_PATH",
      "A prepared CLR source input cannot be a symlink.", artifact_id
    )
  }
  hash <- triomics_sha256(path)
  prior <- which(vapply(inputs, function(item) identical(item$artifact_id, artifact_id), logical(1L)))
  if (length(prior)) {
    if (length(prior) != 1L || !identical(inputs[[prior[[1L]]]]$sha256, hash)) {
      triomics_prepared_clr_abort(
        stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_SOURCE_HASH_MISMATCH",
        "A prepared CLR input identity is duplicated with different bytes.",
        artifact_id
      )
    }
    return(inputs)
  }
  c(inputs, list(list(artifact_id = artifact_id, sha256 = hash)))
}

triomics_prepared_clr_read_raw_assays <- function(root, config, ingested, config_sha, stage) {
  payload_relative <- file.path("A", "assays.json")
  envelope_relative <- file.path("A", "assays.envelope.json")
  payload_path <- triomics_b07_child_path(root, payload_relative)
  envelope_path <- triomics_b07_child_path(root, envelope_relative)
  if (!file.exists(payload_path) || !file.exists(envelope_path) || dir.exists(payload_path) ||
      dir.exists(envelope_path) || triomics_is_symlink(payload_path) ||
      triomics_is_symlink(envelope_path) || !triomics_validate_envelope(envelope_path)) {
    triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_ARTIFACT_HASH_MISMATCH",
      "The same-root raw Stage A assay artifact is missing or invalid.", payload_relative
    )
  }
  envelope <- triomics_b07_read_json(envelope_path, envelope_relative)
  payload <- triomics_b07_read_json(payload_path, payload_relative)
  expected_source_inputs <- unname(lapply(ingested$source_manifests, function(source) {
    list(artifact_id = as.character(source$source_id), sha256 = as.character(source$sha256))
  }))
  if (!identical(as.character(envelope$artifact_type), "assays") ||
      !identical(as.character(envelope$artifact_id), "stage-a-assays") ||
      !identical(as.character(envelope$run_id), "a-t02") ||
      !identical(as.character(envelope$status), "complete") ||
      !identical(as.character(envelope$study_id), as.character(config$study_id)) ||
      !identical(as.character(envelope$config_sha256), as.character(config_sha)) ||
      !identical(as.character(payload$schema_version), "2.0") ||
      !identical(as.character(payload$study_id), as.character(config$study_id)) ||
      !identical(triomics_canonical_json(envelope$inputs),
                 triomics_canonical_json(expected_source_inputs))) {
    triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_ARTIFACT_HASH_MISMATCH",
      "The raw Stage A assay envelope does not match this study, configuration, or source bytes.",
      envelope_relative
    )
  }
  payload_block_ids <- vapply(payload$blocks, function(block) as.character(block$block_id), character(1L))
  expected_block_ids <- vapply(config$blocks, function(block) as.character(block$block_id), character(1L))
  if (anyDuplicated(payload_block_ids) || !identical(payload_block_ids, expected_block_ids)) {
    triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_ARTIFACT_HASH_MISMATCH",
      "The raw Stage A assay block order differs from the configured block order.", "blocks"
    )
  }
  for (block_id in expected_block_ids) {
    observed <- payload$blocks[[match(block_id, payload_block_ids)]]
    expected <- triomics_assay_payload_block(block_id, ingested$assays[[block_id]])
    if (!identical(triomics_canonical_json(observed), triomics_canonical_json(expected))) {
      triomics_prepared_clr_abort(
        stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_ARTIFACT_HASH_MISMATCH",
        "The raw Stage A assay payload differs from the current ingested matrix.",
        paste0("blocks.", block_id)
      )
    }
  }
  list(
    payload_path = payload_path,
    envelope_path = envelope_path,
    payload_sha256 = triomics_sha256(payload_path),
    envelope_sha256 = triomics_sha256(envelope_path),
    payload = payload
  )
}

triomics_prepared_clr_upstream_inputs <- function(config, config_path, block_ids,
                                                 output_root, ingested, config_sha,
                                                 stage = "A") {
  if (is.null(config_path) || !triomics_nonempty_string(config_path) || !file.exists(config_path)) {
    triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_SOURCE_MISSING",
      "Prepared CLR requires the current configuration path.", "config_path"
    )
  }
  references <- tryCatch(
    triomics_check_config_references(config, config_path),
    error = function(error) triomics_prepared_clr_abort(
      stage, if (identical(stage, "B")) "B_PROVENANCE_SOURCE" else "A_SOURCE_MISSING",
      "A prepared CLR source reference is missing or changed.", "source_files"
    )
  )
  inputs <- list()
  source_ids <- vapply(config$sources, function(source) as.character(source$source_id), character(1L))
  for (source_id in source_ids) {
    path <- references$sources[[source_id]]
    inputs <- triomics_prepared_clr_add_input(inputs, source_id, path, stage)
    source <- config$sources[[match(source_id, source_ids)]]
    conversion <- source$conversion_manifest
    if (!is.null(conversion)) {
      conversion_path <- triomics_resolve_declared_input(
        conversion, paste0("sources.", source_id, ".conversion_manifest"), references$root
      )
      inputs <- triomics_prepared_clr_add_input(
        inputs, paste0(source_id, ".conversion_manifest"), conversion_path, stage
      )
    }
  }
  if (!any(vapply(config$sources, function(source) {
    identical(references$sources[[as.character(source$source_id)]], references$metadata)
  }, logical(1L)))) {
    inputs <- triomics_prepared_clr_add_input(inputs, "metadata_file", references$metadata, stage)
  }

  block_ids_in_config <- vapply(config$blocks, function(block) as.character(block$block_id), character(1L))
  for (block_id in block_ids) {
    block <- config$blocks[[match(block_id, block_ids_in_config)]]
    for (field in c("sample_map", "cell_mask")) {
      value <- block[[field]]
      if (is.null(value)) next
      path <- triomics_resolve_declared_input(
        value, paste0("blocks.", block_id, ".", field), references$root
      )
      inputs <- triomics_prepared_clr_add_input(
        inputs, paste0("prepared_clr.", field, ".", block_id), path, stage
      )
    }
  }
  assays <- triomics_prepared_clr_read_raw_assays(
    output_root, config, ingested, config_sha, stage
  )
  inputs <- triomics_prepared_clr_add_input(
    inputs, "stage-a-assays", assays$payload_path, stage
  )
  inputs <- triomics_prepared_clr_add_input(
    inputs, "stage-a-assays-envelope", assays$envelope_path, stage
  )
  inputs
}

triomics_prepared_clr_context <- function(config, block_ids) {
  analyses <- config$analyses
  uses <- vapply(analyses, function(analysis) {
    ids <- as.character(unlist(analysis$block_ids, use.names = FALSE))
    any(block_ids %in% ids)
  }, logical(1L))
  contexts <- vapply(analyses[uses], function(analysis) {
    value <- analysis$preparation_context_id
    if (!is.character(value) || length(value) != 1L || is.na(value)) "" else value
  }, character(1L))
  contexts <- unique(contexts[nzchar(contexts)])
  if (length(contexts) != 1L) {
    triomics_prepared_clr_abort(
      "A", "A_CONFIG_OPERATION",
      "Stage A CLR handoff needs one declared preparation context across its analyzed blocks.",
      "preparation_context_id"
    )
  }
  contexts[[1L]]
}

triomics_prepared_clr_feature_records <- function(registry) {
  fields <- names(registry)
  lapply(seq_len(nrow(registry)), function(i) {
    stats::setNames(lapply(fields, function(field) {
      value <- registry[[field]][[i]]
      if (length(value) != 1L || is.na(value)) NULL else as.character(value)
    }), fields)
  })
}

triomics_prepared_clr_reference_features <- function(parameters) {
  references <- parameters$reference_features
  if (is.list(references) && length(references) && all(vapply(references, function(item) {
    is.list(item) && "feature_key" %in% names(item)
  }, logical(1L)))) {
    return(vapply(references, function(item) as.character(item$feature_key), character(1L)))
  }
  as.character(unlist(references, use.names = FALSE))
}

triomics_prepared_clr_state_parameters <- function(fit_state) {
  parameters <- fit_state$learned_parameters$clr
  if (is.null(parameters)) parameters <- fit_state$learned_parameters$lipid_clr
  parameters
}

triomics_prepared_clr_encode_block <- function(block_id, assay, fit_state, state_ref,
                                                state_file_sha256, registry,
                                                source_id, raw_source_sha256,
                                                raw_assay_sha256, raw_mask_sha256,
                                                source_mask_sha256) {
  output_scale <- as.character(fit_state$output_scale)
  if (!output_scale %in% c("clr_log2", "clr_ln")) {
    triomics_prepared_clr_abort(
      "A", "A_STATE_PARTIAL", "Native CLR preparation did not produce a declared CLR scale.", block_id
    )
  }
  if (!identical(as.character(rownames(assay)), as.character(fit_state$feature_keys))) {
    triomics_prepared_clr_abort(
      "A", "A_STATE_FEATURES", "Prepared CLR matrix order differs from its fitted feature identity.", block_id
    )
  }
  fit_registry <- registry[match(as.character(fit_state$feature_keys), as.character(registry$feature_key)),
                           , drop = FALSE]
  if (anyNA(match(as.character(fit_state$feature_keys), as.character(registry$feature_key)))) {
    triomics_prepared_clr_abort(
      "A", "A_STATE_FEATURES", "Prepared CLR features do not match the raw feature registry.", block_id
    )
  }
  fit_registry$scale <- rep(output_scale, nrow(fit_registry))
  clr_parameters <- triomics_prepared_clr_state_parameters(fit_state)
  if (!is.list(clr_parameters) || !length(clr_parameters$reference_features)) {
    triomics_prepared_clr_abort(
      "A", "A_STATE_PARTIAL", "Native CLR preparation omitted its fitted reference identity.", block_id
    )
  }
  encoded <- triomics_assay_payload_block(block_id, assay)
  encoded$values <- lapply(seq_len(nrow(assay)), function(i) {
    lapply(seq_len(ncol(assay)), function(j) {
      value <- assay[i, j]
      if (is.na(value)) NULL else sprintf("%.17g", as.numeric(value))
    })
  })
  encoded$values_encoding <- "decimal_17_roundtrip"
  encoded$profile_id <- as.character(fit_state$profile_id)
  encoded$quantity <- as.character(fit_state$output_quantity)
  encoded$input_quantity <- as.character(fit_state$input_quantity)
  encoded$input_scale <- as.character(fit_state$input_scale)
  encoded$output_scale <- output_scale
  encoded$training_unit_ids <- unname(as.character(fit_state$training_unit_ids))
  encoded$training_unit_hash <- as.character(fit_state$training_unit_hash)
  encoded$feature_registry <- triomics_prepared_clr_feature_records(fit_registry)
  encoded$reference_features <- unname(triomics_prepared_clr_reference_features(clr_parameters))
  encoded$reference_hash <- as.character(clr_parameters$reference_hash)
  encoded$log_base <- as.numeric(clr_parameters$log_base)
  encoded$zero_policy <- as.character(clr_parameters$zero_policy)
  encoded$zero_value <- clr_parameters$zero_value
  encoded$operation_order <- fit_state$operation_order
  encoded$operation_hash <- as.character(fit_state$operation_hash)
  encoded$source_id <- as.character(source_id)
  encoded$raw_source_sha256 <- as.character(raw_source_sha256)
  encoded$raw_assay_sha256 <- as.character(raw_assay_sha256)
  encoded$raw_mask_sha256 <- as.character(raw_mask_sha256)
  encoded$fit_input_assay_sha256 <- as.character(fit_state$fit_input_hashes$assay)
  encoded$fit_input_mask_sha256 <- as.character(fit_state$fit_input_hashes$mask)
  encoded$source_mask_sha256 <- if (is.null(source_mask_sha256)) NULL else as.character(source_mask_sha256)
  encoded$prepared_assay_sha256 <- triomics_hash_text(triomics_canonical_json(
    triomics_matrix_payload(assay)
  ))
  encoded$fit_state_ref <- list(
    path = file.path("A", "prepared-clr-states", basename(state_ref$path)),
    state_id = as.character(state_ref$state_id),
    state_hash = as.character(state_ref$state_hash),
    file_sha256 = as.character(state_file_sha256)
  )
  encoded
}

triomics_write_prepared_clr_artifact <- function(ingested, config, config_path, output,
                                                 config_sha, privacy_class) {
  block_ids <- triomics_prepared_clr_block_ids(config)
  if (!length(block_ids)) return(invisible(NULL))
  context_id <- triomics_prepared_clr_context(config, block_ids)
  root <- triomics_b07_output_root(output, create = TRUE)
  inputs <- triomics_prepared_clr_upstream_inputs(
    config, config_path, block_ids, root, ingested, config_sha, stage = "A"
  )
  payload_path <- triomics_b07_child_path(root, file.path("A", "prepared-clr.json"))
  state_dir <- triomics_b07_child_path(root, file.path("A", "prepared-clr-states"))

  assembled <- triomics_assemble_study(ingested, alignment = "union")
  block_config_ids <- vapply(config$blocks, function(block) as.character(block$block_id), character(1L))
  source_ids <- vapply(config$sources, function(source) as.character(source$source_id), character(1L))
  block_records <- list()
  for (block_id in block_ids) {
    block_config <- config$blocks[[match(block_id, block_config_ids)]]
    triomics_export_ensure_profile(block_config$profile)
    single_block <- assembled
    single_block$experiments <- assembled$experiments[block_id]
    single_block$assays <- assembled$assays[block_id]
    single_block$masks <- assembled$masks[block_id]
    single_block$sample_maps <- assembled$sample_maps[block_id]
    sample_ids <- colnames(single_block$experiments[[block_id]])
    preparation <- prepare_fit(single_block, list(
      preparation_context_id = context_id,
      training_unit_ids = as.character(sample_ids),
      seed = as.integer(config$execution$seed),
      state_dir = state_dir,
      blocks = list(list(
        block_id = block_id,
        profile_id = block_config$profile,
        operations = triomics_c02_block_operations(block_config)
      ))
    ))
    state_ref <- preparation$state_refs[[block_id]]
    state_path <- triomics_b07_child_path(root, file.path("A", "prepared-clr-states", state_ref$path))
    fit_state <- triomics_read_state(state_ref, state_dir)
    assay <- SummarizedExperiment::assay(preparation$experiments[[block_id]], "analysis")
    storage.mode(assay) <- "double"
    raw_se <- assembled$experiments[[block_id]]
    raw_assay <- SummarizedExperiment::assay(raw_se, "analysis")
    raw_mask <- SummarizedExperiment::assay(raw_se, "original_mask")
    raw_assay_hash <- triomics_hash_text(triomics_canonical_json(triomics_matrix_payload(raw_assay)))
    raw_mask_hash <- triomics_hash_text(triomics_canonical_json(triomics_matrix_payload(raw_mask)))
    if (!identical(fit_state$fit_input_hashes$assay, raw_assay_hash) ||
        !identical(fit_state$fit_input_hashes$mask, raw_mask_hash)) {
      triomics_prepared_clr_abort(
        "A", "A_STATE_STALE", "Native CLR state does not bind to the current raw assay and mask.", block_id
      )
    }
    raw_registry <- ingested$feature_registry[
      as.character(ingested$feature_registry$block_id) == block_id, , drop = FALSE
    ]
    source_id <- as.character(raw_registry$source_id[[1L]])
    ingested_source_ids <- vapply(ingested$source_manifests, function(source) {
      as.character(source$source_id)
    }, character(1L))
    source_index <- match(source_id, ingested_source_ids)
    source_sha256 <- as.character(ingested$source_manifests[[source_index]]$sha256)
    cell_mask <- block_config$cell_mask
    mask_sha256 <- if (is.null(cell_mask)) NULL else {
      references <- triomics_check_config_references(config, config_path)
      triomics_sha256(triomics_resolve_declared_input(
        cell_mask, paste0("blocks.", block_id, ".cell_mask"), references$root
      ))
    }
    block_records[[block_id]] <- triomics_prepared_clr_encode_block(
      block_id = block_id,
      assay = assay,
      fit_state = fit_state,
      state_ref = state_ref,
      state_file_sha256 = triomics_sha256(state_path),
      registry = raw_registry,
      source_id = source_id,
      raw_source_sha256 = source_sha256,
      raw_assay_sha256 = raw_assay_hash,
      raw_mask_sha256 = raw_mask_hash,
      source_mask_sha256 = mask_sha256
    )
  }

  payload <- list(
    schema_version = "2.0",
    artifact_type = "prepared_clr",
    artifact_id = "stage-a-prepared-clr",
    study_id = as.character(ingested$study_id),
    run_id = "a-t02",
    status = "complete",
    config_sha256 = as.character(config_sha),
    preparation_context_id = context_id,
    matrix_origin = "stage_a_native_preparation",
    preparation_refit = FALSE,
    inputs = inputs,
    blocks = block_records
  )
  triomics_write_json_atomic(payload, payload_path)
  envelope <- triomics_artifact_envelope(
    artifact_type = "prepared_clr",
    artifact_id = "stage-a-prepared-clr",
    study_id = as.character(ingested$study_id),
    run_id = "a-t02",
    status = "complete",
    config_sha256 = as.character(config_sha),
    payload = payload_path,
    producer_commit = "not-recorded",
    inputs = inputs,
    reason_codes = character(),
    privacy_class = privacy_class
  )
  envelope$preparation_context_id <- context_id
  triomics_write_envelope(envelope, triomics_b07_child_path(
    root, file.path("A", "prepared-clr.envelope.json")
  ))
  envelope_path <- triomics_b07_child_path(root, file.path("A", "prepared-clr.envelope.json"))
  artifact_ref <- list(
      artifact_id = as.character(envelope$artifact_id),
      run_id = as.character(envelope$run_id),
      study_id = as.character(envelope$study_id),
      config_sha256 = as.character(envelope$config_sha256),
      preparation_context_id = context_id,
      block_ids = unname(block_ids),
      payload_path = file.path("A", "prepared-clr.json"),
      envelope_path = file.path("A", "prepared-clr.envelope.json"),
      payload_sha256 = triomics_sha256(payload_path),
      envelope_sha256 = triomics_sha256(envelope_path)
  )
  input_hash <- function(id) {
    hit <- Filter(function(input) identical(as.character(input$artifact_id), id), inputs)
    if (length(hit) != 1L) {
      triomics_prepared_clr_abort("A", "A_STATE_PARTIAL", "Prepared CLR commitment input is missing.", id)
    }
    as.character(hit[[1L]]$sha256)
  }
  commitment <- list(
    schema_version = "2.0",
    run_id = "a-t02",
    study_id = as.character(ingested$study_id),
    stage = "A",
    status = "complete",
    config_sha256 = as.character(config_sha),
    raw_assays = list(
      payload_path = file.path("A", "assays.json"),
      payload_sha256 = input_hash("stage-a-assays"),
      envelope_path = file.path("A", "assays.envelope.json"),
      envelope_sha256 = input_hash("stage-a-assays-envelope")
    ),
    prepared_clr = artifact_ref
  )
  triomics_write_json_atomic(
    commitment,
    triomics_b07_child_path(root, file.path("registries", "prepared-clr.json"))
  )
  invisible(list(artifact_ref = artifact_ref, commitment = commitment))
}

triomics_prepared_clr_decode_assay <- function(block) {
  feature_keys <- as.character(unlist(block$feature_keys, use.names = FALSE))
  sample_ids <- as.character(unlist(block$sample_ids, use.names = FALSE))
  rows <- block$values
  if (!identical(as.character(block$values_encoding), "decimal_17_roundtrip") ||
      !length(feature_keys) || !length(sample_ids) || length(rows) != length(feature_keys) ||
      anyNA(feature_keys) || anyNA(sample_ids) || anyDuplicated(feature_keys) ||
      anyDuplicated(sample_ids) || !is.list(rows)) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE", "Prepared CLR feature or unit identity is invalid.", "blocks"
    )
  }
  matrix <- matrix(NA_real_, nrow = length(feature_keys), ncol = length(sample_ids),
                   dimnames = list(feature_keys, sample_ids))
  for (i in seq_along(feature_keys)) {
    if (!is.list(rows[[i]]) || length(rows[[i]]) != length(sample_ids)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR values do not match their declared dimensions.", "values"
      )
    }
    for (j in seq_along(sample_ids)) {
      value <- rows[[i]][[j]]
      if (is.null(value)) next
      if (!is.character(value) || length(value) != 1L || is.na(value) ||
          !grepl("^-?(?:[0-9]+(?:[.][0-9]*)?|[.][0-9]+)(?:[eE][+-]?[0-9]+)?$", value)) {
        triomics_prepared_clr_abort(
          "B", "B_PROVENANCE_SOURCE", "Prepared CLR numeric encoding is invalid.", "values"
        )
      }
      numeric_value <- suppressWarnings(as.numeric(value))
      if (length(numeric_value) != 1L || (!is.na(numeric_value) && !is.finite(numeric_value))) {
        triomics_prepared_clr_abort(
          "B", "B_PROVENANCE_SOURCE", "Prepared CLR contains a non-numeric or non-finite value.", "values"
        )
      }
      matrix[i, j] <- numeric_value
    }
  }
  matrix
}

triomics_prepared_clr_registry_from_ingested <- function(ingested, block_id, feature_keys,
                                                         output_scale) {
  registry <- ingested$feature_registry[
    as.character(ingested$feature_registry$block_id) == block_id, , drop = FALSE
  ]
  positions <- match(feature_keys, as.character(registry$feature_key))
  if (anyNA(positions) || anyDuplicated(positions)) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE", "Prepared CLR features cannot be joined to the raw FeatureRegistry.",
      paste0("blocks.", block_id, ".feature_keys")
    )
  }
  registry <- registry[positions, , drop = FALSE]
  registry$scale <- rep(output_scale, nrow(registry))
  registry
}

triomics_prepared_clr_operation_match <- function(config_block, fit_state) {
  requested <- triomics_c02_block_operations(config_block)
  frozen <- fit_state$operation_order
  fit_ops <- lapply(frozen, function(operation) {
    operation$input_scale <- NULL
    operation$output_scale <- NULL
    operation$apply <- NULL
    operation
  })
  requested <- lapply(requested, function(operation) {
    operation$apply <- NULL
    operation
  })
  length(fit_ops) == length(requested) && all(vapply(seq_along(requested), function(i) {
    requested_names <- names(requested[[i]])[!vapply(requested[[i]], is.null, logical(1L))]
    all(requested_names %in% names(fit_ops[[i]])) && all(vapply(requested_names, function(name) {
      identical(
        triomics_canonical_json(requested[[i]][[name]]),
        triomics_canonical_json(fit_ops[[i]][[name]])
      )
    }, logical(1L)))
  }, logical(1L)))
}

triomics_read_prepared_clr <- function(output, config, ingested, required_block_ids = NULL,
                                       config_path = NULL) {
  if (!is.null(required_block_ids) &&
      !length(as.character(unlist(required_block_ids, use.names = FALSE)))) return(NULL)
  block_ids <- triomics_prepared_clr_block_ids(config)
  if (!length(block_ids)) return(NULL)
  if (is.null(config_path)) config_path <- attr(config, "config_path")
  if (!triomics_nonempty_string(config_path) || !file.exists(config_path)) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE", "Stage B cannot verify the current configuration bytes.", "config_path"
    )
  }
  if (!is.null(required_block_ids)) {
    requested <- as.character(unlist(required_block_ids, use.names = FALSE))
    if (any(!requested %in% block_ids)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "A required CLR block is absent from the configured preparation.",
        "required_block_ids"
      )
    }
  }
  expected_config_hash <- triomics_sha256(config_path)
  root <- triomics_b07_output_root(output, create = FALSE)
  expected_inputs <- triomics_prepared_clr_upstream_inputs(
    config, config_path, block_ids, root, ingested, expected_config_hash, stage = "B"
  )
  payload_relative <- file.path("A", "prepared-clr.json")
  envelope_relative <- file.path("A", "prepared-clr.envelope.json")
  payload_path <- triomics_b07_child_path(root, payload_relative)
  envelope_path <- triomics_b07_child_path(root, envelope_relative)
  if (!file.exists(payload_path) || !file.exists(envelope_path) || dir.exists(payload_path) ||
      dir.exists(envelope_path) || triomics_is_symlink(payload_path) || triomics_is_symlink(envelope_path) ||
      !triomics_validate_envelope(envelope_path)) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE", "The same-root Stage A prepared CLR artifact is missing or invalid.",
      payload_relative
    )
  }
  envelope <- triomics_b07_read_json(envelope_path, envelope_relative)
  payload <- triomics_b07_read_json(payload_path, payload_relative)
  if (!identical(as.character(envelope$artifact_type), "prepared_clr") ||
      !identical(as.character(envelope$artifact_id), "stage-a-prepared-clr") ||
      !identical(as.character(envelope$run_id), "a-t02") ||
      !identical(as.character(envelope$status), "complete") ||
      !identical(as.character(envelope$study_id), as.character(config$study_id)) ||
      !identical(as.character(envelope$config_sha256), expected_config_hash) ||
      !identical(as.character(payload$schema_version), "2.0") ||
      !identical(as.character(payload$artifact_type), "prepared_clr") ||
      !identical(as.character(payload$artifact_id), "stage-a-prepared-clr") ||
      !identical(as.character(payload$run_id), "a-t02") ||
      !identical(as.character(payload$status), "complete") ||
      !identical(as.character(payload$study_id), as.character(config$study_id)) ||
      !identical(as.character(payload$config_sha256), expected_config_hash) ||
      !identical(as.character(payload$matrix_origin), "stage_a_native_preparation") ||
      !identical(payload$preparation_refit, FALSE) ||
      !identical(triomics_canonical_json(envelope$inputs), triomics_canonical_json(expected_inputs)) ||
      !identical(triomics_canonical_json(payload$inputs), triomics_canonical_json(expected_inputs)) ||
      !identical(sort(names(payload$blocks)), sort(block_ids))) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE",
      "Stage A prepared CLR provenance does not match this run, configuration, and raw source bytes.",
      payload_relative
    )
  }
  context_id <- triomics_prepared_clr_context(config, block_ids)
  if (!identical(as.character(payload$preparation_context_id), context_id) ||
      !identical(as.character(envelope$preparation_context_id), context_id)) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE", "Prepared CLR uses a different preparation context.",
      "preparation_context_id"
    )
  }
  run_path <- triomics_b07_child_path(root, file.path("registries", "run.json"))
  commitment_path <- triomics_b07_child_path(root, file.path("registries", "prepared-clr.json"))
  if (!file.exists(run_path) || dir.exists(run_path) || triomics_is_symlink(run_path) ||
      !file.exists(commitment_path) || dir.exists(commitment_path) || triomics_is_symlink(commitment_path)) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE", "The same-root Stage A run record or CLR commitment is missing or unsafe.",
      "registries/prepared-clr.json"
    )
  }
  run_record <- triomics_b07_read_json(run_path, "registries/run.json")
  commitment <- triomics_b07_read_json(commitment_path, "registries/prepared-clr.json")
  expected_run_ref <- list(
    artifact_id = as.character(envelope$artifact_id),
    run_id = as.character(envelope$run_id),
    study_id = as.character(envelope$study_id),
    config_sha256 = as.character(envelope$config_sha256),
    preparation_context_id = context_id,
    block_ids = unname(block_ids),
    payload_path = payload_relative,
    envelope_path = envelope_relative,
    payload_sha256 = as.character(envelope$payload_sha256),
    envelope_sha256 = triomics_sha256(envelope_path)
  )
  raw_payload_input <- Filter(function(input) {
    identical(as.character(input$artifact_id), "stage-a-assays")
  }, expected_inputs)
  raw_envelope_input <- Filter(function(input) {
    identical(as.character(input$artifact_id), "stage-a-assays-envelope")
  }, expected_inputs)
  expected_raw_ref <- list(
    payload_path = file.path("A", "assays.json"),
    payload_sha256 = if (length(raw_payload_input) == 1L) {
      as.character(raw_payload_input[[1L]]$sha256)
    } else {
      NULL
    },
    envelope_path = file.path("A", "assays.envelope.json"),
    envelope_sha256 = if (length(raw_envelope_input) == 1L) {
      as.character(raw_envelope_input[[1L]]$sha256)
    } else {
      NULL
    }
  )
  if (!identical(sort(names(run_record)), sort(c(
        "schema_version", "run_id", "study_id", "stage", "status"
      ))) ||
      !identical(as.character(run_record$run_id), "a-t02") ||
      !identical(as.character(run_record$stage), "A") ||
      !identical(as.character(run_record$status), "complete") ||
      !identical(as.character(run_record$study_id), as.character(config$study_id)) ||
      !identical(as.character(run_record$schema_version), "2.0") ||
      !identical(as.character(commitment$schema_version), "2.0") ||
      !identical(as.character(commitment$run_id), "a-t02") ||
      !identical(as.character(commitment$stage), "A") ||
      !identical(as.character(commitment$status), "complete") ||
      !identical(as.character(commitment$study_id), as.character(config$study_id)) ||
      !identical(as.character(commitment$config_sha256), expected_config_hash) ||
      length(raw_payload_input) != 1L || length(raw_envelope_input) != 1L ||
      !identical(triomics_canonical_json(commitment$raw_assays),
                 triomics_canonical_json(expected_raw_ref)) ||
      !identical(triomics_canonical_json(commitment$prepared_clr),
                 triomics_canonical_json(expected_run_ref))) {
    triomics_prepared_clr_abort(
      "B", "B_PROVENANCE_SOURCE",
      "The Stage A run commitment does not bind the raw and prepared assay payload and envelope bytes.",
      "registries/prepared-clr.json"
    )
  }

  assembled <- triomics_assemble_study(ingested, alignment = "union")
  config_block_ids <- vapply(config$blocks, function(block) as.character(block$block_id), character(1L))
  prepared_blocks <- list()
  for (block_id in block_ids) {
    block_payload <- payload$blocks[[block_id]]
    config_block <- config$blocks[[match(block_id, config_block_ids)]]
    if (!is.list(block_payload) || !identical(as.character(block_payload$block_id), block_id)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR block identity is invalid.", paste0("blocks.", block_id)
      )
    }
    state_ref <- block_payload$fit_state_ref
    if (!is.list(state_ref) || !triomics_nonempty_string(state_ref$path) ||
        !grepl("^A/prepared-clr-states/[^/\\\\]+[.]json$", state_ref$path)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR fit-state reference is not local to this run.",
        paste0("blocks.", block_id, ".fit_state_ref")
      )
    }
    state_relative <- as.character(state_ref$path)
    state_path <- triomics_b07_child_path(root, state_relative)
    state_dir <- triomics_b07_child_path(root, file.path("A", "prepared-clr-states"))
    state_ref_for_read <- list(
      path = basename(state_relative),
      state_id = as.character(state_ref$state_id),
      state_hash = as.character(state_ref$state_hash)
    )
    if (!file.exists(state_path) || dir.exists(state_path) || triomics_is_symlink(state_path) ||
        !identical(triomics_sha256(state_path), as.character(state_ref$file_sha256))) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR fit-state bytes are missing or changed.", state_relative
      )
    }
    fit_state <- tryCatch(triomics_read_state(state_ref_for_read, state_dir), error = function(error) NULL)
    if (is.null(fit_state) || !identical(fit_state$block_id, block_id) ||
        !identical(fit_state$profile_id, as.character(config_block$profile)) ||
        !triomics_prepared_clr_operation_match(config_block, fit_state)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR fit state does not match the declared profile operations.",
        paste0("blocks.", block_id, ".fit_state_ref")
      )
    }
    raw_se <- assembled$experiments[[block_id]]
    raw_assay <- SummarizedExperiment::assay(raw_se, "analysis")
    raw_mask <- SummarizedExperiment::assay(raw_se, "original_mask")
    actual_assay_hash <- triomics_hash_text(triomics_canonical_json(triomics_matrix_payload(raw_assay)))
    actual_mask_hash <- triomics_hash_text(triomics_canonical_json(triomics_matrix_payload(raw_mask)))
    expected_state_mask_lineage <- triomics_mask_lineage(raw_mask, as.character(fit_state$feature_keys))
    if (!identical(actual_assay_hash, as.character(block_payload$fit_input_assay_sha256)) ||
        !identical(actual_mask_hash, as.character(block_payload$fit_input_mask_sha256)) ||
        !identical(actual_assay_hash, as.character(fit_state$fit_input_hashes$assay)) ||
        !identical(actual_mask_hash, as.character(fit_state$fit_input_hashes$mask)) ||
        !identical(actual_assay_hash, as.character(block_payload$raw_assay_sha256)) ||
        !identical(actual_mask_hash, as.character(block_payload$raw_mask_sha256)) ||
        !identical(triomics_canonical_json(expected_state_mask_lineage),
                   triomics_canonical_json(fit_state$mask_lineage)) ||
        !identical(as.character(fit_state$training_unit_hash), triomics_hash_text(
          triomics_canonical_json(as.character(fit_state$training_unit_ids))
        )) ||
        !identical(as.character(fit_state$training_unit_ids), as.character(colnames(raw_assay)))) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR input masks or fitted unit order do not match current A inputs.",
        paste0("blocks.", block_id, ".fit_input_hashes")
      )
    }
    input_source <- Filter(function(input) {
      identical(as.character(input$artifact_id), as.character(block_payload$source_id))
    }, expected_inputs)
    mask_input_id <- paste0("prepared_clr.cell_mask.", block_id)
    input_mask <- Filter(function(input) identical(as.character(input$artifact_id), mask_input_id),
                         expected_inputs)
    recorded_mask_hash <- block_payload$source_mask_sha256
    if (!is.null(recorded_mask_hash)) recorded_mask_hash <- as.character(recorded_mask_hash)
    expected_mask_hash <- if (length(input_mask)) as.character(input_mask[[1L]]$sha256) else NULL
    if (length(input_source) != 1L || length(input_mask) > 1L ||
        !identical(as.character(block_payload$raw_source_sha256), as.character(input_source[[1L]]$sha256)) ||
        !identical(recorded_mask_hash, expected_mask_hash)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR raw source or cell-mask file hashes do not match.",
        paste0("blocks.", block_id, ".source_sha256")
      )
    }
    assay <- triomics_prepared_clr_decode_assay(block_payload)
    output_scale <- as.character(fit_state$output_scale)
    matrix_hash <- triomics_hash_text(triomics_canonical_json(triomics_matrix_payload(assay)))
    if (!identical(rownames(assay), as.character(fit_state$feature_keys)) ||
        !identical(colnames(assay), as.character(fit_state$training_unit_ids)) ||
        !identical(as.character(block_payload$output_scale), output_scale) ||
        !identical(as.character(block_payload$input_scale), as.character(fit_state$input_scale)) ||
        !identical(as.character(block_payload$prepared_assay_sha256), matrix_hash) ||
        !identical(as.character(block_payload$fit_input_assay_sha256), actual_assay_hash) ||
        !identical(as.character(block_payload$fit_input_mask_sha256), actual_mask_hash)) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR matrix identity, scale, or content hash is inconsistent.",
        paste0("blocks.", block_id)
      )
    }
    fit_registry <- triomics_prepared_clr_registry_from_ingested(
      ingested, block_id, rownames(assay), output_scale
    )
    registry_records <- triomics_prepared_clr_feature_records(fit_registry)
    if (!identical(
      triomics_canonical_json(block_payload$feature_registry),
      triomics_canonical_json(registry_records)
    )) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR feature identities or scales differ from the raw registry.",
        paste0("blocks.", block_id, ".feature_registry")
      )
    }
    clr_parameters <- triomics_prepared_clr_state_parameters(fit_state)
    if (!identical(as.character(block_payload$reference_hash), as.character(clr_parameters$reference_hash)) ||
        !identical(as.character(unlist(block_payload$reference_features, use.names = FALSE)),
                   triomics_prepared_clr_reference_features(clr_parameters)) ||
        !identical(as.numeric(block_payload$log_base), as.numeric(clr_parameters$log_base)) ||
        !identical(as.character(block_payload$zero_policy), as.character(clr_parameters$zero_policy))) {
      triomics_prepared_clr_abort(
        "B", "B_PROVENANCE_SOURCE", "Prepared CLR reference or zero-rule identity is inconsistent.",
        paste0("blocks.", block_id, ".reference_features")
      )
    }
    prepared_blocks[[block_id]] <- list(
      block_id = block_id,
      assay = assay,
      feature_registry = fit_registry,
      fit_state = fit_state,
      scale = output_scale,
      training_unit_ids = as.character(fit_state$training_unit_ids),
      feature_keys = as.character(fit_state$feature_keys),
      raw_source_sha256 = as.character(block_payload$raw_source_sha256),
      raw_mask_sha256 = actual_mask_hash
    )
  }
  list(
    blocks = prepared_blocks,
    artifact_ref = list(
      artifact_id = as.character(envelope$artifact_id),
      run_id = as.character(envelope$run_id),
      study_id = as.character(envelope$study_id),
      config_sha256 = as.character(envelope$config_sha256),
      preparation_context_id = as.character(payload$preparation_context_id),
      payload_path = payload_relative,
      envelope_path = envelope_relative,
      payload_sha256 = as.character(envelope$payload_sha256),
      envelope_sha256 = triomics_sha256(envelope_path)
    ),
    inputs = expected_inputs
  )
}
