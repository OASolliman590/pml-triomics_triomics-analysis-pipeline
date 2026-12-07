triomics_string_endpoints <- function() {
  c(
    "https://version-12-5.string-db.org/api/tsv/network",
    "https://string-db.org/api/tsv/network"
  )
}

triomics_string_public_namespace <- function(value) {
  if (!triomics_d_nonempty_string(value) || !identical(value, trimws(value))) return(NULL)
  key <- tolower(gsub("[^[:alnum:]]", "", value))
  switch(
    key,
    ncbigene = "ncbi_gene",
    geneid = "ncbi_gene",
    entrezgene = "ncbi_gene",
    ncbientrezgene = "ncbi_gene",
    uniprot = "uniprot",
    uniprotkb = "uniprot",
    ensembl = "ensembl",
    ensemblgene = "ensembl",
    string = "string",
    stringdb = "string",
    NULL
  )
}

triomics_string_public_id <- function(namespace, identifier, taxon_id) {
  if (is.null(namespace) || !triomics_d_nonempty_string(identifier) ||
      !identical(identifier, trimws(identifier)) ||
      !grepl("^[1-9][0-9]{0,9}$", taxon_id)) return(FALSE)
  switch(
    namespace,
    ncbi_gene = grepl("^[1-9][0-9]*$", identifier),
    uniprot = grepl(
      "^(?:[OPQ][0-9][A-Z0-9]{3}[0-9]|[A-NR-Z][0-9][A-Z][A-Z0-9]{2}[0-9]|[A-NR-Z][0-9][A-Z0-9]{3}[0-9][A-Z0-9]{3}[0-9])(?:-[1-9][0-9]*)?$",
      identifier, perl = TRUE
    ),
    ensembl = grepl("^ENS[A-Z]*G[0-9]{11}(?:\\.[0-9]+)?$", identifier, perl = TRUE),
    string = grepl(paste0("^", taxon_id, "\\.(?:ENSP[0-9]{11}|STRING_[0-9]+)$"), identifier),
    FALSE
  )
}

triomics_string_http_client <- function(url, parameters) {
  allowed <- c("identifiers", "species", "required_score", "caller_identity")
  if (!identical(sort(names(parameters)), sort(allowed))) {
    stop("STRING transport received an unexpected request field.", call. = FALSE)
  }
  values <- vapply(allowed, function(name) as.character(parameters[[name]]), character(1L))
  query <- paste0(
    utils::URLencode(allowed, reserved = TRUE), "=",
    vapply(values, utils::URLencode, character(1L), reserved = TRUE)
  )
  request_url <- paste0(url, "?", paste(query, collapse = "&"))
  destination <- tempfile("triomics-string-response-")
  on.exit(unlink(destination), add = TRUE)
  utils::download.file(request_url, destination, quiet = TRUE, mode = "wb", method = "libcurl")
  bytes <- readBin(destination, what = "raw", n = file.info(destination)$size)
  list(status_code = 200L, body = rawToChar(bytes))
}

triomics_string_http_result <- function(response, taxon_id) {
  if (is.data.frame(response)) {
    table <- response
    status_code <- 200L
  } else {
    status_code <- if (is.list(response)) {
      suppressWarnings(as.integer(response$status_code %||% response$status %||% 200L))
    } else {
      200L
    }
    body <- if (is.raw(response)) rawToChar(response) else if (is.character(response) && length(response) == 1L) {
      response
    } else if (is.list(response)) {
      candidate <- response$body %||% response$content %||% response$data
      if (is.raw(candidate)) rawToChar(candidate) else if (is.character(candidate) && length(candidate) == 1L) {
        candidate
      } else {
        NULL
      }
    } else {
      NULL
    }
    if (length(status_code) != 1L || is.na(status_code) || status_code < 200L || status_code >= 300L ||
        is.null(body) || !nzchar(body)) {
      return(list(ok = FALSE, reason_code = "D_STRING_API_UNREACHABLE"))
    }
    table <- tryCatch(
      utils::read.delim(text = body, sep = "\t", header = TRUE, check.names = FALSE,
                        colClasses = "character", quote = "", comment.char = "", fill = TRUE),
      error = function(error) NULL
    )
  }
  required <- c("stringId_A", "stringId_B", "ncbiTaxonId", "score")
  if (is.null(table) || !all(required %in% names(table))) {
    return(list(ok = FALSE, reason_code = "D_STRING_API_UNREACHABLE"))
  }
  if (!nrow(table)) return(list(ok = TRUE, edges = list()))
  score <- suppressWarnings(as.numeric(table$score))
  row_taxon <- as.character(table$ncbiTaxonId)
  id_a <- as.character(table$stringId_A)
  id_b <- as.character(table$stringId_B)
  valid_id <- function(value) grepl(paste0("^", taxon_id, "\\.[A-Za-z0-9_.:-]+$"), value)
  keep <- is.finite(score) & score >= 0.7 & score <= 1 & !is.na(row_taxon) & row_taxon == taxon_id &
    !is.na(id_a) & !is.na(id_b) & id_a != id_b & valid_id(id_a) & valid_id(id_b)
  if (!any(keep)) return(list(ok = TRUE, edges = list()))
  indices <- which(keep)
  edges <- lapply(indices, function(index) {
    a_name <- if ("preferredName_A" %in% names(table)) as.character(table$preferredName_A[[index]]) else ""
    b_name <- if ("preferredName_B" %in% names(table)) as.character(table$preferredName_B[[index]]) else ""
    if (!length(a_name) || is.na(a_name) || !nzchar(a_name)) a_name <- id_a[[index]]
    if (!length(b_name) || is.na(b_name) || !nzchar(b_name)) b_name <- id_b[[index]]
    list(
      from = id_a[[index]], to = id_b[[index]],
      label_from = a_name, label_to = b_name,
      taxon_id = taxon_id, score = as.numeric(score[[index]])
    )
  })
  keys <- vapply(edges, function(edge) {
    paste(paste(sort(c(edge$from, edge$to)), collapse = "\r"), edge$taxon_id, sep = "\r")
  }, character(1L))
  edges <- edges[!duplicated(keys)]
  edges <- edges[order(vapply(edges, `[[`, character(1L), "from"),
                       vapply(edges, `[[`, character(1L), "to"),
                       vapply(edges, `[[`, numeric(1L), "score"), method = "radix")]
  list(ok = TRUE, edges = unname(edges))
}

triomics_string_cache_path <- function(cache_dir, request_sha256) {
  if (!triomics_d_nonempty_string(cache_dir) ||
      !grepl("^[0-9a-f]{64}$", request_sha256)) return(NULL)
  root <- tryCatch(
    triomics_d_create_directory_safely(
      cache_dir, "D_STRING_CACHE_UNSAFE", "The STRING cache path is invalid or crosses a symbolic link.",
      "string_cache_dir"
    ),
    error = function(error) NULL
  )
  if (is.null(root) || !dir.exists(root) || triomics_is_symlink(root)) return(NULL)
  file.path(root, paste0("string-v12.5-", request_sha256, ".json"))
}

triomics_string_cache_read <- function(path, request_sha256) {
  safe_path <- if (is.null(path)) NULL else tryCatch(
    triomics_d_secure_path(
      path, "D_STRING_CACHE_UNSAFE", "The STRING cache path is invalid or crosses a symbolic link.",
      "string_cache_path"
    ),
    error = function(error) NULL
  )
  if (is.null(safe_path) || !file.exists(safe_path) || dir.exists(safe_path) || triomics_is_symlink(safe_path)) {
    return(list(status = "missing"))
  }
  envelope <- tryCatch(jsonlite::read_json(safe_path, simplifyVector = FALSE), error = function(error) NULL)
  body <- if (is.list(envelope)) envelope$body else NULL
  if (!is.list(body) || !identical(as.character(body$request_sha256), request_sha256) ||
      !identical(as.character(envelope$cache_sha256), triomics_hash_text(triomics_canonical_json(body))) ||
      !identical(as.character(body$edges_sha256), triomics_hash_text(triomics_canonical_json(body$edges %||% list()))) ||
      !is.list(body$edges) || !is.list(body$source) || !triomics_d_nonempty_string(body$source$endpoint_used) ||
      !body$source$endpoint_used %in% triomics_string_endpoints() ||
      !as.character(body$source$network_version) %in% c("12.5", "unversioned_fallback") ||
      !is.list(body$source$endpoint_attempts)) {
    return(list(status = "invalid"))
  }
  list(status = "valid", body = body)
}

triomics_string_cache_write <- function(path, body) {
  safe_path <- if (is.null(path)) NULL else tryCatch(
    triomics_d_secure_path(
      path, "D_STRING_CACHE_UNSAFE", "The STRING cache path is invalid or crosses a symbolic link.",
      "string_cache_path"
    ),
    error = function(error) NULL
  )
  if (is.null(safe_path) || triomics_is_symlink(safe_path)) return(FALSE)
  envelope <- list(body = body, cache_sha256 = triomics_hash_text(triomics_canonical_json(body)))
  temporary <- tempfile(".string-cache-", tmpdir = dirname(safe_path), fileext = ".tmp")
  safe_temporary <- tryCatch(triomics_d_secure_path(
    temporary, "D_STRING_CACHE_UNSAFE", "The temporary STRING cache path crosses a symbolic link.",
    "string_cache_path"
  ), error = function(error) NULL)
  if (is.null(safe_temporary)) return(FALSE)
  temporary <- safe_temporary
  on.exit(unlink(temporary), add = TRUE)
  serialized <- triomics_canonical_json(envelope)
  written <- tryCatch({
    writeChar(serialized, temporary, eos = NULL, useBytes = TRUE)
    file.exists(temporary) && !dir.exists(temporary) && file.rename(temporary, safe_path)
  }, error = function(error) FALSE)
  isTRUE(written)
}

triomics_string_observations <- function(mappings) {
  if (!is.list(mappings) || is.data.frame(mappings)) return(list(ids_by_taxon = list(), invalid = 0L))
  candidates <- list()
  invalid <- 0L
  for (resource_id in names(mappings) %||% character()) {
    mapping <- mappings[[resource_id]]
    observations <- if (is.list(mapping)) mapping$observations else NULL
    if (!is.list(observations) || is.data.frame(observations)) next
    for (observation in observations) {
      if (!is.list(observation) || !identical(as.character(observation$mapping_status %||% ""), "mapped")) next
      nominations <- observation$nominations
      nominated <- is.list(nominations) && length(nominations) > 0L && all(vapply(nominations, function(item) {
        is.list(item) && triomics_d_nonempty_string(item$nomination_id) &&
          triomics_d_nonempty_string(item$source_branch) &&
          item$source_branch %in% c("primary_statistics", "integration", "integration_selection")
      }, logical(1L)))
      namespace <- triomics_string_public_namespace(as.character(observation$source_namespace %||% ""))
      identifier <- as.character(observation$source_id %||% "")
      taxon_id <- as.character(observation$taxon_id %||% "")
      if (!nominated || !triomics_string_public_id(namespace, identifier, taxon_id)) {
        invalid <- invalid + 1L
        next
      }
      candidates[[length(candidates) + 1L]] <- list(taxon_id = taxon_id, identifier = identifier)
    }
  }
  if (!length(candidates)) return(list(ids_by_taxon = list(), invalid = as.integer(invalid)))
  taxons <- sort(unique(vapply(candidates, `[[`, character(1L), "taxon_id")), method = "radix")
  ids_by_taxon <- stats::setNames(lapply(taxons, function(taxon_id) {
    sort(unique(vapply(Filter(function(item) identical(item$taxon_id, taxon_id), candidates),
                       `[[`, character(1L), "identifier")), method = "radix")
  }), taxons)
  list(ids_by_taxon = ids_by_taxon, invalid = as.integer(invalid))
}

triomics_string_fetch_taxon <- function(taxon_id, identifiers, cache_dir, network_policy, http_client) {
  endpoints <- triomics_string_endpoints()
  caller_identity <- "triomics"
  request_body <- list(
    network_version = "12.5", endpoints = endpoints,
    identifiers = identifiers, taxon_id = taxon_id,
    required_score = 700L, caller_identity = caller_identity
  )
  request_sha256 <- triomics_hash_text(triomics_canonical_json(request_body))
  cache_path <- triomics_string_cache_path(cache_dir, request_sha256)
  cached <- triomics_string_cache_read(cache_path, request_sha256)
  if (identical(cached$status, "valid")) {
    body <- cached$body
    return(list(
      status = "available", taxon_id = taxon_id, network_version = body$source$network_version,
      request_sha256 = request_sha256,
      edges = body$edges, edges_sha256 = body$edges_sha256,
      endpoint_used = body$source$endpoint_used,
      endpoint_attempts = body$source$endpoint_attempts,
      source = "cache", cache_path = basename(cache_path),
      cache_sha256 = triomics_hash_text(triomics_canonical_json(body))
    ))
  }
  allowed_policy <- is.character(network_policy) && length(network_policy) == 1L &&
    !is.na(network_policy) && identical(network_policy, "approved_reference_fetch_only")
  if (!allowed_policy) {
    return(triomics_string_unavailable_taxon(
      taxon_id, request_sha256, "D_STRING_API_UNREACHABLE",
      endpoint_attempts = list(), cache_status = cached$status
    ))
  }
  if (is.null(cache_path)) {
    return(triomics_string_unavailable_taxon(
      taxon_id, request_sha256, "D_STRING_CACHE_UNSAFE",
      endpoint_attempts = list(), cache_status = "unsafe"
    ))
  }
  attempts <- list()
  for (endpoint in endpoints) {
    parameters <- list(
      identifiers = paste(identifiers, collapse = "\r"), species = taxon_id,
      required_score = "700", caller_identity = caller_identity
    )
    response <- tryCatch(http_client(endpoint, parameters), error = function(error) NULL)
    parsed <- triomics_string_http_result(response, taxon_id)
    attempts[[length(attempts) + 1L]] <- list(
      endpoint = endpoint,
      status = if (isTRUE(parsed$ok)) "success" else "unavailable",
      reason_code = if (isTRUE(parsed$ok)) NULL else "D_STRING_API_UNREACHABLE"
    )
    if (!isTRUE(parsed$ok)) next
    source <- list(
      endpoint_used = endpoint, endpoint_attempts = attempts,
      network_version = if (identical(endpoint, endpoints[[1L]])) "12.5" else "unversioned_fallback",
      required_score = 700L, caller_identity = caller_identity
    )
    edges_sha256 <- triomics_hash_text(triomics_canonical_json(parsed$edges))
    body <- list(
      schema_version = 1L, request_sha256 = request_sha256,
      edges = parsed$edges, edges_sha256 = edges_sha256, source = source
    )
    if (!triomics_string_cache_write(cache_path, body)) {
      return(triomics_string_unavailable_taxon(
        taxon_id, request_sha256, "D_STRING_CACHE_WRITE_FAILED", endpoint,
        attempts, source = "live", cache_status = "write_failed"
      ))
    }
    readback <- triomics_string_cache_read(cache_path, request_sha256)
    if (!identical(readback$status, "valid")) {
      return(triomics_string_unavailable_taxon(
        taxon_id, request_sha256, "D_STRING_CACHE_READBACK_FAILED", endpoint,
        attempts, source = "live", cache_status = "readback_failed"
      ))
    }
    body <- readback$body
    return(list(
      status = "available", taxon_id = taxon_id, network_version = body$source$network_version,
      request_sha256 = request_sha256,
      edges = body$edges, edges_sha256 = body$edges_sha256,
      endpoint_used = body$source$endpoint_used,
      endpoint_attempts = body$source$endpoint_attempts,
      source = "live", cache_path = basename(cache_path),
      cache_sha256 = triomics_hash_text(triomics_canonical_json(body))
    ))
  }
  triomics_string_unavailable_taxon(
    taxon_id, request_sha256, "D_STRING_API_UNREACHABLE",
    endpoint_attempts = attempts, cache_status = cached$status
  )
}

triomics_string_unavailable_taxon <- function(taxon_id, request_sha256, reason_code,
                                               endpoint_used = NULL, endpoint_attempts = list(),
                                               source = "none", cache_status = NULL) {
  edges <- list()
  result <- list(
    status = "unavailable", reason_code = reason_code,
    taxon_id = taxon_id,
    network_version = if (identical(endpoint_used, triomics_string_endpoints()[[1L]])) {
      "12.5"
    } else if (identical(endpoint_used, triomics_string_endpoints()[[2L]])) {
      "unversioned_fallback"
    } else {
      "not_retrieved"
    },
    request_sha256 = request_sha256, edges = edges,
    edges_sha256 = triomics_hash_text(triomics_canonical_json(edges)),
    endpoint_used = endpoint_used, endpoint_attempts = endpoint_attempts,
    source = source
  )
  if (!is.null(cache_status)) result$cache_status <- cache_status
  result
}

triomics_string_networks <- function(mappings, cache_dir, network_policy,
                                     http_client = triomics_string_http_client) {
  observations <- triomics_string_observations(mappings)
  ids_by_taxon <- observations$ids_by_taxon
  if (!length(ids_by_taxon)) {
    empty_edges <- list()
    return(list(
      status = "unavailable", reason_code = "D_STRING_NO_ELIGIBLE_PUBLIC_IDS",
      network_version = "not_retrieved", required_score = 700L, caller_identity = "triomics",
      requests = list(), edges = empty_edges,
      edges_sha256 = triomics_hash_text(triomics_canonical_json(empty_edges)),
      invalid_observation_count = observations$invalid
    ))
  }
  if (!is.function(http_client)) {
    http_client <- triomics_string_http_client
  }
  policy <- if (is.character(network_policy) && length(network_policy) == 1L && !is.na(network_policy)) {
    network_policy
  } else {
    "offline"
  }
  requests <- lapply(names(ids_by_taxon), function(taxon_id) {
    triomics_string_fetch_taxon(taxon_id, ids_by_taxon[[taxon_id]], cache_dir,
                                policy, http_client)
  })
  names(requests) <- names(ids_by_taxon)
  successful <- vapply(requests, function(request) identical(request$status, "available"), logical(1L))
  edges <- unlist(lapply(requests[successful], `[[`, "edges"), recursive = FALSE, use.names = FALSE)
  status <- if (all(successful)) "available" else if (any(successful)) "partial" else "unavailable"
  network_versions <- unique(vapply(requests[successful], `[[`, character(1L), "network_version"))
  network_version <- if (!length(network_versions)) "not_retrieved" else if (length(network_versions) == 1L) {
    network_versions[[1L]]
  } else {
    "mixed"
  }
  reason_code <- if (identical(status, "unavailable")) {
    first <- Filter(function(request) !identical(request$status, "available"), requests)[[1L]]
    first$reason_code %||% "D_STRING_API_UNREACHABLE"
  } else if (identical(status, "partial")) {
    "D_STRING_API_UNREACHABLE"
  } else {
    NULL
  }
  list(
    status = status, reason_code = reason_code,
    network_version = network_version, required_score = 700L, caller_identity = "triomics",
    requests = requests, edges = unname(edges),
    edges_sha256 = triomics_hash_text(triomics_canonical_json(unname(edges))),
    invalid_observation_count = observations$invalid
  )
}
