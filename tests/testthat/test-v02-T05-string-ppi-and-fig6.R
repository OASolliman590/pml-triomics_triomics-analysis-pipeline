triomics_v02_t05_mapped_observation <- function(namespace, source_id, taxon_id = "9606",
                                                mapping_status = "mapped", nomination = TRUE) {
  nominations <- if (isTRUE(nomination)) list(list(
    nomination_id = paste(rep("a", 64L), collapse = ""),
    source_branch = "primary_statistics",
    sample_id = "synthetic_sample_sentinel",
    statistic = 123.45
  )) else list()
  list(source_namespace = namespace, source_id = source_id, taxon_id = taxon_id,
       mapping_status = mapping_status, nominations = nominations)
}

triomics_v02_t05_tsv <- function(taxon_id = "9606") {
  prefix <- taxon_id
  paste(
    "stringId_A\tstringId_B\tpreferredName_A\tpreferredName_B\tncbiTaxonId\tscore",
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000355109\tTP53\tMDM2\t", taxon_id, "\t0.95"),
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000400123\tTP53\tMDM4\t", taxon_id, "\t0.7"),
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000355109\tTP53\tMDM2\t", taxon_id, "\t0.9"),
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000355110\tTP53\tLOW\t", taxon_id, "\t0.69"),
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000355111\tTP53\tHIGH\t", taxon_id, "\t1.01"),
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000355112\tTP53\tMISSING_TAXON\t\t0.99"),
    paste0(prefix, ".ENSP00000354587\t", prefix, ".ENSP00000355113\tTP53\tWRONG_TAXON\t10090\t0.99"),
    sep = "\n"
  )
}

testthat::test_that("STRING requests only sorted, nominated public IDs and hashes qualified TSV edges", {
  mappings <- list(resource = list(observations = list(
    triomics_v02_t05_mapped_observation("UniProtKB", "Q9Y261"),
    triomics_v02_t05_mapped_observation("NCBI Gene", "7157"),
    triomics_v02_t05_mapped_observation("uniprot", "P12345"),
    triomics_v02_t05_mapped_observation("NCBI Gene", "999", mapping_status = "unmapped"),
    triomics_v02_t05_mapped_observation("synthetic_gene", "SYN-GENE-001"),
    triomics_v02_t05_mapped_observation("Ensembl", "not-an-ensembl-id"),
    triomics_v02_t05_mapped_observation("NCBI Gene", "100", nomination = FALSE)
  )))
  calls <- list()
  testthat::local_mocked_bindings(
    triomics_string_http_client = function(url, parameters) {
      calls[[length(calls) + 1L]] <<- list(url = url, parameters = parameters)
      list(status_code = 200L, body = triomics_v02_t05_tsv())
    },
    .package = "triomics"
  )
  cache <- tempfile("t05-string-cache-")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  output <- triomics_string_networks(mappings, cache,
                                     "approved_reference_fetch_only")
  testthat::expect_identical(output$status, "available")
  testthat::expect_length(calls, 1L)
  testthat::expect_identical(calls[[1L]]$url, triomics_string_endpoints()[[1L]])
  parameters <- calls[[1L]]$parameters
  testthat::expect_setequal(names(parameters), c("identifiers", "species", "required_score", "caller_identity"))
  testthat::expect_identical(parameters$identifiers, paste(c("7157", "P12345", "Q9Y261"), collapse = "\r"))
  testthat::expect_identical(parameters$species, "9606")
  testthat::expect_identical(parameters$required_score, "700")
  testthat::expect_identical(parameters$caller_identity, "triomics")
  testthat::expect_false(grepl("synthetic_sample_sentinel|statistic|SYN-GENE", paste(unlist(parameters), collapse = " ")))
  testthat::expect_length(output$edges, 2L)
  testthat::expect_true(all(vapply(output$edges, function(edge) edge$score >= 0.7 && edge$score <= 1, logical(1L))))
  testthat::expect_identical(output$network_version, "12.5")
  testthat::expect_true(triomics_sha256_text(output$edges_sha256))
  testthat::expect_identical(output$edges_sha256, triomics_hash_text(triomics_canonical_json(output$edges)))
})

testthat::test_that("STRING cache is verified offline and a corrupt cache is not used", {
  mappings <- list(resource = list(observations = list(
    triomics_v02_t05_mapped_observation("UniProtKB", "P12345"),
    triomics_v02_t05_mapped_observation("UniProtKB", "Q9Y261")
  )))
  cache <- tempfile("t05-string-cache-")
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  live <- triomics_string_networks(mappings, cache, "approved_reference_fetch_only",
    http_client = function(url, parameters) list(status_code = 200L, body = triomics_v02_t05_tsv()))
  testthat::expect_identical(live$status, "available")
  cache_files <- list.files(cache, pattern = "^string-v12\\.5-.*\\.json$", full.names = TRUE)
  testthat::expect_length(cache_files, 1L)
  offline <- triomics_string_networks(mappings, cache, "offline",
    http_client = function(url, parameters) stop("offline cache must not call the transport"))
  testthat::expect_identical(offline$status, "available")
  testthat::expect_identical(offline$requests[[1L]]$source, "cache")
  testthat::expect_identical(offline$edges, live$edges)
  testthat::expect_identical(offline$edges_sha256, live$edges_sha256)
  writeLines("{corrupt", cache_files[[1L]])
  corrupt <- triomics_string_networks(mappings, cache, "offline",
    http_client = function(url, parameters) stop("offline corrupt cache must not call the transport"))
  testthat::expect_identical(corrupt$status, "unavailable")
  testthat::expect_identical(corrupt$reason_code, "D_STRING_API_UNREACHABLE")
})

testthat::test_that("STRING records the unversioned fallback endpoint accurately", {
  mappings <- list(resource = list(observations = list(
    triomics_v02_t05_mapped_observation("UniProtKB", "P12345")
  )))
  calls <- character()
  cache <- tempfile("t05-string-fallback-")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  output <- triomics_string_networks(mappings, cache,
    "approved_reference_fetch_only", http_client = function(url, parameters) {
      calls <<- c(calls, url)
      if (identical(url, triomics_string_endpoints()[[1L]])) return(list(status_code = 503L, body = ""))
      list(status_code = 200L, body = triomics_v02_t05_tsv())
    })
  testthat::expect_identical(output$status, "available")
  testthat::expect_identical(calls, triomics_string_endpoints())
  testthat::expect_identical(output$network_version, "unversioned_fallback")
  testthat::expect_identical(output$requests[[1L]]$endpoint_used, triomics_string_endpoints()[[2L]])
  testthat::expect_identical(output$requests[[1L]]$network_version, "unversioned_fallback")
  testthat::expect_length(output$requests[[1L]]$endpoint_attempts, 2L)
})

testthat::test_that("network requests are sorted per taxon and offline misses stay offline", {
  mappings <- list(resource = list(observations = list(
    triomics_v02_t05_mapped_observation("UniProtKB", "P12345", "10090"),
    triomics_v02_t05_mapped_observation("UniProtKB", "Q9Y261", "9606")
  )))
  seen_taxons <- character()
  cache <- tempfile("t05-string-taxa-")
  offline_cache <- tempfile("t05-string-offline-")
  partial_cache <- tempfile("t05-string-partial-")
  on.exit(unlink(c(cache, offline_cache, partial_cache), recursive = TRUE), add = TRUE)
  output <- triomics_string_networks(mappings, cache,
    "approved_reference_fetch_only", http_client = function(url, parameters) {
      seen_taxons <<- c(seen_taxons, parameters$species)
      list(status_code = 200L, body = triomics_v02_t05_tsv(parameters$species))
    })
  testthat::expect_identical(seen_taxons, c("10090", "9606"))
  testthat::expect_length(output$requests, 2L)
  partial <- triomics_string_networks(mappings, partial_cache, "approved_reference_fetch_only",
    http_client = function(url, parameters) {
      if (identical(parameters$species, "9606")) return(list(status_code = 503L, body = ""))
      list(status_code = 200L, body = triomics_v02_t05_tsv(parameters$species))
    })
  testthat::expect_identical(partial$status, "partial")
  testthat::expect_identical(partial$network_version, "12.5")
  testthat::expect_identical(triomics_ppi_panel_data(partial)$status, "partial")
  offline <- triomics_string_networks(mappings, offline_cache, "offline",
    http_client = function(url, parameters) stop("offline policy must not call the transport"))
  testthat::expect_identical(offline$status, "unavailable")
  testthat::expect_identical(offline$reason_code, "D_STRING_API_UNREACHABLE")
  testthat::expect_true(all(vapply(offline$requests, function(request) length(request$endpoint_attempts) == 0L, logical(1L))))
})

testthat::test_that("STRING cache creation rejects symlinked ancestors before transport", {
  root <- tempfile("t05-string-symlink-")
  target <- tempfile("t05-string-target-")
  dir.create(root)
  dir.create(target)
  on.exit(unlink(c(root, target), recursive = TRUE), add = TRUE)
  link <- file.path(root, "linked")
  testthat::expect_true(file.symlink(target, link))
  mappings <- list(resource = list(observations = list(
    triomics_v02_t05_mapped_observation("UniProtKB", "P12345")
  )))
  called <- FALSE
  output <- triomics_string_networks(mappings, file.path(link, "cache"),
    "approved_reference_fetch_only", http_client = function(url, parameters) {
      called <<- TRUE
      list(status_code = 200L, body = triomics_v02_t05_tsv())
    })
  testthat::expect_false(called)
  testthat::expect_identical(output$status, "unavailable")
  testthat::expect_identical(output$reason_code, "D_STRING_CACHE_UNSAFE")
  testthat::expect_false(dir.exists(file.path(target, "cache")))
})

testthat::test_that("Figure 6 draws only observed adjacent lipid transitions and records panel availability", {
  ppi <- list(status = "available", network_version = "12.5", edges = list(
    list(from = "9606.ENSP00000354587", to = "9606.ENSP00000355109",
         label_from = "TP53", label_to = "MDM2", taxon_id = "9606", score = 0.95),
    list(from = "9606.ENSP00000355109", to = "9606.ENSP00000400123",
         label_from = "MDM2", label_to = "MDM4", taxon_id = "9606", score = 0.8)
  ))
  lipid_mappings <- list(local = list(observations = list(
    list(mapping_status = "mapped", class = "PC", carbons = 16L, unsaturations = 0L),
    list(mapping_status = "mapped", class = "PC", carbons = 18L, unsaturations = 0L),
    list(mapping_status = "mapped", class = "PC", carbons = 18L, unsaturations = 1L),
    list(mapping_status = "mapped", class = "PC", carbons = 20L, unsaturations = 1L),
    list(mapping_status = "mapped", class = "PE", carbons = 16L, unsaturations = 0L),
    list(mapping_status = "unmapped", class = "PC", carbons = 20L, unsaturations = 2L),
    list(mapping_status = "mapped", class = "PC", carbons = 24L, unsaturations = 5L)
  )))
  figures <- tempfile("t05-fig6-")
  on.exit(unlink(figures, recursive = TRUE), add = TRUE)
  figure <- triomics_render_figure_networks(ppi, lipid_mappings, figures)
  testthat::expect_identical(figure$status, "available")
  testthat::expect_identical(figure$panels$ppi$status, "available")
  testthat::expect_identical(figure$panels$lipid$status, "available")
  testthat::expect_identical(figure$panels$lipid$edge_count, 3L)
  testthat::expect_setequal(vapply(figure$lipid_edges, `[[`, character(1L), "transition"),
                            c("potential_elongation", "potential_desaturation"))
  testthat::expect_match(figure$html, "data:image/png;base64,", fixed = TRUE)
  testthat::expect_true(all(file.exists(file.path(figures, c("fig6-networks.pdf", "fig6-networks.png")))))
  lipid_only_dir <- tempfile("t05-fig6-lipid-only-")
  on.exit(unlink(lipid_only_dir, recursive = TRUE), add = TRUE)
  lipid_only <- triomics_render_figure_networks(
    list(status = "unavailable", reason_code = "D_STRING_API_UNREACHABLE", edges = list()),
    lipid_mappings, lipid_only_dir
  )
  testthat::expect_identical(lipid_only$status, "available")
  testthat::expect_identical(lipid_only$panels$ppi$reason_code, "D_STRING_API_UNREACHABLE")
  no_panels_dir <- tempfile("t05-fig6-no-panels-")
  no_panels <- triomics_render_figure_networks(
    list(status = "unavailable", reason_code = "D_STRING_API_UNREACHABLE", edges = list()),
    list(local = list(observations = list())), no_panels_dir
  )
  testthat::expect_identical(no_panels$status, "unavailable")
  testthat::expect_identical(no_panels$panels$ppi$status, "unavailable")
  testthat::expect_identical(no_panels$panels$lipid$status, "unavailable")
  testthat::expect_false(dir.exists(no_panels_dir))
  empty_ppi_panel <- triomics_ppi_panel_data(list(status = "available", edges = list()))
  testthat::expect_identical(empty_ppi_panel$status, "unavailable")
  testthat::expect_identical(empty_ppi_panel$reason_code, "D_STRING_NO_INTERACTIONS")
})

testthat::test_that("Figure 6 does not infer transitions from isolated or unmapped compositions", {
  lipid_mappings <- list(local = list(observations = list(
    list(mapping_status = "mapped", class = "PC", carbons = 16L, unsaturations = 0L),
    list(mapping_status = "unmapped", class = "PC", carbons = 18L, unsaturations = 0L)
  )))
  panel <- triomics_lipid_network_data(lipid_mappings)
  testthat::expect_identical(panel$status, "unavailable")
  testthat::expect_identical(panel$reason_code, "D_LIPID_NETWORK_NO_COMPOSITION_ADJACENCY")
  testthat::expect_equal(nrow(panel$edges), 0L)
})
