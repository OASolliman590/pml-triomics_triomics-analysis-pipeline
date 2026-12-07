testthat::test_that("signed ORA separates families and cameraPR uses one measured statistic per entity", {
  keys <- letters[1:8]
  ids <- c("X", "X", "Y", "Y", "Z", "U", "V", "W")
  effect <- c(1, -3, 2, 4, -1, 0, 1, 1)
  statistic <- c(1, -7, 2, 4, -3, NA, 0.5, 2)
  rows <- lapply(seq_along(keys), function(i) list(effect = effect[i], statistic = statistic[i],
                                                    statistic_name = "moderated_t"))
  resolved <- list(source_branch = "primary_statistics", nomination_feature_keys = keys[c(1, 3, 5)],
                   producer_rows = stats::setNames(rows, keys))
  included <- Map(function(key, id) list(feature_key = key, entity_id = id), keys, ids)
  universe <- list(source = "measured", ids = unique(ids), included = included)
  sets <- list(list(set_id = "alpha", eligible = TRUE, members = c("X", "Y", "Z")),
               list(set_id = "beta", eligible = TRUE, members = c("Y", "U")),
               list(set_id = "gamma", eligible = TRUE, members = "V"))
  inventory <- list(qualified = TRUE, status = "full_unselected")
  mapping <- list(rule = "unique", status = "compatible")
  run <- function() triomics_ora_signed_results(resolved, universe, sets, inventory, mapping, 0.02)
  result <- run()
  testthat::expect_equal(result$directional$discordant_entity_count, 1L)
  for (dir in c("up", "down")) {
    expected <- if (dir == "up") "Y" else "Z"
    u <- universe
    u$ids <- setdiff(u$ids, "X")
    testthat::expect_equal(result$directional[[dir]], triomics_ora_family(u, sets, expected, inventory, mapping))
  }
  scores <- c(X = -7, Y = 4, Z = -3, W = 2, V = 0.5)
  index <- stats::setNames(lapply(sets, function(s) which(names(scores) %in% s$members)),
                           c("alpha", "beta", "gamma"))
  ref <- limma::cameraPR(scores, index, inter.gene.cor = 0.02, directional = TRUE, sort = FALSE)
  testthat::expect_equal(result$cameraPR$na_statistic_count, 1L)
  testthat::expect_equal(result$cameraPR$n_statistics, 5L)
  testthat::expect_equal(vapply(result$cameraPR$sets, `[[`, numeric(1), "q"), ref$FDR)
  members <- list(alpha = c("X","Y","Z"), beta = c("Y","U"), gamma = "V")
  edges <- triomics_enrichment_edges(members)
  testthat::expect_equal(edges, data.frame(from = "alpha", to = "beta"))
  unsigned <- triomics_ora_family(universe, sets, c("X", "Y", "Z"), inventory, mapping)
  claim <- list(status = "complete", identity = list(claim_id = "synthetic"), measured_universe = universe,
                set_family = list(result = c(unsigned, result), declared = sets))
  dest <- tempfile("fig5-")
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  fig <- triomics_render_figure_enrichment(list(claim), dest)
  testthat::expect_match(fig$html, "data:image/png;base64,", fixed = TRUE)
  testthat::expect_true(all(file.exists(file.path(dest, c("fig5-enrichment.png", "fig5-enrichment.pdf")))))
  testthat::expect_identical(triomics_render_figure_enrichment(list(), dest)$status, "unavailable")
  resolved$producer_rows <- lapply(resolved$producer_rows, function(r) { r$statistic <- NA_real_; r })
  testthat::expect_identical(run()$cameraPR$status, "unavailable")
  inventory$qualified <- FALSE
  testthat::expect_identical(run()$directional$status, "unavailable")
  resolved$source_branch <- "integration_selection"
  testthat::expect_identical(run()$directional$status, "not_applicable")
})
