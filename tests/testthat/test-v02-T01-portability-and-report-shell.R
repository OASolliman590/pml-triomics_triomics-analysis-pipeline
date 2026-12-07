t01_copy_tree <- function(src, dst) {
  dir.create(dst, recursive = TRUE, showWarnings = FALSE)
  entries <- list.files(src, all.files = FALSE, full.names = FALSE, no.. = TRUE)
  for (entry in entries) {
    s <- file.path(src, entry)
    d <- file.path(dst, entry)
    if (dir.exists(s)) {
      t01_copy_tree(s, d)
    } else {
      file.copy(s, d, overwrite = TRUE)
    }
  }
}

testthat::test_that("DESCRIPTION lowers R floor to 4.3.0, declares approved deps only, and loads them", {
  repo_root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = TRUE)
  desc <- read.dcf(file.path(repo_root, "DESCRIPTION"))
  depends <- as.character(desc[1L, "Depends"])
  suggests <- as.character(desc[1L, "Suggests"])
  imports <- as.character(desc[1L, "Imports"])

  testthat::expect_match(depends, "R \\(>= 4\\.3\\.0\\)")
  testthat::expect_false(grepl("4\\.6\\.0", depends, fixed = TRUE))

  approved <- c("ggplot2", "patchwork", "ggrepel", "igraph", "graphlayouts", "scales", "readxl")
  declared <- paste(imports, suggests, sep = ",")
  for (pkg in approved) {
    testthat::expect_match(declared, paste0("\\b", pkg, "\\b"),
                           info = paste("Expected approved package in DESCRIPTION:", pkg))
    testthat::expect_true(requireNamespace(pkg, quietly = TRUE),
                          info = paste("Expected approved package to load:", pkg))
  }

  forbidden <- c("ggraph", "tidygraph", "viridis")
  for (pkg in forbidden) {
    testthat::expect_false(grepl(paste0("\\b", pkg, "\\b"), paste(depends, imports, suggests)),
                           info = paste("Forbidden package found in DESCRIPTION:", pkg))
  }

  r_sources <- list.files(file.path(repo_root, "R"), pattern = "\\.R$", full.names = TRUE)
  r_sources <- r_sources[!grepl("^\\._", basename(r_sources))]
  r_text <- paste(unlist(lapply(r_sources, readLines, warn = FALSE), use.names = FALSE), collapse = "\n")
  for (pkg in forbidden) {
    testthat::expect_false(grepl(paste0("\\b", pkg, "\\b"), r_text),
                           info = paste("Forbidden package referenced in R/:", pkg))
  }
})

testthat::test_that("CLI and provenance identity decode ~+~ spaces and ignore OS sidecars on R/*.R", {
  repo_root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = TRUE)
  base_tmp <- tempfile("t01-space-")
  spaced_root <- file.path(base_tmp, "dir with spaces")
  dir.create(spaced_root, recursive = TRUE)
  on.exit(unlink(base_tmp, recursive = TRUE, force = TRUE), add = TRUE)

  dir.create(file.path(spaced_root, "R"))
  dir.create(file.path(spaced_root, "exec"))
  dir.create(file.path(spaced_root, "inst", "exec"), recursive = TRUE)
  file.copy(file.path(repo_root, "DESCRIPTION"), file.path(spaced_root, "DESCRIPTION"))
  r_files <- list.files(file.path(repo_root, "R"), pattern = "\\.R$", full.names = TRUE)
  r_files <- r_files[!grepl("^\\._", basename(r_files))]
  file.copy(r_files, file.path(spaced_root, "R"))
  file.copy(file.path(repo_root, "inst", "exec", "triomics"), file.path(spaced_root, "inst", "exec", "triomics"))
  file.copy(file.path(repo_root, "exec", "triomics"), file.path(spaced_root, "exec", "triomics"))

  # Corrupt AppleDouble sidecar with .R suffix must be ignored by exec launcher
  writeLines("this is not valid R syntax {{{", file.path(spaced_root, "R", "._corrupt_sidecar.R"))
  writeLines("binary-ds-store", file.path(spaced_root, "R", ".DS_Store"))

  r_bin <- file.path(R.home("bin"), "R")
  for (rel_exec in list(c("inst", "exec", "triomics"), c("exec", "triomics"))) {
    encoded_exec <- do.call(file.path, c(list(file.path(base_tmp, "dir~+~with~+~spaces")), as.list(rel_exec)))
    out <- system2(
      r_bin,
      c("--vanilla", "--slave", paste0("--file=", encoded_exec), "--args", "--help"),
      stdout = TRUE, stderr = TRUE
    )
    status <- attr(out, "status")
    testthat::expect_true(is.null(status) || identical(as.integer(status), 0L),
                          info = paste(out, collapse = "\n"))
    testthat::expect_true(any(grepl("Usage: triomics", out, fixed = TRUE)))
  }
  encoded_exec <- file.path(base_tmp, "dir~+~with~+~spaces", "inst", "exec", "triomics")

  # Verify triomics_source_identity_context() directly decodes ~+~ inside a child R process
  writeLines(
    c(
      "triomics_main <- function(...) {",
      "  ctx <- triomics_source_identity_context()",
      "  cat('CTX_ROOT:', if (is.null(ctx)) 'NULL' else ctx$root, '\\n', sep = '')",
      "  0L",
      "}"
    ),
    file.path(spaced_root, "R", "zz_test_ctx.R")
  )
  out_ctx <- system2(
    r_bin,
    c("--vanilla", "--slave", paste0("--file=", encoded_exec)),
    stdout = TRUE, stderr = TRUE
  )
  ctx_status <- attr(out_ctx, "status")
  testthat::expect_true(is.null(ctx_status) || identical(as.integer(ctx_status), 0L),
                        info = paste(out_ctx, collapse = "\n"))
  ctx_line <- grep("^CTX_ROOT:", out_ctx, value = TRUE)
  testthat::expect_length(ctx_line, 1L)
  testthat::expect_identical(
    sub("^CTX_ROOT:", "", ctx_line),
    normalizePath(spaced_root, winslash = "/", mustWork = TRUE)
  )
})

testthat::test_that("triomics_source_git_revision ignores untracked ._* and .DS_Store sidecars but aborts on real dirty files", {
  git_bin <- Sys.which("git")
  testthat::skip_if(!nzchar(git_bin), "git binary unavailable")

  repo <- tempfile("t01-git-sidecar-")
  dir.create(file.path(repo, "R"), recursive = TRUE)
  dir.create(file.path(repo, "inst", "exec"), recursive = TRUE)
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  repo <- normalizePath(repo, winslash = "/", mustWork = TRUE)

  writeLines(c("Package: triomics", "Version: 0.1.0"), file.path(repo, "DESCRIPTION"))
  writeLines("triomics_c_stub <- function() NULL", file.path(repo, "R", "export_c.R"))
  writeLines("#!/usr/bin/env Rscript", file.path(repo, "inst", "exec", "triomics"))

  run_git <- function(args) system2(git_bin, c("-C", shQuote(repo), args), stdout = TRUE, stderr = TRUE)
  run_git(c("init", "-q"))
  run_git(c("config", "user.email", "test@example.invalid"))
  run_git(c("config", "user.name", "Test User"))
  run_git(c("add", "."))
  run_git(c("commit", "-q", "-m", "init"))
  expected_sha <- trimws(run_git(c("rev-parse", "HEAD"))[[1L]])

  # Seed un-ignored OS sidecars across root, subdirs, and paths with spaces
  dir.create(file.path(repo, "dir with spaces"), recursive = TRUE)
  writeLines("appledouble", file.path(repo, "._DESCRIPTION"))
  writeLines("appledouble", file.path(repo, "R", "._export_c.R"))
  writeLines("appledouble", file.path(repo, "dir with spaces", "._sidecar"))
  writeLines("dsstore", file.path(repo, ".DS_Store"))
  writeLines("dsstore", file.path(repo, "inst", ".DS_Store"))

  testthat::expect_identical(triomics_source_git_revision(repo), expected_sha)

  # Tracked rename to a sidecar filename must still fail closed with "unavailable"
  run_git(c("mv", "R/export_c.R", "R/._moved_export_c.R"))
  testthat::expect_identical(triomics_source_git_revision(repo), "unavailable")
  run_git(c("reset", "--hard", "-q"))

  # Untracked symlink named like an OS sidecar must also fail closed with "unavailable"
  if (isTRUE(tryCatch(file.symlink(file.path(repo, "DESCRIPTION"), file.path(repo, "._symlink_git")),
                      error = function(e) FALSE))) {
    testthat::expect_identical(triomics_source_git_revision(repo), "unavailable")
    file.remove(file.path(repo, "._symlink_git"))
    testthat::expect_identical(triomics_source_git_revision(repo), expected_sha)
  }

  # A real untracked file must still fail closed with "unavailable"
  writeLines("dirty", file.path(repo, "unregistered.txt"))
  testthat::expect_identical(triomics_source_git_revision(repo), "unavailable")
})

testthat::test_that("post-Quarto 3-slot splicing, top-50 table cap, Audit Appendix, and asset registration work on inferential cohorts", {
  quarto_bin <- Sys.which("quarto")
  testthat::skip_if(!nzchar(quarto_bin), "quarto binary unavailable")

  root <- tempfile("t01 spaced report-")
  fixture_root <- file.path(root, "fixture")
  output_root <- file.path(root, "run output")
  dir.create(file.path(fixture_root, "data"), recursive = TRUE)
  dir.create(file.path(fixture_root, "tickets"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  src_data <- triomics_test_resource("examples", "data", "independent")
  metadata <- utils::read.delim(file.path(src_data, "metadata.tsv"), check.names = FALSE,
                                stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  utils::write.table(metadata, file.path(fixture_root, "data", "metadata.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE, col.names = TRUE, fileEncoding = "UTF-8")

  # Create 75 proteomics features and 40 metabolomics features -> >50 rows in block_1
  make_assay <- function(prefix, n_features, sample_ids, seed_offset) {
    rows <- lapply(seq_len(n_features), function(i) {
      base <- rep(10 + (i %% 5), length(sample_ids))
      signal <- if (i <= 20L) c(rep(2.5 / i, 6L), rep(0, 6L)) else rep(0, length(sample_ids))
      vals <- round(base + signal + sin(seq_along(sample_ids) + i + seed_offset) * 0.15, 4L)
      as.list(vals)
    })
    df <- as.data.frame(do.call(rbind, lapply(rows, unlist)), stringsAsFactors = FALSE)
    names(df) <- sample_ids
    cbind(data.frame(feature_id = sprintf("%s_%03d", prefix, seq_len(n_features)),
                     stringsAsFactors = FALSE), df)
  }
  prot_df <- make_assay("PROT", 75L, metadata$sample_id, 1L)
  met_df <- make_assay("MET", 40L, metadata$sample_id, 50L)
  utils::write.table(prot_df, file.path(fixture_root, "data", "proteomics.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE, col.names = TRUE, fileEncoding = "UTF-8")
  utils::write.table(met_df, file.path(fixture_root, "data", "metabolomics.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE, col.names = TRUE, fileEncoding = "UTF-8")

  template_cfg <- yaml::yaml.load_file(triomics_test_resource("examples", "tickets", "D-T09.yaml"),
                                       handlers = list(seq = function(value) as.list(value)),
                                       eval.expr = FALSE)
  template_cfg$study_id <- "triomics_v02_t01_inferential"
  template_cfg$execution$max_fits <- 250L
  template_cfg$sources[[1L]]$file <- "../data/metadata.tsv"
  template_cfg$metadata$file <- "../data/metadata.tsv"
  template_cfg$sources[[2L]]$file <- "../data/proteomics.tsv"
  template_cfg$blocks[[1L]]$file <- "../data/proteomics.tsv"
  template_cfg$sources[[3L]]$file <- "../data/metabolomics.tsv"
  template_cfg$blocks[[2L]]$file <- "../data/metabolomics.tsv"
  cfg_path <- file.path(fixture_root, "tickets", "T01.yaml")
  yaml::write_yaml(template_cfg, cfg_path)

  ns <- asNamespace("triomics")
  if (identical(triomics_source_revision(), "unavailable")) {
    orig_rev <- get("triomics_source_revision", envir = ns, inherits = FALSE)
    unlockBinding("triomics_source_revision", ns)
    on.exit({
      assign("triomics_source_revision", orig_rev, envir = ns)
      lockBinding("triomics_source_revision", ns)
    }, add = TRUE)
    assign("triomics_source_revision", function() paste(rep("a", 40L), collapse = ""), envir = ns)
  }

  # Execute Stage A -> B -> C -> D and seed OS sidecars before report
  testthat::expect_identical(triomics_main(c("--config", cfg_path, "--stage", "A", "--output", output_root)), 0L)
  testthat::expect_identical(triomics_main(c("--config", cfg_path, "--stage", "B", "--output", output_root)), 0L)
  testthat::expect_identical(triomics_main(c("--config", cfg_path, "--stage", "C", "--output", output_root)), 0L)
  d_code <- triomics_main(c("--config", cfg_path, "--stage", "D", "--output", output_root))
  testthat::expect_true(d_code %in% c(0L, 4L))

  # Seed OS sidecars into D and output_root; must not break Stage D / report
  d_current <- triomics_d_validate_current_pointer(output_root, file.path(output_root, "registries", "current-D.json"))
  testthat::expect_false(is.null(d_current))
  d_gen_dir <- file.path(output_root, dirname(d_current$pointer$generation_manifest$path))
  writeLines("sidecar", file.path(d_gen_dir, "._payload.json"))
  writeLines("dsstore", file.path(d_gen_dir, ".DS_Store"))

  # Wrap triomics_report_prepare_visual_assets temporarily to emit a test PDF/PNG & compendium + OS sidecar
  orig_prep <- get("triomics_report_prepare_visual_assets", envir = ns, inherits = FALSE)
  unlockBinding("triomics_report_prepare_visual_assets", ns)
  on.exit({
    assign("triomics_report_prepare_visual_assets", orig_prep, envir = ns)
    lockBinding("triomics_report_prepare_visual_assets", ns)
  }, add = TRUE)
  assign("triomics_report_prepare_visual_assets", function(data, config, loaded, staging, base_plot) {
    dir.create(file.path(staging, "figures"), showWarnings = FALSE)
    writeLines("%PDF-1.4\n%test", file.path(staging, "figures", "fig-test.pdf"), useBytes = TRUE)
    writeBin(as.raw(c(137L, 80L, 78L, 71L, 13L, 10L, 26L, 10L)),
             file.path(staging, "figures", "fig-test.png"))
    writeLines("appledouble", file.path(staging, "figures", "._fig-test.png"))
    writeLines("dsstore", file.path(staging, ".DS_Store"))
    writeLines("\\documentclass{article}\\begin{document}ok\\end{document}",
               file.path(staging, "figures-compendium.tex"))
    writeLines("%PDF-1.4\n%compendium", file.path(staging, "figures-compendium.pdf"), useBytes = TRUE)
    base_plot
  }, envir = ns)

  report_code <- triomics_main(c("--config", cfg_path, "--stage", "report", "--output", output_root))
  testthat::expect_true(report_code %in% c(0L, 4L))

  report_dir <- file.path(output_root, "report")
  html <- paste(readLines(file.path(report_dir, "report.html"), warn = FALSE, encoding = "UTF-8"),
                collapse = "\n")
  testthat::expect_false(triomics_report_external_reference(html))
  testthat::expect_identical(
    triomics_reproduction_offline_html(file.path(report_dir, "report.html"))$status,
    "offline_assets_verified"
  )

  # All 3 slot markers must have been spliced out (none left in rendered HTML)
  testthat::expect_false(grepl("TRIOMICS_REPORT_CONTENT_7E3A5D92B4C1", html, fixed = TRUE))
  testthat::expect_false(grepl("TRIOMICS_TARGETS_CONTENT_7E3A5D92B4C1", html, fixed = TRUE))
  testthat::expect_false(grepl("TRIOMICS_CLINICAL_CONTENT_7E3A5D92B4C1", html, fixed = TRUE))
  testthat::expect_match(html, "Scientist Synthesis View")
  testthat::expect_match(html, "<details class=\"audit-appendix\">")

  manifest <- jsonlite::read_json(file.path(report_dir, "report_manifest.json"), simplifyVector = FALSE)
  testthat::expect_identical(manifest$render_identity$rendering$report_content_insertion,
                             "post_quarto_fixed_marker_splice_v1")
  testthat::expect_identical(unlist(manifest$render_identity$rendering$report_content_slots),
                             c("report", "targets", "clinical"))

  out_paths <- vapply(manifest$outputs, `[[`, character(1L), "path")
  testthat::expect_true(all(c("figures/fig-test.pdf", "figures/fig-test.png",
                              "figures-compendium.tex", "figures-compendium.pdf") %in% out_paths))
  testthat::expect_false(any(grepl("\\._|\\.DS_Store", out_paths)))

  # Full rows in results.tsv (75 + 40 = 115 rows), capped at <=50 per block in main HTML table (50 + 40 = 90)
  full_results <- utils::read.delim(file.path(report_dir, "results.tsv"),
                                    check.names = FALSE, stringsAsFactors = FALSE)
  testthat::expect_equal(nrow(full_results), 115L)

  top_sec_start <- regexpr("<section><h2>Top per-block results</h2>", html, fixed = TRUE)[[1L]]
  top_sec_end <- regexpr("<section><h2>Integration eligibility", html, fixed = TRUE)[[1L]]
  top_sec <- substr(html, top_sec_start, top_sec_end)
  testthat::expect_true(grepl("Showing top 90 of 115 exported per-block result rows", top_sec, fixed = TRUE))
  testthat::expect_false(grepl(
    "family_member_hash|count_prior_metadata_sha256|source_hash|model_hash|representation_hash|contrast_hash|result_id",
    top_sec
  ))

  appendix_part <- substr(html, regexpr("<details class=\"audit-appendix\">", html, fixed = TRUE)[[1L]], nchar(html))
  for (col in c("family_member_hash", "count_prior_metadata_sha256", "source_hash",
                "model_hash", "representation_hash", "contrast_hash", "result_id")) {
    testthat::expect_true(grepl(col, appendix_part, fixed = TRUE), info = paste("Missing in audit appendix:", col))
  }
  testthat::expect_true(grepl("Configuration SHA-256", appendix_part, fixed = TRUE))

  # Enrichment >50-row truncation note must cite overlap_k (not |effect|)
  enr <- data.frame(
    block_id = rep("block_1", 65L),
    claim_id = rep("contrast_a", 65L),
    set_id = sprintf("SET_%03d", seq_len(65L)),
    q = seq(0.001, 0.5, length.out = 65L),
    p = seq(0.0005, 0.25, length.out = 65L),
    overlap_k = rev(seq_len(65L)),
    stringsAsFactors = FALSE
  )
  capped_enr <- triomics_report_cap_table_rows(enr, c("block_id", "claim_id"), limit = 50L)
  testthat::expect_identical(capped_enr$shown_rows, 50L)
  testthat::expect_identical(capped_enr$total_rows, 65L)
  enr_note <- triomics_report_table_note_html(
    capped_enr, "enrichment", "<code>enrichment.tsv</code>", rank_desc = "q, p, and overlap_k"
  )
  testthat::expect_match(enr_note, "overlap_k")
  testthat::expect_false(grepl("|effect|", enr_note, fixed = TRUE))

  # Unregistered files, subdirectories inside figures/, and OS-named symlinks must all abort fail-closed
  bad_staging <- tempfile("t01-bad-staging-")
  dir.create(file.path(bad_staging, "figures", "nested_dir"), recursive = TRUE)
  on.exit(unlink(bad_staging, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines("ok", file.path(bad_staging, "report.html"))
  writeLines("evil", file.path(bad_staging, "figures", "unregistered.txt"))
  testthat::expect_false("figures/unregistered.txt" %in% triomics_report_optional_asset_paths(bad_staging))
  err_subdir <- tryCatch(triomics_report_clean_staging_inventory(bad_staging), triomics_error = identity)
  testthat::expect_s3_class(err_subdir, "triomics_error")
  testthat::expect_identical(err_subdir$code, "D_REPORT_RENDER_UNSAFE")

  unlink(file.path(bad_staging, "figures", "nested_dir"), recursive = TRUE, force = TRUE)
  testthat::expect_true("figures/unregistered.txt" %in% triomics_report_clean_staging_inventory(bad_staging))

  sym_staging <- tempfile("t01-sym-staging-")
  dir.create(sym_staging, recursive = TRUE)
  on.exit(unlink(sym_staging, recursive = TRUE, force = TRUE), add = TRUE)
  target_file <- tempfile("t01-sym-target-")
  writeLines("target", target_file)
  on.exit(unlink(target_file, force = TRUE), add = TRUE)
  if (isTRUE(tryCatch(file.symlink(target_file, file.path(sym_staging, "._symlink")), error = function(e) FALSE))) {
    err_sym <- tryCatch(triomics_report_clean_staging_inventory(sym_staging), triomics_error = identity)
    testthat::expect_s3_class(err_sym, "triomics_error")
    testthat::expect_identical(err_sym$code, "D_REPORT_RENDER_UNSAFE")
  }
})
