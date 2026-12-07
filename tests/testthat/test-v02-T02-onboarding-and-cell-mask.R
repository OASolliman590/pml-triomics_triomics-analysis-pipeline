t02_xml_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

t02_col_letter <- function(index) {
  letters_vec <- character()
  n <- as.integer(index)
  while (n > 0L) {
    rem <- (n - 1L) %% 26L
    letters_vec <- c(LETTERS[rem + 1L], letters_vec)
    n <- (n - 1L) %/% 26L
  }
  paste(letters_vec, collapse = "")
}

t02_write_minimal_xlsx <- function(path, sheets) {
  zip_dir <- tempfile("t02-xlsx-build-")
  dir.create(file.path(zip_dir, "_rels"), recursive = TRUE)
  dir.create(file.path(zip_dir, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(zip_dir, "xl", "worksheets"), recursive = TRUE)
  on.exit(unlink(zip_dir, recursive = TRUE, force = TRUE), add = TRUE)

  sheet_names <- names(sheets)
  ct_overrides <- paste(sprintf(
    '<Override PartName="/xl/worksheets/sheet%d.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>',
    seq_along(sheets)
  ), collapse = "")
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-officedocument.relationships+xml"/>',
    '<Default Extension="xml" ContentType="application/xml"/>',
    '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
    ct_overrides,
    '</Types>'
  ), file.path(zip_dir, "[Content_Types].xml"), useBytes = TRUE)

  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>',
    '</Relationships>'
  ), file.path(zip_dir, "_rels", ".rels"), useBytes = TRUE)

  wb_sheets <- paste(sprintf(
    '<sheet name="%s" sheetId="%d" r:id="rId%d"/>',
    t02_xml_escape(sheet_names), seq_along(sheets), seq_along(sheets)
  ), collapse = "")
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ',
    'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">',
    '<sheets>', wb_sheets, '</sheets></workbook>'
  ), file.path(zip_dir, "xl", "workbook.xml"), useBytes = TRUE)

  wb_rels <- paste(sprintf(
    '<Relationship Id="rId%d" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet%d.xml"/>',
    seq_along(sheets), seq_along(sheets)
  ), collapse = "")
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    wb_rels, '</Relationships>'
  ), file.path(zip_dir, "xl", "_rels", "workbook.xml.rels"), useBytes = TRUE)

  for (idx in seq_along(sheets)) {
    df <- sheets[[idx]]
    all_rows <- c(list(names(df)), lapply(seq_len(nrow(df)), function(r) as.character(unlist(df[r, ], use.names = FALSE))))
    row_xml <- vapply(seq_along(all_rows), function(r_i) {
      vals <- all_rows[[r_i]]
      cells <- vapply(seq_along(vals), function(c_i) {
        ref <- paste0(t02_col_letter(c_i), r_i)
        paste0('<c r="', ref, '" t="inlineStr"><is><t>', t02_xml_escape(vals[[c_i]]), '</t></is></c>')
      }, character(1L))
      paste0('<row r="', r_i, '">', paste(cells, collapse = ""), '</row>')
    }, character(1L))
    writeLines(paste0(
      '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
      '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>',
      paste(row_xml, collapse = ""),
      '</sheetData></worksheet>'
    ), file.path(zip_dir, "xl", "worksheets", sprintf("sheet%d.xml", idx)), useBytes = TRUE)
  }

  abs_out <- normalizePath(path, winslash = "/", mustWork = FALSE)
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(zip_dir)
  res <- utils::zip(zipfile = abs_out, files = c("[Content_Types].xml", "_rels", "xl"), flags = "-q -r")
  if (!identical(as.integer(res), 0L) || !file.exists(abs_out)) {
    stop("Failed to build synthetic OOXML workbook.", call. = FALSE)
  }
  invisible(abs_out)
}

testthat::test_that("workbook onboarding scrubs PII, classifies censored/placeholders, rejects stale caches, and feeds Stage A with cell_mask", {
  testthat::expect_true("prepare_study_onboarding" %in% getNamespaceExports("triomics"))

  base_tmp <- tempfile("v02-t02-onboard-")
  root <- file.path(base_tmp, "cohort space")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(base_tmp, recursive = TRUE, force = TRUE), add = TRUE)

  wb_path <- file.path(root, "cohort_workbook.xlsx")
  samples <- paste0("SYN_0", 1:8)
  raw_cols <- paste0("RAW_COL_", 1:8)

  clin_df <- data.frame(
    subject_id = paste0("SUBJ_", 1:8),
    visit_id = rep("V1", 8L),
    sample_id = samples,
    time = rep("2020-01-31", 8L),
    glucose = c("4.8", "< 6", "5.3", "-", "6.1", "4.9", "< 6", "5.7"),
    bmi = c("22.1", "24.5", "-", "28.0", "23.4", "NA", "25.1", "26.2"),
    cohort_flag = c("control", "control", "control", "control", "case", "case", "case", "case"),
    patient_email = paste0("synth_user_", 1:8, "@example.invalid"),
    contact_phone = rep("555-019-2834", 8L),
    patient_notes = paste0("SYNTH_PRIVATE_FREE_TEXT_", 1:8),
    neutral_field = c(rep("ok", 7L), "hidden_email_9@example.invalid"),
    history_summary = paste0("Long uncoded synthetic clinical observation narrative; entry=", 1:8),
    stringsAsFactors = FALSE
  )
  sm_df <- data.frame(
    raw_header = raw_cols,
    sample_id = samples,
    stringsAsFactors = FALSE
  )
  prot_df <- data.frame(
    feature_id = c("PROT_A", "PROT_B", "PROT_C"),
    matrix(c(
      "10.5", "11.2", "9.8", "12.1", "10.0", "11.4", "-", "12.0",
      "5.1", "5.4", "5.2", "5.0", "6.2", "6.4", "6.1", "6.3",
      "8.0", "8.1", "8.3", "8.2", "9.5", "9.6", "9.4", "9.7"
    ), nrow = 3L, ncol = 8L, byrow = TRUE),
    stringsAsFactors = FALSE
  )
  names(prot_df) <- c("feature_id", raw_cols)

  mask_df <- data.frame(
    feature_id = c("PROT_A", "PROT_B", "PROT_C"),
    matrix(c(
      "obs", "imputed", "obs", "obs", "obs", "obs", "missing", "obs",
      rep("obs", 8L),
      rep("obs", 8L)
    ), nrow = 3L, ncol = 8L, byrow = TRUE),
    stringsAsFactors = FALSE
  )
  # Use raw acquisition headers in cell_mask to verify sample_map normalization
  names(mask_df) <- c("feature_id", raw_cols)

  t02_write_minimal_xlsx(wb_path, list(
    Clinical = clin_df,
    SampleMap = sm_df,
    Proteomics = prot_df,
    ProteomicsMask = mask_df
  ))

  intake_path <- file.path(root, "intake.yaml")
  yaml::write_yaml(list(
    schema_version = "1.0",
    study_id = "triomics_v02_t02_onboard",
    clinical = list(
      file = "cohort_workbook.xlsx",
      sheet = "Clinical",
      formula_derived = TRUE,
      cache_status = "checked_cached",
      variables = list(
        glucose = list(units = "mmol/L", role = "measured"),
        bmi = list(units = "kg/m2", role = "measured")
      )
    ),
    sample_map = list(
      file = "cohort_workbook.xlsx",
      sheet = "SampleMap",
      source_column = "raw_header",
      sample_id_column = "sample_id"
    ),
    blocks = list(list(
      block_id = "proteomics",
      file = "cohort_workbook.xlsx",
      sheet = "Proteomics",
      feature_id_column = "feature_id",
      formula_derived = TRUE,
      cache_status = "recalculated",
      cell_mask = list(
        file = "cohort_workbook.xlsx",
        sheet = "ProteomicsMask"
      )
    ))
  ), intake_path)

  bundle_dir <- file.path(root, "onboard-bundle")
  testthat::expect_identical(
    triomics_main(c("--stage", "onboard", "--intake", intake_path, "--output", bundle_dir)),
    0L
  )

  # All expected Study Onboarding Bundle files exist
  expected_files <- c(
    "dictionary.tsv", "observations.tsv", "links.tsv", "sample_map.tsv",
    "proteomics.tsv", "proteomics.conversion-manifest.json", "proteomics.cell_mask.tsv",
    "conversion_manifest.json", "onboarding-preflight.md"
  )
  for (fn in expected_files) {
    testthat::expect_true(file.exists(file.path(bundle_dir, fn)), info = paste("Missing:", fn))
  }

  # Zero synthetic PII strings anywhere in emitted files
  bundle_text <- paste(unlist(lapply(
    list.files(bundle_dir, full.names = TRUE),
    function(p) readLines(p, warn = FALSE, encoding = "UTF-8")
  )), collapse = "\n")
  testthat::expect_false(grepl("@example\\.invalid|555-019-2834|SYNTH_PRIVATE_FREE_TEXT", bundle_text))

  # 16-column dictionary validates directly with censored + placeholder tokens registered
  dict <- triomics_load_clinical_dictionary(file.path(bundle_dir, "dictionary.tsv"), "triomics_v02_t02_onboard")
  testthat::expect_true(all(c("glucose", "bmi", "cohort_flag", "history_summary") %in% names(dict)))
  testthat::expect_identical(dict$glucose$censoring, "allowed")
  testthat::expect_identical(dict$glucose$missing_map[["-"]], "placeholder")
  testthat::expect_identical(dict$bmi$missing_map[["-"]], "placeholder")
  testthat::expect_identical(dict$bmi$missing_map[["NA"]], "missing")
  testthat::expect_identical(dict$cohort_flag$declared_type, "binary")
  testthat::expect_identical(sort(names(dict$cohort_flag$codebook)), c("case", "control"))
  testthat::expect_identical(dict$history_summary$declared_type, "text")
  testthat::expect_identical(dict$history_summary$privacy, "free_text")
  testthat::expect_identical(dict$history_summary$allowed_model_roles, "excluded")
  dict_lines <- paste(readLines(file.path(bundle_dir, "dictionary.tsv"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  testthat::expect_false(grepl("Long uncoded synthetic clinical observation narrative", dict_lines, fixed = TRUE))

  manifest <- jsonlite::read_json(file.path(bundle_dir, "conversion_manifest.json"), simplifyVector = FALSE)
  testthat::expect_identical(manifest$mode, "external")
  testthat::expect_equal(length(manifest$pii_redactions), 4L)
  testthat::expect_equal(manifest$censored_variables$glucose, 2L)
  testthat::expect_true("neutral_field" %in% vapply(manifest$pii_redactions, function(x) x$column, character(1L)))
  cm_header <- triomics_read_cell_mask(file.path(bundle_dir, "proteomics.cell_mask.tsv"))$header
  testthat::expect_identical(cm_header, c("feature_id", samples))

  # Stale formula cache triggers A_SOURCE_STALE_CONVERSION
  stale_intake <- file.path(root, "stale_intake.yaml")
  yaml::write_yaml(list(
    schema_version = "1.0",
    study_id = "triomics_v02_t02_stale",
    clinical = list(
      file = "cohort_workbook.xlsx",
      sheet = "Clinical",
      formula_derived = TRUE,
      cache_status = "stale"
    )
  ), stale_intake)
  stale_err <- tryCatch(
    prepare_study_onboarding(stale_intake, file.path(root, "stale-out")),
    triomics_error = identity
  )
  testthat::expect_s3_class(stale_err, "triomics_error")
  testthat::expect_identical(stale_err$code, "A_SOURCE_STALE_CONVERSION")

  # Feed the Study Onboarding Bundle directly into Stage A with cell_mask wired via YAML
  meta_path <- file.path(bundle_dir, "metadata.tsv")
  writeLines(c(
    "sample_id\tsubject_id\tgroup",
    paste(samples, paste0("SUBJ_", 1:8), c(rep("control", 4L), rep("case", 4L)), sep = "\t")
  ), meta_path, useBytes = TRUE)

  a_cfg_path <- file.path(bundle_dir, "stage-a.yaml")
  yaml::write_yaml(list(
    schema_version = "2.0",
    study_id = "triomics_v02_t02_onboard",
    data_class = "synthetic",
    sources = list(
      list(source_id = "sample_metadata", file = "metadata.tsv", format = "tsv",
           role = "sample_metadata", selection_history = "full_unselected",
           selection_evidence = "Synthetic onboarded fixture metadata."),
      list(source_id = "proteomics", file = "proteomics.tsv", format = "tsv",
           role = "measurement_matrix", selection_history = "full_unselected",
           selection_evidence = "Synthetic onboarded proteomics sheet.",
           conversion_manifest = "proteomics.conversion-manifest.json")
    ),
    metadata = list(
      file = "metadata.tsv", sample_id = "sample_id", subject_id = "subject_id",
      column_types = list(sample_id = "string", subject_id = "string", group = "factor"),
      factor_levels = list(group = list("control", "case"))
    ),
    blocks = list(list(
      block_id = "proteomics",
      name = "Proteomics",
      profile = "proteomics",
      profile_spec_ref = NULL,
      file = "proteomics.tsv",
      feature_id_column = "feature_id",
      id_namespace = "synthetic",
      feature_metadata = NULL,
      source_refs = list("proteomics"),
      sample_map = "sample_map.tsv",
      cell_mask = "proteomics.cell_mask.tsv",
      missing_tokens = list("NA", ""),
      measurement = list(
        quantity = "intensity", scale = "linear", units = "synthetic_arbitrary_units",
        acquisition = "Synthetic workbook fixture.", missingness_assumption = "unknown",
        missingness_evidence = "Synthetic mask fixture.", upstream_steps = list(),
        original_mask_status = "partly_known", denominator_ref = NULL
      ),
      preprocessing = list(
        context_id = "t02_ctx",
        filter = list(prevalence = 0.5, min_observed = 1L, scope = "global",
                      stratum = NULL, selection_justification = "Synthetic test."),
        transform = list(method = "none", zero_policy = "error", zero_value = NULL,
                         reference_set = NULL, log_base = NULL),
        normalisation = list(method = "none", reference = "none", reference_file = NULL,
                             metadata_column = NULL, standards_map = NULL, qualification_ref = NULL),
        imputation = list(method = "none", tail_probability = NULL, scale_multiplier = NULL,
                          k = NULL, trees = NULL, qualification_ref = NULL),
        derive = list()
      ),
      annotation_route = "none"
    )),
    analyses = list(list(
      analysis_id = "t02_analysis",
      block_ids = list("proteomics"),
      preparation_context_id = "t02_ctx",
      design = list(
        kind = "independent", condition = "group", condition_type = "factor",
        subject_id = NULL, repeated = FALSE, representation = "levels",
        reference_level = "control", target_level = "case", between_group = NULL,
        visit_column = NULL, reference_visit = NULL, target_visit = NULL,
        covariates = list(), missing_visits = "error", time_column = NULL,
        time_unit = NULL, time_origin = NULL, spline_knots = list(),
        spline_boundary = list(), residual_contract_ref = NULL
      ),
      statistics = list(
        method = "limma",
        contrasts = list(list(contrast_id = "case_vs_control",
                              weights = list(condition.control = -1, condition.case = 1),
                              interpretation = "Synthetic contrast.")),
        trend = FALSE, robust = FALSE, q_threshold = 0.05, effect_threshold = 0.5,
        effect_unit = "group_difference", family_scope = "one_scalar_contrast_all_retained_features",
        selection_validity = "qualified",
        selection_justification = "Full synthetic panel.",
        dependence_justification = "Independent synthetic subjects.",
        rank_sensitivity = FALSE, count_metadata = NULL, fallback = "none"
      ),
      integration = list(),
      completeness = "strict"
    )),
    clinical = list(
      enabled = TRUE,
      dictionary_file = "dictionary.tsv",
      observations_file = "observations.tsv",
      links_file = "links.tsv",
      objectives = list()
    ),
    annotation = list(resources = list(), requests = list()),
    target_investigation = list(
      enabled = FALSE, mode = "assess", targets = list(), drug_ref = NULL,
      context_ref = NULL, universe_ref = NULL, external_evidence_file = NULL,
      mechanism_file = NULL, protocol_ref = NULL, quantitative_method_ref = NULL,
      required = FALSE
    ),
    execution = list(
      seed = 20260920L, network_policy = "offline", workers = 1L,
      cpu_limit = 1L, memory_gib = 2L, max_fits = 40L,
      audience = "private_research", disclosure_policy_ref = NULL
    )
  ), a_cfg_path)

  # Direct ingest preserves known_imputed & known_missing from cell_mask
  cfg_loaded <- triomics_read_config(a_cfg_path)
  ingested <- triomics_ingest_configured_study(cfg_loaded, a_cfg_path)
  fk_prot_a <- ingested$feature_registry$feature_key[[
    which(ingested$feature_registry$block_id == "proteomics" &
            ingested$feature_registry$original_id == "PROT_A")[[1L]]
  ]]
  testthat::expect_identical(unname(ingested$original_masks$proteomics[fk_prot_a, "SYN_02"]), "known_imputed")
  testthat::expect_identical(unname(ingested$original_masks$proteomics[fk_prot_a, "SYN_07"]), "known_missing")
  testthat::expect_identical(unname(ingested$original_masks$proteomics[fk_prot_a, "SYN_01"]), "known_observed")

  # End-to-end Stage A execution writes verified assays + clinical artifacts
  stage_a_out <- file.path(root, "stage-a-out")
  testthat::expect_identical(
    triomics_main(c("--config", a_cfg_path, "--stage", "A", "--output", stage_a_out)),
    0L
  )
  testthat::expect_true(file.exists(file.path(stage_a_out, "A", "assays.json")))
  testthat::expect_true(file.exists(file.path(stage_a_out, "clinical", "dictionary.json")))
  testthat::expect_true(file.exists(file.path(stage_a_out, "clinical", "observations.json")))
  testthat::expect_true(file.exists(file.path(stage_a_out, "clinical", "links.json")))
  testthat::expect_true(file.exists(file.path(stage_a_out, "registries", "run.json")))

  # Fail-closed checks: partly_known without cell_mask aborts A_SOURCE_MASK
  cfg_no_mask <- cfg_loaded
  cfg_no_mask$blocks[[1L]]$cell_mask <- NULL
  no_mask_path <- file.path(bundle_dir, "stage-a-no-mask.yaml")
  yaml::write_yaml(cfg_no_mask, no_mask_path)
  err_missing_mask <- tryCatch(
    triomics_ingest_configured_study(triomics_read_config(no_mask_path), no_mask_path),
    triomics_error = identity
  )
  testthat::expect_s3_class(err_missing_mask, "triomics_error")
  testthat::expect_identical(err_missing_mask$code, "A_SOURCE_MASK")

  # Missing cell_mask path fails --validate-only with A_SOURCE_MISSING
  cfg_bad_path <- cfg_loaded
  cfg_bad_path$blocks[[1L]]$cell_mask <- "does_not_exist.tsv"
  bad_path <- file.path(bundle_dir, "stage-a-bad-path.yaml")
  yaml::write_yaml(cfg_bad_path, bad_path)
  err_bad_path <- tryCatch(
    triomics_validate_config_paths(triomics_read_config(bad_path), bad_path),
    triomics_error = identity
  )
  testthat::expect_s3_class(err_bad_path, "triomics_error")
  testthat::expect_identical(err_bad_path$code, "A_SOURCE_MISSING")

  # Mismatched cell_mask marking a numeric cell 'missing' aborts A_SOURCE_MASK
  bad_mask_tsv <- file.path(bundle_dir, "bad_cell_mask.tsv")
  cm_lines <- readLines(file.path(bundle_dir, "proteomics.cell_mask.tsv"), warn = FALSE)
  cm_lines[[2L]] <- sub("\tobserved\timputed\t", "\tmissing\timputed\t", cm_lines[[2L]])
  writeLines(cm_lines, bad_mask_tsv, useBytes = TRUE)
  cfg_bad_mask <- cfg_loaded
  cfg_bad_mask$blocks[[1L]]$cell_mask <- "bad_cell_mask.tsv"
  bad_mask_cfg <- file.path(bundle_dir, "stage-a-bad-mask.yaml")
  yaml::write_yaml(cfg_bad_mask, bad_mask_cfg)
  err_mismatch_mask <- tryCatch(
    triomics_ingest_configured_study(triomics_read_config(bad_mask_cfg), bad_mask_cfg),
    triomics_error = identity
  )
  testthat::expect_s3_class(err_mismatch_mask, "triomics_error")
  testthat::expect_identical(err_mismatch_mask$code, "A_SOURCE_MASK")

  # CLI argument safety checks
  err_bad_stage_intake <- triomics_main(c("--stage", "A", "--intake", intake_path, "--output", file.path(root, "bad-cli-1")))
  testthat::expect_true(err_bad_stage_intake != 0L)
  err_onboard_config <- triomics_main(c("--stage", "onboard", "--config", a_cfg_path, "--output", file.path(root, "bad-cli-2")))
  testthat::expect_true(err_onboard_config != 0L)
  err_onboard_val <- triomics_main(c("--stage", "onboard", "--validate-only", "--intake", intake_path, "--output", file.path(root, "bad-cli-3")))
  testthat::expect_true(err_onboard_val != 0L)
})

t02_write_formula_xml_xlsx <- function(path, sheet_xml) {
  zip_dir <- tempfile("t02-xml-formula-")
  dir.create(file.path(zip_dir, "_rels"), recursive = TRUE)
  dir.create(file.path(zip_dir, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(zip_dir, "xl", "worksheets"), recursive = TRUE)
  on.exit(unlink(zip_dir, recursive = TRUE, force = TRUE), add = TRUE)

  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-officedocument.relationships+xml"/>',
    '<Default Extension="xml" ContentType="application/xml"/>',
    '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
    '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>',
    '</Types>'
  ), file.path(zip_dir, "[Content_Types].xml"), useBytes = TRUE)
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>',
    '</Relationships>'
  ), file.path(zip_dir, "_rels", ".rels"), useBytes = TRUE)
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ',
    'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">',
    '<sheets><sheet name="SheetA" sheetId="1" r:id="rId9"/></sheets></workbook>'
  ), file.path(zip_dir, "xl", "workbook.xml"), useBytes = TRUE)
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId9" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>',
    '</Relationships>'
  ), file.path(zip_dir, "xl", "_rels", "workbook.xml.rels"), useBytes = TRUE)
  writeLines(sheet_xml, file.path(zip_dir, "xl", "worksheets", "sheet1.xml"), useBytes = TRUE)

  abs_out <- normalizePath(path, winslash = "/", mustWork = FALSE)
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(zip_dir)
  res <- utils::zip(zipfile = abs_out, files = c("[Content_Types].xml", "_rels", "xl"), flags = "-q -r")
  if (!identical(as.integer(res), 0L)) stop("zip failed", call. = FALSE)
}

testthat::test_that("OOXML formula cache checks, undeclared clinical units, region slicing, and export_a cell_mask resume invalidation fail closed", {
  root <- tempfile("v02-t02-edge-")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  # 1. Real OOXML <f> without cached <v> is rejected even with cache_status = recalculated
  uncached_wb <- file.path(root, "uncached_formula.xlsx")
  t02_write_formula_xml_xlsx(uncached_wb, paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>',
    '<row r="1"><c r="A1" t="inlineStr"><is><t>feature_id</t></is></c><c r="B1" t="inlineStr"><is><t>S1</t></is></c></row>',
    '<row r="2"><c r="A2" t="inlineStr"><is><t>F1</t></is></c><c r="B2"><f>1+1</f></c></row>',
    '</sheetData></worksheet>'
  ))
  uncached_yaml <- file.path(root, "uncached.yaml")
  yaml::write_yaml(list(
    study_id = "uncached_test",
    blocks = list(list(block_id = "prot", file = "uncached_formula.xlsx", sheet = "SheetA", cache_status = "recalculated"))
  ), uncached_yaml)
  err_uncached <- tryCatch(prepare_study_onboarding(uncached_yaml, file.path(root, "out1")), triomics_error = identity)
  testthat::expect_s3_class(err_uncached, "triomics_error")
  testthat::expect_identical(err_uncached$code, "A_SOURCE_STALE_CONVERSION")

  # 2. OOXML error cell (t="e") rejected cleanly
  err_wb <- file.path(root, "err_formula.xlsx")
  t02_write_formula_xml_xlsx(err_wb, paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>',
    '<row r="1"><c r="A1" t="inlineStr"><is><t>feature_id</t></is></c><c r="B1" t="inlineStr"><is><t>S1</t></is></c></row>',
    '<row r="2"><c r="A2" t="inlineStr"><is><t>F1</t></is></c><c r="B2" t="e"><f>1/0</f><v>#DIV/0!</v></c></row>',
    '</sheetData></worksheet>'
  ))
  err_yaml <- file.path(root, "err_formula.yaml")
  yaml::write_yaml(list(
    study_id = "err_test",
    blocks = list(list(block_id = "prot", file = "err_formula.xlsx", sheet = "SheetA", cache_status = "checked_cached"))
  ), err_yaml)
  err_eval <- tryCatch(prepare_study_onboarding(err_yaml, file.path(root, "out2")), triomics_error = identity)
  testthat::expect_s3_class(err_eval, "triomics_error")
  testthat::expect_identical(err_eval$code, "A_SOURCE_STALE_CONVERSION")

  # 3. Unannotated continuous variable without units fails closed (A_CLINICAL_UNIT_UNVERIFIED)
  no_unit_wb <- file.path(root, "no_unit.xlsx")
  t02_write_minimal_xlsx(no_unit_wb, list(
    Clinical = data.frame(
      subject_id = paste0("SUB_", 1:4),
      cohort_flag = c("a", "a", "b", "b"),
      undeclared_conc = c("1.2", "2.4", "3.1", "4.0"),
      stringsAsFactors = FALSE
    )
  ))
  no_unit_yaml <- file.path(root, "no_unit.yaml")
  yaml::write_yaml(list(study_id = "no_unit_test", clinical = list(file = "no_unit.xlsx", sheet = "Clinical")), no_unit_yaml)
  err_nounit <- tryCatch(prepare_study_onboarding(no_unit_yaml, file.path(root, "out3")), triomics_error = identity)
  testthat::expect_s3_class(err_nounit, "triomics_error")
  testthat::expect_identical(err_nounit$code, "A_CLINICAL_UNIT_UNVERIFIED")

  # 4. Offset workbook region slicing with header_row
  offset_wb <- file.path(root, "offset.xlsx")
  t02_write_formula_xml_xlsx(offset_wb, paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>',
    '<row r="1"><c r="A1" t="inlineStr"><is><t>Workbook banner</t></is></c></row>',
    '<row r="3"><c r="B3" t="inlineStr"><is><t>feature_id</t></is></c><c r="C3" t="inlineStr"><is><t>S1</t></is></c></row>',
    '<row r="4"><c r="B4" t="inlineStr"><is><t>P1</t></is></c><c r="C4" t="inlineStr"><is><t>9.5</t></is></c></row>',
    '</sheetData></worksheet>'
  ))
  offset_yaml <- file.path(root, "offset.yaml")
  yaml::write_yaml(list(
    study_id = "offset_test",
    blocks = list(list(
      block_id = "prot", file = "offset.xlsx", sheet = "SheetA",
      header_row = 3L,
      region = list(row_start = 1L, row_end = 1L, col_start = 2L, col_end = 3L)
    ))
  ), offset_yaml)
  offset_out <- file.path(root, "out4")
  prepare_study_onboarding(offset_yaml, offset_out)
  parsed_offset <- triomics_read_delimited(file.path(offset_out, "prot.tsv"), "tsv")
  testthat::expect_identical(parsed_offset$header, c("feature_id", "S1"))
  testthat::expect_identical(parsed_offset$rows[[1L]], c("P1", "9.5"))

  # 5. known block rejects imputed cell_mask + triomics_export_a path & resume invalidation
  cm_a <- file.path(root, "mask_a.tsv")
  cm_b <- file.path(root, "mask_b.tsv")
  mat_f <- sprintf("prot_f%04d", 1:4)
  s_ids <- sprintf("sim%04d", 1:6)
  writeLines(c(
    paste(c("feature_id", s_ids), collapse = "\t"),
    paste(c("prot_f0001", "imputed", rep("observed", 5L)), collapse = "\t"),
    paste(c("prot_f0002", rep("observed", 6L)), collapse = "\t"),
    paste(c("prot_f0003", rep("observed", 6L)), collapse = "\t"),
    paste(c("prot_f0004", rep("observed", 6L)), collapse = "\t")
  ), cm_a, useBytes = TRUE)
  writeLines(c(
    paste(c("feature_id", s_ids), collapse = "\t"),
    paste(c("prot_f0001", "observed", "imputed", rep("observed", 4L)), collapse = "\t"),
    paste(c("prot_f0002", rep("observed", 6L)), collapse = "\t"),
    paste(c("prot_f0003", rep("observed", 6L)), collapse = "\t"),
    paste(c("prot_f0004", rep("observed", 6L)), collapse = "\t")
  ), cm_b, useBytes = TRUE)

  assay_dummy <- matrix(1, nrow = 4L, ncol = 6L, dimnames = list(mat_f, s_ids))
  err_known_imp <- tryCatch(
    triomics_build_original_mask("known", triomics_read_cell_mask(cm_a), "feature_id", mat_f, assay_dummy),
    triomics_error = identity
  )
  testthat::expect_s3_class(err_known_imp, "triomics_error")
  testthat::expect_identical(err_known_imp$code, "A_SOURCE_MASK")

  find_art <- function(res, role, block_id) {
    Filter(function(item) identical(item$role, role) && identical(item$block_id, block_id), res$artifacts)[[1L]]
  }
  exp_dir <- file.path(root, "export-a")
  req <- list(
    study_id = "v02_t02_export_mask",
    version = "0.2.0",
    design = "independent",
    data_class = "synthetic",
    capabilities = c("ingest", "prepare", "export"),
    preparation_context_id = "ctx_mask",
    seed = 7L,
    n_subjects = 6L,
    n_features = c(prot = 4L),
    profiles = c(prot = "proteomics"),
    cell_mask = list(prot = cm_a)
  )
  res1 <- triomics_export_a(req, exp_dir, resume = FALSE)
  f1 <- find_art(res1, "feature", "prot")
  s1 <- find_art(res1, "state", "prot")
  feat1 <- jsonlite::read_json(f1$payload_path, simplifyVector = FALSE)
  state1 <- jsonlite::read_json(s1$payload_path, simplifyVector = FALSE)
  saved1 <- triomics:::triomics_read_state(
    list(state_id = state1$state_id, state_hash = state1$state_hash, path = state1$state_path),
    file.path(exp_dir, "state")
  )
  testthat::expect_identical(feat1$block_id, "prot")
  testthat::expect_identical(state1$block_id, "prot")
  testthat::expect_identical(saved1$mask_lineage[[1L]]$codes[[1L]], "known_imputed")

  res_same <- triomics_export_a(req, exp_dir, resume = TRUE)
  testthat::expect_true(isTRUE(find_art(res_same, "feature", "prot")$reused))
  testthat::expect_true(isTRUE(find_art(res_same, "state", "prot")$reused))

  req$cell_mask <- list(prot = cm_b)
  res2 <- triomics_export_a(req, exp_dir, resume = TRUE)
  f2 <- find_art(res2, "feature", "prot")
  s2 <- find_art(res2, "state", "prot")
  state2 <- jsonlite::read_json(s2$payload_path, simplifyVector = FALSE)
  saved2 <- triomics:::triomics_read_state(
    list(state_id = state2$state_id, state_hash = state2$state_hash, path = state2$state_path),
    file.path(exp_dir, "state")
  )
  testthat::expect_false(identical(f1$cache_key, f2$cache_key))
  testthat::expect_false(isTRUE(f2$reused))
  testthat::expect_false(isTRUE(s2$reused))
  testthat::expect_identical(unlist(saved2$mask_lineage[[1L]]$codes[1:2]), c("known_observed", "known_imputed"))
})
