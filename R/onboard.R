triomics_onboard_abort <- function(code, message, key = NULL, remediation = NULL) {
  triomics_abort(
    code,
    message,
    key = key,
    module = "onboard",
    stage = "A",
    remediation = remediation %||% "Review intake declaration and source workbook inputs."
  )
}

triomics_onboard_write_tsv <- function(path, header, rows_list) {
  clean_cell <- function(x) {
    v <- if (length(x) != 1L || is.na(x)) "" else as.character(x)
    gsub("[\t\r\n]+", " ", v)
  }
  header <- vapply(header, clean_cell, character(1L))
  lines <- paste(header, collapse = "\t")
  if (length(rows_list) > 0L) {
    body <- vapply(rows_list, function(row) {
      cells <- vapply(row, clean_cell, character(1L))
      paste(cells, collapse = "\t")
    }, character(1L))
    lines <- c(lines, body)
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))), con)
  invisible(path)
}

triomics_onboard_resolve_path <- function(path, root, key) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    triomics_onboard_abort("A_SOURCE_MISSING", paste0("Missing path for '", key, "'."), key = key)
  }
  candidate <- if (grepl("^(?:[A-Za-z]:[/\\\\]|/)", path)) path else file.path(root, path)
  if (!file.exists(candidate) || dir.exists(candidate) || triomics_is_symlink(candidate)) {
    triomics_onboard_abort(
      "A_SOURCE_MISSING",
      paste0("Declared onboarding input is missing or unsafe at '", key, "'."),
      key = key
    )
  }
  normalizePath(candidate, winslash = "/", mustWork = TRUE)
}

triomics_onboard_col_letter <- function(index) {
  letters_vec <- character()
  n <- as.integer(index)
  while (n > 0L) {
    rem <- (n - 1L) %% 26L
    letters_vec <- c(LETTERS[rem + 1L], letters_vec)
    n <- (n - 1L) %/% 26L
  }
  paste(letters_vec, collapse = "")
}

triomics_onboard_xml_unescape <- function(x) {
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

triomics_onboard_xml_attr <- function(attrs, name) {
  rx <- paste0("(?:^|\\s)", name, "\\s*=\\s*\"([^\"]*)\"")
  m <- regexec(rx, attrs, perl = TRUE)
  parts <- regmatches(attrs, m)[[1L]]
  if (length(parts) >= 2L) triomics_onboard_xml_unescape(parts[[2L]]) else NULL
}

triomics_onboard_inspect_ooxml <- function(path, sheet_name, key = "source") {
  tmp_dir <- tempfile("triomics-ooxml-")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  extracted <- tryCatch(
    utils::unzip(path, exdir = tmp_dir),
    warning = function(w) NULL,
    error = function(e) NULL
  )
  wb_xml_path <- file.path(tmp_dir, "xl", "workbook.xml")
  if (is.null(extracted) || !file.exists(wb_xml_path)) {
    triomics_onboard_abort("A_SOURCE_CONTRACT", "Malformed Excel OOXML archive: missing xl/workbook.xml.", key = key)
  }
  wb_xml <- paste(readLines(wb_xml_path, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  calc_match <- regmatches(wb_xml, gregexpr("<calcPr\\b[^>]*>", wb_xml, perl = TRUE))[[1L]]
  full_calc_on_load <- FALSE
  if (length(calc_match)) {
    val <- triomics_onboard_xml_attr(calc_match[[1L]], "fullCalcOnLoad")
    full_calc_on_load <- !is.null(val) && tolower(val) %in% c("1", "true")
  }

  sheet_tags <- regmatches(wb_xml, gregexpr("<sheet\\b[^>]*/?>", wb_xml, perl = TRUE))[[1L]]
  r_id <- NULL
  for (tag in sheet_tags) {
    nm <- triomics_onboard_xml_attr(tag, "name")
    if (identical(nm, sheet_name)) {
      r_id <- triomics_onboard_xml_attr(tag, "r:id")
      break
    }
  }
  rels_path <- file.path(tmp_dir, "xl", "_rels", "workbook.xml.rels")
  if (is.null(r_id) || !file.exists(rels_path)) {
    triomics_onboard_abort("A_SOURCE_CONTRACT", paste0("Missing workbook relationship for sheet '", sheet_name, "'."), key = key)
  }
  rels_xml <- paste(readLines(rels_path, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  rel_tags <- regmatches(rels_xml, gregexpr("<Relationship\\b[^>]*/?>", rels_xml, perl = TRUE))[[1L]]
  target <- NULL
  for (tag in rel_tags) {
    if (identical(triomics_onboard_xml_attr(tag, "Id"), r_id)) {
      target <- triomics_onboard_xml_attr(tag, "Target")
      break
    }
  }
  if (is.null(target) || !nzchar(target)) {
    triomics_onboard_abort("A_SOURCE_CONTRACT", paste0("Missing worksheet target path for sheet '", sheet_name, "'."), key = key)
  }
  rel_clean <- sub("^/+", "", target)
  sheet_xml_path <- if (startsWith(rel_clean, "xl/")) file.path(tmp_dir, rel_clean) else file.path(tmp_dir, "xl", rel_clean)
  if (!file.exists(sheet_xml_path)) {
    triomics_onboard_abort("A_SOURCE_CONTRACT", paste0("Worksheet XML missing at '", target, "'."), key = key)
  }
  ws_xml <- paste(readLines(sheet_xml_path, warn = FALSE, encoding = "UTF-8"), collapse = " ")

  has_error <- grepl("<c\\b[^>]*\\bt\\s*=\\s*\"e\"[^>]*>", ws_xml, perl = TRUE)
  ws_nonempty <- gsub("<c\\b[^>]*/>", "", ws_xml, perl = TRUE)
  cell_blocks <- regmatches(ws_nonempty, gregexpr("<c\\b[^>]*>.*?</c>", ws_nonempty, perl = TRUE))[[1L]]
  has_uncached_formula <- FALSE
  if (length(cell_blocks)) {
    f_cells <- cell_blocks[grepl("<f(?:\\s|>|/)", cell_blocks, perl = TRUE)]
    if (length(f_cells)) {
      for (fc in f_cells) {
        vm <- regexec("<v\\b[^>]*>([^<]*)</v>", fc, perl = TRUE)
        vparts <- regmatches(fc, vm)[[1L]]
        if (length(vparts) < 2L || !nzchar(trimws(vparts[[2L]]))) {
          has_uncached_formula <- TRUE
          break
        }
      }
    }
  }
  list(
    has_uncached_formula = has_uncached_formula,
    has_error = has_error,
    full_calc_on_load = full_calc_on_load
  )
}

triomics_onboard_read_table <- function(path, sheet = NULL, region = NULL, header_row = NULL, key = "source") {
  ext <- tolower(tools::file_ext(path))
  ooxml <- NULL
  bounds <- if (!is.null(region)) triomics_json_bounds(region) else NULL
  h_row <- if (!is.null(header_row)) {
    hr <- suppressWarnings(as.integer(header_row))
    if (length(hr) != 1L || is.na(hr) || hr < 1L) {
      triomics_onboard_abort("A_SOURCE_CONVERSION", "header_row must be a positive integer.", key = key)
    }
    hr
  } else 1L

  if (ext %in% c("xlsx", "xlsm", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      triomics_onboard_abort(
        "A_ONBOARD_DEPENDENCY_MISSING",
        "The readxl package is required to onboard Excel workbooks.",
        key = key,
        remediation = "Install readxl (>= 1.4.0) before running --stage onboard."
      )
    }
    sheet_arg <- if (is.null(sheet)) 1L else sheet
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) NULL)
    if (is.null(sheets) || !length(sheets)) {
      triomics_onboard_abort("A_SOURCE_CONTRACT", "Workbook contains no readable sheets.", key = key)
    }
    sheet_name <- if (is.numeric(sheet_arg)) {
      idx <- as.integer(sheet_arg)
      if (is.na(idx) || idx < 1L || idx > length(sheets)) {
        triomics_onboard_abort("A_SOURCE_CONTRACT", "Requested sheet index is out of range.", key = key)
      }
      sheets[[idx]]
    } else {
      sname <- as.character(sheet_arg)
      if (!sname %in% sheets) {
        triomics_onboard_abort("A_SOURCE_CONTRACT", paste0("Sheet '", sname, "' not found in workbook."), key = key)
      }
      sname
    }
    if (ext %in% c("xlsx", "xlsm")) {
      ooxml <- triomics_onboard_inspect_ooxml(path, sheet_name, key = key)
    }
    range_str <- if (!is.null(bounds)) {
      paste0(
        triomics_onboard_col_letter(bounds$col_start), h_row, ":",
        triomics_onboard_col_letter(bounds$col_end), h_row + bounds$row_end
      )
    } else NULL
    df <- tryCatch(
      as.data.frame(readxl::read_excel(
        path, sheet = sheet_name, range = range_str,
        col_names = FALSE, col_types = "text", .name_repair = "minimal"
      ), stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) triomics_onboard_abort(
        "A_SOURCE_CONTRACT", paste0("Failed to read workbook sheet '", sheet_name, "': ", conditionMessage(e)),
        key = key
      )
    )
    if (!is.null(bounds)) {
      if (nrow(df) < (1L + bounds$row_end) || ncol(df) < (bounds$col_end - bounds$col_start + 1L)) {
        triomics_onboard_abort("A_SOURCE_CONVERSION", "Declared workbook region exceeds source table dimensions.", key = key)
      }
      raw_header <- vapply(seq_len(ncol(df)), function(j) {
        v <- df[[j]][[1L]]
        if (length(v) != 1L || is.na(v)) NA_character_ else as.character(v)
      }, character(1L))
      data_indices <- seq.int(1L + bounds$row_start, 1L + bounds$row_end)
      col_seq <- seq_len(ncol(df))
    } else {
      if (nrow(df) < (h_row + 1L)) {
        triomics_onboard_abort("A_SOURCE_CONTRACT", "Source workbook sheet has no data rows.", key = key)
      }
      raw_header <- vapply(seq_len(ncol(df)), function(j) {
        v <- df[[j]][[h_row]]
        if (length(v) != 1L || is.na(v)) NA_character_ else as.character(v)
      }, character(1L))
      data_indices <- seq.int(h_row + 1L, nrow(df))
      col_seq <- seq_len(ncol(df))
    }
    rows <- lapply(data_indices, function(i) {
      vapply(col_seq, function(j) {
        v <- df[[j]][[i]]
        if (length(v) != 1L || is.na(v)) "" else as.character(v)
      }, character(1L))
    })
    used_sheet <- sheet_name
  } else if (ext %in% c("tsv", "csv", "txt")) {
    fmt <- if (identical(ext, "csv")) "csv" else "tsv"
    if (identical(fmt, "csv")) {
      df <- tryCatch(
        utils::read.csv(path, colClasses = "character", check.names = FALSE, stringsAsFactors = FALSE, na.strings = character()),
        error = function(e) NULL
      )
      if (is.null(df)) {
        tbl <- triomics_read_delimited(path, "csv")
        raw_header <- tbl$header
        rows <- tbl$rows
      } else {
        raw_header <- as.character(names(df))
        rows <- if (nrow(df) > 0L) {
          lapply(seq_len(nrow(df)), function(i) {
            vapply(seq_along(raw_header), function(j) {
              v <- df[[j]][[i]]
              if (length(v) != 1L || is.na(v)) "" else as.character(v)
            }, character(1L))
          })
        } else list()
      }
    } else {
      tbl <- triomics_read_delimited(path, "tsv")
      raw_header <- tbl$header
      rows <- tbl$rows
    }
    if (!is.null(bounds)) {
      if (bounds$row_end > length(rows) || bounds$col_end > length(raw_header)) {
        triomics_onboard_abort("A_SOURCE_CONVERSION", "Declared table region exceeds source dimensions.", key = key)
      }
      col_idx <- seq.int(bounds$col_start, bounds$col_end)
      raw_header <- raw_header[col_idx]
      rows <- lapply(rows[seq.int(bounds$row_start, bounds$row_end)], function(r) r[col_idx])
    }
    used_sheet <- "delimited_table"
  } else {
    triomics_onboard_abort("A_SOURCE_CONTRACT", paste0("Unsupported onboarding source extension '.", ext, "'."), key = key)
  }

  if (length(raw_header) < 1L || anyNA(raw_header) ||
      any(!nzchar(trimws(raw_header))) || anyDuplicated(trimws(raw_header))) {
    triomics_onboard_abort("A_SOURCE_CONTRACT", "Source table header must contain unique non-empty column names.", key = key)
  }
  header <- trimws(raw_header)
  if (length(rows) < 1L) {
    triomics_onboard_abort("A_SOURCE_CONTRACT", "Source table contains zero data rows.", key = key)
  }
  has_formula_prefix <- any(grepl("^=", header)) || any(vapply(rows, function(r) {
    any(grepl("^=", trimws(r)))
  }, logical(1L)))
  used_region <- if (!is.null(bounds)) {
    bounds
  } else {
    list(
      row_start = 1L,
      row_end = as.integer(length(rows)),
      col_start = 1L,
      col_end = as.integer(length(header))
    )
  }
  list(
    header = header,
    rows = rows,
    sheet = used_sheet,
    region = used_region,
    ooxml = ooxml,
    has_formula_prefix = has_formula_prefix,
    original_sha256 = triomics_sha256(path),
    converter = if (ext %in% c("xlsx", "xlsm", "xls")) "readxl" else "triomics_delimited",
    converter_version = if (ext %in% c("xlsx", "xlsm", "xls")) {
      as.character(utils::packageVersion("readxl"))
    } else "0.2.0"
  )
}

triomics_onboard_check_formula_cache <- function(spec, table, formula_policy) {
  formula_derived <- isTRUE(spec$formula_derived)
  cache_status <- spec$cache_status %||%
    (if (is.list(formula_policy)) formula_policy$default_cache_status else NULL)
  if (isTRUE(table$has_formula_prefix)) {
    triomics_onboard_abort(
      "A_SOURCE_STALE_CONVERSION",
      "Unrecalculated formula strings ('=...') remain in workbook cells.",
      key = "cache_status",
      remediation = "Evaluate and cache workbook formulas in Excel before onboarding."
    )
  }
  if (!is.null(table$ooxml)) {
    if (isTRUE(table$ooxml$has_error)) {
      triomics_onboard_abort(
        "A_SOURCE_STALE_CONVERSION",
        "Workbook contains evaluated formula error cells (t='e').",
        key = "cache_status",
        remediation = "Resolve formula errors and re-save evaluated values before onboarding."
      )
    }
    if (isTRUE(table$ooxml$has_uncached_formula)) {
      triomics_onboard_abort(
        "A_SOURCE_STALE_CONVERSION",
        "Workbook contains uncached formula cells (<f> without cached <v>).",
        key = "cache_status",
        remediation = "Recalculate and save cached formula values before onboarding."
      )
    }
    if (isTRUE(table$ooxml$full_calc_on_load) && !identical(cache_status, "recalculated")) {
      triomics_onboard_abort(
        "A_SOURCE_STALE_CONVERSION",
        "Workbook marks fullCalcOnLoad=1 without recalculated confirmation.",
        key = "cache_status",
        remediation = "Recalculate workbook cleanly so fullCalcOnLoad is cleared or confirm cache_status='recalculated'."
      )
    }
  }
  if (formula_derived && !cache_status %in% c("checked_cached", "recalculated")) {
    triomics_onboard_abort(
      "A_SOURCE_STALE_CONVERSION",
      "Formula-derived workbook cache is stale or unverified.",
      key = "cache_status",
      remediation = "Verify cached values ('checked_cached') or recalculate workbook ('recalculated')."
    )
  }
  list(
    formula_derived = formula_derived,
    cache_status = if (is.null(cache_status)) "not_applicable" else as.character(cache_status)
  )
}

triomics_onboard_pii_match <- function(col_name, col_values, var_hint = NULL, pii_cfg = NULL) {
  redact_list <- as.character(unlist(pii_cfg$redact_columns %||% character(), use.names = FALSE))
  if (col_name %in% redact_list) {
    return(list(flagged = TRUE, rule = "declared_redact_column",
                reason = "Explicitly listed in PII redact_columns.", n_cells = length(col_values)))
  }
  privacy_hint <- if (is.list(var_hint) && !is.null(var_hint$privacy)) as.character(var_hint$privacy) else ""
  if (privacy_hint %in% c("identifier", "free_text", "sensitive")) {
    return(list(flagged = TRUE, rule = paste0("declared_privacy:", privacy_hint),
                reason = paste0("Declared privacy class '", privacy_hint, "'."), n_cells = length(col_values)))
  }
  header_rx <- paste0(
    "(?i)(?:^|[_\\-. ])(",
    "e[-_]?mail|phone|mobile|tel|telephone|ssn|national[-_]?id|passport|",
    "postal|post[-_]?code|zip(?:[-_ ]?code)?|address|street|full[-_]?name|first[-_]?name|last[-_]?name|",
    "patient[-_ ]?(?:name|id)|dob|birth[-_ ]?date|notes?|comments?|remarks?|narrative|free[-_]?text|mrn",
    ")(?:$|[_\\-. ])"
  )
  if (grepl(header_rx, col_name, perl = TRUE)) {
    return(list(flagged = TRUE, rule = "header_pii_pattern",
                reason = "Column header matches direct identifier or free-text PII pattern.",
                n_cells = sum(nzchar(trimws(col_values)))))
  }
  non_empty <- trimws(col_values[nzchar(trimws(col_values))])
  if (!length(non_empty)) return(list(flagged = FALSE))
  detectors <- list(
    email = "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}",
    phone = "(?:^|\\s)(?:\\+\\d{1,3}[-.\\s]?)?(?:\\(\\d{2,4}\\)[-.\\s]?|\\d{3}[-.\\s])\\d{3}[-.\\s]\\d{4}(?:$|\\s)",
    ssn = "\\b\\d{3}-\\d{2}-\\d{4}\\b",
    postal_us_zip4 = "\\b\\d{5}-\\d{4}\\b",
    postal_uk_ca = "\\b(?:[A-Z]{1,2}\\d[A-Z\\d]?\\s?\\d[A-Z]{2}|[ABCEGHJKLMNPRSTVXY]\\d[ABCEGHJKLMNPRSTVWXYZ]\\s?\\d[ABCEGHJKLMNPRSTVWXYZ]\\d)\\b"
  )
  custom <- pii_cfg$custom_patterns %||% list()
  if (length(custom)) {
    for (k in seq_along(custom)) {
      nm <- names(custom)[[k]] %||% paste0("custom_", k)
      detectors[[nm]] <- as.character(custom[[k]])
    }
  }
  for (rule_name in names(detectors)) {
    hits <- sum(grepl(detectors[[rule_name]], non_empty, perl = TRUE))
    if (hits > 0L) {
      return(list(flagged = TRUE, rule = paste0("cell_regex:", rule_name),
                  reason = paste0("Detected ", hits, " cell(s) matching PII pattern '", rule_name, "'."),
                  n_cells = as.integer(hits)))
    }
  }
  list(flagged = FALSE)
}

triomics_onboard_encode_pairs <- function(pairs_vec) {
  if (!length(pairs_vec)) return("")
  keys <- names(pairs_vec)
  vals <- unname(pairs_vec)
  paste(paste0(keys, "=", vals), collapse = ";")
}

triomics_onboard_build_dictionary_and_obs <- function(clin_table, clin_spec, formula_info, study_id, pii_cfg) {
  header <- clin_table$header
  rows <- clin_table$rows
  subject_col <- as.character(clin_spec$subject_id_column %||% "subject_id")
  if (!subject_col %in% header) {
    triomics_onboard_abort("A_CLINICAL_DEFINITION_UNRESOLVED",
                           paste0("Clinical subject identifier column '", subject_col, "' not found."),
                           key = "subject_id_column")
  }
  check_opt_col <- function(declared, key_name, default_col) {
    if (!is.null(declared)) {
      val <- as.character(declared)
      if (length(val) != 1L || is.na(val) || !nzchar(val) || !val %in% header) {
        triomics_onboard_abort("A_CLINICAL_DEFINITION_UNRESOLVED",
                               paste0("Declared clinical column '", val, "' for '", key_name, "' not found."),
                               key = key_name)
      }
      return(val)
    }
    if (default_col %in% header) default_col else ""
  }
  visit_col <- check_opt_col(clin_spec$visit_id_column, "visit_id_column", "visit_id")
  sample_col <- check_opt_col(clin_spec$sample_id_column, "sample_id_column", "sample_id")
  time_col <- check_opt_col(clin_spec$time_column, "time_column", "time")
  time_unit_col <- if ("time_unit" %in% header) "time_unit" else ""
  specimen_col <- if ("specimen" %in% header) "specimen" else ""
  id_cols <- unique(c(subject_col, visit_col, sample_col, time_col, time_unit_col, specimen_col))
  id_cols <- id_cols[nzchar(id_cols) & id_cols %in% header]

  placeholders <- as.character(unlist(clin_spec$placeholders %||% c("-", "NA", "N/A", "nd", "ND", "."),
                                      use.names = FALSE))
  placeholders <- placeholders[nzchar(placeholders)]
  num_rx <- "^-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?$"
  iso_date_rx <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
  var_hints <- clin_spec$variables %||% list()

  col_vectors <- lapply(seq_along(header), function(j) {
    vapply(rows, function(r) trimws(r[[j]]), character(1L))
  })
  names(col_vectors) <- header

  pii_redactions <- list()
  retained_vars <- character()
  for (col in header) {
    hint <- var_hints[[col]]
    res <- triomics_onboard_pii_match(col, col_vectors[[col]], hint, pii_cfg)
    if (isTRUE(res$flagged)) {
      if (col %in% id_cols) {
        triomics_onboard_abort(
          "A_CLINICAL_PRIVACY",
          paste0("Identifier column '", col, "' triggered PII rule '", res$rule, "'."),
          key = col
        )
      }
      pii_redactions[[length(pii_redactions) + 1L]] <- list(
        source = "clinical", column = col, rule = res$rule,
        reason = res$reason, redacted_cell_count = as.integer(res$n_cells)
      )
    } else if (!col %in% id_cols) {
      retained_vars <- c(retained_vars, col)
    }
  }
  if (!length(retained_vars)) {
    triomics_onboard_abort("A_CLINICAL_DEFINITION_UNRESOLVED",
                           "No non-PII clinical variables remain after scrubbing.",
                           key = "clinical")
  }

  dict_header <- c(
    "variable_id", "label", "type", "units", "units_verification", "role",
    "allowed_model_roles", "time_semantics", "privacy", "verification", "evidence",
    "codebook", "missing_map", "censoring", "value_separator", "time_format"
  )
  dict_rows <- list()
  censored_summary <- list()
  placeholder_summary <- list()

  default_time_sem <- if (nzchar(visit_col) && visit_col %in% header) "visit" else "subject_static"
  default_time_fmt <- if (nzchar(time_col) && time_col %in% header) "iso8601_date" else "none"

  for (var_id in retained_vars) {
    vals <- col_vectors[[var_id]]
    hint <- var_hints[[var_id]] %||% list()
    present_placeholders <- unique(vals[vals %in% placeholders])
    missing_pairs <- stats::setNames(
      ifelse(present_placeholders %in% c("NA", "N/A", "nd", "ND"), "missing", "placeholder"),
      present_placeholders
    )
    non_missing <- vals[nzchar(vals) & !(vals %in% placeholders)]
    censored_hits <- vapply(non_missing, function(tok) !is.null(triomics_clinical_censored_token(tok)), logical(1L))
    n_censored <- sum(censored_hits)
    all_num_or_cens <- length(non_missing) > 0L &&
      all(censored_hits | grepl(num_rx, non_missing))
    all_dates <- length(non_missing) > 0L && all(grepl(iso_date_rx, non_missing))

    uniq_non_missing <- unique(non_missing)
    looks_like_text <- length(uniq_non_missing) > 0L && (
      any(grepl("[;=]", uniq_non_missing)) ||
      max(nchar(uniq_non_missing)) > 40L ||
      (length(uniq_non_missing) > 20L && any(grepl("\\s", uniq_non_missing))) ||
      length(uniq_non_missing) > 50L
    )
    inferred_type <- hint$type %||% if (length(non_missing) == 0L) {
      "continuous"
    } else if (all_num_or_cens) {
      "continuous"
    } else if (all_dates) {
      "date"
    } else if (length(uniq_non_missing) == 2L && !any(grepl("[;=]", uniq_non_missing)) && max(nchar(uniq_non_missing)) <= 40L) {
      "binary"
    } else if (looks_like_text && is.null(hint$codebook)) {
      "text"
    } else {
      "nominal"
    }
    inferred_verif <- hint$verification %||% if (length(non_missing) == 0L) "unverified" else "verified"
    inferred_censoring <- hint$censoring %||% if (identical(inferred_type, "continuous") && n_censored > 0L) {
      "allowed"
    } else "forbidden"

    if (inferred_type %in% c("continuous", "count")) {
      declared_units <- if (!is.null(hint$units)) trimws(as.character(hint$units)) else ""
      if (!nzchar(declared_units)) {
        triomics_onboard_abort(
          "A_CLINICAL_UNIT_UNVERIFIED",
          paste0("Continuous/count variable '", var_id, "' has no declared verified units."),
          key = paste0("clinical.variables.", var_id, ".units"),
          remediation = "Declare explicit units in intake$clinical$variables (or declare type/privacy to exclude). Do not fabricate units."
        )
      }
      units <- declared_units
      units_verif <- as.character(hint$units_verification %||% "verified")
    } else {
      units <- "inapplicable"
      units_verif <- "inapplicable"
    }

    codebook_str <- if (inferred_type %in% c("binary", "nominal", "ordinal", "multi_response")) {
      if (!is.null(hint$codebook) && nzchar(as.character(hint$codebook))) {
        as.character(hint$codebook)
      } else {
        lvls <- sort(uniq_non_missing)
        triomics_onboard_encode_pairs(stats::setNames(lvls, lvls))
      }
    } else ""

    time_sem <- as.character(hint$time_semantics %||% default_time_sem)
    time_fmt <- as.character(hint$time_format %||%
      if (identical(inferred_type, "date") || identical(time_sem, "visit")) default_time_fmt else "none")
    var_role <- as.character(hint$role %||% "measured")
    privacy_val <- as.character(hint$privacy %||% if (identical(inferred_type, "text")) "free_text" else "ordinary")
    allowed_roles <- as.character(hint$allowed_model_roles %||%
      if (var_role %in% c("administrative", "reference") || identical(inferred_type, "text") ||
          privacy_val %in% c("identifier", "free_text", "sensitive")) "excluded" else "predictor")
    evidence <- as.character(hint$evidence %||%
      paste0("Onboarded from sheet ", clin_table$sheet, " (formula_cache=", formula_info$cache_status, ")"))

    dict_rows[[length(dict_rows) + 1L]] <- c(
      var_id,
      as.character(hint$label %||% var_id),
      inferred_type,
      units,
      units_verif,
      var_role,
      allowed_roles,
      time_sem,
      privacy_val,
      inferred_verif,
      evidence,
      codebook_str,
      if (!is.null(hint$missing_map)) as.character(hint$missing_map) else triomics_onboard_encode_pairs(missing_pairs),
      inferred_censoring,
      if (identical(inferred_type, "multi_response")) as.character(hint$value_separator %||% ";") else "",
      time_fmt
    )
    if (n_censored > 0L) censored_summary[[var_id]] <- as.integer(n_censored)
    if (length(present_placeholders) > 0L) {
      placeholder_summary[[var_id]] <- stats::setNames(
        as.list(vapply(present_placeholders, function(p) sum(vals == p), integer(1L))),
        present_placeholders
      )
    }
  }

  obs_header <- character()
  rename_map <- list()
  rename_map[[subject_col]] <- "subject_id"
  obs_header <- c(obs_header, "subject_id")
  if (nzchar(visit_col) && visit_col %in% header) {
    rename_map[[visit_col]] <- "visit_id"
    obs_header <- c(obs_header, "visit_id")
  }
  if (nzchar(sample_col) && sample_col %in% header) {
    rename_map[[sample_col]] <- "sample_id"
    obs_header <- c(obs_header, "sample_id")
  }
  if (nzchar(time_col) && time_col %in% header) {
    rename_map[[time_col]] <- "time"
    obs_header <- c(obs_header, "time")
  }
  if (nzchar(time_unit_col)) obs_header <- c(obs_header, "time_unit")
  if (nzchar(specimen_col)) obs_header <- c(obs_header, "specimen")
  obs_header <- c(obs_header, retained_vars)

  src_cols_for_obs <- c(names(rename_map), setdiff(c(time_unit_col, specimen_col), c("")), retained_vars)
  obs_rows <- lapply(seq_along(rows), function(i) {
    vapply(src_cols_for_obs, function(cname) col_vectors[[cname]][[i]], character(1L))
  })

  list(
    dict_header = dict_header,
    dict_rows = dict_rows,
    obs_header = obs_header,
    obs_rows = obs_rows,
    subject_col = subject_col,
    visit_col = visit_col,
    sample_col = sample_col,
    time_col = time_col,
    col_vectors = col_vectors,
    pii_redactions = pii_redactions,
    censored_summary = censored_summary,
    placeholder_summary = placeholder_summary,
    retained_vars = retained_vars
  )
}

triomics_onboard_normalize_cell_mask <- function(mask_spec, block_id, feature_col, expected_features,
                                                sample_cols, intake_root, sample_map_df = NULL,
                                                formula_policy = NULL) {
  mpath <- triomics_onboard_resolve_path(mask_spec$file, intake_root, paste0("blocks[", block_id, "].cell_mask.file"))
  mtab <- triomics_onboard_read_table(mpath, sheet = mask_spec$sheet, region = mask_spec$region,
                                      header_row = mask_spec$header_row, key = "cell_mask")
  triomics_onboard_check_formula_cache(if (is.list(mask_spec)) mask_spec else list(), mtab, formula_policy)
  m_feat_col <- as.character(mask_spec$feature_id_column %||% feature_col)
  if (!m_feat_col %in% mtab$header) {
    triomics_onboard_abort("A_SOURCE_MASK", paste0("Cell mask missing feature column '", m_feat_col, "'."), key = "cell_mask")
  }
  canon_cols <- sample_cols
  if (!is.null(sample_map_df) && nrow(sample_map_df) > 0L) {
    idx <- match(sample_cols, sample_map_df$source_column)
    canon_cols <- ifelse(is.na(idx), sample_cols, sample_map_df$sample_id[idx])
  }
  lookup_cols <- if (all(canon_cols %in% mtab$header)) {
    canon_cols
  } else if (all(sample_cols %in% mtab$header)) {
    sample_cols
  } else {
    triomics_onboard_abort("A_SOURCE_MASK", "Cell mask does not cover all assay sample columns.", key = "cell_mask")
  }
  f_pos <- match(m_feat_col, mtab$header)
  mask_fids <- vapply(mtab$rows, function(r) trimws(r[[f_pos]]), character(1L))
  if (!identical(mask_fids, expected_features)) {
    triomics_onboard_abort("A_SOURCE_MASK", "Cell mask feature ids do not align with assay rows.", key = "cell_mask")
  }
  imp_tokens <- tolower(as.character(unlist(mask_spec$impute_tokens %||% c("imputed", "imp", "1"), use.names = FALSE)))
  mis_tokens <- tolower(as.character(unlist(mask_spec$missing_tokens %||% c("missing", "na", ""), use.names = FALSE)))
  unk_tokens <- tolower(as.character(unlist(mask_spec$unknown_tokens %||% c("unknown", "unk"), use.names = FALSE)))
  obs_tokens <- tolower(as.character(unlist(mask_spec$observed_tokens %||% c("observed", "obs", "0"), use.names = FALSE)))

  s_pos <- match(lookup_cols, mtab$header)
  counts <- c(observed = 0L, missing = 0L, imputed = 0L, unknown = 0L)
  out_rows <- lapply(seq_along(mtab$rows), function(i) {
    row <- mtab$rows[[i]]
    mapped <- vapply(s_pos, function(j) {
      tok <- tolower(trimws(row[[j]]))
      code <- if (tok %in% obs_tokens) {
        "observed"
      } else if (tok %in% mis_tokens) {
        "missing"
      } else if (tok %in% imp_tokens) {
        "imputed"
      } else if (tok %in% unk_tokens) {
        "unknown"
      } else {
        triomics_onboard_abort("A_SOURCE_MASK", paste0("Unsupported cell mask token '", row[[j]], "'."), key = "cell_mask")
      }
      counts[[code]] <<- counts[[code]] + 1L
      code
    }, character(1L))
    c(mask_fids[[i]], mapped)
  })
  list(header = c(feature_col, canon_cols), rows = out_rows, counts = as.list(counts),
       original_sha256 = mtab$original_sha256)
}

prepare_study_onboarding <- function(intake_path, output_dir) {
  if (!is.character(intake_path) || length(intake_path) != 1L || is.na(intake_path) || !file.exists(intake_path) ||
      dir.exists(intake_path) || triomics_is_symlink(intake_path)) {
    triomics_onboard_abort("A_SOURCE_MISSING", "Intake declaration YAML does not exist or is unsafe.", key = "intake")
  }
  if (!is.character(output_dir) || length(output_dir) != 1L || is.na(output_dir) || !nzchar(output_dir)) {
    triomics_onboard_abort("A_OUTPUT_INVALID", "Onboarding output must be a valid directory path.", key = "output")
  }
  if (triomics_is_symlink(output_dir) || (file.exists(output_dir) && !dir.exists(output_dir))) {
    triomics_onboard_abort("A_OUTPUT_INVALID", "Onboarding output path exists and is not a safe directory.", key = "output")
  }
  if (dir.exists(output_dir) &&
      length(triomics_filter_os_sidecars(list.files(output_dir, all.files = TRUE, no.. = TRUE), root = output_dir))) {
    triomics_onboard_abort("A_ARTIFACT_IMMUTABLE", "Onboarding output directory must be empty or non-existent.", key = "output")
  }

  intake_abs <- normalizePath(intake_path, winslash = "/", mustWork = TRUE)
  intake_root <- dirname(intake_abs)
  intake <- tryCatch(
    yaml::yaml.load_file(intake_abs, handlers = list(seq = function(v) as.list(v)), eval.expr = FALSE),
    error = function(e) triomics_onboard_abort("A_CONFIG_PARSE", paste0("Failed to parse intake YAML: ", conditionMessage(e)), key = "intake")
  )
  if (!is.list(intake) || is.null(names(intake)) || !triomics_manifest_string(intake$study_id)) {
    triomics_onboard_abort("A_CONFIG_SCHEMA", "Intake declaration must specify study_id.", key = "study_id")
  }
  study_id <- as.character(intake$study_id)
  pii_cfg <- intake$pii %||% list()
  formula_policy <- intake$formula_policy %||% list()

  output_dir <- sub("/+$", "", output_dir)
  parent_dir <- dirname(normalizePath(output_dir, winslash = "/", mustWork = FALSE))
  dir.create(parent_dir, recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile(".onboard-staging-", tmpdir = parent_dir)
  if (!dir.create(staging, recursive = FALSE, showWarnings = FALSE)) {
    triomics_onboard_abort("A_OUTPUT_INVALID", "Could not create onboarding staging directory.", key = "output")
  }
  on.exit(if (dir.exists(staging)) unlink(staging, recursive = TRUE, force = TRUE), add = TRUE)
  staging <- normalizePath(staging, winslash = "/", mustWork = TRUE)

  all_redactions <- list()
  emitted <- list()
  block_manifests <- list()
  cell_mask_manifests <- list()
  formula_summaries <- list()
  censored_summary <- list()
  placeholder_summary <- list()

  # 1. Clinical onboarding (workbook sheet / csv -> dictionary.tsv + observations.tsv)
  if (!is.null(intake$clinical)) {
    clin_spec <- intake$clinical
    clin_src <- triomics_onboard_resolve_path(clin_spec$file, intake_root, "clinical.file")
    clin_tab <- triomics_onboard_read_table(clin_src, sheet = clin_spec$sheet, region = clin_spec$region,
                                            header_row = clin_spec$header_row, key = "clinical")
    clin_formula <- triomics_onboard_check_formula_cache(clin_spec, clin_tab, formula_policy)
    formula_summaries$clinical <- clin_formula
    clin_res <- triomics_onboard_build_dictionary_and_obs(clin_tab, clin_spec, clin_formula, study_id, pii_cfg)

    dict_path <- file.path(staging, "dictionary.tsv")
    obs_path <- file.path(staging, "observations.tsv")
    triomics_onboard_write_tsv(dict_path, clin_res$dict_header, clin_res$dict_rows)
    triomics_onboard_write_tsv(obs_path, clin_res$obs_header, clin_res$obs_rows)

    # Contract self-check via authoritative clinical dictionary & expand parsers
    loaded_dict <- triomics_load_clinical_dictionary(dict_path, study_id)
    obs_parsed <- triomics_read_delimited(obs_path, "tsv")
    triomics_clinical_expand(obs_parsed, loaded_dict, study_id, triomics_sha256(obs_path))

    all_redactions <- c(all_redactions, clin_res$pii_redactions)
    censored_summary <- clin_res$censored_summary
    placeholder_summary <- clin_res$placeholder_summary
    emitted$dictionary <- list(path = "dictionary.tsv", sha256 = triomics_sha256(dict_path),
                               variable_count = length(clin_res$retained_vars))
    if (nzchar(clin_res$sample_col) && clin_res$sample_col %in% names(clin_res$col_vectors)) {
      s_vals <- clin_res$col_vectors[[clin_res$sample_col]]
      sub_vals <- clin_res$col_vectors[[clin_res$subject_col]]
      has_visit <- nzchar(clin_res$visit_col) && clin_res$visit_col %in% names(clin_res$col_vectors)
      has_time <- nzchar(clin_res$time_col) && clin_res$time_col %in% names(clin_res$col_vectors)
      v_vals <- if (has_visit) clin_res$col_vectors[[clin_res$visit_col]] else rep("", length(s_vals))
      t_vals <- if (has_time) clin_res$col_vectors[[clin_res$time_col]] else rep("", length(s_vals))
      keep_link <- nzchar(s_vals) & !duplicated(s_vals)
      if (any(keep_link)) {
        l_header <- c("link_id", "subject_id", if (has_visit) "visit_id", "sample_id",
                      "cardinality", "match_rule", if (has_time) "reference_time")
        l_rows <- lapply(which(keep_link), function(k) {
          c(paste0("LINK_", s_vals[[k]]), sub_vals[[k]], if (has_visit) v_vals[[k]],
            s_vals[[k]], "one_to_one", "exact_sample", if (has_time) t_vals[[k]])
        })
        links_path <- file.path(staging, "links.tsv")
        triomics_onboard_write_tsv(links_path, l_header, l_rows)
        triomics_clinical_link_rows(links_path)
        emitted$links <- list(path = "links.tsv", sha256 = triomics_sha256(links_path), n_rows = length(l_rows))
      }
    }
    emitted$observations <- list(
      schema_version = "1.0", mode = "external",
      original_ref = basename(clin_src), original_sha256 = clin_tab$original_sha256,
      converter = clin_tab$converter, converter_version = clin_tab$converter_version,
      canonical_ref = "observations.tsv", canonical_sha256 = triomics_sha256(obs_path),
      sheet = clin_tab$sheet,
      region = list(
        row_start = as.integer(clin_tab$region$row_start),
        row_end = as.integer(clin_tab$region$row_start + length(clin_res$obs_rows) - 1L),
        col_start = as.integer(clin_tab$region$col_start),
        col_end = as.integer(clin_tab$region$col_start + length(clin_res$obs_header) - 1L)
      ),
      header_role = "single_header",
      formula_derived = clin_formula$formula_derived,
      cache_status = clin_formula$cache_status
    )
  }

  # 2. Sample map onboarding
  sample_map_df <- NULL
  if (!is.null(intake$sample_map)) {
    sm_spec <- intake$sample_map
    sm_path <- file.path(staging, "sample_map.tsv")
    if (!is.null(sm_spec$file)) {
      sm_src <- triomics_onboard_resolve_path(sm_spec$file, intake_root, "sample_map.file")
      sm_tab <- triomics_onboard_read_table(sm_src, sheet = sm_spec$sheet, region = sm_spec$region,
                                            header_row = sm_spec$header_row, key = "sample_map")
      sm_formula <- triomics_onboard_check_formula_cache(sm_spec, sm_tab, formula_policy)
      formula_summaries$sample_map <- sm_formula
      src_col <- as.character(sm_spec$source_column %||% "source_column")
      sid_col <- as.character(sm_spec$sample_id_column %||% "sample_id")
      if (!src_col %in% sm_tab$header || !sid_col %in% sm_tab$header) {
        triomics_onboard_abort("A_SOURCE_CONTRACT", "Sample map missing declared source_column/sample_id_column.",
                               key = "sample_map")
      }
      i_src <- match(src_col, sm_tab$header)
      i_sid <- match(sid_col, sm_tab$header)
      sm_rows <- lapply(sm_tab$rows, function(r) c(trimws(r[[i_src]]), trimws(r[[i_sid]])))
    } else if (is.list(sm_spec$rows) && length(sm_spec$rows) > 0L) {
      sm_rows <- lapply(sm_spec$rows, function(item) c(as.character(item$source_column), as.character(item$sample_id)))
    } else {
      triomics_onboard_abort("A_SOURCE_CONTRACT", "sample_map must declare file or rows.", key = "sample_map")
    }
    sm_src_vals <- vapply(sm_rows, function(r) r[[1L]], character(1L))
    sm_sid_vals <- vapply(sm_rows, function(r) r[[2L]], character(1L))
    for (pair_check in list(list(name = "source_column", vals = sm_src_vals),
                            list(name = "sample_id", vals = sm_sid_vals))) {
      sm_pii <- triomics_onboard_pii_match(pair_check$name, pair_check$vals, NULL, pii_cfg)
      if (isTRUE(sm_pii$flagged)) {
        triomics_onboard_abort("A_CLINICAL_PRIVACY",
                               paste0("Sample map column '", pair_check$name, "' triggered PII rule '", sm_pii$rule, "'."),
                               key = "sample_map")
      }
    }
    triomics_onboard_write_tsv(sm_path, c("source_column", "sample_id"), sm_rows)
    sample_map_df <- triomics_read_sample_map(sm_path)
    emitted$sample_map <- list(path = "sample_map.tsv", sha256 = triomics_sha256(sm_path), n_rows = length(sm_rows))
  }

  # 3. Assay block onboarding + conversion manifests + cell_mask
  if (!is.null(intake$blocks) && length(intake$blocks) > 0L) {
    for (b_spec in intake$blocks) {
      bid <- as.character(b_spec$block_id)
      if (!triomics_manifest_string(bid)) {
        triomics_onboard_abort("A_CONFIG_SCHEMA", "Each onboarded block needs block_id.", key = "blocks")
      }
      b_src <- triomics_onboard_resolve_path(b_spec$file, intake_root, paste0("blocks[", bid, "].file"))
      b_tab <- triomics_onboard_read_table(b_src, sheet = b_spec$sheet, region = b_spec$region,
                                           header_row = b_spec$header_row, key = bid)
      b_formula <- triomics_onboard_check_formula_cache(b_spec, b_tab, formula_policy)
      formula_summaries[[bid]] <- b_formula

      f_col <- as.character(b_spec$feature_id_column %||% "feature_id")
      if (!f_col %in% b_tab$header) {
        triomics_onboard_abort("A_SOURCE_ROLE", paste0("Block '", bid, "' missing feature_id column '", f_col, "'."), key = bid)
      }
      b_cols <- lapply(seq_along(b_tab$header), function(j) vapply(b_tab$rows, function(r) trimws(r[[j]]), character(1L)))
      names(b_cols) <- b_tab$header

      keep_cols <- character()
      for (cname in b_tab$header) {
        if (!identical(cname, f_col)) {
          pii_res <- triomics_onboard_pii_match(cname, b_cols[[cname]], NULL, pii_cfg)
          if (isTRUE(pii_res$flagged)) {
            all_redactions[[length(all_redactions) + 1L]] <- list(
              source = paste0("block:", bid), column = cname, rule = pii_res$rule,
              reason = pii_res$reason, redacted_cell_count = as.integer(pii_res$n_cells)
            )
            next
          }
        }
        keep_cols <- c(keep_cols, cname)
      }
      placeholders <- as.character(unlist(b_spec$placeholders %||% c("-"), use.names = FALSE))
      keep_idx <- match(keep_cols, b_tab$header)
      f_pos <- match(f_col, keep_cols)

      declared_roles <- b_spec$column_roles
      col_roles <- if (!is.null(declared_roles) && is.list(declared_roles)) {
        declared_roles[keep_cols]
      } else {
        stats::setNames(as.list(ifelse(keep_cols == f_col, "feature_id",
          ifelse(triomics_is_summary_column(keep_cols), "exclusion", "measurement"))), keep_cols)
      }
      triomics_check_role_vocabulary(triomics_column_roles_character(col_roles))
      is_meas <- vapply(keep_cols, function(nm) identical(as.character(col_roles[[nm]]), "measurement"), logical(1L))
      meas_cols <- keep_cols[is_meas]

      canon_rows <- lapply(seq_along(b_tab$rows), function(i) {
        row_vals <- vapply(keep_idx, function(j) trimws(b_tab$rows[[i]][[j]]), character(1L))
        for (k in which(is_meas)) {
          if (row_vals[[k]] %in% placeholders) {
            row_vals[[k]] <- "NA"
          }
        }
        row_vals
      })
      canon_file <- paste0(bid, ".tsv")
      canon_path <- file.path(staging, canon_file)
      triomics_onboard_write_tsv(canon_path, keep_cols, canon_rows)

      conv_file <- paste0(bid, ".conversion-manifest.json")
      conv_obj <- list(
        schema_version = "1.0",
        mode = "external",
        original_ref = basename(b_src),
        original_sha256 = b_tab$original_sha256,
        converter = b_tab$converter,
        converter_version = b_tab$converter_version,
        options = list(sheet = b_tab$sheet),
        canonical_sha256 = triomics_sha256(canon_path),
        sheet = b_tab$sheet,
        region = list(
          row_start = as.integer(b_tab$region$row_start),
          row_end = as.integer(b_tab$region$row_start + length(canon_rows) - 1L),
          col_start = as.integer(b_tab$region$col_start),
          col_end = as.integer(b_tab$region$col_start + length(keep_cols) - 1L)
        ),
        header_role = "single_header",
        column_roles = col_roles,
        formula_derived = b_formula$formula_derived,
        cache_status = b_formula$cache_status,
        tolerance = b_spec$tolerance
      )
      triomics_write_json_atomic(conv_obj, file.path(staging, conv_file))
      block_manifests[[bid]] <- c(list(canonical_file = canon_file, conversion_manifest_file = conv_file), conv_obj)

      if (!is.null(b_spec$cell_mask)) {
        feat_ids <- vapply(canon_rows, function(r) r[[f_pos]], character(1L))
        cm <- triomics_onboard_normalize_cell_mask(
          b_spec$cell_mask, bid, f_col, feat_ids, meas_cols, intake_root,
          sample_map_df = sample_map_df, formula_policy = formula_policy
        )
        cm_file <- paste0(bid, ".cell_mask.tsv")
        cm_path <- file.path(staging, cm_file)
        triomics_onboard_write_tsv(cm_path, cm$header, cm$rows)
        triomics_read_cell_mask(cm_path)
        cell_mask_manifests[[bid]] <- list(file = cm_file, sha256 = triomics_sha256(cm_path), counts = cm$counts)
      }
    }
  }

  master_manifest <- list(
    schema_version = "1.0",
    artifact_type = "triomics.onboarding-conversion-manifest",
    mode = "external",
    study_id = study_id,
    intake_sha256 = triomics_sha256(intake_abs),
    formula_caches = formula_summaries,
    pii_redactions = all_redactions,
    censored_variables = censored_summary,
    placeholder_variables = placeholder_summary,
    clinical = emitted[intersect(c("dictionary", "observations", "links", "sample_map"), names(emitted))],
    blocks = block_manifests,
    cell_masks = cell_mask_manifests
  )
  triomics_write_json_atomic(master_manifest, file.path(staging, "conversion_manifest.json"))

  preflight_lines <- c(
    paste0("# Study Onboarding Preflight: ", study_id),
    "",
    paste0("- **Intake SHA-256:** `", triomics_sha256(intake_abs), "`"),
    paste0("- **PII Columns Scrubbed:** ", length(all_redactions)),
    if (length(all_redactions) > 0L) {
      vapply(all_redactions, function(item) {
        paste0("  - `", item$column, "` (", item$source, "): rule=`", item$rule, "` — ", item$reason)
      }, character(1L))
    } else "  - None detected.",
    paste0("- **Censored Continuous Variables Detected:** ", length(censored_summary)),
    if (length(censored_summary) > 0L) {
      vapply(names(censored_summary), function(v) {
        paste0("  - `", v, "`: ", censored_summary[[v]], " censored token(s) (`censoring=allowed`)")
      }, character(1L))
    } else "  - None.",
    paste0("- **Formula Cache Statuses:** ", paste(vapply(names(formula_summaries), function(nm) {
      paste0(nm, "=", formula_summaries[[nm]]$cache_status)
    }, character(1L)), collapse = "; ")),
    paste0("- **Cell Masks Emitted:** ", length(cell_mask_manifests))
  )
  con_md <- file(file.path(staging, "onboarding-preflight.md"), open = "wb")
  writeBin(charToRaw(enc2utf8(paste0(paste(preflight_lines, collapse = "\n"), "\n"))), con_md)
  close(con_md)

  if (dir.exists(output_dir)) {
    # Replace an existing empty (or OS-sidecar-only) directory cleanly
    unlink(output_dir, recursive = TRUE, force = TRUE)
  }
  if (!file.rename(staging, output_dir)) {
    triomics_onboard_abort("A_ARTIFACT_FINALIZE", "Could not publish onboarding bundle atomically.", key = "output")
  }
  staging <- ""
  invisible(list(
    status = "complete",
    output_dir = normalizePath(output_dir, winslash = "/", mustWork = TRUE),
    pii_redaction_count = length(all_redactions),
    censored_variable_count = length(censored_summary),
    block_count = length(block_manifests),
    cell_mask_count = length(cell_mask_manifests)
  ))
}
