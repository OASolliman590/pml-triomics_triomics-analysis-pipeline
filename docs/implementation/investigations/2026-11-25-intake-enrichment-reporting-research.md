# Primary-Source Investigation: Data Intake, Stage D Scaling, Directional Enrichment & Visual Reporting

Date: 2026-11-25  
Repository: `<repo-root>`

---

## RQ1: Workbook & Clinical Intake Dependencies and Contracts

### 1.1 `R` Constraint, `DESCRIPTION`, `renv.lock`, and Host Installed Packages

- **R version constraint and package metadata (`DESCRIPTION:1-30`)**:
  - `Depends: R (>= 4.6.0)` (`DESCRIPTION:8`).
  - `Imports:` `digest`, `jsonlite`, `jsonvalidate`, `limma`, `methods`, `mixOmics`, `MultiAssayExperiment`, `S4Vectors`, `SummarizedExperiment`, `V8`, `yaml` (`DESCRIPTION:9-20`).
  - `Suggests:` `BiocManager`, `DEqMS (== 1.30.0)`, `MOFA2 (== 1.22.1)`, `processx (== 3.9.0)`, `ps (== 1.9.3)`, `renv`, `reticulate`, `testthat (>= 3.0.0)` (`DESCRIPTION:21-29`).
  - **Absent from `DESCRIPTION`**: None of `readxl`, `openxlsx`, `writexl`, `xml2`, or `zip` appear in `Depends`, `Imports`, or `Suggests`.
- **`renv` configuration & lockfile (`.Rprofile:1-3`, `renv/settings.json:1-22`, `renv.lock`)**:
  - `.Rprofile` automatically sources `renv/activate.R` when present (`Rscript --vanilla` bypasses it).
  - `renv/settings.json` sets `"bioconductor.enabled": true`, `"bioconductor.version": "3.23"`, `"snapshot.type": "implicit"`, and `"package.dependency.fields": ["Imports", "Depends", "LinkingTo"]`.
  - `renv.lock` pins R `4.6.1`, Bioconductor `3.23`, and `114` package records (`jsonlite::fromJSON("renv.lock")`).
- **Exact Pinned (`renv.lock`) vs. Installed (`R 4.6.1`, `Rscript --vanilla`) Matrix**:

| Package | `DESCRIPTION` | `renv.lock` | Host `installed.packages()` |
|---|---|---|---|
| `jsonlite` | `Imports` | `2.0.0` | `2.0.0` |
| `yaml` | `Imports` | `2.3.12` | `2.3.12` |
| `limma` | `Imports` | `3.68.5` | `3.68.5` |
| `DEqMS` | `Suggests (== 1.30.0)` | `1.30.0` | `1.30.0` |
| `mixOmics` | `Imports` | `6.36.0` | `6.36.0` |
| `MOFA2` | `Suggests (== 1.22.1)` | `<ABSENT>` | `<ABSENT>` |
| `readxl` | `<ABSENT>` | `<ABSENT>` | `1.5.0.1` |
| `openxlsx` | `<ABSENT>` | `<ABSENT>` | `<ABSENT>` |
| `writexl` | `<ABSENT>` | `<ABSENT>` | `2.0.1` |
| `xml2` | `<ABSENT>` | `<ABSENT>` | `1.6.0` |
| `zip` | `<ABSENT>` | `<ABSENT>` | `3.0.2` |
| `cellranger` | `<ABSENT>` | `<ABSENT>` | `1.1.0` |
| `readr` / `vroom` | `<ABSENT>` | `<ABSENT>` | `2.2.0` / `1.7.1` |
| `officer` | `<ABSENT>` | `<ABSENT>` | `0.7.6` |
| `data.table` | `<ABSENT>` | `<ABSENT>` | `1.18.6.1` |

*(Verified via `Rscript --vanilla` in `R version 4.6.1 (2026-06-24)`; `openxlsx` is absent both in the lockfile/manifest and from host libraries, while `readxl`/`writexl`/`xml2`/`zip` are installed locally on the host but remain undeclared in `DESCRIPTION` and unpinned in `renv.lock`.)*

---

### 1.2 Tabular/Workbook Intake, `conversion_manifest`, Caches, `cell_mask`, `selection_history`, and `sample_map`

- **Canonical delimited-only reader & workbook stance (`discovery/spec-v2/A_INGEST_PROFILES.md:16-24`, `R/source_manifest.R:11-36`)**:
  - Spec §2 fixes canonical inputs as UTF-8 TSV/CSV, single declared header, unique measured row keys, and explicit sample-column mapping; *"Native XLSX ingest is an optional later adapter, not a new required raw-data layer."* (`A_INGEST_PROFILES.md:16-24`).
  - `triomics_read_delimited(path, format)` (`R/source_manifest.R:11-36`) accepts only `"tsv"` (`"\t"`) or `"csv"` (`","`), reading UTF-8 lines as raw strings so leading zeros are never coerced. `triomics_parse_measurements` (`R/source_manifest.R:57-82`) enforces regex `triomics_measurement_pattern()` (`53-55`), aborting `A_SOURCE_NUMERIC` on stray text, `Inf`, or `NaN` unless present in `missing_tokens`.
- **`conversion_manifest` & XLSX Formula Cached Values vs. Recalculation (`discovery/spec-v2/schemas/config.schema.json:72-129`, `inst/schema/config.schema.json:139-196`, `R/source_manifest.R:176-304`)**:
  - Both schemas define `$defs/source` with `"format": {"enum": ["tsv", "csv"]}`, optional `"conversion_manifest"`, `"additionalProperties": false`, and `"sha256"`.
  - `triomics_source_record` (`R/source_manifest.R:176-304`) parses `conversion_manifest` JSON and requires `mode %in% c("identity", "external")` (`202-207`, `A_SOURCE_CONVERSION`):
    - **`mode == "identity"` (`208-228`)**: Forbids fictional workbook fields (`original_ref`, `original_sha256`, `converter`, `converter_version`, `options`, `sheet`, `region`, `cache_status`) and `formula_derived = TRUE`; requires `header_role == "single_header"` if supplied.
    - **`mode == "external"` (`229-274`)**: Requires `original_ref`, `original_sha256`, `converter`, `converter_version`, `canonical_sha256` (must match actual file SHA-256 else `A_SOURCE_HASH_MISMATCH`), `sheet`, `header_role == "single_header"`, and `column_roles` from the role vocabulary (`triomics_check_role_vocabulary`, `R/source_manifest.R:105-116`). Validates `region` bounds (`row_start`, `row_end`, `col_start`, `col_end`, `triomics_json_bounds`, `118-148`) against exact `n_rows x n_cols` excluding the header (`263-274`).
    - **Formula cache gate (`246-253`)**: When `isTRUE(manifest$formula_derived)`, `cache_status` MUST be `"checked_cached"` or `"recalculated"`; any other or missing status aborts `A_SOURCE_STALE_CONVERSION` (*"Formula-derived workbook cache is stale or unverified."*).
    - **Overlap conflict check (`R/ingest.R:46-95`)**: `triomics_check_region_overlaps` compares cells across sources sharing `original_hash` and `sheet`, requiring equal `tolerance` and agreement within `tolerance` (`A_SOURCE_OVERLAP`, never averaging).
- **`cell_mask` & Schema/CLI Wiring Gap (`R/ingest.R:19-27, 181-247, 305-307, 631`, `R/export_a.R:671`)**:
  - `triomics_mask_code` (`R/ingest.R:19-27`) maps `"observed" -> "known_observed"`, `"missing" -> "known_missing"`, `"imputed" -> "known_imputed"`, `"unknown" -> "unknown"` (`A_SOURCE_MASK`).
  - `triomics_build_original_mask` (`R/ingest.R:210-247`) accepts `status %in% c("known", "partly_known", "unknown")`:
    - If `status == "partly_known"` and `is.null(cell_mask)`, it aborts `A_SOURCE_MASK` (*"A partly known mask needs a cell mask."*).
    - Non-NULL `cell_mask` is validated via `triomics_codes_from_cell_mask` (`181-208`) for matching `feature_id_column`, `original_ids`, and all `sample_ids`.
    - `status == "unknown"` rejects any mask cell `!= "unknown"`, and all statuses reject disagreements between `"known_missing"` / `"known_observed"|"known_imputed"` and `is.na(assay)` (`238-245`).
  - **Contract/runtime gap**: Neither `discovery/spec-v2/schemas/config.schema.json:$defs/block` (`549-651`) nor runtime `inst/schema/config.schema.json:$defs/block` (`625-718`, loaded by `R/config.R:1-13`) declares a `cell_mask` property (both set `"additionalProperties": false`). Furthermore, `triomics_configured_blocks` (`R/ingest.R:631`) and `R/export_a.R:671` hardcode `cell_mask = NULL`, so config/CLI runs currently cannot pass `cell_mask` for `partly_known` blocks (whereas `tests/testthat/test-A-T02.R:609` calls `triomics_ingest_study_tables` directly).
- **`selection_history` (`config.schema.json:99-110`, `R/ingest.R:29-36`, `R/enrichment_ora.R:26-59`)**:
  - Required per `$defs/source` (`120-127`): enum `["full_unselected", "prespecified_panel", "outcome_selected", "unknown"]` paired with non-empty `selection_evidence`.
  - `triomics_inference_gate` (`R/ingest.R:29-36`) maps `"full_unselected" -> "declared_unselected"`, `"prespecified_panel" -> "panel_only"`, and `"unknown" | "outcome_selected" -> "withheld"`.
- **`sample_map` (`A_INGEST_PROFILES.md:34-36`, `R/ingest.R:148-179, 290-301, 476-489`)**:
  - `triomics_read_sample_map` (`476-489`) reads CSV/TSV requiring `"source_column"` and `"sample_id"` (preserving character identifiers).
  - `triomics_sample_for_column` (`148-179`) and `triomics_ingest_block` (`263-268, 290-301`) enforce strict 1-to-1 mapping (`length(hits) != 1L`, `anyDuplicated(resolved)`, `sample_id %in% registry_ids`, aborting `A_ID_UNKNOWN_SAMPLE` / `A_ID_DUPLICATE_SAMPLE`), and refuse `technical_replicate_spec_ref` (`A_SOURCE_REPLICATE`) rather than averaging replicates.

---

### 1.3 Clinical Dictionary, Parsing, Privacy, Wide-vs-Long Ingest & Linkage

- **`ClinicalVariableDictionary` 16-column contract (`R/clinical_dictionary.R:80-195`)**:
  - `triomics_load_clinical_dictionary` requires **exact bidirectional column equality** (`82-87`: `any(!required %in% table$header) || any(!table$header %in% required)`) on the `16` columns:
    `variable_id`, `label`, `type`, `units`, `units_verification`, `role`, `allowed_model_roles`, `time_semantics`, `privacy`, `verification`, `evidence`, `codebook`, `missing_map`, `censoring`, `value_separator`, `time_format` (aborting `A_CLINICAL_DEFINITION_UNRESOLVED`).
  - Allowed vocabularies (`95-98, 120-122`):
    - `type`: `continuous`, `binary`, `nominal`, `ordinal`, `count`, `date`, `multi_response`, `text`.
    - `role`: `measured`, `derived`, `device_estimated`, `reference`, `administrative` (note `role == "derived"` unconditionally aborts `A_CLINICAL_DEFINITION_UNRESOLVED` at `131-138` because no formula provenance field exists yet; `administrative`/`reference` cannot declare `predictor`/`response` in `allowed_model_roles` at `140-147`).
    - `time_semantics`: `subject_static`, `visit`, `sample`.
    - `privacy`: `ordinary`, `identifier`, `free_text`, `sensitive`.
    - `verification`: `verified`, `unverified`; `time_format`: `iso8601_date`, `none`.
    - `units` & `units_verification`: `continuous`/`count` require `units_verification == "verified"` and non-`"inapplicable"` `units`; all other types require `"inapplicable"` for both (`166-182`, `A_CLINICAL_UNIT_UNVERIFIED`).
    - `codebook`: required (`>= 1` `code=label` pairs separated by `;`) for `binary`, `nominal`, `ordinal`, `multi_response`, forbidden for other types (`148-165`); `value_separator` must be single-character for `multi_response` (`191-195`).
- **`missing_map`, `censoring`, and `privacy` (`R/clinical_dictionary.R:5-33, 183-190, 272-366`, `R/clinical_ingest.R:286-325`, `R/clinical_linkage.R:325-379`)**:
  - **`missing_map`**: Parsed via `triomics_clinical_pairs` (`token=meaning` separated by `;`). In `triomics_parse_clinical_token` (`276-280`), a matching token becomes `value_kind = "placeholder"` when `meaning == "placeholder"` or `"missing"` otherwise (empty string -> `"empty"` missing). If all observations for a variable are `"placeholder"`, `triomics_clinical_apply_availability` (`R/clinical_ingest.R:297-307`) converts them to `"unavailable"` (`reason = "all_placeholder"`, `modelable = FALSE`).
  - **`censoring`**: Allowed in dictionary ONLY when `type == "continuous"` (`R/clinical_dictionary.R:183-190`). Comparator tokens (`<=`, `>=`, `<`, `>`) abort `A_CLINICAL_VALUE_CENSORED_UNRESOLVED` if `censoring != "allowed"` or unreadable (`316-337`); when allowed, `value_kind = "censored"` preserves comparator/limit without coercing to a numeric point, and `triomics_clinical_apply_availability` (`308-311, 317-322`) marks the variable `availability = "censored"`, `modelable = FALSE`.
  - **`privacy`**: When `declared_type == "text"` OR `privacy %in% c("identifier", "free_text", "sensitive")` (`284-287`), `triomics_parse_clinical_token` returns `value_kind = "excluded"`, `exclusion_reason = variable$privacy`, and a SHA-256 `fingerprint` (never storing raw text in `text_value`, which is initialized `NULL` in `R/clinical_ingest.R:70`). Such variables always get `modelable = FALSE` (`R/clinical_ingest.R:320`). `triomics_clinical_public_observation` / `triomics_clinical_public_bundle` (`R/clinical_linkage.R:325-379`) strip `subject_id` (retaining hashed `subject_key = paste0("sub_", substr(sha256, 1, 16))` from `R/clinical_linkage.R:1-3`) and omit `fingerprint`.
- **Wide-vs-long clinical ingest & linkage (`R/clinical_ingest.R:158-284`, `R/clinical_linkage.R:80-295`)**:
  - `triomics_clinical_expand` (`R/clinical_ingest.R:158-232`) detects `long <- all(c("variable_id", "value") %in% header)` (`160`):
    - **Long mode (`165-197`)**: Allows only `c(identity_columns, "variable_id", "value")` where `identity_columns` are `c("subject_id", "sample_id", "visit_id", "specimen", "time", "time_unit", "scope", "source_row")` (`R/clinical_ingest.R:35-37`), rejecting mixed wide columns (`A_CLINICAL_DEFINITION_UNRESOLVED`).
    - **Wide mode (`198-231`)**: Requires `"subject_id"` and requires every non-identity header column to exist in `dictionary`, expanding each cell into an observation.
  - Both layouts run `triomics_clinical_static_values` (`234-265`, aborting `A_CLINICAL_STATIC_CONFLICT` if SHA-256 `fingerprint`s conflict across rows for a `subject_static` variable) and `triomics_clinical_refuse_duplicate_visits` (`267-284`, aborting `A_CLINICAL_JOIN_AMBIGUOUS` on duplicate `(subject_id, scope, visit_id, sample_id, variable_id)`).
  - `triomics_clinical_resolve_links` (`R/clinical_linkage.R:108-295`) supports `match_rule %in% c("exact_sample", "exact_visit", "nearest_visit")`, requiring explicit ISO-8601 dates (`21-36`), non-negative integer `window_days`, `reference_time`, and `tie_rule %in% c("unique_minimum", "refuse_ties")` (`192-240`, aborting `A_CLINICAL_JOIN_AMBIGUOUS` on ties or missing dates).

---

## RQ2: Stage A Compositional Transforms (`clr`) & Pre-Model QC

### 2.1 Current `clr` Implementation (`R/profile_lipidomics.R`, `R/lipid_derivation.R`)

- **Entrypoint & scale check (`R/profile_lipidomics.R:180-189`)**: `triomics_lipidomics_clr(se, params)` verifies `triomics_meta(se)$scale == "linear"` (refusing with `A_SCALE_INPUT` *"CLR requires positive linear parts. Refusing to transform logarithms."*). Requires non-empty string `operation$reference_set` (`194`).
- **Mathematical implementation (`R/lipid_derivation.R:635-722`)**:
  - `triomics_lipid_clr_scale(log_base)` (`635-646`): Requires scalar finite `log_base > 1`; supports ONLY `abs(log_base - 2) < 1e-8 -> "clr_log2"` or `abs(log_base - exp(1)) < 1e-8 -> "clr_ln"`, else aborts `A_CONFIG_OPERATION`.
  - `triomics_lipid_clr_values(assay, reference_features, log_base, zero_policy, zero_value)` (`657-722`):
    - **Reference set freeze**: Requires unique non-NA character `reference_features` satisfying `setequal(reference_features, rownames(assay))` (`662-668`, `A_CONFIG_OPERATION`).
    - **Zero & missingness policy**: Missing/non-finite cells ALWAYS abort (`684-690`, `A_SCALE_INPUT`: *"A CLR part is missing. Missingness is not zero and is not a pseudocount."*). Negative values abort (`691-693`, `A_SCALE_NONPOSITIVE`). Zeros abort (`694-701`, `A_SCALE_ZERO`) unless `zero_policy == "declared_replacement"` with scalar finite positive `zero_value` (`triomics_lipid_json_number(zero_value) > 0`).
    - **Per-sample centering (`704-705`)**: `logged <- log(parts) / log(as.numeric(log_base)); result[reference_features, sample_id] <- logged - mean(logged)`.
- **Fit/Apply State & Provenance (`R/lipid_derivation.R:648-655, 707-721`, `R/profile_lipidomics.R:197-247`)**:
  - `triomics_lipid_reference_hash` hashes `(keys, log_base, zero_policy, zero_value)` via canonical JSON (`648-655`).
  - On `params$mode == "apply"`, `triomics_lipidomics_clr` (`197-202`) checks `params$fitted_state$learned_parameters$lipid_clr$reference_hash == transformed$reference_hash`, aborting `A_STATE_STALE` on mismatch.
  - Updates `rowData(se)$estimand <- "clr_log_ratio"`, writes `metadata(se)$triomics$lipid_clr`, persists `learned_parameters$lipid_clr` (`reference_hash`, `reference_set`, `reference_features`, `log_base`, `zero_policy`, `zero_value`, `output_scale`, `estimand = "clr_log_ratio"`, `abundance_estimand = FALSE`, `class_total_erased_from_assay = TRUE`, `abundance_retained_in_state = TRUE`, per-sample `class_total`, and `abundance_before`), and records operation `"linear" -> transformed$output_scale` via `triomics_record_operation`.
  - Downstream compatibility in Stage B already recognizes `clr_ln`/`clr_log2` -> `effect_unit = "clr_contrast"` (`R/results_b.R:3`, `R/design_paired.R:33`, `R/design_repeated.R:830`).

---

### 2.2 Why `clr` is Refused Outside Lipidomics & Required Amendments

- **Current code & policy gates**:
  - `R/profile_metabolomics.R:6-8, 55-61, 404-409`: `triomics_metabolomics_supported_methods()` contains only `c("identity", "none", "prevalence", "log2", "pqn", "training_median")`. `triomics_metabolomics_lane_decision` (`55-61`) explicitly classifies `"clr"` with `"median_shift"`, `"vsn"`, `"minprob"`, `"qrilc"`, etc. as `list(status = "unavailable", reason = "not_metabolomic_policy")`, and `triomics_metabolomics_transform` (`404-409`) allows only `"none"` or `"log2"`, calling `triomics_metabolomics_refuse_operation` (`A_CONFIG_METHOD`, `69-85`).
  - `R/profile_proteomics.R:5-7, 54-56, 576-582`: `triomics_proteomics_supported_methods()` contains only `c("identity", "none", "prevalence", "log2", "median_shift", "training_median")`. `triomics_proteomics_lane_decision` (`54-56`) explicitly places `"clr"` in `c("knn", "rf", "pqn", "clr", "class_sum", "sample_amount", "internal_standard")` returning `list(status = "unavailable", reason = "not_proteomic_policy")`, and `triomics_proteomics_transform` (`576-582`) permits only `"none"` or `"log2"`.
  - `R/preparation.R:212-222`: `triomics_shared_transform` only implements `"none"` and `"log2"` (aborting `A_CONFIG_METHOD` on `"clr"`).
  - **Contract vs. implementation alignment**: `discovery/spec-v2/schemas/config.schema.json:300-345` (and `inst/schema/config.schema.json`) already permit `"clr"` globally in `$defs/transform` (`method`, `zero_policy`, `zero_value`, `reference_set`, `log_base`), and `discovery/spec-v2/methods.json:25-35` registers `"clr"` (`stage: "transform"`, `mode_support: "fit_apply"`). However, `discovery/spec-v2/A_INGEST_PROFILES.md:59-89` scopes `mol%/CLR` solely under `Lipid policy` (`81`) while fixing `Proteomic policy` (`69-71`) and `Metabolomic policy` (`72-74`) without `clr`, and `methods.json:3, 141` carries `"registry_status": "specified_not_runtime_qualified"` requiring explicit supported-context alignment and fixed wrapper binding.
- **Required `spec-v2`, registry, and code amendments**:
  1. **To share fold-safe `clr` across profiles**:
     - Amend `discovery/spec-v2/A_INGEST_PROFILES.md` §4 (`59-89`) to promote `clr` into `All profiles` (or explicitly authorize it for metabolomics/proteomics with explicit scale-conflict rules: incompatible with prior `log2`, coupled `vsn`, or subsequent log-offset `median_shift`, and clarifying `PQN` quotient vs `CLR` closure compositionality).
     - Update `discovery/spec-v2/methods.json:25-35` to declare `zero_value` and `reference_features` semantics explicitly and list approved `contexts` once runtime-qualified (matching `R/profile_proteomics.R:31-44` qualification conventions).
     - Move `triomics_lipid_clr_scale`/`triomics_lipid_clr_values`/state logic into shared `R/preparation.R` (`triomics_shared_transform`), standardize `learned_parameters$clr` (preserving backward-compatible `lipid_clr` alias if required by existing fixtures), remove `"clr"` from `not_metabolomic_policy` (`R/profile_metabolomics.R:56`) and `not_proteomic_policy` (`R/profile_proteomics.R:54`), and validate `operation` cross-stage constraints (e.g., disallowing `clr` + `median_shift` unless median-centering of CLR ratios is explicitly defined in `triomics_freeze_operations`, `R/preparation.R:326-359`).
  2. **To add non-inferential Stage A pre-model QC checks (sample PCA/Mahalanobis leverage, run/ID-order missingness drift, putative exogenous/contaminant flags)**:
     - **Current state**: Only manual pre-declared `rowData(se)$declared_exclusion %in% c("contaminant", "qc_failure", "")` filtering exists (`R/profile_metabolomics.R:224-236`; `A_INGEST_PROFILES.md:44` expressly states *"Do not infer exclusions from feature identifiers"*). No Stage A PCA, Mahalanobis distance/leverage, run-order drift, or automated exogenous flagging exists, and `R/report.R:2142` explicitly notes *"Additional QC diagnostics are unavailable without a versioned QC export."*
     - **Required amendments**:
       - `A_INGEST_PROFILES.md` §1/§3/§4/§6 & `B_STATISTICS_CLINICAL.md:101-103`: Define Stage A QC outputs as strictly **descriptive/non-inferential** (never automatically dropping samples/features, imputing, or selecting normalization methods from QC plots — per `A_INGEST_PROFILES.md:62-63`). Specify fold-safe `fit`/`apply` boundaries if PCA/Mahalanobis leverage projections are computed across train/apply splits (fitting PCA center/loadings/covariance strictly on `training_unit_ids` without outcome labels).
       - `config.schema.json` (`$defs/metadata` & `$defs/block`): `R/ingest.R:37` forbids inferring group/visit/order from ID patterns and `R/ingest.R:500-505` rejects undeclared `metadata` columns (`A_SOURCE_ROLE`). Thus `column_types` in `config.schema.json` must declare explicit acquisition/injection run-order and batch/blank metadata roles, and `$defs/feature_metadata` / contaminant rules must specify how putative exogenous flags remain advisory (`qc_advisory`) rather than silently mutating the `prevalence`-filtered feature universe unless explicitly declared in `declared_exclusion`.
       - `R/export_a.R` + `methods.json`: Emit a versioned, enveloped Stage A QC artifact (carrying block-level aggregate counts/scores/leverage flags without raw participant identifiers or private sample cells so audience-restricted Stage D reporting at `R/report.R:2142` can ingest it safely).

---

## RQ3: Stage D Payload Bloat & Directional / Correlation-Aware Enrichment

### 3.1 Exact Line-Level Cause of $O(N_{\text{nominated}} \times P_{\text{features}})$ Duplication & Consumer Audit

- **Exact line-level mechanism in `R/annotation_router.R`**:
  1. `triomics_d_find_b_claim` (`R/annotation_router.R:68-74`) calls `triomics_d_resolve_primary_nomination(bundle$b$block_results, bundle$b$family_ledger, nomination, bundle$analysis_id)` (`R/evidence_bundle.R:1400-1467`). Even though `triomics_d_resolve_primary_nomination` returns `list(claim = claim, family_record = family_records[[1L]], row = row)` (`1466`) containing the single nominated feature's `row`, `triomics_d_find_b_claim` returns `tested_rows = resolved$claim$rows` (`72`) — the **entire array of all $P_{\text{features}}$ tested rows** in that claim.
  2. `triomics_d_nomination_evidence` (`R/annotation_router.R:80-102`), when `nomination$source_branch == "primary_statistics"` (`91-96`), copies `selection$tested_rows <- tested$tested_rows` (`93`) into **each** nomination's `evidence` object.
  3. `triomics_d_route_evidence` (`R/annotation_router.R:104-185`) loops over every enabled route and every compatible nomination (`133-157`), storing that full `evidence` payload inside `routes[[route_name]]$nominations[[k]]` (`145-155`), **while also retaining** `inherited_evidence$b = evidence_bundle$b` (with full `block_results`), `inherited_evidence$tested_claims`, and `inherited_evidence$measured_rows` (`175-184`). This writes $O(N_{\text{nominated}} \times P_{\text{features}})$ duplicated row objects into `annotation_routing_result` (`evidence-routing.json`, `R/annotation_router.R:951`).
- **Consumer audit across Stage D**:
  - `R/annotation_apply.R:145-182` (`triomics_d_measured_rows`, called at `1061` for `gene_reaction`/`lipid_ontology`): reads ONLY `nomination$feature_key`, `nomination$nomination_id`, `nomination$source_branch`, and `routed$inherited_evidence$feature_registry`. **Does not read `evidence$tested_rows`.**
  - `R/enrichment_ora.R:193-336` (`triomics_ora_resolve_claim`, called via `triomics_d_ora_run_claim` at `R/annotation_apply.R:796`): reads directly from `evidence_bundle$b$block_results$blocks[[block_id]]` + `claim_id`, `evidence_bundle$b$family_ledger`, `c$candidate_nominations`, and `feature_registry`. **Does not read `evidence$tested_rows`.**
  - `R/target_assessment.R:93-269` (`triomics_target_resolve_observations`): reads `evidence$tested_results` (derived from `triomics_d_tested_rows(claims, feature_registry)` at `R/evidence_bundle.R:1333-1355, 1653`), `evidence$nominations`, `evidence$feature_registry`, and `evidence$c$integration_evidence`. **Does not read `evidence$tested_rows`.**
  - `R/report.R:795-935, 1404-1465` & `R/report_targets.R`: `triomics_report_rows` reads `loaded$payloads$b` (`B/block-results.json`), `triomics_report_route_rows` reads `d$routes[[name]]$nominations` solely for `length(nominations)` (`1417`), and `R/report_targets.R` reads target observations (`claim_id`, etc.) from `d$target_investigation`. **Neither reads `evidence$tested_rows`.**
  - `R/annotation_router.R:653-664` (`triomics_d_validate_generation`): checks `names(payload$routes)` and `C-07`/`C-09` fields, **not `evidence$tested_rows`.**
  - **Only active consumer in repo**: `tests/testthat/test-D-T01.R:445`, which explicitly asserts `testthat::expect_length(routed$routes$gene_reaction$nominations[[1]]$evidence$tested_rows, 2L)`.

---

### 3.2 Filesystem Inventory (`._*` / `.DS_Store`), Dirty Git Status, and Space-Encoded `--file=` (`~+~`)

- **macOS AppleDouble (`._*`) & `.DS_Store` breakages in `list.files(..., all.files = TRUE)`**:
  - `R/annotation_router.R:367-395, 594-599`: `triomics_d_generation_inventory` uses `list.files(directory, all.files = TRUE, no.. = TRUE, full.names = TRUE)` (`375`). `triomics_d_validate_generation` (`594-599`) checks `!identical(inventory$files, expected_files)` where `expected_files` is strictly `c("evidence-routing.envelope.json", "evidence-routing.json", "generation-manifest.json")`. Any `._*` or `.DS_Store` inside `D/generations/<id>` causes immediate abort `D_PROVENANCE_INVALID` (*"The D generation contains an undisclosed file or directory."*).
  - `R/report.R:2573-2578`: `final_inventory <- sort(list.files(staging, all.files = TRUE, no.. = TRUE))` enforces exact equality with `c(output_names, "report_manifest.json", "report_manifest.envelope.json")`; any `.DS_Store` or `._*` in staging aborts `D_REPORT_RENDER_UNSAFE` (*"The report staging directory contains an unregistered output asset."*).
  - Other vulnerable `all.files = TRUE` call sites: `R/clinical_native_handoff.R:306, 315` (`request_dir` strict check `!files %in% c("request-01.json", "request-01.envelope.json")` -> `B_SCORE_REQUEST_AMBIGUOUS`), `R/clinical_native_handoff.R:1857`, `R/cli.R:1925, 2188` (nonempty directory gates triggering `A_ARTIFACT_IMMUTABLE` / `C_EXPORT_ENDPOINT_CONFLICT`), and `R/export_c.R:1762`. (By contrast, `R/cli.R:1482, 2084` use `all.files = FALSE` with filename `pattern`.)
- **Dirty Git Status Gate (`R/provenance_contract.R:37-46`)**:
  - `triomics_source_git_revision` runs `git status --porcelain --untracked-files=all` (`37`) and returns `"unavailable"` whenever `length(status) != 0L` (`38-39`). Any untracked `._*` / `.DS_Store` files on an external volume cause `triomics_source_revision()` to return `"unavailable"` unless excluded/cleaned, propagating `"unavailable"`/`"not-recorded"` into envelopes and report manifests (`R/report.R:2326-2330`).
- **Space-Encoded `--file=` (`~+~`) (`inst/exec/triomics:3-5`, `R/provenance_contract.R:93-108`)**:
  - Both `inst/exec/triomics:3-5` and `R/provenance_contract.R:93-98` extract `sub("^--file=", "", script_arg[[1L]])` and immediately call `normalizePath(..., winslash = "/", mustWork = TRUE)` **without decoding `~+~` back to spaces** (`gsub("~+~", " ", ..., fixed = TRUE)`).
  - `Rscript` replaces spaces in the `--file=` token with `~+~` when invoking scripts on space-containing paths (such as `/path/to/repo with spaces`), documented in `docs/implementation/execution-ledger.json:3214` and explicitly worked around in `inst/qualification/run-c07-qualification.R:793, 4823`. Both `inst/exec/triomics` (error on startup `mustWork = TRUE`) and `triomics_source_identity_context` (`R/provenance_contract.R:97`, silently falling back to `NULL` -> `"unavailable"`) fail when invoked via an unescaped space-containing `--file=` path.

---

### 3.3 Directional ORA & Correlation-Aware Enrichment (`D_ANNOTATION_TARGET_REPORT.md` §3, `limma` `3.68.5`)

- **Current Stage D ORA contract (`D_ANNOTATION_TARGET_REPORT.md:37-60`, `R/enrichment_ora.R`, `R/enrichment_family.R`)**:
  - Strictly one-sided hypergeometric upper-tail test `stats::phyper(k - 1, K, N - K, n, lower.tail = FALSE)` (`R/enrichment_ora.R:1-9`) over measured unique entities resolved via `triomics_ora_unique_entities` (`93-191`), adjusted by `stats::p.adjust(..., method = "BH")` across `estimable` sets inside `triomics_ora_family` (`R/enrichment_family.R:40-44`).
  - Requires `inventory$status %in% c("full_unselected", "prespecified_panel")` (`R/enrichment_ora.R:57`), `mapping$status == "compatible"`, `claim = "not_pathway_activation"`, and forbids using the nominated list as its own background (`R/enrichment_family.R:22-24`).
- **Requirements for Directional ORA (`up` / `down` / `unsigned`)**:
  - Current `triomics_d_ora_run_claim` (`R/annotation_apply.R:841-868`) partitions `resolved$nomination_feature_keys` as a single unsigned set regardless of effect sign.
  - To support `up` and `down` ORA validly: (1) nominations must come from a signed scalar `claim_type` with compatible directional `effect_unit` (refusing unsigned multi-contrast `joint_contrast` claims or unsigned `C` loading magnitudes unless direction-qualified); (2) splitting `selected_ids` into `effect > 0` (`up`) and `effect < 0` (`down`) against the same measured universe $N$ changes the tested family (running both `up` and `down` doubles the hypothesis count in BH unless declared as separate families, and requires deterministic resolution when multiple features map to one entity with discordant signs — e.g., excluding discordant many-to-one features just as `triomics_ora_unique_entities:171` tracks duplicate entity features).
- **Installed `limma` `3.68.5` Signatures & Statistical Integration Requirements**:
  1. **`limma::cameraPR.default`** (verified via `Rscript --vanilla`):
     - Signature: `cameraPR.default(statistic, index, use.ranks = FALSE, inter.gene.cor = 0.01, sort = TRUE, directional = TRUE, ...)`
     - **Inputs & constraints**:
       - `statistic`: named numeric vector of length `G >= 3`; **`NA` values abort** (`stop("NA values for statistic not allowed")`). Stage B already exports `statistic` with `statistic_name = "moderated_t"` (`R/statistics_limma.R:148-149`) for estimated features, **except** failed/non-estimable rows have `NULL`/`NA` (`R/statistics_limma.R:139, 156`), and multiple measured features mapping to one target entity (`mapping_counts$duplicate_entity_feature_count`) require an explicit aggregation rule before forming a unique-entity vector.
       - `inter.gene.cor`: **cannot estimate correlation (`NA` aborts `"NA inter.gene.cor not allowed"`)**; must be a scalar or length-`nsets` numeric value strictly in `(-1, 1)` (default preset `0.01`). (Only `camera(y, ...)` with full assay matrix `y` + `design` can set `inter.gene.cor = NA` via `interGeneCorrelation`.)
       - `directional = FALSE` vs `TRUE`: When `directional = FALSE`, `cameraPR.default` converts `statistic <- abs(statistic)` (with warning if `< 0`), **forces `use.ranks <- TRUE`** (with warning), uses `rankSumTestWithCorrelation(..., df = Inf)`, and returns one-sided `PValue = Up`. When `directional = TRUE`, it computes either `rankSumTestWithCorrelation` (`use.ranks = TRUE`, `df = Inf`) or two-sample $t$ on `G - 2` df with `vif = 1 + (m - 1) * inter.gene.cor[i]` (`use.ranks = FALSE`), returning `Direction` (`"Up"`/`"Down"`), two-sided `PValue = 2 * pmin(Down, Up)`, and BH `FDR` (when `nsets > 1`). Note `sort = FALSE` is needed to preserve fixed set-family ordering alongside non-estimable sets.
  2. **`limma::fry.default`** (verified via `Rscript --vanilla`):
     - Signature: `fry.default(y, index = NULL, design = NULL, contrast = ncol(design), geneid = NULL, gene.weights = NULL, standardize = "posterior.sd", sort = "directional", ...)`
     - **Inputs & constraints**:
       - Self-contained rotation test approximating infinite-rotation `mroast(set.statistic = "mean")`. Outputs `NGenes`, `Direction` (`"Up"`/`"Down"`), `PValue`, `FDR`, `PValue.Mixed`, `FDR.Mixed`; supports set-specific directional signs via `data.frame` entries in `index` or `gene.weights`.
       - Requires numeric matrix `y` (`?fry`: **`NA` or infinite values are NOT allowed**; full feature universe required if `var.prior`/`df.prior` are `NULL`), `design` matrix, `contrast` (column index, name, or contrast weight vector), plus optional `array.weights`, `weights`, `block`, `correlation`, `trend.var`, `robust`, `winsor.tail.p` forwarded via `...` to `.lmEffects` / `fitFDist`.
       - **Architectural boundary in Stage B -> D**: Stage B currently exports `block-results.json`, `family-ledger.json`, `candidate-nominations.json`, and (conditionally for Stage C only) `stage-c-matrix-values.rds` (`R/export_b.R:2841-2915`, `R/results_b.R:505-565`). It does **not** export `design`, `contrast`, residual effects `.lmEffects`, or imputed/complete-case `y` matrices to Stage D, and `D_ANNOTATION_TARGET_REPORT.md:8-10, 54-56` prohibits D from refitting upstream models. Consequently, `cameraPR` (with an explicit policy for `failed`/`NA` statistics, duplicate mappings, and preset `inter.gene.cor`) can execute on Stage B's exported `statistic` vector after D contract/protocol amendment, whereas `fry` (or `camera` with empirical `inter.gene.cor = NA`) must either execute inside Stage B where `(y, design, contrast, weights, correlation)` live or receive a new versioned, non-NA Stage B linear-model/effects handoff artifact.

---

## RQ4: Offline Self-Contained Visualization & Quarto/Pandoc Report Scaling

### 4.1 Exact Line-Level Cause of the Quarto/Pandoc Hang vs. `post_quarto_fixed_marker_splice_v1`

- **How `triomics_report_html_table` + `triomics.qmd` stalls Pandoc (`R/report.R:2057-2175, 2401, 2434-2448`, `inst/report/triomics.qmd:1-16`)**:
  - `triomics_report_html_table` (`R/report.R:2057-2077`) escapes every cell via `triomics_report_html_escape`, builds `<tr><td>...</td></tr>` strings, and joins the entire `<tbody>` with **`paste(rows, collapse = "")`** (`2076`) — placing every row and cell on **one single unbroken line** of raw HTML (`result_columns` at `R/report.R:2102-2115` has `52` columns; at `3,000` rows as tested in `tests/testthat/test-exported-feature-pca.R:190`, that is ~156,000 `<td>` tags on one line).
  - `triomics_report_render_content` (`R/report.R:2079-2175`) embeds all summary tables plus the full `data$block_results` table (`2146`) into one `content` string (`2401`).
  - `inst/report/triomics.qmd:3-14` configures `minimal: true`, `embed-resources: true`, `html-math-method: plain`, `execute: enabled: false`, and embeds **`{{< include report-content.html >}}`** (an un-fenced Markdown include shortcode, rather than a raw block or post-render placeholder).
  - `render_report` (`R/report.R:2443-2448`) invokes `quarto render triomics.qmd --to html --output report.html` (`quarto 1.11.9` / bundled `pandoc 3.10`). On standard runs, Quarto expands `{{< include report-content.html >}}` before Pandoc runs, forcing Pandoc's Markdown+HTML reader, AST builder, Lua filters, and `embed-resources` HTML processor to parse and traverse the massive single-line `<table>` DOM.
- **The existing exploratory workaround (`R/report.R:2354-2371, 2423-2463`, commit `8a3f361`, `docs/implementation/reviews/2026-11-23-exported-feature-pca.md:11-13`)**:
  - When `exploratory_export <- nzchar(data$exploratory_scope_notice)` is `TRUE` (`R/report.R:2423`), `render_report`:
    1. Sets `render_identity$rendering$report_content_insertion <- "post_quarto_fixed_marker_splice_v1"` (`2425`).
    2. Writes only the 58-byte HTML comment `<!-- TRIOMICS_EXPLORATORY_REPORT_CONTENT_7E3A5D92B4C1 -->` (`triomics_report_exploratory_content_marker()`, `2354-2356`) into `report-content.html` (`2434-2435`).
    3. Runs `quarto render` on the tiny template (`2443-2448`).
    4. Reads `report.html` and splices the full escaped `content` literally at the unique marker via `triomics_report_splice_exploratory_content` (`2358-2371, 2460-2463`), then runs `triomics_report_external_reference(html)` (`2464-2467`).
  - **Remaining gap**: Because `exploratory_export` is gated strictly on `nzchar(data$exploratory_scope_notice)` (`2423`), **non-exploratory multi-thousand-feature reports still route the entire `content` HTML string through `report-content.html` -> Quarto/Pandoc**, and `targets-content.html` / `clinical-content.html` (`2436-2439`, `inst/report/triomics.qmd:15-16`) always pass through `{{< include >}}`.

---

### 4.2 Security, Privacy, Offline Self-Containedness, Companion Files & Plot Rules

- **Path safety & template sanitization (`R/report_security.R:7-33`, `R/report.R:2187-2217`, `inst/report/triomics.qmd:1-12`)**:
  - `triomics_report_safe_child` (`R/report_security.R:7-33`) rejects absolute/drive/UNC paths, `.`/`..` traversal, symlinks, and root escapes (`D_REPORT_PATH_UNSAFE`).
  - `triomics_report_stage_section_template` (`R/report.R:2187-2217`) rejects executable chunk openers (`(?m)^\s*```\s*\{`), `<script`, `<iframe`, `<object`, `<embed`, and `javascript:` (`D_REPORT_TEMPLATE_UNSAFE`), and enforces exact `{{< include <section>-content.html >}}`. `triomics.qmd` sets `execute: enabled: false`.
- **Privacy, PII/path redaction, and injection escaping (`R/report_security.R:35-95`, `R/report.R:30-44, 1123-1152, 2140-2142, 2162`, `R/report_clinical.R:1117-1122`, `D_ANNOTATION_TARGET_REPORT.md:167-171`)**:
  - `triomics_report_clean_text` & `triomics_report_contains_private_text` (`R/report_security.R:35-79`) strip control characters and redact `file://`, Windows/UNC/POSIX paths (`[redacted local path]`) and password/secret/token/bearer strings (`[redacted credential]`).
  - `triomics_report_html_escape` (`81-88`) escapes `& < > " '`; `triomics_report_tsv_text` (`90-95`) prepends `'` before leading `[=+@-]` to block spreadsheet formula injection.
  - `R/report.R:37-44` & `R/report_clinical.R:1117-1122` abort `D_REPORT_DISCLOSURE_UNQUALIFIED` whenever `audience == "approved_aggregate"` and `clinical$enabled == TRUE` (no institutional minimum-cell/complementary-suppression policy exists).
  - Direct identifiers, raw clinical rows, free-text answers, source assay cells, and sample/feature identifiers in source-flow/QC prose (`R/report.R:2140-2142, 2162`) are excluded. In exploratory exported-feature PCA scope (`R/report.R:1123-1152`), `p`, `q`, `statistic`, `statistic_name`, `ordinary_df`, and `effective_test_df` are nulled and `inferential_status` is set to `"withheld_exploratory_scope"`.
- **Offline / CDN Ban (`R/report_security.R:169-207`, `R/report.R:2464-2467`, `D_ANNOTATION_TARGET_REPORT.md:164-166`)**:
  - `triomics_report_external_reference(html)` (`R/report_security.R:181-207`) aborts `D_REPORT_RENDER_UNSAFE` if the final `report.html` contains any `<script|link|img|iframe|source|video|audio|object|embed|track|image|use|feimage>` attribute (`src|href|xlink:href|poster|data|srcset`) whose value does not start with `data:` (case-insensitive) or `#`; any CSS `@import` or `url(...)` not using `data:` or `#`; or any JS `fetch(`, `XMLHttpRequest`, `WebSocket(`, or `EventSource(`.
  - Because `embed-resources: true` runs inside Quarto (`triomics.qmd:6`) and `triomics_report_stage_section_template` forbids `<script>` in section templates while `final_inventory` checks staging outputs, offline interactive visualizations must be embedded inline in HTML (e.g., inline `<svg>` or `data:image/png;base64,...`, or vetted inline-only assets with zero external refs/network APIs).
- **Strict companion files (`R/report.R:2472-2578`)**:
  - `render_report` writes and hashes `output_names` (`report.html`, `report_data.json`, `results.tsv`, `clinical_results.tsv`, `integration_eligibility.tsv`, `integration_variance.tsv`, `enrichment.tsv`, `section_statuses.tsv`, `report_data.envelope.json`) plus `report_manifest.json` and `report_manifest.envelope.json`.
  - `final_inventory <- sort(list.files(staging, all.files = TRUE, no.. = TRUE))` (`2573-2578`) requires exact set identity against those 11 files (`D_REPORT_RENDER_UNSAFE` otherwise), so any companion plot file or sidecar asset would fail publication unless explicitly registered in `output_names` and `report_manifest.json`.
- **Visualization Unit & Lineage Rules (`D_ANNOTATION_TARGET_REPORT.md:173-178`, `R/report.R:1818-1912, 2142, 2147-2148`)**:
  - Spec §6 (`177-178`): *"Heatmaps/volcanoes/PCA/score plots/forest plots require correct units and lineage; a decorative figure cannot substitute for evidence."*
  - Currently, only `triomics_report_svg_panel` / `triomics_report_plots` (`R/report.R:1818-1912`) exists: it groups finite `results` by `effect_unit` into separate inline `<svg>` panels, plotting `effect` vs row index (`results.tsv` order) with error bars from source-reported `ordinary_se` or `moderated_se` explicitly labeled as **not** confidence intervals (`2147`).
  - Volcano, heatmap, PCA/score, and forest plots are not yet implemented: volcano/forest plots require `effect_unit`-stratified axes, declared multiplicity/inference lineage (e.g., suppressed in `exploratory_exported_features`), and matching statistic/SE/CI provenance (`B_STATISTICS_CLINICAL.md:54-62`); PCA/score plots must carry representation/preparation context, sample eligibility, and `claim_scope`/`source_selection_history`; and any QC heatmaps or diagnostic plots cannot bypass Stage A's absence of a versioned QC export (`R/report.R:2142`) or leak raw participant values (`D_ANNOTATION_TARGET_REPORT.md:167-171`).
