# CR-v2.1 — Real-Cohort Intake Onboarding, Shared CLR/QC, Stage-D Compaction & Directional Enrichment, STRING v12.5 API PPI & Publication Figure Suite

Status: approved by Omar (Round 1–3 Wayfinder/Grilling, 2026-11-25) for `triomics v0.2` implementation planning  
Base commit: `6eda1411ed7f514e89e9a89c1dd093f8e41f49a4` (`spec/harden-v2-20260920`)  
Related ADRs: `docs/adr/0001-analysis-context-and-shared-contracts.md`, `docs/adr/0002-spec-v2-hardening.md`, `docs/adr/0003-stage-handoff-provenance-and-generation-publication.md`

---

## 1. Purpose and Scope

This change record authorizes five coordinated architecture and contract extensions for `triomics v0.2` motivated by end-to-end real-cohort stress testing while keeping all pinned `FILE_MANIFEST.json` historical delivery files (`AGENTS.md`, `CLAUDE.md`, `discovery/spec-v2/*`) untouched:

1. **Host Portability & Package Contract (`Cand. 5`):** Decodes `Rscript` `~+~` space-encoded paths, excludes OS metadata sidecars (`^\._`, `^\.DS_Store$`) from directory inventories and git cleanliness checks, lowers the R version floor to `R (>= 4.3.0)`, and adds approved optional/plotting packages (`ggplot2`, `patchwork`, `ggrepel`, `igraph`, `graphlayouts`, `scales`, `readxl` — explicitly excluding `ggraph`, `tidygraph`, and `viridis`).
2. **Workbook Onboarding Adapter & `cell_mask` CLI Wiring (`Cand. 2`):** Adds a dedicated `triomics --stage onboard` frontend emitting a verified **Study Onboarding Bundle** (`canonical TSVs`, `sample_map`, 16-column `dictionary`, `cell_mask`, `mode = "external"` `conversion_manifest` with formula-cache checking, and preflight PII/censored/placeholder summary), and exposes optional `cell_mask` inputs in runtime `inst/schema/config.schema.json`, `R/ingest.R`, and `R/export_a.R`.
3. **Shared Stage-A Compositional `clr` & Advisory Pre-Model QC (`Cand. 3`):** Promotes fold-safe compositional `clr` (`clr_log2`, `clr_ln`) across `proteomics`, `lipidomics`, and `metabolomics` in `R/preparation.R` and updates runtime `methods.json` / `config.schema.json` to authorize `zero_policy` in `{"error", "declared_replacement", "training_half_min"}` (where `training_half_min` fits `0.5 * min` positive observed strictly on `training_unit_ids` and freezes it in `fitted_state`). Adds an enveloped, strictly outcome-blind `A/qc-summary.json` artifact capturing per-block PCA (`PC1–PC3`) sample leverage flags (`p < 0.001`), declared run-order/batch missingness drift, and advisory exogenous feature flags.
4. **Stage-D Payload Compaction, Directional Enrichment (`ORA` + `cameraPR`) & Live STRING v12.5 PPI API (`Cand. 4`):**
   - Replaces per-nomination $P$-row `tested_rows` duplication in `triomics_d_nomination_evidence()` (`R/annotation_router.R`) with the nomination's single `tested_row` + `claim_ref` (`block_id`, `claim_id`, `n_tested`), preserving full `block_results` once in `inherited_evidence$b` and updating `tests/testthat/test-D-T01.R`.
   - Evaluates signed `up` (`effect > 0`), `down` (`effect < 0`), and `unsigned` hypergeometric ORA (`enrichment_ora.R`, `annotation_apply.R`) for signed scalar Stage-B contrasts with separate per-direction BH adjustment and discordant multi-feature-to-entity sign exclusion accounting (`discordant_entity_count`).
   - Adds Stage-D `limma::cameraPR` (`directional = TRUE`, configurable `inter_gene_cor` defaulting to `0.01`, resolving duplicate-entity features by max `|statistic|` and accounting for excluded `NA` rows) on Stage-B's exported `moderated_t` statistics. Leaves full-matrix `limma::fry` out of scope for `v0.2`.
   - Adds a live **STRING v12.5 HTTPS API** adapter (`https://version-12-5.string-db.org/api/tsv/network` with fallback to `https://string-db.org/api/tsv/network`, `required_score = 700` i.e. score `>= 0.7`, injectable client for tests), sending **only** public protein/gene IDs + `taxon_id` + `caller_identity` (`AGENTS.md` Rule 9 compliant — zero sample IDs, clinical data, fold-changes, or p-values) and caching + SHA-256-binding retrieved edges inside the Stage-D `Output Generation` with graceful `unavailable` fallback when offline.
5. **Post-Quarto Scientist Synthesis View, Publication Figure Suite & Audit Appendix (`Cand. 1`):**
   - Applies `post_quarto_fixed_marker_splice_v1` to all `report`, `clinical`, and `targets` content slots (`R/report.R`, `inst/report/triomics.qmd`) so Pandoc never parses multi-megabyte HTML tables.
   - Caps inline HTML feature tables at top 50 rows per block/claim, placing complete rows in `results.tsv` / `enrichment.tsv` and cryptographic `Provenance Frame` digests inside a collapsible `<details>` **Audit Appendix**.
   - Renders **7 multi-panel figures** via `ggplot2` (`4.0.3`) + `patchwork` (`1.3.2`, `A/B/C` tags) + `ggrepel` (`0.9.8`) + `scales` (`1.4.0`) + `igraph` (`2.3.4`) + `graphlayouts` (`1.2.5`) as vector PDFs + 300 dpi PNGs under `report/figures/`, base64-embeds PNGs (`data:image/png;base64,...`) in `report.html`, computes EnrichmentMap pathway-overlap networks and `geom_curve` curved-arrow fatty-acid/lipid networks purely in R, and compiles `report/figures-compendium.tex` -> `report/figures-compendium.pdf` via `pdflatex` (when available), registering all outputs in `report_manifest.json` while strictly passing `triomics_report_external_reference()`.

---

## 2. Preserved Scientific & Security Guarantees

- Stage A transformations (`clr`, filtering, PCA leverage parameters) fit strictly on `training_unit_ids` without outcome labels.
- No clinical participant identifiers, sample cells, or private metadata leave the local host (`STRING` requests contain only public protein/gene identifiers and taxon IDs).
- Exploratory unknown-selection runs retain `inferential_status = "withheld_exploratory_scope"` with inferential axes/p-values suppressed in tables and volcano plots.
- `approved_aggregate` disclosure restrictions (`D_REPORT_DISCLOSURE_UNQUALIFIED`), `D_ORA_BACKGROUND_INVALID` measured-universe guarantees, and `Process-Failure Atomicity` generation publication remain unchanged.

---

## 3. Acceptance & Compatibility Notes

- Legacy v1/synthetic fixtures that assert `length(nominations[[i]]$evidence$tested_rows)` (`test-D-T01.R`) are updated cleanly to inspect `tested_row` + `claim_ref` + `inherited_evidence$b`.
- Existing Stage-B, Stage-C (DIABLO, `block.spls`, MOFA2), and Stage-D target-assessment acceptance invariants remain intact and verified through top-level end-to-end `triomics_main` and `triomics --stage onboard` suites.
