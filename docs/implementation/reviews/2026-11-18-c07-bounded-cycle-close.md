# C-07 bounded-cycle close — 18 November 2026

**Closed blocked; C-07 is not accepted and candidate product code is not integrated.** The authorized new cycle from `2a9c409` completed one initial attempt, two targeted repairs, Sol verification and one fresh Astra-low audit. Previous attempts remain preserved. Accepted Stage D, M1–M9 and G7–G9 are unchanged.

## Immutable result

Candidate: `0e617ae28a83c41a413d1e41f935b60390dd3b4f`. Archive SHA-256: `4cd04024e0b7c728afe90bab6c25c5d55c590fa75ae38bd480f7eca25192a2ad`. Runner SHA-256: `0e759adc6af9305ecf7df9b222adfa66d7ec00502a9a0f902a94f1e52cac8ef1`; tests: `cf615c1b1d315b841442cea471d5de188cd84240ed98296d6b49df292e8d9408`. Archive/source and all seven protected hashes were rechecked unchanged after review.

Only the runner `inst/qualification/run-c07-qualification.R` and `tests/testthat/test-RDY-002-c07-qualification.R` changed in the candidate. The integration branch receives this documentation/evidence receipt only. No dirty build-ignore, Git-ignore, renv, AppleDouble or unrelated file is staged.

## Verified software evidence

| Run | Tests | Pass | Fail | Error | Warn | Skip | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Luna final source | 34 | 542 | 0 | 0 | 0 | 0 | 0 |
| Sol independent immutable source | 34 | 542 | 0 | 0 | 0 | 0 | 0 |
| Sol first installed run — unqualified child library path | 34 | 534 | 8 | 0 | 0 | 0 | 1 |
| Sol installed, candidate library bound in parent and children | 34 | 542 | 0 | 0 | 0 | 0 | 0 |

Focused command in both modes: `testthat::test_dir(<archive>/tests/testthat, filter="^RDY-002-c07-qualification$", package="triomics", load_package=<source|installed>, reporter=<streaming reporter>, stop_on_failure=FALSE, stop_on_warning=FALSE)`, launched by `Rscript --vanilla` under a 600-second supervisor cap. Exact expanded argv, environments, streaming test names and namespace identities are retained locally and bound by the [evidence receipt](../evidence/2026-11-18-c07-bounded-cycle/receipt.json). No native scientific models were fit. Named testthat warnings: none.

The first installed run failed only `standalone worker CLI consumes only the persisted no-fit release handshake`. Its parent used candidate lib.loc but child R_LIBS_USER omitted that library. An independent environment probe resolves an older installed package under those paths; the original child's exact namespace was not captured and remains unknown. The corrected external launch prepended the isolated candidate library and passed unchanged tests. The failed run is preserved, not converted to a pass. The namespace diagnostic itself emitted a missing-source-stamp readLines warning; it is a parent probe warning, not a testthat warning.

`R CMD INSTALL` succeeded into the isolated library; it is not a package gate. **Clean-archive package check: not run; no Status: OK. Native qualification fits: 0.** The separate RDY-006 execution audit/command allowance remains unused, and its external supervisor draft still has its previously recorded static findings.

## Remaining blocker and reviews

Sol C07-R2-SOL-01 and [fresh Astra C07-ASTRA-FINAL-01](2026-11-18-c07-final-astra-audit.md) identify the same P2: during CLI error handling, constructing a diagnostic can throw while reading its logs, before the child-cleanup function is reached. The surrounding try hides that secondary error. A retained directory alone is not proof that the owned process stopped.

Sol reproduced this on the immutable candidate with the actual no-fit ready/release path. After exact-identity suspension of the owned child, a post-release exception plus injected diagnostic-read failure left the child alive/exact, called product cleanup zero times and wrote no diagnostic. Sol then cleaned up that exact child; read-back verified its identity absent and private group empty. The witness command's exit0 proves reproduction, not product correctness. An earlier witness with an invalid ps_handle time argument is retained as a driver failure; its literal suspension-basis text is corrected in the local addendum. Only v2 is the controlled proof.

Astra verdict: **audit_pass no**. No additional independently substantiated blocker. Requested gpt-6-astra/low was dispatched; effective runtime settings are not exposed. Astra neither edits nor accepts the milestone. Sol keeps C-07 unaccepted. All run-owned agents are terminal; all owned harnesses and the controlled witness have stopped. No polling or automatic relaunch remains.

## Preserved decisions and next transition

- Ruling: reuse the stable worker-ready identity before direct CLI release, retaining original PID/creation/private-group and exact argv. This prevents premature exec identity binding; if wrong it costs startup refusals or extra helper complexity, not permission to weaken identity checks.
- Ruling: correct the independent installed-check library path without editing product code or erasing the first result. This establishes agreement only for the corrected launch; historical child identity remains unknown.
- Ruling: an ordinary GREEN suite does not close the reproduced all-path defect. The repair cap is exhausted; no repair3, integration or scientific/package execution is allowed. This delays C-07 qualification while preserving the accepted core.

The next work requires a newly authorized bounded cycle from `0e617ae`, limited to making cleanup independent of diagnostic construction failure and adding its failing behavioral test, then the required independent checks and fresh audit. Do not redo accepted Stage D or reset this cycle's attempts. After the safety gate passes, the separately reviewed package execution and frozen four-scenario scientific qualification still remain; successful software checks alone do not qualify the methods.

Literal resume: **Authorize a new bounded C-07 cycle from `0e617ae` for C07-ASTRA-FINAL-01/C07-R2-SOL-01. Preserve all prior attempts; use a fresh Luna, independent Sol verification and fresh Astra review. Do not restart the closed worker or redo accepted Stage D. No native scientific or package run before its applicable prerequisites pass.**

No private study data, GitHub push, AIU run or Notion publication occurred.
