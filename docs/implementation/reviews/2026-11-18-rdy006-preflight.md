# RDY-006 package preflight

Sol withheld the single native package-check reservation. On this host, a detached child survived after its launching process exited and its original group had zero members. Sol replayed the counterexample independently with the same runner bytes on `87ae7a2`. Both witnesses stopped the exact owned process and verified that an unrelated process with the same arguments survived. A clean outer group cannot certify cleanup of the entire package run. This finding concerns the external supervisor. The prior C-07 runner verification and accepted Stage D retain their recorded scope.

## Packaged test repair

The archived source and earlier installed-mode suite had access to source-tree documents. In the packaged-test directory, the standalone C-07 plan test failed before reaching its volume check. The build excludes `docs/`. On `31dfa02`, the independently replayed test passed two assertions and failed one with a missing protocol. The test now obtains both frozen documents from the public project root already supplied for D-T09. A source checkout remains a supported fallback. The runner continues to verify the protocol hashes. An invalid supplied root fails explicitly.

Sol integrated the one-file test repair at `87ae7a2cdfdf9e835e56eac164bdddf715b48d8c`, archive SHA-256 `284976dd4dc8f910fecd44552d3bf6d2aaef63fcd114a7744cc9ed6001de8002`. Source code, scientific protocols and numerical criteria are byte-identical to `31dfa02`. The complete test file ran from the archive and its installed package. The separate installed-layout reproduction exercised the actual named test against an external protocol authority and passed three assertions. This reproduction used an isolated test directory. A built tarball has yet to be tested on this commit.

| Gate on corrected archive | Tests | Passed | Failures | Errors | Warnings | Skips |
|---|---:|---:|---:|---:|---:|---:|
| Archived source | 40 | 606 | 0 | 0 | 0 | 0 |
| Installed package | 40 | 606 | 0 | 0 | 0 | 0 |

Fresh Astra approved integrating the test-only change. It verified the source fallback, explicit missing-file refusal, unchanged protocol bytes and unchanged CLI assertions. The separate RDY-006 execution audit remains pending.

## External supervision

The macOS witness launched two self-expiring dummy processes with the same arguments. A nested launcher started its child in a separate process group, then exited. The operating system reparented the child. The child's environment did not expose the proposed run marker. The harness could identify it through a deliberate identity handoff. The current package has no equivalent record covering every detached launch. Hashes for both observations are in the [receipt](../evidence/2026-11-18-rdy006-preflight/receipt.json).

The external prototype passed eight of ten harmless scenarios on its final run. These included a paused controller with failed log capture, a failed deadline guard, a stalled capture helper and a coordinator exception. Seven deliberately inconsistent cleanup records were rejected. The partial-log timeout and controller-loss fixtures missed their command-start wait, so their intended faults were untested on the final prototype. The final suite exited 1. Subsequent inspection found all 63 saved identity records absent and all 36 observed groups empty. This is a partial preflight. A positive result for an earlier draft does not close either case.

The archive inventory matched all 1,290 expanded files on `31dfa02` and all 1,292 files on the corrected candidate. Each projects 57 files under `tests/`, including 55 test files, the helper and the entry script. Static review found no new fitting or enrichment entry from the C-07 tests. The configured R, MOFA and Quarto versions matched the local M9 runtime. Python NumPy uses Accelerate. The runtime check observed all six thread settings in the parent environment, but Python's pool inspector returned no entries and Accelerate reported automatic threading. Effective single-thread behavior across applicable children remains unverified.

## Resume

Define and audit a way to account for every package-owned detached process, including children launched by dependencies. One candidate is a durable registration check before a detached worker may start its own work. Prove that an unregistered child cannot escape and that cancellation blocks new registrations. Repeat the harmless timeout, parent-loss and unrelated-process checks against the complete boundary. Verify effective runtime thread limits and complete the independent execution audit before reserving the single package check. Zero package attempts, qualification fits or private study runs occurred in this cycle.
