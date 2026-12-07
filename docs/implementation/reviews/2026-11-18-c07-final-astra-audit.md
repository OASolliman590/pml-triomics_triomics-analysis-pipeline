# C07 final bounded-cycle independent audit

Date: 2026-11-18. audit_pass: **no**.
Product: `0e617ae28a83c41a413d1e41f935b60390dd3b4f`.
Requested reviewer: gpt-6-astra / low. Effective model and effort are not exposed to this reviewer; requested labels are not asserted as verified runtime settings.

## Scope and integrity

Read the exact final brief first, spec-v2 README authority, entire cycle diff and relevant final runner/test code, final repair brief, parent live-review rulings, Sol rereview/addendum, hash-bound verification records and controlled v2 witness. This was a read-only code/evidence audit: no test, model, native qualification, package command, process probe, implementation, commit, acceptance, ledger write or child agent. Only this report was written.

Verified subject SHA256 `f17b7b90ebd4625c08d99592b72c02c88943666f8a07950126c97962821b0dab`; every file digest listed in astra-subject.json matches. Expanded source files match the archive members without mismatches. Runner SHA256 `0e759adc6af9305ecf7df9b222adfa66d7ec00502a9a0f902a94f1e52cac8ef1` and test SHA256 `cf615c1b1d315b841442cea471d5de188cd84240ed98296d6b49df292e8d9408` match snapshot.json. The cycle diff contains the three preserved cycle commits and changes only the runner and its focused tests.

## Blocking finding

**C07-ASTRA-FINAL-01 / P2 — Diagnostic construction still prevents required exact-identity unwind cleanup.**

Source: `inst/qualification/run-c07-qualification.R:4110`, `4131`, `4247–4251`, `4261–4265`; equivalent handoff ordering at `4346–4350`.

After successful spawn/release, an exception invokes unwind_cleanup. Its initial diagnostic call precedes cleanup_bound_cli_child. The diagnostic record evaluates log_text, whose readLines is unguarded; the tryCatch protects only saving an already constructed record. A log-read exception therefore prevents the cleanup call. The surrounding on.exit try suppresses that secondary error. Setting preserve_root first preserves the directory but establishes neither a durable cleanup-unverified receipt nor an owned-process stop. This violates the existing final repair all-path requirement, not a new product or statistical requirement.

I independently inspected the v2 witness mechanism: it retains the original process handle, uses the actual ready/release path, confirms exact identity before suspending only that child, injects a post-release exception, and makes diagnostic log reading throw. The stored receipt reports product_cleanup_calls=0, child still alive with exact identity, and diagnostic_exists=false. Its subsequent original-helper parent cleanup reports verified_stopped=true, final PID absent and private group empty. This supports a concrete escaped-cleanup path, not merely a static possibility. Witness command exit 0 means reproduction succeeded; it does not mean the product passed. Holding the handle and suspending the no-fit child prevent incidental exit/GC from obscuring the ordering defect. This does not establish that a child leaked in either ordinary GREEN suite.

The first diagnostic witness is not equivalent proof: the addendum explicitly corrects its invalid suspension setup and unsuccessful immediate cleanup. Its later absence readback is separate. The v2 witness is the controlled evidence used for this finding.

No additional independently substantiated blocker was found in the reviewed changes. This is not certification of all possible process races.

## Other reviewed behavior

- Root exit and actual exit remain separate. Saved ready identity is bound to request argv/private ownership; an absent/exited root transitions to waiting for the observer, not a fabricated zero exit. Typed tree inspection preserves identities and timing before disposition. A disappearing descendant permits only one constrained reinspection with exact live root, independently absent subject and remaining deadline; changed/permission/unknown states refuse. Observer wait=TRUE exit evidence, identity/request bindings, payload hash and finished-tree checks remain prerequisites (`runner:827–868`, `1076–1104`, `1230–1340`, `1598–1840`, `2306` onward).
- The exit42 no-fit production witness checks complete payload alongside observed actual process exit42 and failed cell, with worker/observer/watchdog cleanup assertions. The returned-fit failure fixture deliberately exits its wrapper at process status0; its **actual1** refers to fit count, not process exit1. It correctly remains a failed payload/cell. Do not conflate these two evidence dimensions in summaries.
- Invocation without a returned fit remains unknown, while a bound returned-fit marker survives later extraction/score failure. Predictive evaluation without a returned inspected count remains unknown. Reservations stay charged; tests retain returned fit1/attempt1/nonrecovery1 and predictive reservation15, total16, without a ten-trial interval (`runner:879–915`, `3112–3339`, `3379–3424`; corresponding accounting/end-to-end tests).
- CLI stable-ready binding retains original PID/creation/private group, then requires current/ready executable and argv agreement for exact script/mode/root/run/cell before release. Ordinary injected release and post-release failures exercise exact cleanup and retained diagnostics. They do not inject log-read failure (`tests:880–935`).
- No frozen scenario, statistical threshold, seed design, 282-cell/2550-fit reservation, no-refund/no-retry policy or accepted Stage D file is changed by this diff. The added observation deadline does not replace the existing outer elapsed-time cancellation. No new native authorization follows from these changes.

## Evidence and disposition assessment

Hash-bound Sol source and installed-bound records each report 34 tests, 542 passing expectations, zero failures/errors/warnings/skips and zero native fits. Loaded namespace/runner records bind the two modes to this candidate; the corrected external installed launch places candidate-library first in R_LIBS_USER and exits0. These are supplied execution records inspected by this auditor, not auditor reruns. They provide focused software evidence only.

The initial installed record remains 534 pass/8 fail. The addendum distinguishes parent lib.loc loading from child library-path propagation and explicitly leaves original child namespace identity unknown. The corrected launch supports installed agreement for that launch without proving the exact historical child identity. The preserved failed run is not counted as passing or erased. Successful R CMD INSTALL is not a clean-archive package gate; package qualification attempts remain0.

The process readback records show the three harness identities absent with empty private groups, and separately show the first witness PID absent. The v2 receipt independently records its exact child's final stop. These records do not reconstruct an inventory of every transient actor; they are consistent with the stated stopped harnesses and the tests' own cleanup assertions.

Scientific qualification: **not established**. Native qualification fits0, no StatusOK, and no biological/clinical validity inference is justified by no-fit fixtures. C07 standalone qualification remains separate from real-study C06 checks. RDY006 package pre-execution audit/command allowance and the separately reported static-RED supervisor adapter are not executed or cleared by this audit.

Product integration/acceptance: **not justified** by the supplied evidence while C07-ASTRA-FINAL-01 remains open. Preserve this immutable candidate without acceptance, record the incomplete safety target and pending scientific/package work. The stated cycle budget of initial1 plus repairs2/2 is exhausted; this audit supplies no repair3 authorization or attempt reset. This is final-audit initial1, focused rereview0. Accepted Stage D/M1–M9/G7–G9 remain unchanged. Sol owns disposition; Astra does not accept, merge, dispatch or close.
