# RDY-006 detached process supervision

The repaired supervisor tracks children across process-group changes and reparenting in a dedicated, one-shot macOS user job. It verifies the service, both kernel coalition identifiers, process generation, UID and creation time before stopping a process. Cleanup requires the kernel's started and exited counts to agree and an independent membership scan to find the job empty. Launching another service through an external broker is beyond this ownership claim. [Apple's XNU coalition documentation](https://github.com/apple-oss-distributions/xnu/blob/main/doc/observability/coalitions.md)

The earlier process-group-only supervisor left a detached child alive. On immutable public archive `6f78ac5`, Sol repeated the timeout and controller-loss tests with an unmodified processx launcher. Its child was running under PID 1 before each fault. A separate process with identical arguments remained alive after cleanup.

| Check | Result |
|---|---|
| Timeout after command start | The independent guard stopped the job while its controller was paused. |
| Controller killed after command start | The surviving supervisor stopped the detached child and accounted for every remaining job member. |
| Partial log recovery | In both cases the retained check log, test transcript and warning-inventory fixture matched their hashes after removal of the temporary check directory. All snapshots were marked partial. |
| Other kernel rehearsals | Guard loss, capture failure and real command exits 0 and 42 passed. Loss before release left the command unstarted and the charged rehearsal reservation could not be reused. |
| Cooperating launcher | All 15 cases passed, including two detached children and refusals on ambiguous registration. Subsequent inspection found 123 saved identity observations absent and 61 empty group observations. |
| Archived-source / installed C-07 suites | Each passed 606 assertions in 40 tests, with zero failures, errors, warnings, skips or qualification fits. |

The freeze contains 1,294 archive files and 57 files under `tests/`. The standalone and R-embedded Python runtime rehearsals used six thread settings of one. NumPy and SciPy used essentially only the calling thread in the measured products. Accelerate reported automatic policy and the pool inspector returned no entries. This evidence applies to the measured branches.

The first execution audit found a surviving log-capture helper when the guard was killed, and receipt validation outside the overall deadline. Sol matched both historical helper instances to their recorded identities, stopped them and verified their absence. On the revised driver, all six original fault and exit cases passed. In each, Sol checked that the controller, guard, backup, capture process and original job owner had exited. An additional zero-exit command missed its finalization deadline and was refused with its rehearsal reservation charged. Ten synthetic package read-back cases covered valid evidence, warning names and messages, source and test changes, status and count conflicts.

Fresh Astra passed the detached-process and log-recovery repair. Its focused re-review closed both execution findings and approved one check of the frozen archive under the original time limits. The review permits Sol to reserve it after the capacity check passes.

Sol deferred the single package check. At the final capacity read-back two other R test jobs had run for 85 and 82 minutes and were using 89.6% and 90.8% CPU. The native reservation and output were empty. Package status and package test counts are pending.

The previous 8/10 preflight, the newly reproduced slow-start failure and the coordinator's first reparenting observation race remain in local evidence. The first focused kernel witness closed the job but sampled before the child was reliably observed under PID 1. The accepted fault observations wait for that state. The source archive and the supervisor freeze are distinct immutable subjects. Downstream studies were outside this cycle. [Verification counts, hashes and audit disposition](../evidence/2026-11-18-rdy006-detached-ownership/receipt.json)

## Resuming the reserved-command workflow

The local verification store contains `rdy006-detached-6f78ac5/focused/audit-rereview.tar`, SHA-256 `e9757bbb0af265de5a41ce41a09a5d13ddcffd2d3f447f198cafca245e789ecf`. Its manifest pins 327 files, including the external supervisor and the receipt validator. The same directory holds the audit and scheduling decisions. Preserve the capacity deferral as history. Once the host is free, Sol can record the capacity read-back and execution decision, verify the frozen inputs and empty reservation, and invoke the audited launcher. The package subject stays at the reviewed commit even after this documentation receipt is committed.
