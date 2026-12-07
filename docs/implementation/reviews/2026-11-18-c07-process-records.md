# C-07 process readiness and diagnostic cleanup

Sol integrated the reviewed C-07 runner and test file at `31dfa02158795a7323a7cce25f80967d549ddb1c`. The worker commit is `0a9bb808fc54b66a8d777edfd81d3b9c909ce3c5`. The Git archive SHA-256 is `dce3ae802f01394a0a4235e572cf6a7db692d9bab8dea228cf4e3e6ce65a487c`. The [previous receipt](2026-11-18-c07-source-startup.md) retains the source failure, the installed result and the startup review on the preceding commit.

The dummy supervisor test could see a half-written process identity. Its coordinator now publishes each handoff by renaming a complete file. If reading the identity raises an exception, the parent uses its owned process handle to stop and wait for the coordinator and retains the watchdog's evidence directory. The deterministic baseline produced five failures and two passing assertions. The repaired regression passed twelve assertions, and the retained parent-loss test passed eight.

| Independent check | Tests | Assertions passed | Failures | Errors | Warnings | Skips | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Git archive, source namespace | 40 | 606 | 0 | 0 | 0 | 0 | 0 |
| Package installed from that archive | 40 | 606 | 0 | 0 | 0 | 0 | 0 |

Sol installed the archive with `R CMD INSTALL --no-multiarch --with-keep.source`, ran the complete RDY-002 C-07 test file separately against the archive and its installation, and checked both namespace identities. The independent logging-failure replay recorded 1 product cleanup call, no surviving child and zero members of its saved process group. The original injected error remained identifiable and the harness supplied no cleanup.

Fresh read-only Astra verified the archive, runner, tests and receipts. It confirmed atomic publication of all four participating handoffs, scoped approval for integrating the runner and tests, and closure of the RDY-002 source software blocker. The unwind check exercises an R exception on this host. It supplies no evidence about scientific recovery or hardware failure.

This completes verification of the scoped software repair. The package-wide check and four scientific scenarios have separate prerequisites. Both had zero executions here. Study applicability remains unevaluated. The prior attempts and Stage D acceptance stand. [Machine-readable receipt and hashes](../evidence/2026-11-18-c07-process-records/receipt.json)
