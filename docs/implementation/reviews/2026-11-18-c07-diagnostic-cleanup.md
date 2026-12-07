# C-07 diagnostic cleanup repair, 18 November 2026

Sol 6.2 committed the two-file repair on the isolated candidate branch at `ae40233` from `0e617ae`. Fresh Astra reviewed that commit and confirmed that C07-ASTRA-FINAL-01 is fixed. Sol withheld integration because source verification failed. The previous closed cycles and their attempt records are preserved.

The runner now verifies and attempts cleanup before reading worker logs. Both release-write failure and post-release exceptions exercise that order. A failed attempt to write the preliminary record cannot prevent shutdown. In the independent replay of the original fault, the product attempted cleanup once, preserved the primary exception and wrote a diagnostic. The saved child was absent and its private process group empty before the parent needed to intervene.

| Verification | Tests | Passed | Failed | Errors | Warnings | Skips | Exit |
|---|---:|---:|---:|---:|---:|---:|---:|
| Regression on prior runner | 2 | 1 | 26 | 0 | 3 | 0 | 1 |
| Same regression on repaired runner | 2 | 27 | 0 | 0 | 0 | 0 | 0 |
| Independent archived source | 36 | 508 | 1 | 5 | 0 | 0 | 1 |
| Independent installed package | 36 | 569 | 0 | 0 | 0 | 0 | 0 |

The three baseline warnings were the injected log-read warning twice in the release-write test and once in the post-release test. Preliminary sandbox inspection and source startup attempts failed before fault injection and are excluded from the controlled regression counts. The independent checks installed the Git archive locally and ran the C-07 test file using testthat in source and installed modes with the candidate library first in the child library path. The independent witness used the installed copy of the same runner.

The five affected source tests concern the standalone CLI handshake, release failure, post-release unwind and the two new diagnostic failures. Workers missed the existing ten-second ready window. Some assertions subsequently failed because the expected injected error or retained path was unavailable. A separate timing check loaded the archived source with pkgload in 18.749 seconds on this host. This observation explains why source startup deserves investigation but does not establish the cause of every timeout.

Fresh Astra 6.2 (requested low effort) found the specified defect fixed and no additional regression attributable to the two-file change. Its integration verdict was blocked on the source gate. The coordinator retained the candidate on its branch. No scientific fits or package check ran. The C-07 scientific scenarios are still pending. All agents for this run completed. Accepted Stage D was outside this run.

[Verification counts and hashes](../evidence/2026-11-18-c07-diagnostic-cleanup/receipt.json)

Resume from `ae40233` by diagnosing source-mode CLI startup before worker readiness. Re-establish the required source verification on an immutable candidate before integration. Preserve the accepted diagnostic repair and all historical attempts.
