# C-07 source startup and independent cleanup verification

The source worker now publishes its identity before it loads the package. It waits for a verified release before loading the exact namespace or attempting work. The direct no-fit test gives package initialization a separate 60-second observation window and retains 30 seconds for the action, within 90 seconds after release. The production scientific clock and fit budget retain their frozen values.

| Archived candidate | Source assertions | Installed assertions | Decision |
|---|---|---|---|
| `f627bad` | 516 passed, one error | 516 passed, one error | The synthetic fit-accounting fixture assumed a one-second handshake. |
| `30b671e` | 567 passed, seven failed | 574 passed | After correcting the fixture to use the real worker entry point, source loading consumed the direct no-fit test's action window. |
| `ad182b8` | 586 passed, one error | 594 passed | Both startup paths passed. The source parent-loss probe encountered a partial process record. |

The last archive was `ad182b8615eaeae74d7182b4d1e71d30850d1045`, SHA-256 `26d3a7451dba0d71a84cd9940ec7141f090738140e86c17e433457bcf02abc94`. Both runs executed 39 tests with zero warnings or skips. In a separate replay, diagnostic reading failed after release. The runner stopped its owned child, preserved the original exception, and left the saved process group empty. External cleanup was unnecessary.

The source error arose in **the host supervisor reaps a parent-abandoned dummy process tree** while reading `metadata.rds`. The synthetic coordinator opened its final pathname before serialization finished. That producer and reader are present at `0e617ae` and are independent of namespace startup.

Sol 6.2 used one initial attempt and two targeted repairs. Astra passed the focused startup change and withheld overall integration on the source error. This cycle ran zero qualification fits and zero package checks. Continue from the separate process-record publication cycle based on `ad182b8`.
