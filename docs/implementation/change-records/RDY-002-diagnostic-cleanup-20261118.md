# C-07 diagnostic failure repair, 18 November 2026

Omar authorized a fresh bounded repair from `0e617ae` for C07-ASTRA-FINAL-01. The prior cycle closed at `95f1a01`. Its commits, attempts, tests and negative audit remain historical evidence.

The Sol 6.2 implementer owns the C-07 qualification runner and its focused test file in an isolated worktree. The required behavior is to attempt ownership-verified worker cleanup even if reading or constructing diagnostics fails. Both the release-error and post-release error paths must retain truthful cleanup evidence when storage works. The original error must remain identifiable. Process identity checks continue to govern any signal.

The coordinator verifies the Git archive in source and installed modes and independently repeats the controlled diagnostic-failure witness. A fresh read-only Astra reviews that immutable repair. This authorization covers the cleanup defect. The separate package execution proposal and the four scientific scenarios retain their existing prerequisites.
