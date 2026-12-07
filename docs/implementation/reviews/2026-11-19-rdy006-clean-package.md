# RDY-006 clean-archive package check

The package command reached its 7,200-second deadline during the packaged tests. No final Status line was written. Final testthat totals unavailable. The sole approved attempt was charged.

Two consecutive host checks found capacity available. Sol then charged the one reservation against source commit `6f78ac5de93047d6238e4ac2dd9590b5bb28e710`, using the execution audit recorded in `28017a7`. The SHA-256 of the input archive is `4c681babd3228f8a0abfe9d85607dac511cfcc88faab6994f8ff63eb1e11d7c6`. The reviewed command was `Rscript --vanilla tools/check-package.R --root <expanded-archive> --output <fresh-output>`. The supervisor stopped the running command at its deadline. The package wrapper did not return an exit code. The controller exited 1 after cleanup, 7,203.4 seconds after reservation.

The supervisor verified cleanup. All 2,005 processes in the job exited.

The recovered `00check.log` and `testthat.Rout` matched the temporary check files byte for byte. The final line in the check log was `* checking tests ...`. The test transcript contains no final FAIL, WARN, SKIP or PASS totals. The receipt records both file hashes.

All scientific runs for C-07 remain pending. The package command exercised its prescribed software tests. Actual cross-process fit entries are unknown.

**Resume instruction.** Resume from this timeout receipt and its preserved partial logs when deciding how to complete package verification. Any second package command requires a new execution allowance. [Package receipt and log hashes](../evidence/2026-11-19-rdy006-clean-package/receipt.json)
