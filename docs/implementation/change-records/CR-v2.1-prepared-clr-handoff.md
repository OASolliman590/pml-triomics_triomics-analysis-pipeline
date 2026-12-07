# Prepared CLR assay handoff

Omar authorized this bounded amendment on 26 November 2026 after Ticket 07 exposed a missing handoff. The synthetic run requested a centered log-ratio (CLR) transformation. Stage A exported its raw assay and quality-control summary, and Stage B refused to fit the raw values under a CLR declaration.

Stage A retains the raw assay. For an eligible CLR block it also publishes the fitted preparation identity, the ordered features and samples, the output scale, and the resulting values. The committed preparation is tied to the configuration, source measurements and missingness mask used to create it. The existing profile implementation defines the reference features, zero handling and log base.

Stage B verifies the same-run preparation before fitting the declared contrast. Its result records which prepared artifact supplied the values. A missing, stale, substituted or inconsistent input stops the fit. The identity-preparation route continues to support direct analysis of declared measurement matrices. Existing refusals for unsupported operations still apply. Stage C retains its own training-fold preparation for prediction.

Ticket 07 verifies the raw and prepared matrices separately and compares B's effects to treatment-minus-control differences calculated directly from the CLR values. Acceptance requires the native synthetic report, all seven figures and the PDF compendium, followed by the clean regression gate.
