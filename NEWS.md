# seqcompendium 0.0.0.9007

Not a release: the engine is not validated and no version is tagged.

## Fix (approved 2026-11-29)

- Q3 no longer stops the whole run when samples in a comparison have identical make-up. A comparison whose distances
  give fewer than two axes gets no ordination (picture), and its row, the leads table and the report say so. Where
  betadisper has no p-value, spread is not taken to differ and PERMANOVA stays the primary. Rules version unchanged.
- Limits: tested on invented bundles with every distance zero. The one-axis case has no test of its own. A second axis
  made only of rounding noise is still drawn.

# seqcompendium 0.0.0.9006

Not a release: the engine is not validated and no version is tagged.

## Fixes (approved 2026-11-29)

- The override check no longer accepts a method with fewer than 90 of its 100 calibration fits (rule `R-CALMIN`, rules
  version 2026-11-29.1). The figure 90 has no published source. `override.csv` records each method's successful fits.
- `provenance/engine.yaml` records the commit the engine was installed from, or "not recorded".
- Errors the engine catches around a fit or check that can change a result's status or the method used are listed in
  `provenance/errors.csv`, also those from the simulation tasks, in task order.
  `errors.csv` identity checked on 6 rows from one catch
  (run twice, and with 1 and 2 cores); not shown for other catches.
- Q7 rows say when the prevalence screen left features out of the ranking they use.
- Q2: skewness is taken from the fitted model's residuals. A skewed comparison with covariates in its model keeps the
  adjusted model, is marked `default, check failed (skewed residuals)` and cannot be tier 1. A skewed comparison
  without covariates still moves to the Wilcoxon rank-sum test and now says it is not adjusted.

## Known limits (disclosed, not changed)

- One missing 16S denominator skips a whole DESeq2 comparison; if the override picks LinDA, the denominator is not used.
- The override chooses on false discovery rate only, so a method that calls nothing can pass.
- The override calibrates each method without covariates and without the fallback ladder that real runs use.
- The preranked gene-set test may report too many false positives with correlated features (a concern from the
  literature, not measured here).
- The Q2 skewness check is not validated, and no claim is made that the linear model is robust to skew. A longitudinal
  mixed model with skewed residuals still moves to an unadjusted rank test, and says so.
- R stays at 4.6.1. R 4.6.2 fixes `wilcox.test` p-values close to 0 or 1 with `exact = TRUE`; the effect here is
  expected to be negligible (inferred, not measured). Whether a package the engine uses calls the `nlminb` routine fixed
  in 4.6.2 with constraints is unchecked.
- The denominator and override limits are to be revisited before the next engine version.
