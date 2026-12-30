# seqcompendium 0.0.0.9022

Not a release: the engine is not validated and no version is tagged.

## Fix (rung 2 of the longitudinal fallback, approved 2026-12-04)

- When a feature drops to rung 2 because one of its two zero-inflated mixed models is refused, neither model's
  estimates are used: both the Q4 rows and the Q6 feature-change rows come from the rung 2 permutation tests. Before,
  the surviving model's estimate was shown, labelled as rung 1, beside a caveat that said rung 2.
- Leave-one-out is not run on such rows (it is built for the mixed models only), where before it could refit the
  surviving model.
- Not changed: how a fit that did not converge is treated.

# seqcompendium 0.0.0.9021

Not a release: the engine is not validated and no version is tagged.

## Fixed

- Q3 composition no longer runs out of memory on large studies. The agreement set named the top three SIMPER features with
  `vegan::simper()`, which builds every between-group sample pair at once, so its memory grew with the number of pairs
  (measured on invented counts, 1069 features, two equal groups: 1.5 GB at 300 samples, 5.4 GB at 600, 9.4 GB at 800, and a
  stop at the 10 GB and 12 GB limits at 940 samples; a whole-engine run at 936 samples was killed in this step). The same
  top three are now found one sample at a time (`simper_top()`), which needs 0.2 GB at 940 samples. The ranking is the same
  as vegan's (tested), and the CSVs of two invented snapshot runs are byte-identical to the previous version. Other steps
  may still need more memory at this size; the whole-pipeline memory check is not finished.

# seqcompendium 0.0.0.9020

Not a release: the engine is not validated and no version is tagged.

## Added (user decisions of 2026-12-17)

- The run stops before any analysis when the largest study sample's total count would need more memory for the Q2
  diversity estimates than is available. The message gives the sample, its total, the memory needed and the memory
  available. If the available memory cannot be read, there is a warning and the run continues. Rules R-Q2MEMBASE and
  R-Q2MEMPER1E9 (from the measured curve: 0.86 GB at 1e8, 2.4 at 3e8, 7.6 at 1e9).
- A warning (not a refusal) when a sample's denominator, divided by its read total, is more than 100 times above or below
  the layer's median of that ratio (rule R-DENRATIO). It says the cause may be one extreme denominator. Found by a scan
  of one sample's denominator from 1e3 to 1e15 on toy bundles: Q4's residual checks fail from about 1000 times the real
  value, and from 1e8 leads are lost and refits fail.

## Fixed: a constant Hill number in a longitudinal layer (found by the 2026-12-18 handoff rerun; reporting chosen by the user, 2026-12-18)

- When a Hill number is the same in every sample (for example richness when every feature is in every sample), the Q2 mixed model
  is not fitted. Before, lmerTest failed (for some constant values, such as 10) with "no applicable method for `@` applied to
  an object of class matrix". Now each comparison of that order has one row with status "not testable" and the reason "no
  variation in the Hill number: it has the same value in every sample, so there is nothing to test" (Q2 group contrasts, in
  `03_results/Q2_alpha/results.csv`; Q6 changes, in `03_results/Q6_change/alpha.csv`, where the reason is in the caveat column),
  and `provenance/errors.csv` also says so. The other Hill orders are unaffected. The single-timepoint Q2 path follows the same rule (next item).
- **This changes a result the engine produced before.** In the single-timepoint Q2 (one timepoint and block), when a Hill number is the
  same in every sample of a comparison the row is now "not testable" with the same reason. Before, the row was a tested one: effect 0
  with p = 1 when no covariates applied (Welch path), or a p-value made from rounding noise (effect about 1e-15, p about 0.33 in the
  test) when the comparison was adjusted for batch or other predictors. Comparisons where the groups are each constant but differ
  are unchanged ("not testable: no variation within either group"). Decided by the user, 2026-12-18 (W110).
