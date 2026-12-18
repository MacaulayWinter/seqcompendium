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

## Fixed: a constant Hill number in a longitudinal layer (found by the 2026-12-18 handoff rerun)

- When a Hill number is the same in every sample (for example richness when every feature is in every sample), the Q2 mixed model
  is not fitted and `provenance/errors.csv` says so plainly. Before, lmerTest failed (for some constant values, such as 10) with
  "no applicable method for `@` applied to an object of class matrix". The result is unchanged: that Hill order has no result rows.
  Whether such an order should instead give `not_testable` rows with a reason (as the cross-sectional Welch path does) is a design
  question left open.

## Fixed: a sparse reference group no longer stops the run (D60)

- When fewer features are present in half of the reference samples than the override check needs to plant (10% of the
  features), that comparison reports "not run: fewer than N features present in half of the reference samples" and the run
  carries on. Before, `sample()` stopped the whole run with a raw R error. N is the existing 10% formula; no new rule value.
- Provisional wording (text only, to be removed when the simulator repair passes its own mark): the report and a new
  `provisional` column in override.csv say the simulated data were more variable than real data in our tests, so the method
  choice and the smallest detectable change are provisional.

## Fixed: four crashes on malformed input (found by a sweep of invented toy bundles)

- A layer whose data file has no rows, or in which no study sample has any counts, stops the run with that reason.
- A sample with a total count above 1,000,000,000 stops the run and is named. New rule R-MAXTOTAL (rules version
  2026-12-17.2): the diversity estimates need memory in proportion to a sample's total (about 8 GB at that size), so
  larger totals ran out of memory.
- A predictor with no value in any sample: the run finishes and nothing is tested for it (before: an R error).
- A table with one feature: the run finishes; the plug-in diversity agreement comparison is left out, and the Q2 results
  say so (before: an R error).
- A predictor with no values, or only one group, in a timepoint and block now has a `not_testable` row with that reason
  in every per-group question (before: no row).

# seqcompendium 0.0.0.9018

Not a release: the engine is not validated and no version is tagged.

## Fixed: a blank or unusable denominator no longer crashes or silently switches a comparison (W93)

- A snapshot comparison whose denominator (the first column named in the manifest) is blank, zero, negative, not a number or
  not finite for any sample in the comparison is skipped whole in Q4, whichever method would have run it, with the existing
  reason now naming the samples and what to do. Before, a comparison the override step had switched to LinDA crashed the run
  (older versions) or ran on library size without saying why (main).
- The override step checks the whole comparison (reference and other group) before simulating: it is "not run" with the same
  reason, not "switched", and the caveat and report sentence say it was not checked and not analysed.
- mvabund is not run for such a comparison. If it would have been the Q3 primary, Q3 is "not testable" with the reason; PERMANOVA
  stays where it is the primary. Q7 gives the same reason for the layers that have a set column.
- Comparisons with usable denominators are unchanged.

# seqcompendium 0.0.0.9017

Not a release: the engine is not validated and no version is tagged.

## Changed: leave-one-out refits can run side by side (V-E10c, step 2 of the long-study speed-up)

- With `cores` above 1, the leave-one-out refits of Q3, snapshot Q4, longitudinal Q2, longitudinal Q4 and Q6 diversity,
  features and composition run in forked workers, one task per left-out sample. Snapshot Q2, Q5 and Q7 stay serial.
  `cores = 1` (the default) runs them one after another as before.
- Results are joined in task order, errors caught in a task are written to `provenance/errors.csv` in task order, a refit
  that stops with an error stops the stage with the same error at any number of cores, and each stage leaves the random
  stream as it found it. A worker that dies stops the run with a message naming `cores`.
- `provenance/run_settings.yaml` lists each stage by its own label with `cores_asked`, `workers_used` and the reason.
- A snapshot Q4 comparison whose leads include a method the V-E10c mark does not show (D04, D17) stays at one core.
- Not yet validated: the byte-identity mark V-E10c (`validation/PREREGISTRATION.md` section 15) has not been run.

# seqcompendium 0.0.0.9016

## Changed: long studies (speed, step 1)

- `provenance/step_timings.tsv` now also times the longitudinal Q2 and Q4 models, Q6 composition, the two Q6 agreement
  checks and the three Q6 leave-one-out steps. Before, this time appeared under no step.
- Leave-one-out for Q6 composition now computes only the PERMANOVA it keeps (one group and one change) for each left-out
  sample, not every group and change. The results are the same, byte for byte (tested against the old loop).
- `provenance/errors.csv` can have **fewer rows** than before: errors from the tests that are no longer computed, and whose
  results were thrown away, are no longer recorded.

# seqcompendium 0.0.0.9014

Not a release: the engine is not validated and no version is tagged.

## Fixed: a one-sample group stopped the whole run

- When a group in any predictor had fewer than 3 samples at a timepoint, every Q4 method became ineligible for that layer.
  A comparison of another predictor was still testable, so the run stopped in the override check with
  `non-character object(s)`, and Q4 would have stopped next.
- The run now carries on. The override check is skipped for that layer, and each Q4 comparison that would have been tested
  is listed as not testable with the reason (`smallest group is 1, below 3`). Q7 has nothing to rank from them.
- Not changed: one small group still makes Q4 not testable for every predictor in that layer. That is the existing
  eligibility rule.

# seqcompendium 0.0.0.9013

Not a release: the engine is not validated and no version is tagged.

## Changed: DivNet is no longer part of the default Q2 diversity agreement check (user decision, 2026-12-09: "Leave marked unused")

- Q2's agreement check now uses one alternative: plug-in Hill numbers on rarefied counts (A01), compared with a Welch test.
  DivNet (A04) is not run, and there is no option to turn it back on. The report says so in plain words.
- **Why.** DivNet's p values were not reproducible on invented data: with 20 different seeds the p value spread was 0.13
  to 0.83 in 22 of 24 groups (the call differed across seeds in several, for example 16 of 20 and 12 of 20 agreeing), and
  between two computers the same input gave, for example, 0 against 0.334, which flips the call. It is also slow and its
  memory grows with the square of the number of features (D41, D42). (The first-call seeding problem of D53 was fixed
  earlier; it is not the reason.)
- **The bar for corroboration is lower.** For q = 1 and 2 a Q2 lead used to need both alternatives to agree to read
  `agreed`; now one method is enough.
- **What an agreement label now means for diversity.** Before, for q = 1 and q = 2 an "agreed" label rested on two
  alternatives (plug-in and DivNet). Now it rests on one: the label reads `agreed` (1/1) or `disagreed` (0/1), and
  `partly agreed` cannot occur for Q2 (it already could not for q = 0, or when DivNet was skipped above 2,000 features or
  did not fit). The k/n shown on each lead row is still there.
- The rule R-DIVNETMAX and the catalogue row A04 stay, marked unused (the row is now `excluded` with its reason), so DivNet
  can return after a seed-stability test. DivNet stays pinned in `renv.lock` and `DESCRIPTION`.
- Limits: no mark names DivNet agreement; the first-call seeding code (D53) is kept and does nothing for Q2 now.

# seqcompendium 0.0.0.9012

Not a release: the engine is not validated and no version is tagged. (9011 belongs to the rung-2 pull request.)

## Fixes (crashes found by the 2026-12-05 mutation sweep of invented bundles, engine 7e5dab7; no design decision changed)

- Q7: a feature set for which the enrichment test gives no p value is now "not testable" (it had a missing status, and the lead table stopped). Found by the sweep row with many extra features.
- The chance simulation of a method that ignores denominators (LinDA, CLR) uses library size when a sample's denominator is unusable; before, that case stopped the run. With usable denominators nothing changes.
- **A denominator that is infinite, negative or text** no longer stops the run. The check for a missing or zero
  denominator (E5) now also catches these, in longitudinal and single-timepoint comparisons alike: the comparison is
  "not testable" and the reason now reads "a denominator is missing, zero, negative or not a finite number for a sample
  in this comparison" (it said "missing or zero"). Text in the denominator column is read as missing.
- **A method that ignores the denominators** (LinDA, the CLR tests) chosen in a layer whose denominators are unusable
  no longer fails in its chance simulation: that simulation scales by library size, as in a layer without denominators.
- **A longitudinal design whose groups cannot be compared over time** (a group column with one level among the usable
  samples, or a group with fewer than R-MINGRP subjects) no longer fails inside the mixed models. It falls back to
  per-timepoint analyses, as a design with too few subjects does, and the reason is shown where the longitudinal part
  would be (Q6 leads row and the report).
- **A group with no sample at one timepoint** no longer leaves a missing feature list in the longitudinal Q4.
- **Fewer than 3 features with counts** in a comparison: Q3 (and the Q6 composition change and Q3 leave-one-out) skip
  the composition distance (robust Aitchison), which is undefined for 2 parts and failed on about 4 in 10 data sets,
  and Q3 says why. The distance also fails on some sparse data with 3 or 4 features (a singular system, about 1 in 20
  random sparse sets): that is recorded in `provenance/errors.csv` and Q3 says it could not be computed.
- Limits: a design with one unusable group falls back for all its predictors; the 3-feature minimum is a technical
  limit of the distance, not a rule in `rules.yaml`; a unit with no usable group level is not reported separately in a
  snapshot design (as before); the calibration step still treats an unusable denominator as before (it records the
  failed simulations); the case of very many features (370 added to the spread bundle) is not fixed here.

# seqcompendium 0.0.0.9010

Not a release: the engine is not validated and no version is tagged.

## Fix (E2, approved 2026-11-29, option A; details E2-1 to E2-4 approved 2026-12-04, relayed)

- A negative control whose counts are all zero is a clean blank: it is no longer lost from the contaminant check (Q0)
  with the other empty samples. The Q0 leads row and the report say how many had no counts in the supplied table and
  were counted as clean blanks. Controls stay out of every other question.
- Where a count layer has no usable negative control (no declared one has data in it), Q0 for that layer is
  "not testable" with the reason, in the leads and the report, and the run carries on.
- Limits: real samples with no detected feature are still left out of count layers; other questions' leads do not repeat
  that contaminants were unchecked; mock recovery is unchanged.

# seqcompendium 0.0.0.9009

Not a release: the engine is not validated and no version is tagged.

## Added (E1, approved 2026-11-29, option A; the form approved 2026-12-02)

- Every report now says, at the top and in the Q4, Q6 (per-feature part) and Q7 sections, that differential abundance is
  not validated; the leads rows of Q4, Q7 and the per-feature rows of Q6 carry the flag `da_not_validated` (and, where
  tested, the label in their caveats). The wording lives in one place (`R/warnings.R`).
- A bundle's manifest `warnings:` are printed once, as written, at the top of the report and in
  `00_input_check/bundle_warnings.csv`; every leads row then carries the flag `bundle_warnings` and a short caveat. A
  bundle with no warnings gets none of these. A warning that is not text is shown as given and noted in the input check.
- The label never changes a tier or a rank (the flag is added after they are set); the flag lets `leads.csv` be filtered.
- One more line at the top of every report on the engine's overall status ("no validated release; differential
  abundance in particular did not pass its check against published results"), approved 2026-12-02; it is one
  constant (`STATUS_SENTENCE`, `R/warnings.R`).
- Limits: the label is on every run and marks only differential abundance; other methods that are not validated are not
  marked; the engine does not judge what a bundle's warnings say.

# seqcompendium 0.0.0.9008

Not a release: the engine is not validated and no version is tagged.

## Fix (E5, approved 2026-11-30 and 2026-12-01)

- A longitudinal run no longer stops on a layer with denominators where one is missing, zero or below for a sample.
  That comparison (layer, predictor and block, all timepoints and groups) is not testable: one differential-abundance
  row, one feature-change row and its feature-set rows say "a denominator is missing or zero for a sample in this
  comparison", and the report says to give every sample a denominator, or none. No model, agreement method or LEfSe is
  run for it and no sample is dropped. Longitudinal leave-one-out is guarded the same way.
- Limits: one bad denominator leaves every feature of the comparison untested, including by methods that need no
  denominator. Diversity, composition and presence results are unchanged.

# seqcompendium 0.0.0.9007

Not a release: the engine is not validated and no version is tagged.

## Fixes (approved 2026-11-29 and 2026-11-30)

- Q3 no longer stops the whole run when samples in a comparison have identical make-up. A comparison whose distances
  give fewer than two axes gets no ordination (picture), and its row, the leads table and the report say so. Where
  betadisper has no p-value, the row says spread could not be tested and PERMANOVA stays the primary.
- A data set the simulator (MIDASim) cannot make, in the override check or the minimum-effect runs, counts as a failed
  fit, is listed in `provenance/errors.csv` and the run carries on. With fewer data sets simulated than R-CALMIN
  allows, the check reads "not run" with the simulator's message and the default is kept with that caveat. Any other
  error still stops the run. The report names the simulator, not the group size, as the reason (also when the
  simulator could not be fitted).
- No minimum detectable effect is given if any fold change has fewer than half its data sets simulated (a rule of
  thumb with no published source); otherwise the note counts any that failed. Rules version unchanged.
- Limits: invented data only. The one-axis case is tested by forcing it. A second axis made only of rounding noise is
  still drawn. The minimum-effect count covers simulator failures only, not fits that fail on simulated data. With
  some failed data sets but a minimum effect found, leads show the number; the count is in `override.csv`.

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
