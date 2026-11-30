# V-E7(c) engine-side tables (frozen before any reference file was opened)

**Status, added 2026-11-29 (pre-registration section 13):** both published references are recorded not congruent (2026-11-18), so under 9.7 V-E7(c) cannot pass whatever the planted-truth result; its formal state stays "Not confirmed". v0.1.0 is not tagged on this pre-registration, and later runs under it are diagnostic and cannot count towards a tag. No recorded result changes.

Quick counts (no override check) of the engine's Q4 methods on each reference's feature table, from `validation/ve7c_quick.R` at commit 06aba15
(engine unchanged from main at the merge of PR 10), in one container (8 GB for Wallen, 4 GB for Zhou, 1 core). Only feature tables and group labels were read.
**No reference count or result file was on disk when these were made.** `SHA256SUMS` in each folder is the freeze: the scorer runs only after this commit.

`zhou/` (frozen 2026-11-18): CDI, IBD, RA, SMOKE from Zhou 2022's deposited inputs. Engine counts at BH q < 0.05 (D09 LinDA, D06 ANCOM-BC2, D04 ALDEx2, D17 Wilcoxon on CLR, D19 LEfSe):
CDI 3 / 69 / 1 / 16 / 29; IBD 33 / 96 / 1 / 208 / 116; RA 24 / 275 / 1 / 2 / 76; SMOKE 37 / 94 / 2 / 40 / 56 (order D09 / D06 / D04 / D17 / D19).
Zhou 2022 is a method-author reference (LinDA's authors): LinDA is on its own line (section 9.4). Effect = second group level versus first (`*_meta.csv`).

`wallen/` (frozen 2026-11-18, quick counts on the **unfiltered** deposited phyloseq tables: only all-zero features dropped, then the engine's own prevalence rule). Wallen 2021 is the method-author-free reference.
Order LinDA (D09) / ANCOM-BC2 (D06) / ALDEx2 (D04) / Wilcoxon on CLR (D17) / LEfSe (D19):
data set 1 (201 Case vs 132 Control, 6,844 features in, 258 prevalent): 43 / 139 / 1 / 29 / 63; data set 2 (323 vs 184, 12,198 in, 673 prevalent): 105 / 371 / 13 / 42 / 60.
Not a mark change: the earlier T_count run (`tcount/`) prefiltered the tables at 5% overall prevalence before the engine; Wilcoxon on CLR then gave 14 and 54 instead of 29 and 42, because the CLR is centred over the features in the table (the others moved by at most 1-4%). Which table the paper's number refers to is a question for the scoring step (section 9.2, G4), not decided here.

## Correction note, 2026-11-30 (found after the results, by a reading-only audit of the comparison)

**No recorded line, reference verdict or outcome changes.** The files in this folder are not edited. The corrected numbers below are
diagnostic only: they are not used to judge anything, in either direction. Wallen 2021 stays recorded not congruent, and V-E7(c) still
cannot pass (pre-registration section 13). Nothing was run for this note. The user approved writing it on 2026-11-30.

1. **LEfSe reference counts were misread.** `scoring/ve7c_method_lines.csv` records 133 and 192 for Wallen data sets 1 and 2. In the
   deposited `LEfSe_10pct.txt` files (checksums as in `scoring/`), the `FDR_BH` column holds "-" for features that are not significant:
   101 "-" and 32 numbers (all below 0.05) in data set 1; 159 "-" and 36 numbers (all below 0.05) in data set 2. The scorer
   (`validation/ve7c_run_score.R`) counted `q < 0.05` on the column without checking it was numeric; comparing the column as text
   reproduces 133 and 192 exactly. The counts are **32 and 36** (data set 1 agrees with the paper's Table S5; data set 2 rests on the
   file). So the engine's lefser (63 and 60) is above
   the reference, not below it as the recorded lines imply; this comparison is itself not like for like (item 2).
   `SCORING_MAPPING.md` also says a file's own BH column is checked to equal BH of its p column; the scorer does not make that check,
   which would have caught this.
2. **Wallen's results are per genus; the engine was run on sequence variants.** Each reference file has one row per genus (133 and 195
   rows; Table S5 names 133 genera for data set 1), identified by one representative sequence. The engine was run on the deposited
   unfiltered tables, whose features are sequences (258 and 673 tested, from 6,844 and 12,198). **No Wallen line compares like with
   like**, including the one that met the count rule (data set 2, Wilcoxon on CLR, 42 against 41) and every sign-agreement and Spearman
   value, which match an engine sequence to a whole genus. That the paper's code merged sequences to genus is inferred from the files;
   the code was not read.
3. **Zhou 2022's "Wilcoxon" is not Wilcoxon on CLR.** In the authors' deposited code (`realdata/code_result/competing_methods.R`,
   `wilco.spear.fun`; column set in `runfun.R`), it is a Wilcoxon test on counts divided by GMPR size factors, with no CLR and no
   covariates. The engine's Wilcoxon on CLR was scored against it.

These faults mean the affected lines are **not evidence about the engine's settings, in either direction**. Not checked: how many
representative sequences matched an engine feature; the Wallen paper and its code. The resistome V4 and V-E7(b) scorers were checked on
2026-11-30 for the same three kinds of fault (misread reference value, different feature level, different method); none was found in what could be checked; for V-E7(b)
the paper's feature level is inferred and its method settings were not verified, and for V4 only the saved tables could be checked
(limits recorded with each).

### Update, 2026-11-30 (after Wallen's scripts were read)

Seven of Wallen's analysis scripts (GitHub `zwallen/Wallen_DAMethodCompare_2021`, as deposited on 2026-11-30, read as web pages with the user's approval) were read after the note above was written. Where they differ, this update replaces the note's wording. Still no recorded line, verdict or outcome changes; this is diagnostic only.

- Item 2: the merge to genus is in the scripts (`tax_glom` at genus level, then a 10% prevalence filter over all samples, then each test). It is no longer only inferred from the files.
- Item 1: "-" marks a genus that LEfSe did not call, that has no LDA score, or whose BH-adjusted p is above 0.05. Wallen's own data set 1 summary code counts only the numeric values (32). So Wallen's LEfSe count includes a BH step that the engine's lefser does not have: 63 against 32 differs in selection rule as well as in feature level. How many genera the BH step removed cannot be read from the file.
- Wilcoxon on CLR: Wallen computed CLR after the filter, over the retained genera, with pseudocount 1, and tested with Kruskal-Wallis. The engine computes CLR over all features with pseudocount 0.5.
- The note's "Not checked" line now reads: the Wallen paper, the data set 2 summary script and the other method scripts. The scripts as deposited today may differ from those that produced the published tables.
