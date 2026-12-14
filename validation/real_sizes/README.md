# Real-size robustness runs

Does the engine finish, stop with a reason, or fail on real 16S tables of many sizes, and at what cost in time and
memory? **This is not a validation mark and compares nothing with any paper.** Kept per study: `outcome.tsv`,
`errors.csv`, `step_timings.tsv`, `run_settings.yaml`, `engine.yaml`. Counts, calls and reports are deleted.
Error messages may name features.

Data: Nearing et al. 2022 (doi:10.1038/s41467-022-28034-z), figshare 14531724. Never committed.

`studies.yaml` says how to read each study folder of the archive: metadata file, group column, reference level and
sample set. It holds no data and no sizes; the engine is given the features present in at least 10% of the samples. All are
two-group snapshot comparisons, so longitudinal, blocked, covariate, control and denominator paths are **not** tested.

A study that leads to a code change has been developed against: do not use it later as a blind reference. Which studies
to hold back is decided before the list is written; the scripts have no rule built in.

## Held-back studies (rule chosen 2026-12-14, before any real-size run)

Take the folder names in `studies.yaml`, leave out `ArcticFireSoils`, `ArcticFreshwaters` (already used by V-E3b) and
`ob_zupancic` (unreadable), sort the remaining 36 in C-locale order and hold back every third one (positions 3, 6, ...,
36). Then move `GWMC_ASIA_NA` to the run list (changed 2026-12-14, before any real-size run): it shares 711 of its 864
sample names with `GWMC_HOT_COLD`, which is run, so it could not be a blind study. That gives 25 to run and 11 held back.
Do not run the engine on a held-back study or open its results. No other held-back study shares a sample name with a run
study (names only: the same sample under two names would not be found). This prints the run list:

```bash
grep -E '^[A-Za-z0-9_]+:$' validation/real_sizes/studies.yaml | tr -d : | grep -vxE 'ArcticFireSoils|ArcticFreshwaters|ob_zupancic' | LC_ALL=C sort | awk 'NR%3!=0 || $0=="GWMC_ASIA_NA"'
```

Not fully blind: for `Blueberry` and `MALL`, values from the paper's study-description sheet (including its effect size
per study) were displayed while the runs were being planned. Every table, held back or not, was also read once to write
its input files and check their size. The engine was not run on any of them.

1. Write a study list, one folder name per line.
2. `VAL=<work folder> bash validation/grid/prepare_real_sizes.sh <list>`
3. Set up the environment and engine as in `validation/grid/README.md`.
4. One task: `VAL=<work folder> bash validation/grid/run_real_sizes.sh <list> 1 4`
   (SLURM: `slurm_real_sizes_example.sbatch`). Start with the smallest study as a rehearsal.

`peak_gb_main_process` does not count forked workers; use the scheduler's peak (for example `MaxRSS`) for the job.
A task killed by time or memory leaves `outcome.tsv` saying `started`; its job log shows the stages that ended.
