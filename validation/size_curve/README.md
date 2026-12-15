# Invented size-curve runs (job 6)

How do the engine's **time and memory grow** with the number of samples and features, does it **stay up** (finish, or
stop with a reason), and are the outputs **byte-identical at 1 core and at N cores**? **This is not a validation mark. It
compares nothing with any paper and never counts towards a version tag.** The data are invented from the engine's small
toy bundle by `validation/R/size_bits.R`; nothing is downloaded and no research data is involved.

## What a task does

One array task = one line (size) of `sizes.yaml`, in file order. It invents the bundle (fixed seed), runs the engine once
at the cores the launcher gives it and, where the size says `compare_one_core: "yes"` and cores > 1, runs it again at
1 core and compares every CSV the engine wrote, byte for byte (no tolerance, as in V-E10b). Then it deletes everything
except these files in `$VAL/results_size_curve/<size>/`:

| File | What it is |
|---|---|
| `outcome.tsv` | size asked and made, cores, outcome (`finished`, `stopped_by_design`, `error_in_bundle`, `error_in_engine`; `started` = killed by time or memory), seconds, 1-core seconds, identity result, engine version, CPU |
| `errors.csv`, `step_timings.tsv`, `run_settings.yaml`, `engine.yaml` | the engine's own provenance files (where the run got far enough to write them) |
| `identity.tsv`, `csv_md5.tsv`, `csv_md5_1core.tsv`, `step_timings_1core.tsv`, `run_settings_1core.yaml` | only where a 1-core comparison was run: md5 of every CSV in both runs, and the 1-core run's times and settings |

Counts, leads and reports are deleted. Error messages may name invented features only.

## The sizes (`sizes.yaml`)

Each entry names a toy variant, the study samples and features wanted and a seed. `main` is **longitudinal** (subjects
sampled at 2 timepoints, with a denominator, blanks and a mock); `adjust` is a **snapshot** (one timepoint, two
predictors, group and diet). Limits asked for: longitudinal up to 500 samples and 1,000 features; snapshot up to 2,000
samples. The table has 8 longitudinal and 8 snapshot sizes; samples (30 to 2,000) and features (30 to 1,000) form a grid.

How a bundle is grown (so you know what it can and cannot show):
- **Samples:** the nearest whole number of copies of the toy's study samples (24 for `main`, 20 for `adjust`), so the
  made number is a multiple of that (the asked and made numbers are both in `outcome.tsv`). Each copy has new sample
  and subject names and counts redrawn as Poisson around the toy's. Blanks and the mock are kept once.
- **Features:** the toy's 30, plus invented noise features (negative binomial, each with its own mean, no group effect). Only the toy's 30
  carry a planted effect. The denominator is the toy's, so it does not include the extra features' reads.
- The engine runs with its **production settings** (R-SIMREP 100 and so on). An entry may add `simrep` and `chancerep`
  to run the override and chance checks with fewer simulated data sets, which makes it faster and so not comparable
  with a production run; none of the committed entries does.

## Narrower than comprehensive

- Invented data from one small generator: counts are far tidier than real tables, and **time and memory on real tables of the
  same size can be very different** (real tables are sparser, with heavier tails). Do not quote these numbers as the
  cost of a real study. The curve says how cost grows, not what a given study will cost.
- Only two designs (longitudinal with 2 timepoints; one-timepoint snapshot), one group predictor (plus diet in snapshot), no
  blocks, no mock composition, no proportions layer, no tree or set columns. Other paths are not timed.
- Copies of a sample are not independent samples, and the extra features carry no signal, so nothing here says whether
  the engine **finds** anything at these sizes (that is validation, not this job).
- Identity is checked only for sizes marked `compare_one_core`, at the one core count you give. It covers CSVs only
  (the report and figures are not compared).
- `peak_gb_main_process` is the main R process only (Linux); forked workers are not counted. Use the scheduler's peak
  (`sacct -j <job> --format=JobID,MaxRSS,Elapsed,State`) for memory.
- A task killed by time or memory leaves `outcome.tsv` saying `started`; its job log shows the stages that ended.
- Tests: `validation/tests/test-size-curve.R`. The bundle, table, identity-check and no-ISCA-detail tests run without the
  engine; the two tests that run the engine need it installed (container or the grid environment) and were not run on
  the Mac host.

## Running it

1. Set up the environment and engine as in `validation/grid/README.md` (`setup_env.sh`).
2. Rehearsal, one task on the smallest size: `VAL=<work folder> bash validation/grid/run_size_curve.sh 1 2`
   (a task number, then cores).
3. The whole table: `VAL=<work folder> sbatchm --export=ALL --array=1-16 <your options> validation/grid/slurm_size_curve_example.sbatch`
   (`slurm_size_curve_example.sbatch` is an example; the cores and memory per size are your command-line options).
   `bash -c 'Rscript validation/size_curve.R validation/size_curve/sizes.yaml list | cat -n'` prints the task numbers.

## Estimates of cost (guesses, not measurements)

Anchors: on the Mac, with the override settings cut to 6 simulated data sets (not production), an invented 27-sample, 30-feature
longitudinal run took 28 s and a 23-sample 400-feature snapshot 2,670 s; 368 samples of the snapshot at 30 features took about 3 h
on 4 cores. With production settings the override check dominates and costs roughly 16 times more of its share. Real tables
under production settings: 936 samples x 346 features about 20 h on one core, 147 x 3,656 about 40 h. Nothing here has been
run at the sizes in the table with production settings, so these are **estimates with wide error**:

| Sizes | Cores | Memory to ask for | Time to ask for | Estimated run time |
|---|---|---|---|---|
| `*_s_*` (48 to 100 samples, 30 to 100 features) | 4 | 8 G | 1 day | hours |
| `*_m_*` (120 to 300 samples, 100 to 300 features) | 4 | 16 G | 3 days | about 1 to 2 days |
| `*_l_*` (240 to 600 samples, 300 to 1,000 features) | 4 | 32 G | 14 days | several days |
| `*_xl_*`, `*_xxl_*` (500 to 2,000 samples, 300 to 1,000 features) | 4 | 64 G | longest your partition allows | possibly more than 14 days; the largest may not finish |

A task with `compare_one_core: "yes"` runs the engine twice, so ask for about twice the time. Leave the largest sizes to last:
if they do not finish, `outcome.tsv` and the job log still show how far they got, which is itself part of the curve.
