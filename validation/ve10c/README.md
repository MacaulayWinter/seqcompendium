# V-E10c: parallel leave-one-out (validation/PREREGISTRATION.md section 15)

Invented data only; nothing here reads a study. The ten bundles are made by `bundles.R` (committed before the first run).

- `run_one.R <bundle> <cores> <out> [fresh,shuffle]`: one run in its own R process; keeps the `.csv` files, `run_settings.yaml`,
  `step_timings.tsv` and `engine.yaml`.
- `compare.R <A> <B>`: same `.csv` file set and the same md5 for each file.
- `run_marks.sh`: for each bundle, the step 1 merge commit at 1 core (`base_c1`), the engine under test at 1, 2 and 4 cores,
  at 4 with the tasks handed out in a shuffled order (`new_c4s`) and at 4 again (`new_c4b`), then every comparison of the arms.
- `report.R <results>`: arms, refitted leads per stage and method, workers reached, seconds per leave-one-out step.

Container: `--memory=10g`, at least 3 processors. The `seqcompendium.ram_gb` hook is not used.
