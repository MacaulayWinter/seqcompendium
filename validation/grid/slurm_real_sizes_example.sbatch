#!/bin/bash
# An EXAMPLE SLURM launcher: one array task per line of a study list. Account, partition and mail settings come from
# your own command line, never from this file. Submit from the repository root:
#   VAL=<work folder> sbatch --export=ALL --array=1-<lines in the list> validation/grid/slurm_real_sizes_example.sbatch <study list>
# Large studies can take days: choose a partition whose limit covers --time.
#SBATCH --job-name=seqcomp-real
#SBATCH --cpus-per-task=4
#SBATCH --mem=64G
#SBATCH --time=14-00:00:00
#SBATCH --output=seqcomp-real_%A_%a.log
set -euo pipefail
bash validation/grid/run_real_sizes.sh "${1:?study list}" "$SLURM_ARRAY_TASK_ID" "$SLURM_CPUS_PER_TASK"
