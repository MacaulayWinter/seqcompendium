#!/bin/bash
# An EXAMPLE SLURM launcher: one array task per size of validation/size_curve/sizes.yaml. Account, partition, mail
# settings and the cores and memory each size needs come from your own command line (command-line options override the
# defaults below), never from this file. Submit from the repository root, for example:
#   VAL=<work folder> sbatch --export=ALL --array=1-4 validation/grid/slurm_size_curve_example.sbatch
# Cores, memory and time per size: validation/size_curve/README.md. Check the real peak afterwards with the scheduler (MaxRSS).
#SBATCH --job-name=seqcomp-size
#SBATCH --cpus-per-task=4
#SBATCH --mem=32G
#SBATCH --time=2-00:00:00
#SBATCH --output=seqcomp-size_%A_%a.log
set -euo pipefail
bash validation/grid/run_size_curve.sh "$SLURM_ARRAY_TASK_ID" "$SLURM_CPUS_PER_TASK"
