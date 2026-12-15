#!/usr/bin/env bash
# Runs size number <task> of the sizes table on any machine, in the environment built by setup_env.sh.
#   VAL=<work folder> bash validation/grid/run_size_curve.sh <task> [cores] [sizes table]
# Results: $VAL/${SIZE_OUT:-results_size_curve}/<size>/    (invented data only: nothing to download or prepare)
set -euo pipefail
source validation/grid/need_conda.sh
: "${VAL:?set VAL}"; ENV_DIR="${SEQCOMP_ENV:-$VAL/env}"
TASK="${1:?task number}"; CORES="${2:-1}"; TABLE="${3:-validation/size_curve/sizes.yaml}"
# shellcheck disable=SC1091
source "$(conda info --base)/etc/profile.d/conda.sh"; conda activate "$ENV_DIR"
source validation/grid/isolate_env.sh
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
export SEQCOMPENDIUM_TIMING_LOG=1   # one line per finished stage in the job log, so a killed task still shows how far it got
Rscript validation/size_curve.R "$TABLE" "$VAL/${SIZE_OUT:-results_size_curve}" "$TASK" "$CORES"
