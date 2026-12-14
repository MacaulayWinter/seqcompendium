#!/usr/bin/env bash
# Runs study number <task> of a study list on any machine, in the environment built by setup_env.sh.
#   VAL=<work folder> bash validation/grid/run_real_sizes.sh <study list> <task> [cores]
# Results: $VAL/${REAL_OUT:-results_real_sizes}/<study>/
set -euo pipefail
source validation/grid/need_conda.sh
: "${VAL:?set VAL}"; ENV_DIR="${SEQCOMP_ENV:-$VAL/env}"
LIST="${1:?study list}"; TASK="${2:?task number}"; CORES="${3:-1}"
STUDY="$(awk 'NF' "$LIST" | sed -n "${TASK}p")"; [ -n "$STUDY" ] || { echo "the list has no study number $TASK" >&2; exit 2; }
# shellcheck disable=SC1091
source "$(conda info --base)/etc/profile.d/conda.sh"; conda activate "$ENV_DIR"
source validation/grid/isolate_env.sh
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
export SEQCOMPENDIUM_TIMING_LOG=1   # one line per finished stage in the job log, so a killed task still shows how far it got
Rscript validation/real_sizes.R "$VAL/nearing/Hackathon/Studies" validation/real_sizes/studies.yaml "$VAL/${REAL_OUT:-results_real_sizes}" "$STUDY" "$CORES"
