#!/usr/bin/env bash
# Runs the arms of mark V-E10c for the bundles named on the command line, one R process per run (section 15.3).
#   LIB_NEW=<library with the engine under test> LIB_BASE=<library with the step 1 merge commit> OUT=<results folder> \
#     bash validation/ve10c/run_marks.sh [fresh] <bundle> [<bundle> ...]
# `fresh` uses the same bundles with every seed + 500000 (the confirmation after a fail). Runs that finished are skipped,
# so the script can be started again. Run it in a container limited to --memory=10g with at least 3 processors.
set -uo pipefail
: "${LIB_NEW:?}"; : "${LIB_BASE:?}"; : "${OUT:?}"
here="$(cd "$(dirname "$0")" && pwd)"; FLAG=""; [ "${1:-}" = "fresh" ] && { FLAG="fresh"; shift; }
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
run() { # <bundle> <run name> <library> <cores> <flags>
  local d="$OUT/$1/$2"; [ -f "$d/.done" ] && return 0
  R_LIBS="$3" Rscript "$here/run_one.R" "$1" "$4" "$d" "$5" && touch "$d/.done" || echo "RUN FAILED $1 $2"
}
for b in "$@"; do
  echo "=== $(date '+%F %T') $b"
  run "$b" base_c1 "$LIB_BASE" 1 "$FLAG"
  run "$b" new_c1  "$LIB_NEW"  1 "$FLAG"
  run "$b" new_c2  "$LIB_NEW"  2 "$FLAG"
  run "$b" new_c4  "$LIB_NEW"  4 "$FLAG"
  run "$b" new_c4s "$LIB_NEW"  4 "${FLAG:+$FLAG,}shuffle"
  run "$b" new_c4b "$LIB_NEW"  4 "$FLAG"
  for r in base_c1 new_c2 new_c4 new_c4s; do
    printf '%s %s vs new_c1: ' "$b" "$r"; Rscript "$here/compare.R" "$OUT/$b/$r" "$OUT/$b/new_c1" 2>&1 | tail -1
  done
  printf '%s new_c4b vs new_c4: ' "$b"; Rscript "$here/compare.R" "$OUT/$b/new_c4b" "$OUT/$b/new_c4" 2>&1 | tail -1
done
