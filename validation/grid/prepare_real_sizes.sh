#!/usr/bin/env bash
# Fetches the Nearing et al. 2022 archive (figshare 14531724), checks it and extracts, for the listed studies only,
# the metadata file, the ASV table and the rarefied table (read for its sample names). Links are never extracted.
# From the repository root:  VAL=<work folder> bash validation/grid/prepare_real_sizes.sh <study list>
# Already have the archive? Point TARBALL at it. Afterwards: $VAL/nearing/Hackathon/Studies/<study>/
set -euo pipefail
: "${VAL:?set VAL}"; LIST="${1:?give a file with one study name per line}"
N="$VAL/nearing"; mkdir -p "$N/raw"; TARBALL="${TARBALL:-$N/raw/DA_COMPARE_DATA_21_03_08.tar.gz}"
SHA="${NEARING_SHA256:-53337642e26735fc138ed17089f6a467135719413bafbd1f9e5bff048c164b84}"
[ -s "$TARBALL" ] || curl -fL --retry 3 -o "$TARBALL" https://ndownloader.figshare.com/files/27857901
echo "$SHA  $TARBALL" | sha256sum -c - 2>/dev/null || echo "$SHA  $TARBALL" | shasum -a 256 -c -
W="$(mktemp -d)"; trap 'rm -rf "$W"' EXIT
tar -tzvf "$TARBALL" | awk '$1 ~ /^-/ {print $NF}' > "$W/files"     # ordinary files only
: > "$W/want"
while read -r s || [ -n "$s" ]; do
  [ -n "$s" ] || continue
  case "$s" in *[!A-Za-z0-9_]*) echo "not a study name: $s" >&2; exit 2 ;; esac
  grep -E "^Hackathon/Studies/$s/${s}_(ASVs_table\.tsv|ASVs_table_rare\.tsv|meta\.tsv|metadata\.tsv|metadata\.csv)$" "$W/files" >> "$W/want" \
    || { echo "the archive has no files for study: $s" >&2; exit 2; }
done < "$LIST"
tar -xzf "$TARBALL" -C "$N" -T "$W/want"
echo "extracted $(wc -l < "$W/want" | tr -d ' ') files into $N/Hackathon/Studies"
