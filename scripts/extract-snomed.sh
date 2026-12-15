#!/usr/bin/env bash
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

zip=${1:?usage: extract-snomed.sh <release.zip> [outdir]}
root=$(cd "$(dirname "$0")/.." && pwd)

# The five Snapshot files the loader consumes.
patterns=(
  'Snapshot/Terminology/sct2_Concept_Snapshot'
  'Snapshot/Terminology/sct2_Relationship_Snapshot'
  'Snapshot/Terminology/sct2_Description_Snapshot'
  'Snapshot/Refset/Language/der2_cRefset_LanguageSnapshot'
  'Snapshot/Refset/Content/der2_Refset_SimpleSnapshot'
)

mapfile -t entries < <(unzip -Z1 "$zip")

matches=()
for p in "${patterns[@]}"; do
  found=0
  for e in "${entries[@]}"; do
    case $e in
      *"$p"*.txt) matches+=("$e"); found=1 ;;
    esac
  done
  if [ "$found" -eq 0 ]; then
    echo "error: no entry matching $p in $zip" >&2
    exit 1
  fi
done

# Release date from the first matched file name (…_YYYYMMDD.txt),
# edition from the zip name (SnomedCT_InternationalRF2_… -> international).
date=$(basename "${matches[0]}" | grep -oE '[0-9]{8}\.txt$' | cut -c1-8)
edition=$(basename "$zip" | sed -nE 's/^SnomedCT_([A-Za-z]+)RF2_.*/\1/p' \
            | tr '[:upper:]' '[:lower:]')
out=${2:-$root/data/snomed/${edition:-unknown}-${date:-unknown}}

mkdir -p "$out"
for e in "${matches[@]}"; do
  f=$out/$(basename "$e").zst
  echo "extracting $(basename "$e") ..."
  unzip -p "$zip" "$e" | zstd -T0 -12 -q -f -o "$f"
done

zstd -t -q "$out"/*.zst
echo "done: $(ls "$out"/*.zst | wc -l) files in $out"
