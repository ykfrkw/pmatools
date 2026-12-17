#!/bin/sh
# Runs reproduce.R twice in separate R processes and compares the SHA-256
# manifests of the CSV outputs. Run from the repository root.
set -eu
OUT=paper/medrxiv/analysis/output
Rscript paper/medrxiv/analysis/reproduce.R >/dev/null 2>&1
cp "$OUT/SHA256SUMS.txt" "$OUT/SHA256SUMS.run1.txt"
Rscript paper/medrxiv/analysis/reproduce.R >/dev/null 2>&1
if cmp -s "$OUT/SHA256SUMS.txt" "$OUT/SHA256SUMS.run1.txt"; then
  echo "identical: two independent runs produced byte-identical CSV outputs"
else
  echo "DIFFERENT"; diff "$OUT/SHA256SUMS.run1.txt" "$OUT/SHA256SUMS.txt"; exit 1
fi
rm "$OUT/SHA256SUMS.run1.txt"
