#!/bin/sh
# Asks the original for the texts that it shows before each level (the boxes "Player Info",
# "Level Info" and "Extra Info"), and compares them with oracle/info.tsv.
# One line per level: name, then the lines of each box, separated by "|".
#
#   oracle/info.sh OUTDIR            compare
#   oracle/info.sh OUTDIR --update   write oracle/info.tsv
set -eu

REPO=$(cd "$(dirname "$0")/.." && pwd)
OUTDIR=${1:?usage: oracle/info.sh OUTDIR [--update]}
mkdir -p "$OUTDIR"

python3 "$REPO/oracle/jobs.py" info | "$REPO/oracle/run.sh" "$OUTDIR" > "$OUTDIR/info.tsv"

if [ "${2:-}" = "--update" ]; then
  cp "$OUTDIR/info.tsv" "$REPO/oracle/info.tsv"
  echo "oracle/info.tsv updated: $(wc -l < "$OUTDIR/info.tsv") levels"
elif cmp -s "$OUTDIR/info.tsv" "$REPO/oracle/info.tsv"; then
  echo "identical to oracle/info.tsv: $(wc -l < "$OUTDIR/info.tsv") levels"
else
  echo "differs from oracle/info.tsv:"
  diff "$REPO/oracle/info.tsv" "$OUTDIR/info.tsv" | head -20
  exit 1
fi
