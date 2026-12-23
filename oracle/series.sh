#!/bin/sh
# Plays 300 games of six levels each with the oracle: the same players go from one
# level to the next, and some leave on the way. Compares the results of the 1800
# levels (number of frames, winning team, hashes of the final state, of the level
# configuration and of the state before the first frame) with oracle/series.sums.
#
#   oracle/series.sh OUTDIR            compare with oracle/series.sums
#   oracle/series.sh OUTDIR --update   rewrite oracle/series.sums
#
# The traces (hashes only, about 30 MB) stay in OUTDIR.
set -eu

REPO=$(cd "$(dirname "$0")/.." && pwd)
OUTDIR=${1:?usage: oracle/series.sh OUTDIR [--update]}
mkdir -p "$OUTDIR"

python3 "$REPO/oracle/jobs.py" series > "$OUTDIR/series.jobs"
"$REPO/oracle/run.sh" "$OUTDIR" < "$OUTDIR/series.jobs" > "$OUTDIR/series.out"
python3 "$REPO/oracle/jobs.py" sums "$OUTDIR/series.jobs" "$OUTDIR/series.out" > "$OUTDIR/series.sums"

if [ "${2:-}" = "--update" ]; then
  cp "$OUTDIR/series.sums" "$REPO/oracle/series.sums"
  echo "oracle/series.sums updated: $(wc -l < "$OUTDIR/series.sums") levels"
elif cmp -s "$OUTDIR/series.sums" "$REPO/oracle/series.sums"; then
  echo "series identical to oracle/series.sums: $(wc -l < "$OUTDIR/series.sums") levels"
else
  echo "series differ from oracle/series.sums:"
  diff "$REPO/oracle/series.sums" "$OUTDIR/series.sums" | head -20
  exit 1
fi
