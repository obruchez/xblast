#!/bin/sh
# Plays five games on each level (the 1188 original ones and the test levels of
# oracle/levels) with the oracle and compares the
# results (number of frames, winning team, hashes of the final state, of the
# level configuration and of the state before the first frame) with
# oracle/sweep.sums.
#
#   oracle/sweep.sh OUTDIR            compare with oracle/sweep.sums
#   oracle/sweep.sh OUTDIR --update   rewrite oracle/sweep.sums
#
# The traces (hashes only, about 85 MB) stay in OUTDIR.
set -eu

REPO=$(cd "$(dirname "$0")/.." && pwd)
OUTDIR=${1:?usage: oracle/sweep.sh OUTDIR [--update]}
mkdir -p "$OUTDIR"

python3 "$REPO/oracle/jobs.py" sweep > "$OUTDIR/sweep.jobs"
"$REPO/oracle/run.sh" "$OUTDIR" < "$OUTDIR/sweep.jobs" > "$OUTDIR/sweep.out"

# one line per job: NAME FRAMES LASTTEAM HASH CONFIG START SCENE STALE, or NAME CRASH, or NAME HANG
sed -e 's/.*out=\/out\/\([^ ]*\)\.trace.*/\1/' "$OUTDIR/sweep.jobs" > "$OUTDIR/sweep.names"
sed -e 's/^OK level=[^ ]* frames=\([0-9]*\) lastTeam=\([-0-9]*\) hash=\([0-9a-f]*\) config=\([0-9a-f]*\) start=\([0-9a-f]*\) scene=\([0-9a-f]*\) stale=\([0-9]*\)$/\1 \2 \3 \4 \5 \6 \7/' \
    -e 's/^CRASH .*/CRASH/' -e 's/^HANG .*/HANG/' "$OUTDIR/sweep.out" > "$OUTDIR/sweep.results"
paste -d' ' "$OUTDIR/sweep.names" "$OUTDIR/sweep.results" > "$OUTDIR/sweep.sums"

if [ "${2:-}" = "--update" ]; then
  cp "$OUTDIR/sweep.sums" "$REPO/oracle/sweep.sums"
  echo "oracle/sweep.sums updated: $(wc -l < "$OUTDIR/sweep.sums") jobs"
elif cmp -s "$OUTDIR/sweep.sums" "$REPO/oracle/sweep.sums"; then
  echo "sweep identical to oracle/sweep.sums: $(wc -l < "$OUTDIR/sweep.sums") jobs"
else
  echo "sweep differs from oracle/sweep.sums:"
  diff "$REPO/oracle/sweep.sums" "$OUTDIR/sweep.sums" | head -20
  exit 1
fi
