#!/bin/sh
# Reads all the image files of assets/image with the code of the original, and compares
# the result (sizes, hashes of the pixels) with oracle/media.sums.
#
#   oracle/media.sh OUTDIR            compare
#   oracle/media.sh OUTDIR --update   write oracle/media.sums
set -eu

REPO=$(cd "$(dirname "$0")/.." && pwd)
OUTDIR=${1:?usage: oracle/media.sh OUTDIR [--update]}
mkdir -p "$OUTDIR"

python3 "$REPO/oracle/jobs.py" media | "$REPO/oracle/run.sh" "$OUTDIR" > "$OUTDIR/media.sums"

if [ "${2:-}" = "--update" ]; then
  cp "$OUTDIR/media.sums" "$REPO/oracle/media.sums"
  echo "oracle/media.sums updated: $(wc -l < "$OUTDIR/media.sums") files"
elif cmp -s "$OUTDIR/media.sums" "$REPO/oracle/media.sums"; then
  echo "identical to oracle/media.sums: $(wc -l < "$OUTDIR/media.sums") files"
else
  echo "differs from oracle/media.sums:"
  diff "$REPO/oracle/media.sums" "$OUTDIR/media.sums" | head -20
  exit 1
fi
