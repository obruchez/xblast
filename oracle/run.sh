#!/bin/sh
# Runs the oracle in its container.
#
#   oracle/run.sh OUTDIR < JOBS
#
# JOBS holds one job per line (see oracle_main.c); the trace files are written to
# OUTDIR, which the jobs name /out. The image and the binary are built when they
# are missing or older than their sources.
set -eu

REPO=$(cd "$(dirname "$0")/.." && pwd)
OUTDIR=${1:?usage: oracle/run.sh OUTDIR < JOBS}
IMAGE=xblast-oracle
BUILD="$REPO/oracle/build"

mkdir -p "$OUTDIR" "$BUILD"
OUTDIR=$(cd "$OUTDIR" && pwd)

if ! docker image inspect "$IMAGE" >/dev/null 2>&1; then
  docker build -q -t "$IMAGE" "$REPO/oracle" >/dev/null
fi

if [ ! -x "$BUILD/xblast-oracle" ] || [ -n "$(find "$REPO/oracle/src" "$REPO/oracle/build.sh" -newer "$BUILD/xblast-oracle" 2>/dev/null)" ]; then
  docker run --rm -v "$REPO:/repo:ro" -v "$BUILD:/build" "$IMAGE" \
    /repo/oracle/build.sh /build/xblast-oracle >&2
fi

# The game writes its configuration to $HOME: a directory that dies with the container.
# It reads all its levels from one directory: the original levels and the test levels.
# The images are only read by the "media" lines (see media.c).
docker run --rm -i -e HOME=/tmp/home \
  -v "$BUILD:/build:ro" -v "$REPO/assets/levels:/levels/original:ro" \
  -v "$REPO/oracle/levels:/levels/test:ro" -v "$REPO/assets/image:/data/image:ro" \
  -v "$OUTDIR:/out" \
  "$IMAGE" sh -c 'mkdir -p /tmp/home /data/level \
    && cp /levels/original/*.xal /levels/test/*.xal /data/level/ \
    && /build/xblast-oracle 2>/out/oracle.log'
