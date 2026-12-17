#!/bin/sh
# Each program run directly, then dumped and resumed: both should exit 0.
# FIXPT=path/to/fixpt ./run.sh        (default: Heist's vendored build)
here=$(cd "$(dirname "$0")" && pwd)
FIXPT=${FIXPT:-$here/../../../fixpt/target/release/fixpt}
tmp=$(mktemp -d)
for p in 1-set-after-resume 2-found-before-missing-after; do
  "$FIXPT" run "$here/$p.fx"; a=$?
  "$FIXPT" dump "$tmp/$p.img" "$here/$p.fx"
  "$FIXPT" resume "$tmp/$p.img"; b=$?
  echo "$p: run exits $a, resume exits $b"
done
rm -rf "$tmp"
