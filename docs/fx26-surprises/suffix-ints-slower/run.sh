#!/bin/sh
# FIXPT=path/to/fixpt ./run.sh : seconds (the least of three) for each size.
here=$(cd "$(dirname "$0")" && pwd)
FIXPT=${FIXPT:-$here/../../../fixpt/target/release/fixpt}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
for bytes in 4096 16777216; do
  for f in suffix indexed bytes bytes32 flat array; do
    sed "s/BYTES/$bytes/" "$here/$f.fx" > "$tmp/$f.fx"
    python3 - "$FIXPT" "$tmp/$f.fx" "$f" "$bytes" <<'PY'
import subprocess, sys, time
best = None
for _ in range(3):
    a = time.time(); r = subprocess.run([sys.argv[1], "run", sys.argv[2]], capture_output=True, text=True); d = time.time() - a
    best = d if best is None else min(best, d)
print("%9s bytes  %-6s  %5.2f s  %s" % (sys.argv[4], sys.argv[3], best, (r.stdout + r.stderr).strip()[:60]))
PY
  done
done
