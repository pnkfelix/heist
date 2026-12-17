#!/bin/sh
# The measurements of ../bdd.md: seconds, the least of three, of whole
# runs (start-up and the making of the arrays in each: the N=4 rows say
# how much). Needs kit/bdd.fasl (bin/heist-compile kit) and rustc.
#   docs/bdd/run.sh [N]     queens of N (10)
here=$(cd "$(dirname "$0")" && pwd)
fixpt=$here/../../fixpt/target/release/fixpt
n=${1:-10}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
t() { python3 - "$@" <<'PY'
import subprocess, sys, time
best = None
for _ in range(3):
    a = time.time(); r = subprocess.run(sys.argv[2:], capture_output=True, text=True); d = time.time() - a
    best = d if best is None else min(best, d)
print("  %6.2f s  %-34s %s" % (best, sys.argv[1], (r.stdout + r.stderr).strip()[:70]))
PY
}
cd "$here" || exit 1
for k in 4 "$n"; do
  echo "queens of $k"
  for f in queens kernel kernel-scattered kernel-suffix; do
    sed "s/(define N int 10)/(define N int $k)/" $f.fx > "$tmp/$f.fx"
    sed -i "s|\"../../kit/bdd.fx\"|\"$here/../../kit/bdd.fx\"|" "$tmp/$f.fx"
    t "$f.fx" "$fixpt" run "$tmp/$f.fx"
  done
done
rustc -O -o "$tmp/kernel" kernel.rs 2>/dev/null &&
  { echo "the kernel in Rust (its own clock, the arrays' making not in it): scattered, then by the greater child"
    "$tmp/kernel" "$n" 23 20 0; "$tmp/kernel" "$n" 23 20 4; }
echo "a diagram of 124 nodes evaluated 5,000,000 times"
for w in none walk stage-only code; do
  sed "s/WHICH/$w/; s|\"../../kit/bdd.fx\"|\"$here/../../kit/bdd.fx\"|" evaluate.fx > "$tmp/ev-$w.fx"
  t "evaluate.fx ($w)" "$fixpt" run "$tmp/ev-$w.fx"
done
