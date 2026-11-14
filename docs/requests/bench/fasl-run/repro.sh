#!/bin/sh
# docs/requests/bench/fasl-run/repro.sh: `fixpt run` of ratfink.fx's modules
# up to main.fx, with main.fasl and without (docs/requests/fixpt-fasl-run.md).
# Run after `bin/heist-compile ratfink`. Works on a copy; changes nothing.
#   => on fcb33f0b: with main.fasl, killed at 120 s; without, 0.7 s.
#      On 4e130166: 5.3 s either way (it loads all from source).
heist=$(cd "$(dirname "$0")/../../../.." && pwd)
fixpt=${FIXPT:-$heist/fixpt/target/release/fixpt}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
cp -a "$heist/ratfink" "$heist/kit" "$tmp/"
head -21 "$tmp/ratfink/ratfink.fx" > "$tmp/ratfink/upto-main.fx"
t() { s=$(date +%s.%N); (cd "$tmp/ratfink" && timeout 120 "$fixpt" run upto-main.fx >/dev/null 2>&1); c=$?
      printf '%s: %.2f s (exit %s)\n' "$1" "$(echo "$(date +%s.%N) - $s" | bc)" $c; }
t "with main.fasl"
rm "$tmp/ratfink/main.fasl"
t "without main.fasl"
