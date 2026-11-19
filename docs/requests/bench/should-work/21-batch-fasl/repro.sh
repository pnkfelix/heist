#!/bin/sh
# main.fasl compiled together with fx26.fx is ~12x the size it is alone.
# Run after `bin/heist-compile ratfink`; works on a copy. FIXPT= for another build.
set -e
heist=$(cd "$(dirname "$0")/../../../../.." && pwd)
fixpt=${FIXPT:-$heist/fixpt/target/release/fixpt}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
cp -r "$heist/ratfink" "$heist/kit" "$heist/combo" "$tmp/"
cd "$tmp/ratfink"
"$fixpt" compile-file fx26.fx main.fx >/dev/null
echo "compile-file fx26.fx main.fx: main.fasl $(wc -c < main.fasl) bytes"
rm main.fasl
"$fixpt" compile-file main.fx >/dev/null
echo "compile-file main.fx:         main.fasl $(wc -c < main.fasl) bytes"
