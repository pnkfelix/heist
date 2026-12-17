#!/bin/sh
# Usage: run.sh [FIXPT]   (default: fixpt on the PATH).
fixpt=${1:-fixpt}
cd "$(dirname "$0")" || exit 2
for f in fails passes-region passes-none passes-other-name; do
  echo "== $f.fx"
  "$fixpt" check --module $f.fx 2>&1 | tail -2 | sed 's/^/check --module: /'
  "$fixpt" compile-file $f.fx 2>&1 | sed 's/^/compile-file:   /'
  rm -f $f.fasl
done
rm -f low.fasl
