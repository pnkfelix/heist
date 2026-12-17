#!/bin/sh
# Usage: run.sh [FIXPT]   (default: fixpt on the PATH).
fixpt=${1:-fixpt}
cd "$(dirname "$0")" || exit 2
for f in fails fails-module passes-no-empty-list passes-module passes-same-file passes-quoted; do
  echo "== $f.fx"
  echo "check:          $("$fixpt" check $f.fx 2>&1 | tail -1)"
  echo "check --module: $("$fixpt" check --module $f.fx 2>&1 | tail -1)"
  "$fixpt" compile-file $f.fx 2>&1 | sed 's/^/compile-file:   /'
  rm -f $f.fasl
done
rm -f lib.fasl
