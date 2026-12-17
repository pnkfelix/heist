#!/bin/sh
# FIXPT=path/to/fixpt ./run.sh : each program's exit status and everything it wrote.
here=$(cd "$(dirname "$0")" && pwd)
FIXPT=${FIXPT:-$here/../../../fixpt/target/release/fixpt}
cd "$here" || exit 1
rm -f ./*.fasl
for f in uses-plain.fx uses-field.fx; do
  out=$("$FIXPT" run $f 2>&1); echo "$f: exit $?, wrote: ${out:-nothing}"
done
"$FIXPT" compile-file "$here/field.fx" >/dev/null 2>&1
out=$("$FIXPT" run uses-field.fx 2>&1); echo "uses-field.fx, field.fx from its .fasl: exit $?, wrote: ${out:-nothing}"
rm -f ./*.fasl
