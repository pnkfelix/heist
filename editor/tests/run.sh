#!/bin/sh
# The editor's module tests, on Heist's own build of Fixpt (fixpt/).
# A test passes if it prints no line starting with FAIL and exits 0.
#   run.sh [NAME-test.fx …]    those tests; all if none named
here=$(cd "$(dirname "$0")" && pwd)
fixpt="$here/../../fixpt/target/release/fixpt"
[ -x "$fixpt" ] || { echo "build fixpt first: (cd fixpt && cargo build --release -p fixpt-cli)"; exit 2; }
status=0
[ $# -gt 0 ] || set -- "$here"/*-test.fx
for t in "$@"; do
  t="$here/$(basename "$t")"
  # A test that uses the editor's files says which (`;;; needs: a.fx …`),
  # and its arguments (`;;; args: …`). It runs in editor/, after a prelude
  # that makes the modules of editor.fx up to the last file it needs (each
  # made of all those before it) and includes them.
  needs=$(sed -n 's/^;;; needs: //p' "$t")
  args=$(sed -n 's/^;;; args: //p' "$t")
  if [ -n "$needs" ]; then
    last=$(basename "${needs##* }" .fx)
    prelude="$here/../prelude-$$.fx"
    # The editor is made in layers (editor.fx: bundles lower.fx, mid.fx,
    # upper.fx): the bundles up to the one that makes the last file needed,
    # then each module up to that file, named from its bundle and included.
    bundle_of() { grep -l "^(define m-$1 " "$here"/../lower.fx "$here"/../mid.fx "$here"/../upper.fx | head -1 | xargs basename | sed 's/\.fx$//'; }
    lastb=$(bundle_of "$last")
    { sed -n "1,/^(define m-$lastb /p" "$here/../editor.fx" | grep "^(define m-"
      for f in $(cat "$here/../program"); do
        m=$(basename "$f" .fx)
        b=$(bundle_of "$m" 2>/dev/null)
        [ -n "$b" ] && echo "(define m-$m m-$b::m-$m)" && echo "(include m-$m)"
        [ "$m" = "$last" ] && break
      done
    } > "$prelude"
    out=$(cd "$here/.." && "$fixpt" run "$(basename "$prelude")" "tests/$(basename "$t")" -- $(for a in $args; do echo "tests/$a"; done) 2>&1)
    code=$?
    rm -f "$prelude"
  else
    out=$(cd "$here" && "$fixpt" run "$(basename "$t")" 2>&1)
    code=$?
  fi
  # The notes of globals redefined across the files, dropped.
  out=$(printf '%s\n' "$out" | grep -v '^; ' || true)
  if [ $code -ne 0 ] || echo "$out" | grep -q '^FAIL'; then
    # Where the test ran, as make says it, for M-x compile's next-error.
    if [ -n "$needs" ]; then dir="$here/.."; else dir="$here"; fi
    echo "FAIL $(basename "$t") (exit $code)"
    echo "run.sh: Entering directory '$(cd "$dir" && pwd)'"
    echo "$out" | sed 's/^/  /'
    echo "run.sh: Leaving directory '$(cd "$dir" && pwd)'"
    status=1
  else
    echo "ok   $(basename "$t")"
  fi
done
exit $status
