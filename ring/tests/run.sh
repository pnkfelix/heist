#!/bin/sh
# ring's tests, of two kinds, each checked by `fixpt check` (refused at
# nothing, both checkers agreeing) and run by `fixpt run`:
#   NAME-test.fx here    its asserts fail the run on a wrong answer, and it
#                        ends by writing "NAME: ok"
#   ../examples/NAME.fx  what it prints (a graph's literal, `#Lsvg"…"`, or
#                        several) is compared with ../examples/NAME.out.
#                        UPDATE=1 writes them: look at the pictures first
#                        (docs/ring.md, "Tests").
#   run.sh [NAME …]    those tests; all if none named
here=$(cd "$(dirname "$0")" && pwd)
ex="$here/../examples"
fixpt="$here/../../fixpt/target/release/fixpt"
status=0
if [ $# -eq 0 ]; then
  set --
  for f in "$here"/*-test.fx; do set -- "$@" "$(basename "$f" -test.fx)"; done
  for f in "$ex"/*.fx; do set -- "$@" "$(basename "$f" .fx)"; done
fi
for n in "$@"; do
  if [ -e "$here/$n-test.fx" ]; then dir="$here"; t="$n-test.fx"; unit=1
  elif [ -e "$ex/$n.fx" ]; then dir="$ex"; t="$n.fx"; unit=
  else echo "FAIL $n: no such test"; status=1; continue; fi
  checked=$(cd "$dir" && "$fixpt" check "$t" 2>&1)
  if printf '%s\n' "$checked" | grep -q '^!' || ! printf '%s\n' "$checked" | grep -q '^; both checkers agree$'; then
    echo "FAIL $n: check"; printf '%s\n' "$checked" | grep -v '^define \|^(' | sed 's/^/  /'; status=1; continue
  fi
  if [ -n "$unit" ]; then
    ran=$(cd "$dir" && "$fixpt" run "$t" 2>&1); code=$?
    if [ $code -eq 0 ] && [ "$ran" = "$n: ok" ]; then echo "ok   $n"
    else echo "FAIL $n: run (exit $code)"; printf '%s\n' "$ran" | sed 's/^/  /'; status=1; fi
  else
    got=$(cd "$dir" && "$fixpt" run "$t" 2>&1; echo "[exit $?]")
    if [ -n "$UPDATE" ]; then printf '%s\n' "$got" > "$ex/$n.out"; echo "wrote $n.out"
    elif [ "$got" = "$(cat "$ex/$n.out" 2>/dev/null)" ]; then echo "ok   $n"
    else echo "FAIL $n: what it prints differs from $n.out"; status=1; fi
  fi
done
exit $status
