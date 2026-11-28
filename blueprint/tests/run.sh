#!/bin/sh
# blueprint's tests: each ../examples/NAME.fx is checked by `fixpt check`
# (refused at nothing, both checkers agreeing) and run by `fixpt run`; what
# it prints (a diagram's literal, `#Lsvg"…"`, or several) is compared with
# ../examples/NAME.out. UPDATE=1 writes them: look at the picture first
# (open NAME.out in bin/heist-edit after renaming it NAME.scm, or see
# docs/blueprint.md, "Looking at one").
#   run.sh [NAME …]    those tests; all if none named
here=$(cd "$(dirname "$0")" && pwd)
ex="$here/../examples"
fixpt="$here/../../fixpt/target/release/fixpt"
status=0
if [ $# -eq 0 ]; then
  set --; for f in "$ex"/*.fx; do set -- "$@" "$(basename "$f" .fx)"; done
fi
for n in "$@"; do
  [ -e "$ex/$n.fx" ] || { echo "FAIL $n: no such test"; status=1; continue; }
  checked=$(cd "$ex" && "$fixpt" check "$n.fx" 2>&1)
  if printf '%s\n' "$checked" | grep -q '^!' || ! printf '%s\n' "$checked" | grep -q '^; both checkers agree$'; then
    echo "FAIL $n: check"; printf '%s\n' "$checked" | grep -v '^define \|^(' | sed 's/^/  /'; status=1; continue
  fi
  got=$(cd "$ex" && "$fixpt" run "$n.fx" 2>&1; echo "[exit $?]")
  if [ -n "$UPDATE" ]; then
    printf '%s\n' "$got" > "$ex/$n.out"; echo "wrote $n.out"
  elif [ "$got" = "$(cat "$ex/$n.out" 2>/dev/null)" ]; then
    echo "ok   $n"
  else
    echo "FAIL $n: what it prints differs from $n.out"; status=1
  fi
done
exit $status
