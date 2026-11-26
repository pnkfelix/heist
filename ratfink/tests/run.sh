#!/bin/sh
# ratfink's tests: each NAME.scm here and each fx26/NAME.fx, checked by
# bin/ratfink with combo, the solver in its own process (--solver combo: no
# z3 is needed); what it writes, and its exit status, compared with
# FILE.out. UPDATE=1 writes them.
#   run.sh [FILE …]    those tests (NAME.scm, fx26/NAME.fx); all if none named
here=$(cd "$(dirname "$0")" && pwd)
ratfink="$here/../../bin/ratfink"
status=0
if [ $# -eq 0 ]; then
  set -- $(cd "$here" && ls *.scm fx26/*.fx 2>/dev/null)
fi
for name in "$@"; do
  [ -e "$here/$name" ] || { echo "FAIL $name: no such test"; exit 1; }
  got=$(cd "$here" && "$ratfink" --solver combo "$name" 2>&1; echo "[exit $?]")
  if [ -n "$UPDATE" ]; then
    printf '%s\n' "$got" > "$here/$name.out"; echo "wrote $name.out"
  elif [ "$got" = "$(cat "$here/$name.out" 2>/dev/null)" ]; then
    echo "ok   $name"
  else
    echo "FAIL $name"; printf '%s\n' "$got" | diff "$here/$name.out" - | sed 's/^/  /'; status=1
  fi
done
exit $status
