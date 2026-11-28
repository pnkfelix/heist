#!/bin/sh
# heist-image's tests: each NAME.py here runs it (imagetest.py: a PNG made
# by hand, and what a terminal would make of its bytes; Python's standard
# library alone), and what it prints is compared with NAME.out. UPDATE=1
# writes them. heist-image is built first if it is not.
#   run.sh [NAME …]    those tests; all if none named
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../../.." && pwd)
[ -x "$heist/target/release/heist-image" ] || (cd "$heist" && cargo build --release -p heist-image >/dev/null 2>&1) ||
  { echo "FAIL: heist-image could not be built (cargo build --release -p heist-image)"; exit 1; }
status=0
if [ $# -eq 0 ]; then
  set --; for f in "$here"/*.py; do n=$(basename "$f" .py); [ "$n" = imagetest ] || set -- "$@" "$n"; done
fi
for n in "$@"; do
  [ -e "$here/$n.py" ] || { echo "FAIL $n: no such test"; status=1; continue; }
  got=$(PYTHONPATH="$here" python3 "$here/$n.py" 2>&1; echo "[exit $?]")
  if [ -n "$UPDATE" ]; then
    printf '%s\n' "$got" > "$here/$n.out"; echo "wrote $n.out"
  elif [ "$got" = "$(cat "$here/$n.out" 2>/dev/null)" ]; then
    echo "ok   $n"
  else
    echo "FAIL $n"; printf '%s\n' "$got" | diff "$here/$n.out" - | sed 's/^/  /'; status=1
  fi
done
exit $status
