#!/bin/sh
# Images in the editor's terminal front end: each images/NAME.py runs the
# editor in a pseudo-terminal on an image file, and reads what it writes
# as a terminal would (tools/heist-image/tests/imagetest.py); what it
# prints is compared with images/NAME.out. UPDATE=1 writes them.
# heist-image is built first if it is not.
#   images.sh [NAME …]    those tests; all if none named
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
[ -x "$heist/target/release/heist-image" ] || (cd "$heist" && cargo build --release -p heist-image >/dev/null 2>&1) ||
  { echo "FAIL: heist-image could not be built (cargo build --release -p heist-image)"; exit 1; }
status=0
if [ $# -eq 0 ]; then
  set --; for f in "$here"/images/*.py; do set -- "$@" "$(basename "$f" .py)"; done
fi
for n in "$@"; do
  [ -e "$here/images/$n.py" ] || { echo "FAIL $n: no such test"; status=1; continue; }
  got=$(PYTHONPATH="$heist/tools/heist-image/tests" python3 "$here/images/$n.py" 2>&1; echo "[exit $?]")
  if [ -n "$UPDATE" ]; then
    printf '%s\n' "$got" > "$here/images/$n.out"; echo "wrote $n.out"
  elif [ "$got" = "$(cat "$here/images/$n.out" 2>/dev/null)" ]; then
    echo "ok   $n"
  else
    echo "FAIL $n"; printf '%s\n' "$got" | diff "$here/images/$n.out" - | sed 's/^/  /'; status=1
  fi
done
exit $status
