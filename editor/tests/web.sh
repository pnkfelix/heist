#!/bin/sh
# The editor in web mode (bin/heist-edit --web; web.fx), through a socket:
# each web/NAME.py is a client (front/tests/wsclient.py) that speaks the
# page's protocol; what it prints is compared with web/NAME.out. UPDATE=1
# writes them. The page itself (web.html) is not run: no browser here.
#   web.sh [NAME …]    those tests; all if none named
here=$(cd "$(dirname "$0")" && pwd)
status=0
if [ $# -eq 0 ]; then
  set --; for f in "$here"/web/*.py; do set -- "$@" "$(basename "$f" .py)"; done
fi
for n in "$@"; do
  [ -e "$here/web/$n.py" ] || { echo "FAIL $n: no such test"; status=1; continue; }
  got=$(PYTHONPATH="$here/../../front/tests" python3 "$here/web/$n.py" 2>&1 | sed 's|/tmp/tmp[A-Za-z0-9_]*|TMP|g'; echo "[done]")
  if [ -n "$UPDATE" ]; then
    printf '%s\n' "$got" > "$here/web/$n.out"; echo "wrote $n.out"
  elif [ "$got" = "$(cat "$here/web/$n.out" 2>/dev/null)" ]; then
    echo "ok   $n"
  else
    echo "FAIL $n"; printf '%s\n' "$got" | diff "$here/web/$n.out" - | sed 's/^/  /'; status=1
  fi
done
exit $status
