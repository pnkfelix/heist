#!/bin/sh
# Heist's 3D viewer in a real browser: not one of the suite's tests (it
# needs Chrome, with WebGL, and node 20+, and it waits on a program that
# takes its time), but the check to run by hand after changing
# front/viewer, how a page shows a model, or three.js's version.
#   viewer.sh [OUTDIR]    a screen of each step is written there
# It runs ring/demo/settling.fx in the console (bin/heist-run --web) and
# opens a file with a model literal in the editor (bin/heist-edit --web),
# and has viewer.mjs use both pages with a real mouse. Expect "true" at
# every check, "the editor's cursor moved: false", and no errors. Then it
# ends the console with Ctrl-C (SIGINT) and says what is left running.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "viewer.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-viewer.XXXXXX)
out=${1:-$tmp}
mkdir -p "$out"
(cd "$heist/front/viewer/three" && sha256sum -c --quiet SHA256SUMS) || { echo "viewer.sh: three.js is not as SHA256SUMS has it" >&2; exit 1; }
cat > "$tmp/gen.fx" <<FX
(define pure (load-module "$heist/ring/pure.fx"))
(define space (load-module "$heist/ring/space.fx"))
(import pure cube (type graph))
(import space spread3 space-model)
(define g graph (cube 3))
(tagcase (write-out (string-append "; a cube, to turn\n(define solid " (space-model "The 3-cube" g (spread3 g)) ")\n")) (#:done u #u) (#:failed e #u))
FX
"$heist/fixpt/target/release/fixpt" run "$tmp/gen.fx" > "$tmp/cube.fx"
# A console in a process group of its own, as a terminal's foreground job is: its pid, which is its group's.
console_of() {
  python3 -c 'import subprocess, sys
out = open(sys.argv[1], "w")
print(subprocess.Popen(sys.argv[2:], start_new_session=True, stdout=out, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL).pid)' "$@"
}
console=$(console_of "$tmp/console" "$heist/bin/heist-run" --web "$heist/ring/demo/settling.fx")
"$heist/bin/heist-edit" --web "$tmp/cube.fx" > "$tmp/editor" 2>&1 &
editor=$!
"$chrome" --headless=new --no-sandbox --enable-unsafe-swiftshader --remote-debugging-port=9338 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $editor $browser 2>/dev/null; kill -TERM -$console 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp/profile"' EXIT
sleep 3
node --experimental-websocket "$here/viewer.mjs" "$(head -1 "$tmp/console")" "$(head -1 "$tmp/editor")" "$out" 9338 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
# Ctrl-C: SIGINT to a console's process group, as a terminal sends it, while its program is busy and silent
# (--slowly: it writes nothing for a minute, so nothing but being ended ends it). A page must open for the
# program to start: a WebSocket, here.
slow=$(console_of "$tmp/slow" "$heist/bin/heist-run" --web "$heist/ring/demo/settling.fx" --slowly)
sleep 2
port=$(head -1 "$tmp/slow" | sed 's|.*:\([0-9]*\)/.*|\1|')
python3 - "$(head -1 "$tmp/slow")" <<'PY'
import base64, os, socket, sys, time, urllib.parse
u = urllib.parse.urlparse(sys.argv[1]); t = urllib.parse.parse_qs(u.query)["t"][0]
s = socket.create_connection((u.hostname, u.port))
s.sendall(("GET /ws?t=%s HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n\r\n" % (t, base64.b64encode(os.urandom(16)).decode())).encode())
s.recv(4096); time.sleep(2)
PY
busy() { ps -A -o args= | grep -c "[s]ettling\.fx -- --slowly"; }
before=$(busy)
kill -INT -$slow 2>/dev/null
sleep 3
if python3 -c "import socket,sys; s=socket.socket(); s.settimeout(1); sys.exit(0 if s.connect_ex(('127.0.0.1', $port)) else 1)"; then closed=yes; else closed=no; fi
echo "Ctrl-C: its busy program running before: $before | after: $(busy) | its port closed: $closed"
echo "screens: $out"
