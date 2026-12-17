#!/bin/sh
# vault's headset mode, with an emulated headset: not one of the suite's
# tests (it needs Chrome, with WebGL, and node 20+), but the check to run
# by hand after changing what vault.html does in a headset.
#   xr.sh [OUTDIR]    screens are written there
# It serves a small world and has xr.mjs load IWER (tests/iwer: a WebXR
# device written in JavaScript) into Chrome ahead of the page, enter VR,
# and use an emulated controller and hand. Expect "true" at every check
# and no errors. It shows that the page's own code does what it should
# when told what a headset would tell it; it does not show a real headset
# telling it that.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "xr.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-vault-xr.XXXXXX)
out=${1:-$tmp}
mkdir -p "$out"
printf 'box 0 -1 0 0 0 1600 1000 1000 1 =world =\nbox 1 0 100 100 100 600 450 450 1 =alpha =an%%20open%%20box\nbox 2 0 950 150 200 220 160 160 0 =key =\n' > "$tmp/w.world"
"$heist/bin/vault" --web "$tmp/w.world" > "$tmp/address" 2>&1 &
vault=$!
"$chrome" --headless=new --no-sandbox --enable-unsafe-swiftshader --remote-debugging-port=9340 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $vault $browser 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp/profile"' EXIT
sleep 3
node --experimental-websocket "$here/xr.mjs" "$(head -1 "$tmp/address")" "$out" 9340 "$here/iwer/iwer.min.js" 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
echo "the file, after:"; sed 's/^/  /' "$tmp/w.world"
echo "screens: $out"
