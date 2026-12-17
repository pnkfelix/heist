#!/bin/sh
# vault's page in a real browser: not one of the suite's tests (it needs
# Chrome, with WebGL, and node 20+), but the check to run by hand after
# changing vault/vault.html.
#   browser.sh [OUTDIR]    a screen of each step is written there
# It serves a small world (bin/vault --web FILE) and has browser.mjs use
# the page with a real mouse and keys. Expect "true" at every check and no
# errors; then the file is shown, as the server left it.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "browser.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-vault.XXXXXX)
out=${1:-$tmp}
mkdir -p "$out"
printf 'box 0 -1 0 0 0 1600 1000 1000 1 =world =\nbox 1 0 150 200 200 700 500 500 1 =notes =things%%20to%%20keep\nbox 2 1 60 60 60 220 160 160 0 =idea =\n' > "$tmp/w.world"
"$heist/bin/vault" --web "$tmp/w.world" > "$tmp/address" 2>&1 &
vault=$!
"$chrome" --headless=new --no-sandbox --enable-unsafe-swiftshader --remote-debugging-port=9339 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $vault $browser 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp/profile"' EXIT
sleep 3
node --experimental-websocket "$here/browser.mjs" "$(head -1 "$tmp/address")" "$out" 9339 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
echo "the file, after:"; sed 's/^/  /' "$tmp/w.world"
echo "screens: $out"
