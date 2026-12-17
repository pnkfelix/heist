#!/bin/sh
# Portals by address, between two vaults: not one of the suite's tests (it
# needs Chrome, with WebGL, and node 20+), but the check to run by hand
# after changing how vault.html makes, draws or goes through a portal.
#   worlds.sh [OUTDIR]    screens are written there
# It serves two small worlds (two servers) and has worlds.mjs, in the page
# of the first, make a portal to a box of the same world by its names, and
# one to a box of the second by that vault's address; look through it; go
# through it; and come back. Expect "true" at every check and no errors.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "worlds.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-vault-worlds.XXXXXX)
out=${1:-$tmp}
mkdir -p "$out"
printf 'box 0 -1 0 0 0 1600 1000 1000 1 =world =\nbox 1 0 80 80 80 500 400 400 1 =notes =\nbox 2 1 60 60 60 220 160 160 0 =idea =\nbox 3 0 700 80 80 360 300 300 1 =near =\nbox 4 0 1150 80 80 360 300 300 1 =door =\n' > "$tmp/a.world"
printf 'box 0 -1 0 0 0 1600 1000 1000 1 =world =\nbox 1 0 100 100 100 700 500 500 1 =far =\nbox 2 1 60 60 60 220 160 160 0 =treasure =\n' > "$tmp/b.world"
"$heist/bin/vault" --web "$tmp/a.world" > "$tmp/a" 2>&1 &
va=$!
"$heist/bin/vault" --web "$tmp/b.world" > "$tmp/b" 2>&1 &
vb=$!
"$chrome" --headless=new --no-sandbox --enable-unsafe-swiftshader --remote-debugging-port=9342 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $va $vb $browser 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp/profile"' EXIT
sleep 3
node --experimental-websocket "$here/worlds.mjs" "$(head -1 "$tmp/a")" "$(head -1 "$tmp/b")" "$out" 9342 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
echo "world A's file, after:"; sed 's/^/  /' "$tmp/a.world"
echo "world B's file, after:"; sed 's/^/  /' "$tmp/b.world"
echo "screens: $out"
rm -rf "$tmp"
