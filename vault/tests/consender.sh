#!/bin/sh
# What vault has of consender's, in a real browser: not one of the suite's
# tests (it needs Chrome, with WebGL, and node 20+), but the check to run
# by hand after changing vault.html's choosing of several, grouping,
# scripts, colours, `render` or the stack of cards.
#   consender.sh [OUTDIR]    screens are written there
# It serves a small world and has consender.mjs use the page with a real
# mouse (and the page's own way of asking the server, for making boxes).
# A model for `render` is made by a Heist program (ring/space.fx: a cube's
# graph, as #Lglb). Expect "true" at every check and no errors.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "consender.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-vault-consender.XXXXXX)
out=${1:-$tmp}
mkdir -p "$out"
cat > "$tmp/gen.fx" <<FX
(define pure (load-module "$heist/ring/pure.fx"))
(define space (load-module "$heist/ring/space.fx"))
(import pure cube (type graph))
(import space spread3 space-model)
(define g graph (cube 2))
(tagcase (write-out (string-append (space-model "a square" g (spread3 g)) "\n")) (#:done u #u) (#:failed e #u))
FX
"$heist/fixpt/target/release/fixpt" run "$tmp/gen.fx" > "$tmp/model.lit"
printf 'box 0 -1 0 0 0 1600 1000 1000 1 =world =\nbox 1 0 100 480 100 260 220 220 1 =a =\nbox 2 0 480 480 100 260 220 220 1 =b =\nbox 3 0 860 480 100 260 220 220 1 =c =\n' > "$tmp/w.world"
"$heist/bin/vault" --web "$tmp/w.world" > "$tmp/address" 2>&1 &
vault=$!
"$chrome" --headless=new --no-sandbox --enable-unsafe-swiftshader --remote-debugging-port=9343 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $vault $browser 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp"' EXIT
sleep 3
node --experimental-websocket "$here/consender.mjs" "$(head -1 "$tmp/address")" "$out" 9343 "$tmp/model.lit" 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
echo "the world, after (bin/vault FILE):"; "$heist/bin/vault" "$tmp/w.world" | cut -c1-110 | sed 's/^/  /'
echo "screens: $out"
