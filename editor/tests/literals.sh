#!/bin/sh
# The literal policies in a real browser: not one of the suite's tests (it
# needs Chrome and node 20+), but the check to run by hand after changing
# how web.html shows `#Lsvg` and `#Lhtml` literals.
#   literals.sh [OUTDIR]    a screen of each policy is written there
# It opens a file with an SVG literal and an HTML literal, each with a
# script that reports what it can see, and has literals.mjs choose each
# policy in turn (real keys) and click the HTML literal (a real click).
# Expect: as images, no script runs; in frames, both run, the click
# reaches the literal, and no script is told the token; cleaned, none
# runs; direct, both run in the page's own window and are told the token.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "literals.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-literals.XXXXXX)
out=${1:-$tmp}
mkdir -p "$out"
cat > "$tmp/page.fx" <<'FX'
; an SVG literal and an HTML literal, each with a script
(define picture #Lsvg"<svg xmlns='http://www.w3.org/2000/svg' width=\"100\" height=\"40\"><rect width='100' height='40' fill='#dff1e0'/><script>window.__svgran=1;try{parent.postMessage({what:'svg ran',href:String(location.href),ref:document.referrer},'*')}catch(e){}</script></svg>")
(define page #Lhtml"<!DOCTYPE html><html data-width=\"300\" data-height=\"100\"><body style='margin:0;font:14px sans-serif'><div id='b' style='padding:20px;background:#dfe8fb'>click me</div><script>var b=document.getElementById('b');window.__probe=(window.__probe||0)+1;function say(w){try{parent.postMessage({what:w,ref:document.referrer,href:String(location.href),seen:(function(){try{return String(parent.location.search)}catch(e){return 'blocked'}})()},'*')}catch(e){}}say('ran');b.onclick=function(){b.textContent='clicked';window.__clicked=1;say('clicked')};</script></body></html>")
FX
"$heist/bin/heist-edit" --web "$tmp/page.fx" > "$tmp/address" 2>&1 &
editor=$!
"$chrome" --headless=new --no-sandbox --disable-gpu --remote-debugging-port=9334 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $editor $browser 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp/profile"' EXIT
sleep 2.5
node --experimental-websocket "$here/literals.mjs" "$(head -1 "$tmp/address")" "$out" 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
echo "screens: $out"
