#!/bin/sh
# The editor's page (web.html) in a real browser: not one of the suite's
# tests (it needs Chrome and node 20+, and one of its checks is a time),
# but the check to run by hand after changing web.html or web.fx.
#   browser.sh [OUT.png]    a screen taken while the page says "working"
# It opens ratfink/machine.fx with --web, starts headless Chrome, and has
# browser.mjs press real keys and the mouse in the page. Expect: a plain
# key shows no "working"; a click at row 3, column 5 puts the cursor
# there; C-c r (the flow analysis, slow on that directory) shows "working"
# after about 300 ms and hides it when the answer comes.
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser) || { echo "browser.sh: no Chrome found" >&2; exit 2; }
tmp=$(mktemp -d /tmp/heist-browser.XXXXXX)
out=${1:-$tmp/working.png}
"$heist/bin/heist-edit" --web "$heist/ratfink/machine.fx" > "$tmp/address" 2>&1 &
editor=$!
"$chrome" --headless=new --no-sandbox --disable-gpu --remote-debugging-port=9333 --user-data-dir="$tmp/profile" about:blank > "$tmp/chrome.log" 2>&1 &
browser=$!
trap 'kill $editor $browser 2>/dev/null; wait 2>/dev/null; rm -rf "$tmp/profile"' EXIT
sleep 2.5
node --experimental-websocket "$here/browser.mjs" "$(head -1 "$tmp/address")" "$out" 2>&1 | grep -v 'ExperimentalWarning\|--trace-warnings'
echo "screen: $out"
