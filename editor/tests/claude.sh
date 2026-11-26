#!/bin/sh
# The editor's conversation with Claude (claude.fx), driven through a
# pseudo-terminal (drive.py) against answers replayed by bin/heist-claude
# (HEIST_CLAUDE_REPLAY), so that no request reaches the API. Each
# claude/NAME/ is a scenario:
#   keys         drive.py's arguments, one a line; the editor visits a.txt,
#                whose text is `alpha\ngamma\n`
#   1.json …     the answers, in turn
#   screen       what the screen (24 by 80) must show at the end
#   check.py     if there, run on the requests the editor made
#                (request-1.json …), in the directory they are in
#   claude.sh [NAME …]             those scenarios; all if none named
#   claude.sh --update [NAME …]    their screens written instead
here=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d /tmp/heist-claude.XXXXXX)
trap 'rm -rf "$tmp"' EXIT
status=0
update=
[ "$1" = "--update" ] && { update=1; shift; }
[ $# -gt 0 ] || set -- $(cd "$here/claude" && ls)
for name in "$@"; do
  name=$(basename "$name")
  s="$here/claude/$name"
  d="$tmp/$name"
  mkdir -p "$d/replay"
  cp "$s"/*.json "$d/replay/"
  printf 'alpha\ngamma\n' > "$d/a.txt"
  keys() { set --
    while IFS= read -r line; do set -- "$@" "$line"; done < "$s/keys"
    HEIST_CLAUDE_REPLAY="$d/replay" "$here/drive.py" --rows 24 --cols 80 --file a.txt "$@"; }
  got=$(cd "$d" && keys | sed -e "s|$tmp/$name|TMP|g" -e "s|$tmp|TMP|g")
  if [ -n "$update" ]; then
    printf '%s\n' "$got" > "$s/screen"; echo "wrote claude/$name/screen"; continue
  fi
  fail=
  if [ "$got" != "$(cat "$s/screen")" ]; then
    fail=1; printf '%s\n' "$got" | diff "$s/screen" - | sed 's/^/  /'
  fi
  if [ -f "$s/check.py" ]; then
    why=$(cd "$d/replay" && python3 -I "$s/check.py" 2>&1) || { fail=1; printf '%s\n' "$why" | sed 's/^/  /'; }
  fi
  if [ -n "$fail" ]; then echo "FAIL claude/$name"; status=1; else echo "ok   claude/$name"; fi
done
exit $status
