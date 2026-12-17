#!/bin/sh
# Sessions recorded (`bin/heist-edit --record`), run again: each
# traces/NAME.trace replayed with nothing shown (`--replay --check`), and
# the replay must end as the trace's own does, with no difference. A
# trace here is a report mended: its `end` says how the editor died when
# it was recorded, and the replay now lives. Only for sessions that need
# nothing of the machine but the editor's own files (docs/editor-trace.md,
# phase 1: files and processes are not in a trace yet).
#   traces.sh [NAME …]         those traces; all if none named
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
status=0
[ $# -gt 0 ] || set -- "$here"/traces/*.trace
for t in "$@"; do
  name=$(basename "$t" .trace)
  said=$(cd "$heist" && bin/heist-edit --replay "$here/traces/$name.trace" --check </dev/null 2>&1)
  if [ $? -eq 0 ]; then echo "ok   traces/$name"
  else echo "FAIL traces/$name"; printf '%s\n' "$said" | sed 's/^/  /' | cut -c1-400; status=1; fi
done
exit $status
