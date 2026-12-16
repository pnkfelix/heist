#!/bin/sh
# The editor driven through a pseudo-terminal (drive.py): each ui/NAME.keys
# is a scenario -- its first line the file's text (\n for newlines), the
# rest the keys, one argument of drive.py a line -- and ui/NAME.screen
# what the screen must show at the end.
# After it may come `#cols N` (its screen N columns wide, not 40), `#faces`
# (each cell's face shown too, as for an FX-26 file's) and `#file NAME TEXT`
# (another file in the scenario's directory). In the keys, `@HEIST@` is
# Heist's directory, to visit one of its own files.
# A listing's times and permission bits, which differ from run to run
# (the clock, the umask), are shown as `YYYY-MM-DD hh:mm` and `.........`.
#   ui.sh [NAME …]             those scenarios; all if none named
#   ui.sh --update [NAME …]    their screens written instead (or UPDATE=1)
#   ui.sh --traces [NAME …]    each recorded as it runs (`heist-edit --record`), then its
#                              files made as they were and its trace replayed twice
#                              (`--replay --check`): `ok   trace/NAME`, or where the
#                              replay parted from the trace (docs/editor-trace.md)
here=$(cd "$(dirname "$0")" && pwd)
heist=$(cd "$here/../.." && pwd)
tmp=$(mktemp -d /tmp/heist-ui.XXXXXX)
trap 'rm -rf "$tmp"' EXIT
status=0
update=${UPDATE:-}
[ "$1" = "--update" ] && { update=1; shift; }
traces=
[ "$1" = "--traces" ] && { traces=1; shift; }
[ $# -gt 0 ] || set -- "$here"/ui/*.keys
for k in "$@"; do
  k="$here/ui/$(basename "$k" .keys).keys"
  name=$(basename "$k" .keys)
  # A scenario named *.fx is of an FX-26 file, its faces shown too; *.scm,
  # of a Scheme file, its faces too (s7st's analysis, scheme.fx).
  case "$name" in *.fx) file=a.fx; faces=--faces;; *.scm) file=a.scm; faces=--faces;; *) file=a.txt; faces=;; esac
 prepare() {
  mkdir -p "$tmp/$name"
  head -1 "$k" | sed 's/\\n/\n/g' > "$tmp/$name/$file"
  printf 'second file\nhere\n' > "$tmp/$name/b.txt"
  # Keys: one drive.py argument per line (in a function, whose own
  # arguments they are, so the scenarios' list stays the script's).
  # Lines after the first, before the keys: `#cols N`; `#faces` (its faces
  # shown, whatever its file); `#file NAME TEXT`, another file in the
  # scenario's directory (\n for newlines). In any order.
  cols=40; skip=2
  while :; do
    line=$(sed -n "${skip}p" "$k")
    case "$line" in
      "#cols "*) cols=${line#\#cols }; skip=$((skip+1));;
      "#faces") faces=--faces; skip=$((skip+1));;
      "#file "*) rest=${line#\#file }; fname=${rest%% *}; printf '%s\n' "${rest#* }" | sed 's/\\n/\n/g' > "$tmp/$name/$fname"; skip=$((skip+1));;
      *) break;;
    esac
  done
 }
  prepare
  if [ -n "$traces" ]; then
    printf '#!/bin/sh\nexec "%s/bin/heist-edit" --record "%s" "$@"\n' "$heist" "$tmp/$name.trace" > "$tmp/record.sh"
    chmod +x "$tmp/record.sh"
    HEIST_EDIT="$tmp/record.sh"; export HEIST_EDIT
  fi
  keys() { set --
    while IFS= read -r line; do set -- "$@" "$line"; done <<KEYS
$(tail -n +$skip "$k" | sed "s|@HEIST@|$heist|g")
KEYS
    "$here/drive.py" --rows 12 --cols $cols $faces --file "$file" "$@"; }
  # The scenario's directory, which listings show, as TMP.
  got=$(cd "$tmp/$name" && keys | sed -e "s|$tmp/$name|TMP|g" -e "s|$tmp|TMP|g" \
         -e 's/[0-9]\{4\}-[0-9][0-9]-[0-9][0-9] [0-9][0-9]:[0-9][0-9]/YYYY-MM-DD hh:mm/g' \
         -e 's/^\(. [-dl?]\)[-r][-w][-xsS][-r][-w][-xsS][-r][-w][-xtT] /\1......... /')
  if [ -n "$traces" ]; then
    said=
    for again in 1 2; do
      rm -rf "$tmp/$name"; prepare
      said=$(cd "$tmp/$name" && "$heist/bin/heist-edit" --replay "$tmp/$name.trace" --check </dev/null 2>&1) || break
      said=
    done
    if [ -z "$said" ]; then echo "ok   trace/$name"
    else echo "FAIL trace/$name"; printf '%s\n' "$said" | sed -e "s|$tmp|TMP|g" -e 's/^/  /' | cut -c1-400; status=1; fi
    continue
  fi
  if [ -n "$update" ]; then
    printf '%s\n' "$got" > "$here/ui/$name.screen"; echo "wrote $name.screen"
  elif [ "$got" = "$(cat "$here/ui/$name.screen")" ]; then
    echo "ok   ui/$name"
  else
    echo "FAIL ui/$name"; printf '%s\n' "$got" | diff "$here/ui/$name.screen" - | sed 's/^/  /'; status=1
  fi
done
exit $status
