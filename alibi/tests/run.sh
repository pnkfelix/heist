#!/bin/sh
# alibi's tests: each program (NAME.alibi here, and those under examples/)
# run by bin/alibi for all its answer sets, and what it writes compared
# with NAME.lp.out as far as ratso and clingo promise it: the answer sets
# as sets (which is found first is the SAT solver's choice), how many, the
# verdict and the exit status; with something to minimize, the least cost
# in place of the answers.
#
# The programs are ratso's own (its tests/diff/cases and its examples, at
# 89fda00e81): each NAME.lp is ratso's file, in clingo's notation, and
# NAME.alibi is it in alibi's, made by `bin/alibi --from-clingo` (`run.sh
# --convert` makes them all again). Each .out is what RATSO wrote for the
# .lp, so that a test passes when alibi agrees with the original (alibi is
# run with --as-clingo, to write atoms as ratso does). A NAME.args (under
# examples/engineering and options/) is a test of several files or of
# options: the arguments of the run, from this directory. options/ holds
# programs that are not ratso's (written here, for options and for what
# ratso's own programs do not reach), checked against ratso all the same.
# A NAME.flags beside one holds options for alibi alone.
#
# control/NAME.fx is an FX-26 program that uses alibi as a library (../control.fx), run by Fixpt.
#
# own/NAME.alibi is a test of alibi alone, where ratso has nothing to say
# (the notation's reader, --text, which answers come first): its first
# line is `; args: ...`, and all it writes (but the times) is compared
# with own/NAME.out, which `UPDATE=1 run.sh own/NAME.alibi` writes.
#   run.sh [FILE ...]              those tests (as listed by `run.sh --list`); all if none named
#   run.sh --convert               every .lp here, in alibi's notation, beside it
#   RATSO=/path/to/ratso UPDATE=1 run.sh    write the .out files again, from a ratso
#   ALIBI_FLAGS=--compile run.sh   the tests against ratso with rules' bodies always compiled (the suite's
#                                  programs are small, and compile none unless told to); --no-compile: never
here=$(cd "$(dirname "$0")" && pwd)
alibi="$here/../../bin/alibi"
norm() {
  awk '/^Answer:/ { getline atoms; n = split(atoms, a, " "); for (i=1;i<=n;i++) for (j=i+1;j<=n;j++) if (a[i]>a[j]) {t=a[i];a[i]=a[j];a[j]=t}
         line=""; for (i=1;i<=n;i++) line = line (i>1?" ":"") a[i]; ans[++na] = line; next }
       /^Optimization:/ { sub(/^Optimization: */, ""); best = $0; next }
       /^SATISFIABLE|^UNSATISFIABLE|^OPTIMUM FOUND/ { st = $0; next }
       END { if (best != "") { print "COST " best } else { for (i=1;i<=na;i++) print "ANSWER " ans[i]; print "MODELS " na+0 } if (st != "") print st }' | sort
}
all() { (cd "$here" && ls *.lp examples/*.lp examples/puzzles/*.lp; ls examples/engineering/*.args options/*.args | sed 's/\.args$//'; ls own/*.alibi; ls control/*.fx); }
[ "$1" = --list ] && { all; exit 0; }
if [ "$1" = --convert ]; then
  (cd "$here" && find . -name '*.lp' | sort | while read -r f; do
     "$alibi" --from-clingo "$f" > "${f%.lp}.alibi" || { echo "FAIL to convert $f"; exit 1; }
   done) && echo "converted" ; exit $?
fi
[ $# -gt 0 ] || set -- $(all)
status=0
for t in "$@"; do
  t=${t#"$here/"}
  # control/NAME.fx: a program that uses alibi as a library (control.fx), run by Fixpt; what it writes
  # (each of its cases, as expected or not) is compared with control/NAME.out.
  case "$t" in control/*)
    [ -e "$here/$t" ] || { echo "FAIL $t: no such test"; status=1; continue; }
    got=$(cd "$here/control" && { "$here/../../fixpt/target/release/fixpt" run "$(basename "$t")" 2>&1; echo "[exit $?]"; })
    if [ -n "$UPDATE" ]; then printf '%s\n' "$got" > "$here/${t%.fx}.out"; echo "wrote ${t%.fx}.out"
    elif [ "$got" = "$(cat "$here/${t%.fx}.out" 2>/dev/null)" ]; then echo "ok   $t"
    else echo "FAIL $t"; status=1; printf '%s\n' "$got" | diff "$here/${t%.fx}.out" - | head -10
    fi
    continue;;
  esac
  case "$t" in own/*)
    [ -e "$here/$t" ] || { echo "FAIL $t: no such test"; status=1; continue; }
    got=$(cd "$here/own" && { "$alibi" $(sed -n '1s/^; args: *//p' "$here/$t") "$(basename "$t")" 2>&1; echo "[exit $?]"; } | grep -v '^Time ' | sed "s|$here/own/||g")
    if [ -n "$UPDATE" ]; then printf '%s\n' "$got" > "$here/${t%.alibi}.out"; echo "wrote ${t%.alibi}.out"
    elif [ "$got" = "$(cat "$here/${t%.alibi}.out" 2>/dev/null)" ]; then echo "ok   $t"
    else echo "FAIL $t"; status=1; printf '%s\n' "$got" | diff "$here/${t%.alibi}.out" - | head -10
    fi
    continue;;
  esac
  # A test is a program, or (NAME.args) the arguments of a run of several files.
  if [ -e "$here/$t.args" ]; then args=$(cat "$here/$t.args"); else args=$t; fi
  [ -e "$here/$t" ] || [ -e "$here/$t.args" ] || { echo "FAIL $t: no such test"; status=1; continue; }
  if [ -n "$UPDATE" ]; then
    [ -x "$RATSO" ] || { echo "run.sh: UPDATE=1 needs RATSO=/path/to/ratso (the .out files are ratso's)" >&2; exit 2; }
    (cd "$here" && { "$RATSO" $args 0 2>/dev/null > "$here/.out.$$"; code=$?; norm < "$here/.out.$$"; echo "[exit $code]"; }) > "$here/$t.out"
    rm -f "$here/.out.$$"; echo "wrote $t.out"; continue
  fi
  # (alibi is given the .alibi of each .lp)
  ours=$(printf '%s' "$args" | sed 's/\.lp\( \|$\)/.alibi\1/g')
  got=$(cd "$here" && { "$alibi" --as-clingo $ALIBI_FLAGS $(cat "$here/$t.flags" 2>/dev/null) $ours 0 2>"$here/.err.$$" > "$here/.out.$$"; code=$?; norm < "$here/.out.$$"; echo "[exit $code]"; })
  if [ "$got" = "$(cat "$here/$t.out" 2>/dev/null)" ]; then
    echo "ok   $t"
  else
    echo "FAIL $t"; status=1
    printf '%s\n' "$got" | diff "$here/$t.out" - | head -10
    head -3 "$here/.err.$$"
  fi
  rm -f "$here/.out.$$" "$here/.err.$$"
done
exit $status
