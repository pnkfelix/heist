#!/bin/sh
# Runs every measurement of ../fixpt-style-costs.md and prints seconds
# (wall clock, the least of three; start-up, some 0.03 s, is in each).
# FIXPT=path/to/fixpt ./run.sh        (default: Heist's vendored build)
here=$(cd "$(dirname "$0")" && pwd)
FIXPT=${FIXPT:-$here/../../../fixpt/target/release/fixpt}
t() {   # t MODE DIR FILE
  ( cd "$here/$2" && python3 - "$FIXPT" "$1" "$3" <<'PY'
import subprocess, sys, time
fixpt, mode, f = sys.argv[1:]
best = None
for _ in range(3):
    a = time.time()
    r = subprocess.run([fixpt, mode, f], capture_output=True, text=True)
    d = time.time() - a
    if r.returncode != 0:
        print("  FAILED %s: %s" % (f, (r.stdout + r.stderr).strip()[:200])); sys.exit(0)
    best = d if best is None else min(best, d)
print("  %6.2f s  %s" % (best, f))
PY
  )
}
start() {   # start DIR FILE: median of 20 starts, in ms
  ( cd "$here/$1" && python3 - "$FIXPT" "$2" <<'PY'
import subprocess, sys, time, statistics
fixpt, f = sys.argv[1:]
ds = []
for _ in range(20):
    a = time.time(); subprocess.run([fixpt, "run", f], capture_output=True); ds.append(time.time() - a)
print("  %6.1f ms  %s" % (1000 * statistics.median(ds), f))
PY
  )
}
echo "1. small procedures, 100,000,000 turns calling three"
for f in call.fx macro.fx within-module.fx within-module-perturbed.fx across-modules.fx within-module-macro.fx; do t run 1-small-procedures $f; done
echo "2. a dispatch over 39 operators, 3,000,000 times"
for f in b-dispatch-symbol.fx b-dispatch-symbol-quoted.fx b-dispatch-symbol-var.fx b-dispatch-string.fx b-dispatch-int.fx b-dispatch-datatype.fx; do t eval 2-symbol-tests $f; done
echo "3. a dispatch of thirty clauses on a form's head, 600,000 times"
for f in dispatch-by-match.fx dispatch-by-match-symbols-first.fx dispatch-by-head-string.fx; do t eval 3-equal-symbols $f; done
echo "4. tables by structured keys"
for f in hashcons-eqtable-big.fx hashcons-by-hand-big.fx; do t run 4-structured-keys $f; done
# Heist's kit/tables.fx, from its .fasl (bin/heist-compile kit makes it; from source it is slower)
[ -e "$here/../../../kit/tables.fasl" ] && t run 4-structured-keys hashcons-kit-table-big.fx
echo "5. a program's start, with and without a procedural macro in a file it loads"
echo " from source (no .fasl):"
rm -f "$here"/5-procedural-macro/*.fasl
start 5-procedural-macro plain-drv.fx; start 5-procedural-macro er-drv.fx
echo " from .fasl:"
( cd "$here/5-procedural-macro" && "$FIXPT" compile-file er-file.fx >/dev/null && "$FIXPT" compile-file plain-file.fx >/dev/null )
start 5-procedural-macro plain-drv.fx; start 5-procedural-macro er-drv.fx
