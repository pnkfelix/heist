#!/bin/sh
# A two-line client of combo/sat.fx: `include` of the load makes its .fasl
# ~14x the size `import` of a few names does. Works on a copy. FIXPT= for another build.
set -e
heist=$(cd "$(dirname "$0")/../../../../.." && pwd)
fixpt=${FIXPT:-$heist/fixpt/target/release/fixpt}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
cp -r "$heist/combo" "$heist/kit" "$tmp/"
cd "$tmp/combo"
printf '(hide (include (load-module "sat.fx")))\n(define nv (subr cb-eff (sat-solver) int) (lambda (s) (sat-new-var! s)))\n' > c-include.fx
printf '(hide (define m (load-module "sat.fx")) (import m sat-new-var! (type sat-solver) (effect cb-eff)))\n(define nv (subr cb-eff (sat-solver) int) (lambda (s) (sat-new-var! s)))\n' > c-import.fx
for f in c-include c-import; do "$fixpt" compile-file $f.fx >/dev/null; echo "$f.fasl: $(wc -c < $f.fasl) bytes"; done
