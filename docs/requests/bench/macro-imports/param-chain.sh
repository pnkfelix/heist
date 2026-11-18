#!/bin/sh
# compile-file of a chain of module files p1.fx … pK.fx, each taking the
# ones before as module parameters, where each file imports a file's macros
# (in a `hide`, so none gives them on), against the same chain where each
# file defines its own copy of the macro. Usage: param-chain.sh [K, default
# 10]. Works in a temporary directory; FIXPT= for another build.
set -e
heist=$(cd "$(dirname "$0")/../../../.." && pwd)
fixpt=${FIXPT:-$heist/fixpt/target/release/fixpt}
max=${1:-10}
for kind in import own; do
  tmp=$(mktemp -d)
  cd "$tmp"
  cat > macros.fx <<'M'
(define-syntax unless (macro (_ c @ expr e @ expr ...) expr)
  (syntax-rules ((_ c e ...) (if c #u (begin e ...)))))
M
  "$fixpt" compile-file macros.fx > /dev/null
  params=""; args=""; i=1
  while [ $i -le "$max" ]; do
    { [ -n "$params" ] && echo "(module-parameters ($params))"
      if [ $kind = import ]; then
        echo '(hide (define mac (load-module "macros.fx")) (import-with-syntax mac (only unless)))'
      else
        echo '(define-syntax unless (syntax-rules ((_ c e ...) (if c #u (begin e ...)))))'
      fi
      echo "(define f$i (lambda ((x int)) (unless (= x 0) #u) x))"; } > p$i.fx
    start=$(date +%s.%N)
    if timeout 120 "$fixpt" compile-file p$i.fx > out.txt 2>&1; then r=ok; else r="failed: $(tail -1 out.txt)"; fi
    end=$(date +%s.%N)
    printf '%-6s p%-2d (%2d parameters) %7.2f s  %s\n' $kind $i $((i - 1)) "$(echo "$end - $start" | bc)" "$r"
    [ "$r" = ok ] || break
    params="$params (m$i (load-moduleof \"p$i.fx\"$args))"; args="$args m$i"
    i=$((i + 1))
  done
  cd /; rm -rf "$tmp"
done
