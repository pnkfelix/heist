#!/bin/sh
# A .fasl's `dep` line for a file reached two ways takes the path as the
# other file spelled it. lib/lists.fx loads "macros.fx"; app/base.fx loads
# "../lib/macros.fx"; app/buf.fx takes base.fx as a parameter and loads
# ../lib/lists.fx. buf.fasl says `dep … macros.fx`, which from app/ is no
# file, and the next compile-file of buf.fx, which reads buf.fasl, fails
# before it can write a new one. FIXPT= for another build.
set -e
heist=$(cd "$(dirname "$0")/../../../.." && pwd)
fixpt=${FIXPT:-$heist/fixpt/target/release/fixpt}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/lib" "$tmp/app"
cat > "$tmp/lib/macros.fx" <<'M'
(define-syntax unless (macro (_ c @ expr e @ expr ...) expr)
  (syntax-rules ((_ c e ...) (if c #u (begin e ...)))))
M
cat > "$tmp/lib/lists.fx" <<'M'
(hide (define m (load-module "macros.fx")) (import-with-syntax m (only unless)))
(define f (lambda ((x int)) (unless (= x 0) #u) x))
M
cat > "$tmp/app/base.fx" <<'M'
(hide (define m (load-module "../lib/macros.fx")) (import-with-syntax m (only unless)))
(define b 1)
M
cat > "$tmp/app/buf.fx" <<'M'
(module-parameters ((m-base (load-moduleof "base.fx"))))
(hide (define lists (load-module "../lib/lists.fx")) (import lists f))
(define g (lambda ((x int)) (f (+ x b))))
M
cd "$tmp/lib" && "$fixpt" compile-file macros.fx lists.fx > /dev/null
cd "$tmp/app" && "$fixpt" compile-file base.fx buf.fx > /dev/null
echo "buf.fasl's dep lines:"; LC_ALL=C grep -a '^dep' buf.fasl
echo "compile-file buf.fx again:"
"$fixpt" compile-file buf.fx || echo "(exit $?)"
