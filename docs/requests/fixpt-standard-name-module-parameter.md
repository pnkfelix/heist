# Fixpt: `self`, `send`, `session-commit!` … are unbound in a module file whose parameter is a module

From Heist, 2026-12-16, against Fixpt `main` at 8c7cc5cc (x86_64 Linux,
a release build, `fixpt prewarm` done). At ad3fd59d Heist's file
compiled; the names were forms then (Fixpt's §341, step 3, made them
standard procedures that a file built in gives).

```sh
docs/requests/fixpt-standard-name-module-parameter/run.sh /path/to/fixpt
```

`fails.fx` (`low.fx` is `(define one int 1)`):

```scheme
(module-parameters ((m-low (load-moduleof "low.fx") #:qualified)))
(define g (subr pure ((inbox int @p)) (addr int @p)) (lambda (b) (self b)))
```

```
check --module: Rust:  ! fails.fx:1:1: in `fails.fx`, 3:67: unbound variable `self`
check --module: ; the checkers disagree
compile-file:   fixpt compile-file: in `fails.fx`, 3:67: unbound variable `self`
compile-file:     and as a program's file: in `fails.fx`: unbound variable `module-parameters`
```

The checker written in FX-26 takes it; the Rust one does not, and
`compile-file` makes no `.fasl`. The same file with a region for its
parameter (`passes-region.fx`), with no parameter (`passes-none.fx`), or
naming only `+` (`passes-other-name.fx`) checks and compiles; `out.txt`
is the whole of what the runner wrote here. The parameter's names are
qualified, so none of them is the file's own: `self` cannot be the
module's.

**Where Heist met it:** `editor/eval.fx`, whose parameters are two
modules, calls `session-commit!`: ``in `eval.fx`, 155:15: unbound
variable `session-commit!` ``.

**The way round, in Heist now:** `((with #%fx session-commit!) …)` in
place of the plain name, which checks and compiles.

**Asked:** the plain name to mean the standard procedure there, as it
does in a file of no parameter or a region's; and the two checkers to
agree.
