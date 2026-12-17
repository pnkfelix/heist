# Fixpt: a use of an imported macro whose expansion holds `()` ends the FX-26 front end

From Heist, 2026-12-16, against Fixpt `main` at c25e269b (x86_64 Linux,
a release build, `fixpt prewarm` done). **Answered** by Fixpt 8c7cc5cc
(2026-12-16, its TODO §356): the runner gives "; both checkers agree"
and `; compiled` for every file, Heist builds, and `compile-file` now
says why a file was not compiled as a module file. At ad3fd59d (2026-12-02) the same
files check and compile. Not bisected: 81 commits lie between.

**It stops Heist.** `bin/heist-compile --force all` fails for the editor,
combo, ratfink, casing and alibi (and so no dump of those, nor of s7st
and the CFA): kit's `loop` with no bindings, `(loop go eff () r body)`,
is `(letrec ((go (subr eff () r) (lambda () body))) (go))`, and twenty
places use it. No way round was found in Heist: the fault needs only
that the form using the macro has an empty list in it after expansion.

```sh
docs/requests/fixpt-imported-macro-empty-list/run.sh /path/to/fixpt
```

## The programs

`lib.fx`, a module file with one macro, the identity:

```scheme
(define-syntax same (macro (_ e @ expr) expr) (syntax-rules ((_ e) e)))
```

`fails.fx`:

```scheme
(define lib (load-module "lib.fx"))
(import-with-syntax lib (only same))
(define seven (subr pure () int) (same (lambda () 7)))
```

`fixpt check fails.fx`, and `fixpt check --module fails.fx`, write one
line and exit 1:

```
fixpt: the FX-26 front end: fails.fx:1:1: error: cellular word: car or cdr of a non-pair
```

The place said is 1:1 whichever form has the use (with two definitions
put before it, still 1:1).

`fails-module.fx` is the same in a module file with a parameter
(`(module-parameters ((r region)))`, the library loaded inside `hide`),
as Heist's files are. `fixpt compile-file fails-module.fx`:

```
fixpt compile-file: error: cellular word: car or cdr of a non-pair
```

and no `.fasl`.

## What it needs, and what it does not

Each of these checks and compiles ("; both checkers agree"); the runner
runs them beside the two above, and `out.txt` is what it wrote here.

| the file | differs from `fails.fx` by |
| --- | --- |
| `passes-no-empty-list.fx`, `passes-module.fx` | `(same (lambda (x) 7))`: one parameter, no `()` |
| `passes-same-file.fx` | `same` defined in the file that uses it |
| `passes-quoted.fx` | the empty list quoted: `(same '())` |

Tried beside these, not in the runner:

- **Where the `()` is does not matter**, as long as it is in the
  expansion and not quoted: in the macro's argument as above; in its
  template (`(_ e)` to `(lambda () e)`, to `(let () e)`, to `(letrec ()
  e)`); in a type only (`(_ e)` to `(the (subr pure () int) e)`).
- **A `()` the pattern takes and the template drops is fine:** `(_ (i
  ...) body)` to `(begin body i ...)`, used `(m () 2)`.
- A second clause for the empty case, written `(_ go eff () r body)`
  with no ellipsis, fails the same: it is the expansion, not the
  matching of `...` against nothing.
- An imported macro's use with no `()` in that form, in a file that has
  `()` in other forms, is fine.

## Two more things seen on the way

- **`fixpt run fails.fx` runs it** (exit 0, and `main` if there is one):
  the fault is in the front end written in FX-26, which `check` and
  `compile-file` use, and not in the one `run` used here.
- **`fixpt compile-file fails.fx` says `; compiled` and exits 0**, where
  `fixpt check fails.fx` fails: a file that can be a program's is
  compiled so after the module file's way has failed, and the failure is
  not said. For a file that cannot be a program's (`fails-module.fx`),
  both failures are said, the second often misleading. Heist's
  `combo/sat.fx` gave:

  ```
  fixpt compile-file: error: cellular word: car or cdr of a non-pair
    and as a program's file: in `sat.fx`: unbound variable `ivec-take`
  ```

## What was looked at in Fixpt's source, and did not find it

Two heads of lists taken with no test for an empty one in
`crates/fixpt-fx26/src/macros-walk.fx`, both new since ad3fd59d:
`quoting?` (`(syn-symbol? (car items))`, called by `kernel-paths-plain`
with a list's items) and `app-headed` (`(car ys)` and `(car items)`).
Each was guarded with `(not (null? …))` in a build of our own, and
`fails.fx` failed as before; the guards were taken out again. So they
are not this fault, though each would fail on `()` if reached.

## Asked

1. `fails.fx` and `fails-module.fx` to check and compile, as at
   ad3fd59d.
2. A test of it in Fixpt's suite: an imported macro whose expansion has
   a procedure of no parameters is in most of Heist's files.
3. If it is cheap: the front end's failure of this kind to say where in
   its own code it was (the word's name), and `compile-file` not to
   answer `; compiled` by a second way when the first ended in an
   `error:` of the front end's own.
