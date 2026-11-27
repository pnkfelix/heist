# Request to Fixpt: a repeated part inside a repeated part, in a macro's signature

Status: answered, Fixpt 802405af and e98d0c82 (pulled 2026-11-27):
`paths.fx` prints 8. Drafted 2026-11-27 by Heist, against Fixpt
c9dc9a69.

## What Heist wants

Fixpt suggested `let-fields` for kit (kit/macros.fx):

    (let-fields e ((x k) ...) body)   ; (let ((p e)) (let ((x (extract p k)) ...) body))

Heist's code reads a field of a field 51 times, all two deep:
`(extract (extract st #:annotation) #:references)`. A binding of a path
would cover them, `(refs #:annotation #:references)`, a binding's labels
a list:

    (macro (_ e @ expr ((x @ bvar k @ label ...) ...) body @ expr) expr
      (bind (x ...) in body))

## What happens

In `docs/requests/fixpt-nested-repetition/`, each run with `fixpt run`
(the output in `results.txt`):

- `paths.fx`, the signature above (and a recursive `extract*` for the
  template): `read error: paths.fx:8:23: a repeated part in a repeated
  part: not yet`.
- `oneof.fx`, each binding one of two fixed shapes instead, `(b @ (oneof
  (x @ bvar k @ label) (x @ bvar k @ label k2 @ label)) ...)`: `a label
  in a union's member that has no name: name the member, a node in a
  letrec-shape, whose facts may say it` (`should-work.md` entry 6 is
  near this).

## Asked

A repeated part inside a repeated part, `(x @ bvar k @ label ...) ...`,
with its `bind` facts over the outer repetition's binders (here `(x ...)`
in `body`). Until then Heist's `let-fields` takes one label a binding,
and a chain is one binding of its first step and an `extract` of that
name.
