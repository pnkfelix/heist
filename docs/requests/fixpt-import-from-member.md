# Request to Fixpt: `import` of names from a module that is not a parameter or a definition's own

Status: answered, Fixpt 0440cf2e (pulled at e98d0c82, 2026-11-27):
`import` from a module a parameter holds; the three qualified repros print
41. The `#:unqualified` forms (`unqualified-env*`) are refused still,
as Heist does not need them. The editor now takes its layers as
bundles. Drafted 2026-11-27 by Heist, against Fixpt 23af3a07.

## What Heist wants

Every editor file takes `base.fx` and `buffer.fx` as two parameters
(`m-base`, `m-buffer`), each `#:qualified`, and names what it uses of
them in a `(hide (import m-base …))` line. Heist would take the two as
one parameter: a bundle file that makes them once and combines them,

    ;; basis.fx
    (module-parameters ())
    (define m-base ((load-module "base.fx")))
    (define m-buffer ((load-module "buffer.fx") m-base))
    (define core (extend m-base m-buffer))

each file taking `(m-basis (load-moduleof "basis.fx") #:qualified)`
(the dependent module type of 2026-11-20/21, `docs/fx26.md`) and
naming what it uses of `core` in one `import`, as it does now of
`m-base`. The import is what fails.

## What happens

`import` of names from the bundle's member, however the member is named
in the file, is refused: `` `wrap` uses `wrap`, before it is made ``.
`include` of the member by path works, and so does a path to a name
through the member. Repros in `docs/requests/fixpt-import-from-member/`,
each run from there with `fixpt run`; the output is `results.txt`.

`a.fx` (state, a type `t`), `b.fx` (over `a.fx`, a type naming `t`),
`ab.fx` (the bundle above), and for each way a client `c-WAY.fx` and a
program `prog-WAY.fx` that makes `ab.fx` once, then the client over it,
and prints the client's `(x41)`:

| way | the client's lines | `fixpt run prog-WAY.fx` |
| --- | --- | --- |
| `include` | `(hide (include m-ab::core))` | `41` |
| `path` | `(hide (import m-ab core))`, then `(core::wrap 41)` | `41` |
| `import-core` | `(hide (import m-ab core))` `(hide (import core wrap (type u)))` | `` `wrap` uses `wrap`, before it is made `` |
| `import-member` | `(hide (import m-ab m-b))` `(hide (import m-b wrap (type u)))` | the same |
| `define-alias` | `(hide (define core m-ab::core))` `(hide (import core wrap (type u)))` | the same |

The bundle as Fixpt's own note on bundles writes it (`lower.fx`: the
members made, no `extend`), taken `#:unqualified` so that the members
are the file's names (`c-unqualified-env.fx`), refuses the same way; and
a member's type is not reached by `(select m-a t)` there either, only
by `(select (with env m-a) t)` (`c-unqualified-env-select.fx`):

| way | the client's lines | `fixpt run prog-WAY.fx` |
| --- | --- | --- |
| `unqualified-env` | `(env (load-moduleof "lower.fx") #:unqualified)`, `(hide (import m-b wrap (type u)))` | `` `wrap` uses `wrap`, before it is made `` |
| `unqualified-env-select` | the same parameter, `(select m-a t)` in a type | `` `(select m-a t)`: `m-a` is not bound here `` |

The message is at the `import`'s name (`c-import-core.fx`, 4:20). And
`(import m-ab::core wrap …)`, the path written in the `import`, is
refused by the form's own rule: "the module, named by a variable".

## Asked

Any of:

1. `import` from a module a file has by `import` or by a `define` of a
   parameter's path (`import-core`, `define-alias`), as from a
   parameter; or
2. `import` naming its module by a path, `(import m-ab::core wrap …)`.

3. in a file over an `#:unqualified` bundle, its members as modules a
   type may select from, `(select m-a t)`, as a parameter is.

Any of 1 or 2, with 3, lets each editor file take one parameter for base and buffer and
still list exactly what it uses of them. Until then Heist keeps the two
parameters (`include` would bring all ~110 of their names into each
file, unlisted; a path at every use, `core::wrap`, would be several
hundred).
