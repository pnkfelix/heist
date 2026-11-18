# Request to Fixpt: an imported macro whose expansion uses a procedural macro of its own file

Status: open. Drafted 2026-11-18 by Heist, against Fixpt 7d5ab26d.

`kit/records.fx` holds `product-with`, an explicit-renaming macro (with a
contract) that copies a record but for the fields its use gives, and
`define-updater`, a `syntax-rules` macro that defines a record type's
updater, `(settings-but s (limit 5))`, whose template uses `product-with`.
`define-updater` works at a program's top level, but not in a module file,
which is where Heist would use it. The repros are in
`bench/macro-imports-2/`: `kit/r.fx` defines `pw`, a procedural macro, and
two macros whose expansions use it.

## 1. A module file can't use an imported `syntax-rules` macro whose template uses a procedural one

`(define-syntax via (macro (_ e @ expr) expr) (syntax-rules ((_ e) (pw
e))))`, with `pw` procedural in the same file:

| where `(via 7)` is | repro | result |
| --- | --- | --- |
| a program's top level | `app/top.fx` | 7 |
| a module file | `app/main-via.fx` | refused |

    fixpt: main-via.fx:1:1: the checkers disagree: the Rust checker takes
    `%shared:uses-via.fx`'s definition, and the one written in FX-26
    refuses it: a use of `%syntax:../kit/r.fx:pw` that no clause of it matches

The checker written in FX-26 seems to read `pw` as a `syntax-rules` macro.
A module file that imports `pw` itself and uses it, directly or in its own
`syntax-rules` template, is fine, and that is what Heist does for now: each
file defines its updaters itself, at about 110 characters a record type,
instead of a `define-updater` line.

## 2. An imported procedural macro whose expansion renames another macro of its file

`(define-syntax via-er (macro (_ e @ expr) expr) (er-macro-transformer
(lambda (form rename compare) `(,(rename 'pw) ,(car (cdr form))))))`:

| where `(via-er 7)` is | repro | result |
| --- | --- | --- |
| a program's top level | `app/top-er.fx` | refused |
| a module file | `app/main-via-er.fx` | refused |

    fixpt: top-er.fx:6:1: `(with #%fx name)` names one standard binding
      in the expansion of `via-er` at top-er.fx:6:1

`rename` of the file's own macro `pw` seems to give a standard binding's
name, which `pw` isn't. Heist doesn't need this today, but it is the
natural way to write a procedural `define-updater`.

**Expected:** both expand to `(pw 7)` meaning the file's `pw`, as a
`syntax-rules` template's free name does at a program's top level.
