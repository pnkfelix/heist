# Request to Fixpt: importing macros, continued

Status: items 1 and 2 fixed, item 3 in part, in Fixpt e5a55c09 (TODO §298,
§300). Rechecked 2026-11-18: `app/`'s four repros run; `main-param.fx`
runs once `user-param.fx` imports in a `hide`, `(hide (import-with-syntax
m-lib …))`, which Fixpt now asks for. `main-own.fx` (an instance a module
file makes itself) and the top-level instances (`main-top.fx`,
`main-top-proj.fx`, Fixpt's step 4) are still refused. Item 4, found
since, is open. Drafted 2026-11-18 by Heist, against Fixpt 7d5ab26d.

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

## 3. No way to import the macros of a file with module parameters

The editor's commands are 58 of the shape `(subr pure (…) frame-action)
(lambda (…) (lambda ((fr (actor frame)) (f frame)) …))` and 49 of `(lambda
((b buffer)) …)`. A `define-frame-command` macro would save about 4.1 KB
(`docs/survey-modules-macros.md`, X2). Its template names `frame-action`
and `frame`, which `frame.fx` defines. `frame.fx` takes module parameters
(7), and so does each of the 7 files that would use the macro, which
receives `frame.fx`'s instance as a parameter of its own. A macro's free
names mean what they mean where it is defined, so it must be defined in
`frame.fx` (or in a file that sees its types), and imported from an
instance of it. Every way of doing so is refused
(`bench/macro-imports-2/instance/`, where `lib.fx` takes one module
parameter and defines `make-thing`, whose template names a type it gives):

| where | how | repro | result |
| --- | --- | --- | --- |
| a program's top level | `(define lib ((load-module "lib.fx") base))` | `main-top.fx` | "`import-with-syntax` takes a name defined as `(load-module "path")`, and `lib` is not one" |
| a program's top level | `(define lib ((proj (load-module "lib.fx") base)))` | `main-top-proj.fx` | "`base` is not a type" |
| a module file | the instance as its module parameter `m-lib` | `main-param.fx` | "… and `m-lib` is not one" |
| a module file | `(define m-lib ((load-module "lib.fx") m-base))` | `main-own.fx` | "… and `m-lib` is not one" |

fx26.md's "The macros of a file with module parameters are imported of an
instance of it" covers `((proj (load-module "counter.fx") @globals))`, a
file whose parameters are regions; its "Not yet" names the module-file
case. A file of module parameters seems to have no instance
`import-with-syntax` takes.

So each of the 7 files would define the macro itself, at about 500
characters each, and Heist hasn't written it.

**What would help, most to least:**
- `import-with-syntax` of a module parameter (`m-frame`), its macros
  meaning the instance the parameter is. That is how Heist's module files
  are built, and it needs no `include` of an item.
- `import-with-syntax` of an instance of a file with module parameters,
  `((load-module "f") m …)`, at a program's top level.

## 4. A file whose macros are imported from a parameter can't import from one itself

Found 2026-11-18 on Fixpt e5a55c09, with `define-buffer-command`. The
editor's `buffer.fx` defines it; `frame.fx` would import it from its
parameter `m-buffer`; and `calls.fx`, `files.fx` and the rest already
import `frame.fx`'s own macros from their parameter `m-frame`. `frame.fx`
compiles on its own, but loading it as `calls.fx`'s parameter refuses its
import. The repro is `chain/`: `a.fx` defines `inc`; `b.fx` imports it from
its parameter `m-a` and defines `inc2`; `c.fx` imports `inc2` from its
parameter `m-b`.

    fixpt: main.fx:7:12: in `c.fx`, 3:7: in `b.fx`, 3:7: `import-with-syntax`
      takes a name defined as `(load-module "path")`, and `m-a` is not one

Without `c.fx`'s import, `main.fx` gives 3. So `b.fx`'s
`(hide (import-with-syntax m-a …))` is taken when `b.fx` is checked alone
or loaded, but not when `b.fx` is read for the macros another file imports
of it.

**Expected:** 3. **Workaround:** `frame.fx` keeps its 4 buffer commands
written out (`tools/macros/commands.py`).
