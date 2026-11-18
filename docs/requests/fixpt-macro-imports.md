# Request to Fixpt: two bugs met moving Heist's macros to kit

Status: both fixed in Fixpt 7d5ab26d (2026-11-18, TODO §298): the chain
of 11 parameters compiles in 0.11 s (0.09 s with its own copies), and
`buf.fasl` lists only `base.fx` and `../lib/lists.fx`, compiling again
cleanly. Heist's 50 module files now all import kit's macros. Drafted
2026-11-18 by Heist, against Fixpt 6f7bd739.

Since 6e8aa8a4 a module file can import a file's macros. Heist's module
files defined `loop`, `iterate`, `when` and `unless` 68 times between
them, one text each, so we put the four in `kit/macros.fx` (with
signatures) and had each file import the ones it used:

    (hide (define kit-macros (load-module "../kit/macros.fx"))
          (import-with-syntax kit-macros (only loop unless)))

Two bugs stopped us. Today only the 8 files that take no module
parameters (but `kit/lists.fx`, below) import from kit; the other 42
module files, and s7st (§13 below), keep their own copies.

## 1. Compiling a chain of files that import macros takes time exponential in its length

In a chain of module files where each takes the ones before as module
parameters (as the editor's, ratfink's and combo's do), and each imports a
file's macros, each file compiles in about twice the time of the one
before. `bench/macro-imports/param-chain.sh` builds such a chain of tiny
files:

| file | parameters | each imports the macro | each defines its own |
| --- | --- | --- | --- |
| p5 | 4 | 0.07 s | 0.04 s |
| p8 | 7 | 0.19 s | 0.06 s |
| p10 | 9 | 0.63 s | 0.07 s |
| p12 | 11 | 2.61 s | 0.09 s |

The import is in a `hide`, so no file gives the macros on, and none of
them uses another's macros. It looks as if each parameter's `load-moduleof`
reads its file's imports again, and so the imports of every file before
it, once for each way down the chain.

In the editor, whose modules are larger, it is far worse. A file with
eldoc.fx's first 8 parameters, every one of whose files imports kit's
macros, took 9–15 s; `help.fx` (11 parameters) did not finish in 60 s;
`eldoc.fx` (12) ran out of heap after two minutes and 16 GB: "the heap is
full: it would need 3859166918 words live, and holds at most 2147483648".
`bin/heist-compile --force all` took 336 s, against 30.

**Also:** a `compile-file` of a file whose `.fasl` exists seems to reuse
what that `.fasl` holds. `help.fx` compiled in 0.9 s beside its
`help.fasl`; renamed, or with `help.fasl` removed, it did not finish in
60 s. So a build that only recompiles hides the cost until a `.fasl` is
missing.

**Expected:** a hidden import costs a file about what its own
`define-syntax` would, whatever its parameters.

## 2. A `.fasl` can record a dependency by another file's relative path, and then never recompile

When a file depends on another file by two routes, its `.fasl`'s `dep`
line for that file may take the path as the other route spelled it,
relative to some other directory. `bench/macro-imports/dep-path.sh`
reproduces it:

- `lib/lists.fx` loads `"macros.fx"` (its neighbour);
- `app/base.fx` loads `"../lib/macros.fx"`;
- `app/buf.fx` takes `base.fx` as a module parameter and loads
  `"../lib/lists.fx"`.

`buf.fasl` then says:

    dep module 78a5cba71539e001 base.fx
    dep module e487f5e02530b610 macros.fx
    dep module 88c29af51fd9f833 ../lib/lists.fx

From `app/`, `macros.fx` names no file. The next `fixpt compile-file
buf.fx` reads `buf.fasl` first and fails before it can write a new one:

    fixpt compile-file: cannot read `macros.fx`: No such file or directory (os error 2)
      and as a program's file: in `buf.fx`: unbound variable `module-parameters`

Only deleting `buf.fasl` gets out of this. In Heist this happened when
`kit/lists.fx` imported `kit/macros.fx` as `"macros.fx"`, and
`editor/base.fx` imported it as `"../kit/macros.fx"`. It hit
`editor/buffer.fx`, `combo/term.fx` and `casing/circuit.fx`. We work
around it by keeping `kit/lists.fx`'s own `loop`. Every other importer
is in a directory beside `kit/` and spells the path the same way, so a
borrowed spelling still resolves.

**Expected:** each `dep` path is relative to the file whose `.fasl` it
is, or absolute. Also, a `.fasl` whose `dep` can't be read should be
treated as stale and replaced, not refused.

## Also seen, already reported

- `import-with-syntax` at a program's top level reads its path from the
  current directory (`should-work.md` §13): still so on 6f7bd739, so
  s7st keeps its own macros.
- A local binder now shadows a macro (272aebcf). So `ratfink/eval.fx`,
  which has a parameter `when`, keeps its `if-so`. That is right, but a
  file can't import a macro under another name, as R7RS's `(rename …)`
  would let it.
