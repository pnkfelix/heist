# Fixpt: a module's small member that reads a field, inlined in a program, costs its caller its native code

From Heist, 2026-12-02, against Fixpt `main` at b92fccc7 (x86_64 Linux, a
release build, `fixpt prewarm` done). **Answered** by Fixpt b7396c3a
(2026-12-02, its TODO §331): the runner below gives exit 0 and nothing
written for all three, and kit's way round is undone.

```sh
FIXPT=/path/to/fixpt docs/requests/fixpt-inlined-member-extract/run.sh
```

A module file has one member, `(define* cnt (subr pure (box) int) (lambda
(t) (extract t #:count)))` (`field.fx`). A program loads the file,
imports `cnt` and calls it in `main` (`uses-field.fx`). `fixpt run`
gives the right answer and writes, to standard output:

```
; not in the native convention yet, so `main` runs as cellular code: `main` has no register code
; not in the native convention yet, so run as cellular code: `lambda@0` has no register code
```

The same with the member's body `5` in place of the `extract`
(`plain.fx`, `uses-plain.fx`) writes nothing. The same from the module
file's `.fasl`. What the runner prints here:

```
uses-plain.fx: exit 0, wrote: nothing
uses-field.fx: exit 0, wrote: (the two lines)
uses-field.fx, field.fx from its .fasl: exit 0, wrote: (the two lines)
```

**What it looks like.** §326's stage 2 (a module's small member inlined
behind a re-export at a program's top level, 3d3fb596). Fixpt's own
`tests/programs/native/inlined-extract.fx` says of top-level procedures
that an inlined `extract` needs its field resolved when the body is
kept, "else the caller has no register code, and runs as cellular code,
ten times slower"; the member kept from a module looks to be without
that.

**How it was met.** `kit/tables.fx`'s `table-count`, `(- (get (extract t
#:count)) 1)`, called from a test's `check` and from a benchmark's
`main`. Heist's programs are module files and the suite did not meet it,
but any accessor a program imports would. kit's works round it (the
member calls a hidden one, which a member naming another member is not
inlined for).

**Asked.** That such a member be inlined with its field resolved, or not
inlined; and, apart from this fault, that the message go to standard
error, where a program's own output is not.
