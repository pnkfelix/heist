# Request to Fixpt: `NATIVE_OF_WORD` outlives the heap its weak references are in

Status: answered. Fixpt e5acbb77 (in a0f2bfa2, pulled 2026-11-26) keeps a
table for each heap, by its serial, dropping a dead heap's (`native_of_word`
in `direct.rs`); Heist's F9 is dropped. `bin/heist-compile --force all`,
which runs the multi-file `compile-file` below, passes on it, twice.
Drafted 2026-11-26 by Heist, against Fixpt f2b2dc42.

## The prompt

`fixpt compile-file` of many files in one process panics, every time, on
the same file:

    thread 'fixpt' panicked at crates/fixpt-heap/src/heap.rs:2894:26:
    index out of bounds: the len is 42 but the index is 84

in `Heap::weak_get`, called from `native_code_of` in
`crates/fixpt-native/src/direct.rs`. `NATIVE_OF_WORD` is a thread-local
cache from a cellular closure's word to the native code `adapt` made for
it, and it holds both as weak references *by number* (`Heap::weak_add`).
Those numbers are good only in the heap that made them, but the cache is
per thread, and `compile-file` makes a heap for each file it compiles. A
later file's heap is asked for an earlier heap's numbers, and its `weak`
table is shorter. (Even where the number happens to be in range, the
`weak_get(w) == Some(word)` check is against another heap's slot.)

`Heap` already has `serial`, documented "for a weak reference held
outside, to be read only in its own heap"; the cache does not use it.

Repro, in Heist at the commit that adds claude.fx (any 25-file
`compile-file` that reaches enough cellular code should do): from
`editor/`,

    ../fixpt/target/release/fixpt compile-file ../kit/macros.fx core.fx rope.fx \
      keys.fx regexp.fx screen.fx json.fx base.fx buffer.fx resolve.fx syntax.fx \
      sexp.fx index.fx view.fx frame.fx calls.fx process.fx files.fx help.fx \
      eldoc.fx scheme.fx cfa.fx eval.fx claude.fx main.fx

Before the fix: 23 files compiled, then the panic (exit 134), three runs out
of three. `fixpt compile-file claude.fx` alone succeeds. After it: all 25,
exit 0, twice.

Heist's fix records the heap's serial in the cache's tuple and, when
`native_code_of` finds itself in another heap, drops the entries without
releasing them (their numbers are the old heap's):

    NATIVE_OF_WORD.with(|t| {
        let mut t = t.borrow_mut();
        if t.2 != heap.serial() {
            t.0.clear();
            t.1 = 64;
            t.2 = heap.serial();
        }
    });

A cache keyed per heap, or kept in the heap itself, would also do.
