# Fixpt: a mapping by identity that was in a heap dump

From Heist, 2026-11-30, against Fixpt `main` at 4fbd1a81 (x86_64 Linux,
a release build). **Answered** by Fixpt b92fccc7 (2026-12-02, its
`TODO.md` §329): both fixed there, the runner gives 0 for each on Fixpt
as it comes, and Heist's patch is dropped. As sent: two faults, both of a mapping keyed by
identity that is a global of a program whose heap is dumped (`fixpt
dump`) and resumed (`fixpt resume`). The first Heist has patched in its
copy; the second it has not.

```sh
FIXPT=/path/to/fixpt docs/requests/fixpt-mapping-in-dump/run.sh
```

On 4fbd1a81 as it came:

```
1-set-after-resume: run exits 0, resume exits 139
2-found-before-missing-after: run exits 0, resume exits 1
```

With Heist's patch (below): `resume exits 0` for the first, the second
unchanged.

## 1. The first write to such a mapping after a resume is a segmentation fault

`1-set-after-resume.fx`: a global mapping keyed by arrays, empty when
the heap is dumped; `main` sets a key and reads it back.

How Heist met it: every start of ratfink from its dump (`ratfink/reader.fx`
keeps the place each datum was read at in such a table). 6 of Heist's
416 tests failed, all by signal 11; from source all passed.

The cause, from gdb and the source. The fault is a store in
`fixpt_runtime::eqtable::set` (in ratfink, `reindex`, under `find`), to
an address in the image's part that `resume` maps `r--p`. The mapping's
index (§324, step 5: "a raw object the collector does not trace") is
made by `heap.alloc(ObjType::Bytevector, …)`. An image made static
(`Heap::image_split_static`) puts each object "in the half its kind or
its frozen fields say": `!layout::settable(kind) || fields_frozen` is
the immutable half, and a bytevector's kind is not settable, since no
reference is written in one. So the index is in the half mapped
read-only, and `set_raw_word` on it faults.

**Heist's patch** (`FIXPT-CHANGES.md`, F10; `fixpt-runtime/src/eqtable.rs`):
the index is a flat array of `FLAT_U64` (`make_flat_array`, `flat_bits`,
`set_flat_bits`), a kind that is settable and whose suffix is not
traced; its layout within is as it was. Fixpt's suite and Heist's pass
with it; the cost on Heist's table benchmark is in `FIXPT-CHANGES.md`.
It is the smallest change that we could see, not a claim about the right
one: `raw_word` on a bytevector that a program can reach
(`bytevector-u8-set!`, if FX-26 has such a thing on a dumped global)
would seem to have the same fault, and we did not look.

## 2. A key set before the dump is not found after the resume

`2-found-before-missing-after.fx`: the same mapping, a key set at load;
`main` looks it up. Run directly it is found; resumed it is not, with
no failure: `mapping-ref` gives its default.

Not patched, and its cause not confirmed. From reading: a mapping whose
hashes hold addresses is stale when its stamp is not the heap's count of
collections (`fresh`); making the image moves every object to the static
area, and a resumed heap's count is, it seems, what the stamp was. Heist
is not hit by it today (ratfink's table is emptied at each run; s7st's
are made at run time), and we do not know that it is new with 4fbd1a81:
the same reasoning holds of the table before §324, which we can no
longer run.
