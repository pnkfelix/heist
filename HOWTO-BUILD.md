# How to build Heist

From a clean checkout to passing tests is four commands, run from the top
of the repository. They take about two and a half minutes on the Linux
x86_64 machine these steps were last checked on (2026-11-25, on a fresh
clone).

```sh
(cd fixpt && cargo build --release -p fixpt-cli)   # 1. Fixpt          44 s
fixpt/target/release/fixpt prewarm                 # 2. Fixpt's caches 11 s
bin/heist-compile all                              # 3. Heist          66 s
cargo build --release -p heist-image               # 3b. images in a terminal (optional)
cargo nextest run                                  # 4. the tests      13 s
```

The last should end with a line like
`Summary [ 13.855s] 415 tests run: 415 passed, 2 skipped`.

## What you need first

| What | For | Needed? |
| --- | --- | --- |
| Rust, stable (`cargo`) | Building Fixpt and the test runner | yes |
| A POSIX shell, and `bash` | The launchers in `bin/` (`bin/ratfink` is bash) | yes |
| [cargo-nextest](https://nexte.st) | Step 4 (`cargo test` runs them too) | for the tests |
| Python 3 | The editor's UI tests, and `s7st/gen-prelude.py` | for the tests |
| `z3` on the `PATH` | ratfink's default solver (`--solver combo` needs none) | optional |
| `python3` | `--web` (it carries the sockets), and the tests that drive a terminal or a socket | for those |
| A checkout of Larceny's `accomplice` repository | s7st's 13 `conformance::` tests, and ratfink's playback | see below |

- **Platforms:** Heist is developed on Linux, x86_64. Fixpt also compiles
  FX-26 to native code on arm64, Linux or macOS. On a Mac, when last
  tried, combo's tests and three UI tests failed because of its `/bin/sh`
  and `mv` (`FIXPT-CHANGES.md`, the entry for Fixpt 59114584).
- **Disk:** about 1.3 GB in the checkout (the heap dumps are 1.1 GB of
  it), plus Fixpt's caches under `~/.cache/fixpt` (or `$XDG_CACHE_HOME`).
- **The conformance tests** read Larceny's R7RS test suite from a git
  repository at a pinned commit (`s7st/conformance/run.sh` names it). Set
  `R7RS_TESTS_REPO` to a clone of `github.com/larcenists/accomplice`.
  Without one those 13 tests fail, and the other 251 are unaffected.
- **ratfink's playback** runs counterexamples under Larceny. Set `LARCENY`
  to its executable. Checking proofs does not need it.

## What each step does

1. **Fixpt.** `fixpt/` is a Cargo workspace of its own, apart from the one
   at the top. This builds `fixpt/target/release/fixpt`, which every
   launcher in `bin/` runs. A launcher that cannot find it says so, with
   this command.
2. **Fixpt's caches.** Fixpt's checker and compiler are themselves FX-26.
   `prewarm` compiles them once and keeps the result, so that the first
   real use does not pay for it. Skipping this step only makes step 3
   slower.
3. **Heist.** `bin/heist-compile all` does two things:
   - It compiles every `.fx` file of every program to a `.fasl` beside it,
     which Fixpt loads in place of the source while the source is
     unchanged.
   - It makes a *heap dump* of each program, loaded and ready, in
     `target/dumps/`. A launcher resumes its dump, starting in about
     0.03 s where loading takes 0.4 to 1.2 s.

   Neither is needed for correctness. With no `.fasl`s and no dumps, the
   launchers load everything from source, slowly.
4. **The tests.** The crate in `tests/` gives each test of each program's
   shell runner a name, such as `combo::php32.cnf` or `ui::dired`.
   `cargo nextest run combo::` runs one program's.

Now try things: [HOWTO-PLAY.md](HOWTO-PLAY.md).

## After changing something

| You changed | Run |
| --- | --- |
| A program's `.fx` files | `bin/heist-compile PROGRAM` (`editor`, `s7st`, `cfa`, `combo`, `ratfink`, `casing`, `alibi`, `front`) |
| s7st's files | `bin/heist-compile s7st cfa` (the CFA loads s7st's files) |
| combo's files | `bin/heist-compile combo ratfink casing alibi` (ratfink, casing and alibi load combo's solver) |
| `front/` | `bin/heist-compile front editor` (the editor loads front's server) |
| `kit/` | `bin/heist-compile all` (everything loads kit) |
| `fixpt/` | steps 1 to 3 again, all of them |

- `bin/heist-compile` compiles every file of its targets, changed or not.
  `--timestamps` compiles only what looks stale by the files' times.
- `bin/heist-dump --stale` lists the heap dumps that are out of date. A
  launcher with a stale dump still works: it loads from source, quietly
  and slowly.
- A stale `.fasl` is not silent. Fixpt warns on the standard error and
  loads from source, and that warning fails the tests that compare
  output.

## Starting over

```sh
bin/heist-compile clean      # remove every .fasl in Heist
bin/heist-dump --clean       # remove every heap dump
rm -rf target fixpt/target   # and the Rust builds
```

`.fasl` files and `target/` are ignored by git, so `git status` will not
show them.

## Updating Fixpt

`fixpt/` is a squashed git subtree of
`git@github.com:pnkfelix/fixpt.git`. To take a newer Fixpt:

1. Pull it, from a clean working tree:

   ```sh
   git subtree pull --prefix=fixpt git@github.com:pnkfelix/fixpt.git main --squash
   ```

2. Build everything again. Old `.fasl`s and dumps are stale against a new
   Fixpt, so compile with `--force`, twice if the first run reports
   anything stale:

   ```sh
   (cd fixpt && cargo build --release -p fixpt-cli)
   fixpt/target/release/fixpt prewarm
   bin/heist-compile --force all
   ```

3. Test both ways of starting the programs, one after the other:

   ```sh
   cargo nextest run                   # resuming the heap dumps
   HEIST_NO_DUMP=1 cargo nextest run   # loading from source
   ```

   Then ratfink against shakedown (`docs/ratfink.md`), and each repro of
   `docs/fx26-surprises.md` (in `docs/requests/bench/should-work/` and
   `docs/fx26-surprises/`), to see which of its entries the new Fixpt
   has answered; mark each there.

4. Record it at the top of `FIXPT-CHANGES.md`, under "Base": the Fixpt
   commit and its date, what it brought, whether Heist had to change, and
   the test counts. The entries already there show the form.

`FIXPT-CHANGES.md`, "Reading and moving the base", has the commands for
seeing Heist's own changes to `fixpt/` and for offering one upstream.
