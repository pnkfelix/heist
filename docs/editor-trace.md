# The editor: a trace of a session, to replay it (a plan)

A plan, 2026-12-16, **its phase 1 built the same day** ("What is
built", next). For bug reports: the user
runs the editor with `--record FILE`, meets the bug, and sends the file;
`--replay FILE` runs the same session again, with nothing of the
machine it was recorded on, to the same screens.

    bin/heist-edit --record bug.trace [FILE]     as ever, and a trace written
    bin/heist-edit --replay bug.trace            the session again, from the trace alone
    bin/heist-edit --replay bug.trace --check    no screen: exit 1 at the first difference, said

A trace has three things, in the order they happened:
1. **what came from outside**: every input, and every answer the world
   gave the editor (a file's text, a process's output, the clock), as rr
   keeps a program's system calls;
2. **what the editor made of it**: each key sequence with the command it
   ran and the buffer it ran in, each turn that failed, each message
   echoed; and each screen's hash;
3. **what it asked of the world** (a file written, a process started, a
   line sent to one), not done again in a replay, only compared.

1 is what a replay needs. 2 and 3 are what a person reads, and what a
replay checks itself against: the first command, write or screen that
differs is where the two runs part, and is said.

## What is built (phase 1)

    bin/heist-edit --record TRACE [--record-bytes] [FILE]
    bin/heist-edit --replay TRACE [--check] [--timed]
    editor/tests/ui.sh --traces [NAME …]     each UI scenario recorded, then replayed twice

- `editor/trace.fx` (the lines and their order), and in `main.fx` two
  front ends around the real one: one writes each `size` and `next` it
  gives, the other gives the trace's. Nothing else in the editor knows.
- **The file is JSON, a line an entry** (not the s-expressions drawn
  below: the editor has a JSON reader and writer, and a test in Python
  reads a line with one call). `trace.fx`'s head lists the entries:
  `trace`, `size`, `next` (with what it `got`: key, mouse, resize, news,
  none), `bytes` (the terminal's, with `--record-bytes`), `note`, `end`.
- **Notes**, each compared in a replay: `command` (the keys, the
  command's name, the buffer: `frame.fx`'s `dispatch-key`), `failed` (a
  turn that failed), `echo` (a message sent to the echo area), `screen`
  (a hash of each screen painted).
- **How it ended:** `{"t":"end","how":"quit"}` written by the editor; if
  it died, `bin/heist-edit` appends `"how":"died"` with Fixpt's exit
  status and what it wrote to standard error, and puts the terminal
  back. No `end`: cut short from outside.
- **The directory the editor was started in** is the trace's `cwd`
  (`bin/heist-edit` gives it as `$HEIST_CWD`, since it changes to
  `editor/`): a buffer with no file finds files and runs commands
  there, and a replay uses the trace's.
- **A replay** takes its file's name from the trace, gives the keys with
  no waiting (`--timed`: as recorded), and at the trace's end hands the
  keyboard to the user, or with `--check` ends: exit 0 and `replay: N
  entries, no difference`, or exit 1 and the entry where it parted, the
  trace's and the editor's side by side.
- **The world is the machine's**, as phase 1 says: files and processes
  are read and run again. A session that saved a file is replayed with
  the file put back first.
- Tried: a session replayed twice from a dump and once from source, no
  difference; a key changed in the trace, a file's text changed: each
  said at its entry; a turn that fails, a file not found, a clean end,
  the editor killed (`died`, exit 137). The first report made with it:
  `editor/tests/traces/find-file-period.trace`.
- **Not yet:** all the UI scenarios through `--traces` (three run:
  agree); a message put in the echo area by a key's own turn ("is
  undefined", "Quit") as a note, which only the screen's hash has; the
  web front end tried.

## Why it can be done here

Read 2026-12-16, at Fixpt 8c7cc5cc:

- **One thread, and queues in order.** `core.fx`'s scheduler has three
  queues of actors with mail (interactive, display, idle), each first in
  first out; `run-turns!` takes the first of the first class that has
  one. No clock, no hash order, nothing random: given the same messages
  delivered in the same order, the same turns run in the same order.
- **A turn does no I/O.** `turn-eff` has no `io`: the checker holds
  every message of every actor to it. What touches the world is a
  command a turn returns (`cmd-eff`, whose `world` is `base.fx`'s list
  of `io` effects) or the loop in `main.fx`.
- **The loop has one way in for input.** `main.fx` is written against
  `frame.fx`'s `front-end` alone: `(#:next timeout)` gives `#:key`,
  `#:mouse`, `#:resize`, `#:news` (a process has something) or `#:none`
  (the time passed). The terminal and the web page are two makers of
  that record. So inputs are recorded once, above both, as keys and not
  bytes.
- **Every command has a name**: `frame.fx`'s `named` (Emacs's names),
  which M-x and the keymaps look up.
- **The world's primitives are few**, and a process is an int:

  | what | primitives | where called |
  | --- | --- | --- |
  | input | the front end's `next`, `size`, `start` | `main.fx` |
  | files read | `read-file`, `file-info`, `list-dir` | `base`, `buffer`, `files`, `frame`, `help`, `claude`, `web` |
  | files written | `write-file` | `files`, `frame`, `help` |
  | processes | `process-start`, `-output`, `-status`, `-exit`, `-news`, `-write`, `-signal`, `-close-input` | `process`, `scheme`, `cfa`, `claude`, `terminal` (images) |
  | the environment | `get-environment-variable`, `(args)` | `buffer`, `web`, `main` |
  | the clock | `(clock)` | `terminal`, `web` (their waits only) |

  Some sixty call sites in twelve files. No `attempt-within` and no
  random number in the editor.

What is not known, and phase 1 finds out by replaying: whether anything
else differs between two runs (the order a `list-dir` gives is recorded,
so not that; a heap dump resumed against a load from source should not,
both running the same code).

## The design

**A module between the editor and the world**, `editor/world.fx`: one
procedure for each primitive in the table, of the primitive's type, and
the editor's files call these and never the primitives (the checker can
hold them to it: `world` in `base.fx` becomes this module's effect, and
a file that names `(io fs-read)` itself no longer checks). Each has
three bodies, chosen once at start:

| mode | a read (`read-file`, `process-output`, `next` …) | a write (`write-file`, `process-write`, `process-start` …) |
| --- | --- | --- |
| plain | the primitive | the primitive |
| record | the primitive, its answer appended to the trace | the primitive, what was asked appended, and its answer |
| replay | the trace's next entry, which must be this call with these arguments | nothing done; compared with the trace's next entry, whose answer is given |

In replay no file is read or written and no process runs: `s7st`, the
CFA and Claude are their recorded output. `process-start` gives the int
it gave when recorded.

**A mismatch in replay is the finding, not a crash.** The editor asked
for something else than it did when recorded: the trace's entry and the
call are shown (`replay: at entry 412 the trace has (read-file
"/a/b.fx") and the editor asked (list-dir "/a")`), and with `--check`
the run ends, exit 1. Without it the replay goes on from there as a
plain run cannot, so it stops too, the screen left as it was.

**The annotations** are written by the editor's own layers through one
more procedure of the module, `(trace-note! kind text)`, nothing in
plain mode:
- `frame.fx`, where a key sequence is resolved: the keys as the keymap
  names them, the command's name, the buffer's name, or `undefined`;
- `core.fx`'s failure handler: the actor and what the failure said;
- `frame.fx`'s `echo`: the message;
- the painter: the screen's hash (rows, cursor, faces), and with
  `--record-screens` its text.

In replay a note is compared with the trace's as a write is.

**Time.** The clock is read only to wait (`next`'s timeout). A wait's
outcome is recorded, and how long it took; a replay does not wait
(`--replay-speed 1` waits as long as the recording did, to watch it).
Eldoc's turn comes after a wait of 100 ms that ended `#:none`, which is
an entry like any other, so it comes at the same place.

## The file

Lines an FX-26 reader reads (`read-datum`), one entry each, so that a
trace is `grep`ped and cut by hand, and a part of one is a test:

```scheme
(heist-trace 1 (fixpt "8c7cc5cc") (heist "COMMIT, or COMMIT+changed") (args "notes.fx") (front terminal))
(in 0 (size 24 80))
(in 1 (read-file "/home/u/notes.fx") (ok #r"..."))
(note 2 (screen #x51c0e2))
(in 3 (next 500) (key C-x) (ms 1840))
(in 4 (next 500) (key C-f) (ms 210))
(note 5 (command "C-x C-f" "find-file" "notes.fx"))
(in 6 (list-dir "/home/u/") (names ("a.fx" "b.fx")))
(out 31 (process-start ("bin/s7st" "--serve") "") (started 3))
(in 40 (process-output 3) "s7st ready\n")
(note 58 (failed "notes.fx" "car: not a pair"))
```

A file's text is there once: a second read that gives the same text
says `(same 1)`.

**What a trace holds, said to the user when recording starts:** the text
of every file the editor read, every directory's names it listed, what
every process wrote (Claude's too), the environment variables it asked
for, and every key typed, a password typed into `*shell*` among them.
`--record` prints that, and the trace's first line repeats it. A trace
is to be read before it is sent.

## Phases

1. **Inputs and notes; replay with the world as it is.** `world.fx` with
   `next`, `size` and `trace-note!` alone; `--record`, `--replay`.
   Files and processes are the machine's own in a replay. Enough for a
   bug that needs only keys in a file the reporter also sends, and it
   measures the first unknown: the UI tests' scenarios
   (`editor/tests/ui/*.keys`), each recorded and replayed, must give
   their `.screen`.
   - Done when: every UI scenario that runs no process replays to the
     same screen hashes, twice.
2. **Files and the environment.** The reads and writes of the table's
   second, third and fifth rows through `world.fx`; a replay touches no
   file. `--check`.
   - Done when: a recording made in one directory replays in an empty
     one, and a scenario that saves a file replays with no file made.
3. **Processes.** The fourth row. The order of `process-news` against
   keys is the recorded order of `next`'s answers, so a slow `s7st`
   replays as slow as it was against the typing.
   - Done when: the scenarios with `s7st`, the CFA, compile and `*shell*`
     replay with none of them installed.
4. **The web front end.** Its `next` is covered by phase 1; what is
   left is what the page asks for besides (`/image/N`, the page itself),
   which a replay has no page to ask. Replay of a web session to hashes
   only, or to a terminal.
5. **Uses beyond a report.** A trace cut to its shortest that still
   fails (drop entries from the end, then keys one at a time, `--check`
   each); a trace as a test (`editor/tests/traces/`, run by nextest);
   `--replay` stopped at an entry and handed to the keyboard, which
   needs the world's state made from the trace (files written to a
   scratch directory) and is the hard part.

## What it costs

- **The source:** sixty call sites changed to the module's names; no
  change to any actor. `terminal.fx` and `web.fx` keep their own reads
  (they are below `next`).
- **Running, not recording:** a call through a record's field where a
  primitive was called. None is in a loop that is hot (a key, a file, a
  process's line).
- **A trace's size:** the files read, once each, and the processes'
  output. Opening Heist's own sources reads tens of files (the index):
  megabytes. `--record` could keep a hash for a file under the
  repository at a named commit (`(at "COMMIT" "editor/frame.fx")`),
  later.

## Open, for the user

- **Keys or bytes.** The plan records keys, above the terminal: one
  trace format for the terminal and the page, and readable. A fault in
  `keys.fx`'s reading of a terminal's bytes is then not in a trace.
  `--record-bytes` could keep them too, as a note.
- **A password in `*shell*`** is in the trace as its keys. Nothing here
  knows a prompt asks for one; the warning is all there is.
- **A replay on another Fixpt or another Heist** than the recording's
  will often part from the trace, which is then the answer to "is it
  fixed" only if it parts where the bug was. The first line says which
  both were; `--replay` warns when they differ.
