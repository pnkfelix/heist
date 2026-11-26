# Claude in the editor

`M-x claude` opens `*claude*`, a conversation with Claude through
Anthropic's Messages API. Claude is told where it is (the system prompt,
`editor/claude-system.md`), and it can look at the editor and act in it
through tools that the editor itself runs (`editor/claude-tools.json`,
carried out in `editor/claude.fx`).

This is the first experiment, using the API directly, against the other
choice of running the external Claude Code. The question to answer is
how much an agent inside the editor gains from seeing the editor's own
state: its buffers as they are, its commands, its FX-26 session.

## Using it

| Keys | What happens |
| --- | --- |
| `M-x claude` | `*claude*` shown in another window and selected (made the first time) |
| `RET` in `*claude*` | the text after the last `> ` sent |
| `C-c C-k` | the request out given up; the question is forgotten |
| `C-c m` (`M-x claude-model`) | the model, completed from `claude-models.json` |
| `C-c e` (`M-x claude-effort`) | the effort: low, medium (the default), high, xhigh, max |
| `M-x claude-ask` | a question read in the minibuffer, from any buffer |
| `M-x claude-reset` | the conversation forgotten |

**The key.** `bin/heist-claude` reads `$ANTHROPIC_API_KEY`, or else the
first line of `~/.config/heist/anthropic-api-key` (make it `chmod 600`).
Keep it out of the repository. The key goes to curl in a header file of
mode 600, not on the command line, where `ps` would show it.

**What it costs.** `*claude*`'s mode line says the model and its price
per million tokens (input/output), the effort, and what every request
since the editor started has used and cost:

    ---- *claude*   L40  opus-5.5 $4/$20/Mtok medium | $0.0342 | 7 req 61.2k in 1.9k out, 52.0k cached

After each answer, a line in the buffer says what that question cost
(all its requests, tools and all). Prices are in `editor/claude-models.json`,
read for each request, so a price can be corrected without rebuilding.
Each request is priced at the rates of the model that answered it (the
answer's `model`). An unknown model is counted but not priced, shown as
`$…+?`. The rates as of 2026-11 ($/Mtok, input / output / cache read /
5-minute cache write):

| Model | Input | Output | Cache read | Cache write |
| --- | --- | --- | --- | --- |
| claude-haiku-5-5 (prompt ≤ 100K) | 0.10 | 0.50 | 0.01 | 0.125 |
| claude-haiku-5-5 (prompt > 100K) | 0.50 | 2.50 | 0.05 | 0.625 |
| claude-sonnet-5-5 | 2 | 10 | 0.10 | 2.50 |
| claude-opus-5-5 | 4 | 20 | 0.20 | 5 |
| claude-fable-5-2 | 8 | 40 | 0.20 | 10 |

Haiku's cache rates are its multipliers (0.1× and 1.25× of input) applied
to its two rate cards. They are not quoted directly, so check them on
the pricing page before relying on them.

**Changing models mid-conversation** works: the conversation is resent
whole on every request, so the next question simply goes to the new
model. What it costs: the prompt cache is a model's own, so the first
request after a switch writes the whole conversation to the cache again
at the write price (1.25× input), and the requests after it read from
the new cache. Thinking blocks are kept and sent back unchanged. A model
that cannot read another's (any move away from Opus 5.5 except up to
Fable 5.2, for instance) has them dropped by the API, unbilled, and
answers without that reasoning. Changing the effort also invalidates the
cached conversation (not the system prompt and tools). To compare models
on one task, `M-x claude-reset` between runs gives each a clean start.

## How it works

The editor runs the agent loop. A request is one run of
`bin/heist-claude`, a shell script that posts the body it reads on stdin
with curl and writes the answer to stdout. It writes its own failures
(no key, no network) as API-shaped errors, so the editor reads one kind
of answer. The editor starts it as a process (Fixpt's `process-*`, F4)
and polls it from the main loop, as it polls the CFA's server
(`claude-poll!` in main.fx). Typing goes on meanwhile.

The answer is parsed by `editor/json.fx`, a JSON reader and writer
written for this. It keeps numbers as their text, so a value read is
written back as it came. The conversation is kept as the JSON the API
gave, and resent as it was, thinking blocks and their signatures too: no
history is edited, so preserved thinking's history check is never in
question. If the answer asks for tools, each is run in turn: most in a
turn of the frame's, which can read every buffer's state (`actor-state`);
`read_file` and `list_directory` in a command, which may do I/O; and
`eval_fx26` through eval.fx's session (M-:'s), which now reports what a
form gave to a caller (`eval-text-reporting!`), not only to the echo area.
A tool whose turn fails (a fault in user code, a bug) gets the failure as
its result: main.fx's failure handler tells `claude-turn-failed!`. All
the results go back in one message, and the next request is made. The
turn ends when an answer asks for no tools, or after 40 requests.

A turn that fails (an API error, a cancel, a bad answer) is forgotten:
the conversation goes back to what it was before the question, so the
next question starts from a valid history. What the failed turn did to
buffers stays, and so does its cost.

The requests ask for: `claude-opus-5-5` by default, `max_tokens` 16000
(not streamed), adaptive thinking (the default, its text omitted),
`output_config.effort` as set, top-level `cache_control` (the
conversation's prefix cached on every request), and `fallbacks:
"default"` (beta `server-side-fallback-2026-07-01`) so that a refusal is
answered by another model. Haiku 5.5 has no fallback, and
`claude-models.json` says not to ask for one.

**The tools** (`claude-tools.json` has their full descriptions):
`editor_state`, `list_buffers`, `read_buffer`, `search_buffers` (the
editor's own regexps), `read_file`, `list_directory`, `list_commands`
(help.fx's table of what each command does), `eval_fx26`, `edit_buffer`
(an exact, unique match replaced, as one undoable change, never saved),
`run_command` (by name, as M-x; one that ends the editor is refused), and
`open_file` (shown in another window). A result is cut at 100,000
characters.

**Tests** (`cargo nextest run claude::`, or `editor/tests/claude.sh`): the
editor driven in a pseudo-terminal against answers replayed by
`bin/heist-claude` (`HEIST_CLAUDE_REPLAY=DIR` serves `DIR/1.json`, … and
keeps each request as `DIR/request-N.json`), so they make no request and
cost nothing. Each scenario checks the screen and, with a `check.py`, the
requests the editor sent. `editor::json-test` tests json.fx.
`HEIST_CLAUDE_LOG=DIR` keeps every real request and response, for
debugging.

## Not yet

- **Streaming.** An answer appears all at once, after the whole request.
  Streaming means reading server-sent events from curl as they come,
  which the polling already allows.
- **Thinking shown.** Summaries (`thinking.display: "summarized"`) or the
  progress notes between tool calls (`"updates"`) would show what a long
  turn is doing.
- **The editor's analyses as tools.** The type at a place (`type-at`),
  definitions, the CFA's callers and callees: what makes this editor
  different, and not offered to Claude yet.
- **Breaking lines between words** in `*claude*` (it wraps at the window's edge, mid-word; cahoots-on-fx26.md).
- **Multi-line questions.** `RET` sends, so a question is one line. A
  key for a newline in `*claude*` is wanted.
- **Compaction or a token budget** for long conversations. Nothing limits
  the conversation's length but the model's context.
- **A spending limit.** The mode line shows the spend but nothing stops
  it; a per-session cap that refuses to send past it would be easy.
- **Cancelling a tool.** `C-c C-k` gives up the request out, or the
  turn once the tool running ends; an `eval_fx26` that does not end
  cannot be stopped (M-:'s own limit).
- **Calling the external Claude Code** instead, the other choice: to be
  compared once this one has been used.
