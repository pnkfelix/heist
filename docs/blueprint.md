# blueprint: diagrams from FX-26 programs

blueprint draws two kinds of diagram, each as an SVG image, and has the
drawing that a third, the graph, is made of:

- a **message sequence chart**: who says what to whom, in order
  (`blueprint/sequence.fx`);
- a **graph** is ring's, a package of its own (`ring/`,
  [ring](ring.md)): boxes and arrows, laid out under constraints. It
  began here, as `blueprint/graph.fx`, and draws with `blueprint/svg.fx`;
- a **trace**: an algorithm's steps, each a row of the cells it works
  on, with what points where and what is marked (`blueprint/trace.fx`).

The user's direction (2026-11-27): to visualise models of code,
algorithms and message sequences, with libraries to display them and a
language, by macros, to describe them.

A diagram is a string, an SVG image's text. `blueprint/svg.fx` has the
two ways out of a program: `show!` prints it as its tagged literal,
`#Lsvg"…"`, which Heist's editor draws where it stands (`docs/front.md`);
`save!` writes a file.

## The language

A sequence chart is written by a macro (as ring's graph is, the same
way):

```scheme
(define svg (load-module "blueprint/svg.fx"))
(define seq (load-module "blueprint/sequence.fx"))
(import-with-syntax seq)

((with svg show!)
 (sequence-chart "A key, typed in the page"
   ((page "page") (relay "relay.py") (ed "editor"))
   (message page relay "k 61")
   (message relay ed "D 3 6b203631")
   (note ed "the frame's turn")
   (message ed ed "lay out, paint")
   (reply ed relay "D 3 {screen}")
   (reply relay page "screen")
   (divider "nothing more to do")
   (signal ed page "settled")))
```

- **The names are variables.** `((page "page") …)` binds each name to
  its participant, and the steps use the variables. So a name
  mistyped in a step is an unbound variable, refused when the program
  is checked, at the step. The macro is four lines: a `let` of the
  names, around a call of the procedure below.
- **The steps are expressions**, of type `step`: calls of ordinary
  procedures (`message`, `reply`, `signal`, `note`, `divider`). A
  program that computes its chart calls them itself, and gives the
  lists to `sequence-svg`. `examples/lists.fx` does.
- **A participant is known by its label.** One that a step names and
  the list lacks is added after those listed.
- **A trace has no macro**: its rows are made as the algorithm runs, so
  they are a list a program builds (`row`, `pointer`, `shade`,
  `numbers`, `trace-svg`). `examples/search.fx` is a binary search that
  returns its steps as rows.

A name that is a word of FX-26's own cannot be a chart's variable:
`read` is refused, and the refusal ("is of none of the shapes this part
may have") does not say which name. Use another (`rd`).

## Looking at one

- **In the editor**, `M-x run-fxpt` is Fixpt's REPL in `*fxpt*`, run in
  the buffer's directory; `C-x C-e` in an FX-26 buffer sends it the
  expression before point. What `show!` prints there is drawn there:
  `*fxpt*` shows tagged literals as things. A picture is as large as it
  is (a cell taken as 10 by 20 pixels) up to the window's height less
  two rows, and smaller beyond.
- **From a shell**, `fixpt run blueprint/examples/key.fx` prints the
  literal; a program that calls `save!` writes an `.svg` file, which a
  browser shows, and which `bin/heist-edit` opens as a picture.

## How they are laid out

- **Sequence chart.** The participants are columns, each at least 110
  pixels from the next, and further where a message between them has
  more words than fit. A message from a participant to itself turns
  back at its right. A note is a box over its participant.
- **Trace.** Every cell is as wide as the widest. A row's caption is at
  its left, its pointers' names under their cells.
- **Text** is one monospaced face, a character taken as 0.6 of its
  size wide, so that widths are known without a font. Coordinates are
  whole pixels. A diagram is on a light panel of its own, so that it
  reads the same on a dark screen and a light one.

## Tests

`blueprint/tests/run.sh` (the tests `blueprint::NAME`): each program of
`blueprint/examples/` is checked and run, and what it prints compared
with `NAME.out`. `ui-web::blueprint`: a chart shown in `*fxpt*` in the
editor's web mode reaches the page as SVG.

The pictures were looked at as PNGs made from the SVGs (`rsvg-convert`),
and one in the editor's page in headless Chrome. None was seen in a
terminal emulator: there the SVG goes through `tools/heist-image`
(resvg), which uses the system's fonts.

## Not yet

- **No picture of a program made from the program**: the module graph
  of Heist's own files, a call graph from the CFA, casing's instances,
  a sequence chart recorded from the editor's actors as they run. Each
  would give ring's `graph-svg` or `sequence-svg` its lists.
- **s7st cannot make them**: no Scheme procedures over these.
- **No way to click on a diagram's part** in the editor: a picture is
  one thing there.
- **`literal:svg` is not bound in FX-26**, so an `#Lsvg"…"` written in
  an FX-26 file is drawn by the editor but refused by the checker.
- A sequence chart has no activation bars, groups (`alt`, `loop`) or
  participants made part way down.
