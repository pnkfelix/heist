# How to play with Heist

You have built it ([HOWTO-BUILD.md](HOWTO-BUILD.md)). Now break into
things. Every command below runs from the top of the repository, and
every output shown is what the command printed here.

If a term below is new, [README.md](README.md) explains it.

## Poke the language first

Fixpt will tell you the type and the effect of anything you hand it:

    $ fixpt/target/release/fixpt eval '(+ 1 2)'
    3 : (nat 3) ! pure

Read that as: the value 3, whose type is "the natural number 3", and
computing it did nothing to anyone (`pure`).

Now lie to it. Put this in `collatz.fx`, a loop nobody has proved ends,
and claim it is `pure`:

```scheme
(define steps (subr pure (int) int)
  (letrec ((go (subr pure (int int) int)
             (lambda (n k) (if (= n 1) k (go (if (= 0 (remainder n 2)) (quotient n 2) (+ (* 3 n) 1)) (+ k 1))))))
    (lambda (n) (go n 0))))
```

    $ fixpt/target/release/fixpt eval collatz.fx
    fixpt: collatz.fx:3:14: `go` is declared a (subr pure (int int) int): a (subr pure (int int) int) is expected here, and this is a (subr spin (int int) int)
      beyond what is expected, it has spin; it may not end: nothing smaller, or related, is passed by the call of `go` in `go` (it counts up, but nothing fixed bounds the count above)

It caught you. Change both `pure`s to `spin` ("this may run forever") and
it lets you through.

For a longer look, run `fixpt/target/release/fixpt` with no arguments for
a REPL. `,help` lists its commands, and `,apropos string` lists every
standard name with "string" in it, with its type. `^D` leaves.

## The editor

    $ bin/heist-edit README.md

If you know Emacs, your fingers know what to do. If you do not: `C-x`
means hold Control and press x, `M-x` means hold Alt (or press Escape
first) and press x.

| Keys | What happens |
| --- | --- |
| `C-x C-c` | Leave. Learn this one first. |
| `C-g` | Give up whatever is going on |
| `C-x C-f` | Open a file |
| `C-x C-s` | Save |
| `C-x d` | List a directory; `RET` opens what the cursor is on |
| `M-x` | Run a command by name |
| `C-h b` | List every key and what it does |
| `C-h k` | Say what the next key you press does |
| `C-h a` | Find commands by a word |

Open one of the editor's own files (`editor/frame.fx`, or anything in
`kit/`) and the mode line says `[heist]`: that code is part of the editor
you are typing into, and what you see is what is running. Change it and
the mode line says `[heist: differs]`. In `editor/view.fx`, find `"   L"`
in `lay-out`, make it `"   Line "`, and press `C-M-x`: every mode line
changes at once, and the buffer says `[heist]` again. Any other file is
only text the editor shows, and gets no mark.

Open a picture (`C-x C-f` and a `.png` or `.jpg`) and you see the
picture, in a terminal too: as a real image where the terminal can draw
one (kitty, Ghostty, WezTerm, iTerm2, foot), else painted in half-block
characters. That needs `cargo build --release -p heist-image` once.

Pictures can live in programs too. In a Scheme file, `M-x insert-image`
and a file name puts the picture right in the text, where a value would
go: `(define logo` and then the picture. In the file it is
`#Limg"…"`, plain text. Then `M-x run-s7st`, type `(read-image
"some.png")`, and the answer is the picture. Or draw one: SVG is text,
so `(svg->image "<svg xmlns='http://www.w3.org/2000/svg' width='60'
height='60'><circle cx='30' cy='30' r='25' fill='gold'/></svg>")` answers
with a gold circle, and `write` shows it as `#Lsvg"…"`, which you can
paste into a program.

Things to try once you are in:

- **Ask it about its own source.** Open `editor/rope.fx`. Put the cursor
  on an expression and press `C-c t`: that is its type, from Fixpt's
  checker. `M-x eldoc-mode` shows types as you move.
- **Follow a name.** `M-.` jumps to the definition of the name under the
  cursor, and `M-,` jumps back. `M-?` lists every use. It works on most
  names: a global (in another file too), a macro, a `define-rec` item, a
  name an `import` brings in, a module (`m-base` opens base.fx), either half
  of `m::x`, and a file named in a string. On a special form, or on type
  syntax like `subr`, it opens Fixpt's grammar at that form. On a standard
  procedure, it opens fx26.md's table row for it (or Fixpt's table of
  built-ins) and shows its type.
- **Ask who calls whom.** On a call, `C-c e` lists the procedures it may
  reach. On a definition's name, `C-c e` lists what its body's calls may
  reach. On a procedure's name or inside it, `C-c r` lists its callers.
  On a variable, `C-c v` lists the lambdas that can reach it, and the
  places where each sum that can reach it is made (where a `#:none`
  comes from). That is
  the CFA answering. Code inside a macro use (other than kit's `loop`,
  `iterate`, `when`, `unless`) is not analysed: it says "code not known".
- **Run Scheme.** `M-x run-s7st` opens a Scheme REPL in a buffer. In a
  `.scm` file, `C-M-x` runs the definition the cursor is in.
- **Run FX-26 inside the editor.** `M-:`, then type a form. It runs in the editor's own process.
- **Start a shell.** `M-x shell`. Also `M-x compile` and `M-x grep`.
- **Talk to Claude.** `M-x claude` opens `*claude*` beside your buffer;
  type after the `>` and press `RET`. Claude can read your buffers and
  files, find commands, run FX-26, and edit a buffer (undoably, never
  saving it). It needs an API key: `ANTHROPIC_API_KEY`, or the file
  `~/.config/heist/anthropic-api-key`. Every question costs money. The
  mode line keeps count, and `C-c m` switches model (Haiku is about 1/40
  of Opus's price). [docs/claude-in-the-editor.md](docs/claude-in-the-editor.md) says more.
- **Stop fighting parentheses.** `M-x paredit-mode` keeps them balanced.
- **Crash it on purpose.** `C-c !` runs a command that fails. The editor
  says so and carries on, which is the point of building it from actors.

## s7st: Scheme

    $ bin/s7st
    s7st> (map (lambda (x) (* x x)) (list 1 2 3))
    (1 4 9)

`^D` leaves. Or give it a file. Put this in `fact.scm`:

```scheme
(define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))
(display (fact 30)) (newline)
(display (call-with-current-continuation (lambda (k) (+ 1 (k 42))))) (newline)
```

    $ bin/s7st fact.scm
    265252859812191058636308480000000
    42

Big numbers stay exact, and continuations work. `s7st/tests/*.scm` has
more to run.

## combo: ask a solver

A puzzle: two numbers add to 10 and differ by 4. Put it in `p.smt2`:

```
(set-logic QF_LIA)
(declare-const x Int)
(declare-const y Int)
(assert (= (+ x y) 10))
(assert (= (- x y) 4))
(check-sat)
(get-model)
```

    $ bin/combo p.smt2
    sat
    (
      (define-fun x () Int
        7)
      (define-fun y () Int
        3)
    )

Change the 4 to a 5 and it answers `unsat`: no such integers. (It then
complains that there is no model to show, which is fair.)

It does plain true-or-false problems too. This one asks whether a set of
pigeons fits in fewer holes:

    $ bin/combo --dimacs combo/tests/php32.cnf
    s UNSATISFIABLE

## casing: break a design

`casing/tests/light.cs` describes a light and a switch, and claims the
light stays off for ever:

    $ bin/casing casing/tests/light.cs
    check stays-off: counterexample found (scope 3, 1 Light, steps 1..4), 2 states
      Light = {Light$0}
      Switch = {Switch$0}
    state 0 (the loop comes back here):
      on = {}
      pressed = {}
    state 1:
      on = {Light$0->Light$0}
      pressed = {}
    ...

casing found a two-state history where the light comes on, and shows it.
To see it as pictures, one for each state, in a browser:

    $ bin/casing --web --draw casing/tests/light.cs

(`--draw` alone writes each picture as text, `#Lsvg"…"`, which the
editor and that page draw.)
Now ask how many ways a claim about pets and owners can go wrong:

    $ bin/casing --count casing/tests/pets.cs | grep -v '^  '
    run two-cats: instance found (scope 3)
    5 instances in all
    check dog-or-cat: no counterexample found (scope 5)
    check everyone-owns: counterexample found (scope 3)
    43 counterexamples in all

Open a `.cs` file, change a `fact`, and see what breaks.
[docs/casing.md](docs/casing.md) has the notation.

## ratfink: prove it, or get caught

Put this in `abs.scm`, claiming an absolute value is always above zero:

```scheme
(define (my-abs x) (if (< x 0) (- x) x))

(define-proof (abs-positive)
  (let ((x (any-integer)))
    (assert (> (my-abs x) 0))))
```

    $ bin/ratfink --solver combo abs.scm
    proof abs-positive:
      FAILURE       (assert (> (my-abs x) 0))
          at abs.scm:5
          x = (any-integer)  ->  0
          path:
            (< x 0)  ->  #f
      VERIFICATION FAILED (1 check failed)
    1 proof, 1 failed.

It ratted you out: zero. Change `>` to `>=` and the proof passes, for
every integer there is.

`--solver combo` asks Heist's own solver, inside ratfink. Leave it off and
ratfink asks `z3`, if you have it installed, which can also decide
questions that multiply two unknowns.

It checks FX-26 too. This one proves things about combo's own arithmetic,
and needs z3 for the multiplying:

    $ bin/ratfink ratfink/tests/fx26/rat.fx
    proof proof-floor-div:
      SUCCESS       (assert (<= (* q d) n))
      SUCCESS       (assert (< n (* (+ q 1) d)))
      (2 other checks passed)
      VERIFICATION SUCCESSFUL
    ...

## alibi: say what a solution is

Put this in `seats.alibi`: three guests, two tables, and two of them who
must not share one.

```scheme
(guest (each #:ann #:bob #:cy))
(table (.. 1 2))
(:- (= (choose (for (at g t) (table t))) 1) (guest g))   ; each guest at one table
(never (at #:ann t) (at #:bob t))                        ; ann and bob apart
(show at 2)
```

    bin/alibi seats.alibi 0

`0` asks for every answer; without it you get one.

    Answer: 1
    (at #:ann 2) (at #:bob 1) (at #:cy 2)
    ...
    SATISFIABLE

    Models       : 4

Now say what is better, and it finds the best: add

```scheme
(minimize (for [1 t] (at #:cy t) (at #:bob t)))   ; cy would rather not sit with bob
```

and each answer is followed by its `Optimization:` cost, down to
`OPTIMUM FOUND`. `bin/alibi --text seats.alibi` shows the program with
its variables replaced (what the solver is given).

The notation is clingo's language as s-expressions. As in FX-26, a bare
name is a variable and a keyword stands for itself: `g` and `t` above
are variables, `#:ann` a constant (leave the `#:` off and alibi warns
that the name is in the rule only once). `(:- head body ...)` is a rule, `(never ...)` a constraint, `(for A B ...)`
"A, where B". [docs/alibi.md](docs/alibi.md) has a table of it beside
clingo's, and `bin/alibi --from-clingo FILE.lp` writes a clingo program
in it.

`alibi/tests/examples/` is a course in the language, ratso's: nineteen
programs from facts and rules to planning in a blocks world, each
explained in its comments, then five puzzles; each `.lp` is ratso's
file and the `.alibi` beside it the same in alibi's notation (the
comments are ratso's, and speak of clingo's spelling). Try
`bin/alibi alibi/tests/examples/06_n_queens.alibi -c n=8 0` (the `-c`
overrides the program's `(const n 8)`).

## The CFA: who calls whom

`cfa/tests/basic.scm` passes procedures around:

```scheme
(define (twice f x) (f (f x)))
(define (inc n) (+ n 1))
(define (dec n) (- n 1))
(define a (twice inc 1))
(define b (twice dec 2))
```

    $ bin/cfa cfa/tests/basic.scm
    cfa/tests/basic.scm:21-22: calls inc | dec
    cfa/tests/basic.scm:24-25: calls inc | dec
    cfa/tests/basic.scm:26-27: x: number
    ...

Each line is a place in the file (character offsets) and what the
analysis knows there. The `f` inside `twice` may be `inc` or `dec`,
because `twice` is called with both. Add `--contexts -m 1` to see what
each caller sees on its own. It reads `.fx` files the same way.

## All of it, in a browser

Every program above also runs with `--web` first. It prints an address;
open it (or add `--open` and it opens itself).

    $ bin/heist-edit --web --open README.md
    http://127.0.0.1:40733/?t=3f9c...

That is the editor, drawn by a web page. The keys are the same ones. The
mouse works too: click to put the cursor, drag to mark a region (then
`C-w` kills it), roll the wheel. Make the window any size. Close the tab
and nothing is lost; the address brings it back. `C-x C-c` ends it.

    $ bin/ratfink --web --solver combo abs.scm
    $ bin/s7st --web

Those are consoles: the program's output, a line to type to it, and
buttons to interrupt it or run it again with other arguments, which you
can edit in the box at the top. A console draws the pictures a program
writes (`bin/casing --web --draw FILE`, above) and shows its 3D models
to be turned (below). Any FX-26 program of your own runs in one:

    $ bin/heist-run --web FILE.fx

Ctrl-C in the terminal ends the server and the program it was running;
so does the page's Quit.

The address has a secret token in it, and whoever has the address can
drive the program, so do not paste it anywhere. It listens on your own
machine only, unless you say otherwise: `--listen 0.0.0.0` lets a
browser on another machine of your network in ("Looking at a 3D model"
below has an example, and what that risks). It needs `python3`
([front](docs/front.md) says why).

## Drawing a diagram

blueprint draws message sequence charts and the steps of an
algorithm, from FX-26 ([blueprint](docs/blueprint.md) has the language).
To see one:

```sh
bin/heist-edit --web --open blueprint/examples/key.fx
```

Then `M-x run-fxpt`, and send it the file's four forms, one at a time:
put the cursor after each and press `C-x C-e`. The chart appears in
`*fxpt*`, under the form that showed it. `blueprint/examples/` has a
binary search drawn as it runs (`search.fx`).

From a shell, `fixpt/target/release/fixpt run blueprint/examples/key.fx`
prints the chart as text (`#Lsvg"…"`), which only the editor draws.

## Drawing a graph

ring lays a graph out and draws it ([ring](docs/ring.md)). Its examples
are run the same way as blueprint's, in the editor (send each form with
`C-x C-e`) or from a shell (which prints the `#Lsvg"…"` text). They have
been looked at only as pictures made from that text, not in the editor.

Graphs with names on them, `ring/ring.fx`:

- `pipeline.fx`: boxes and arrows in rows, with a cycle and a loop.
- `constrained.fx`: one graph four ways, by `above`, `left-of`,
  `same-row` and the like.
- `groups.fx`: files boxed by directory.
- `tree.fx`: a parse tree, each node over its children.
- `distance.fx`: graphs with no direction, laid out by how far apart
  the nodes are in the graph.

One of your own, in a file beside the examples:

```scheme
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import ring edge group left-of graph-svg)
((with svg show!)
 (graph-svg "Lunch" (the (listof string acyclic) nil)
            (list (edge "order" "kitchen" "ticket") (edge "kitchen" "table" "plate")
                  (edge "order" "till" "bill") (left-of "till" "kitchen")
                  (group "staff" (list "kitchen" "till")))))
```

Add `as-tree` or `by-distance` to the list for another layout; a
constraint that cannot be kept is reported in the picture's place.

Graphs of bare dots and lines, `ring/pure.fx`, drawn to show their
symmetry:

- `symmetry.fx`: Petersen's graph, cubes, a prism and others by their
  turns; a ladder, a tree and a grid by their mirrors.
- `parts.fx`: graphs cut where few edges join two parts, each part
  drawn by its own symmetry.
- `states.fx`: the 48 states that touch, which have no symmetry.

```scheme
(define pure (load-module "../pure.fx"))
(import pure cycle complete cartesian symmetric draw (type graph))
(define g graph (cartesian (cycle 6) (complete 2)))
((with svg show!) (draw "A hexagonal prism" g (symmetric g)))
```

`(in-parts g 2)` in place of `(symmetric g)` also cuts at up to two
edges. The makers of graphs (`cube`, `petersen`, `kneser`, the
products, `graph-of` for any edges) are listed at the top of
`ring/pure.fx`.

## Looking at a 3D model

A graph in space, to turn with the mouse:

    $ bin/heist-run --web ring/demo/settling.fx

Open the address it says. A dodecahedron's graph settles into the
solid as you watch. Drag to orbit, right-drag (or shift-drag) to pan,
the wheel to zoom, double click to fit it in view again; your view
stays as the model changes. `heist-run --web` runs any FX-26 program
this way, and shows each 3D model it writes (`#Lglb"…"`:
`space-model` in `ring/space.fx` makes one of a graph). Ctrl-C in the
terminal ends it. The editor shows such a literal the same way.

To look from another machine on your own network (a headset's
browser, say), have it listen on more than this machine alone:

    $ bin/heist-run --web --listen 0.0.0.0 ring/demo/settling.fx

and open the address it says there (it has this machine's name; use
its number if the name is not known there). Only the token in the
address keeps others out, and nothing is encrypted: not for a network
you do not trust. `bin/heist-edit --web --listen 0.0.0.0` likewise.

A program of your own shows a model by writing one: `kit/scene.fx`
builds meshes (balls, rods) and `kit/glb.fx` writes the scene as
`#Lglb"…"`. Written again under the same name, it changes in place.

An older way, still there, is a page of its own (`ring/space.fx`):

```sh
fixpt/target/release/fixpt run ring/examples/solid.fx > dodecahedron.html
```

Open that file in a browser. Drag to turn it; the wheel brings it
nearer or further; click a dot to turn about it and mark its
neighbours; double click for the whole again.

The editor (in a browser) can show such a page in the text, as it
shows pictures: a program prints it as `#Lhtml"…"` (`space-literal`).
At first you see only a note that a page is there, because a page has
a script in it. `M-x literals-in-frames` shows and runs every such
literal in a frame of its own, where its script cannot reach the
editor; click the text to give the keys back to the editor after
clicking in one. `M-x literals-as-images` goes back. (`literals-cleaned`
and `literals-direct` put them in the editor's own page, without their
scripts or with them: [front](docs/front.md) says what each risks.)

## vault: boxes in boxes, in space

    $ bin/vault --web --open things.world

A world of boxes in boxes. `+ box` adds one; click a box's name to
choose it, drag it to move it (into another box, if you let go inside
one), drag the ball at its corner for its size, double click to shut
it to a token or open it. `enter` steps into the box chosen: its space
is now all round, with no walls; `leave` steps out. `alias` makes a
portal onto the box chosen: through its dashed outline you see that
box's space, and `enter` on it steps through (`back`, or the browser's
Back, returns you). `portal...` makes the box chosen a door to an
address you type: `/notes/plans` (a box by its names), or the address
another `bin/vault --web` printed, for a door into that other world.
`rename` and `text` give a box words.

A box is told how to be by its children's names: put a box in it named
`scale` with the text `0.25` and what is in it is a miniature; one
named `arrows` with the text `shown` and its children's order is drawn;
one named `turn` with the text `free` and boxes there can be turned.
A child named `backgroundColor` with the text `deep blue` colours it;
`view` with `list` shows its children as a stack of cards; `render`
with `graph` draws its own text (`a-b b-c c-a`) as a graph in it, and
with `model` shows a 3D model a Heist program wrote (`#Lglb"…"`).

Ctrl-click chooses several; `group` puts them in a box, `collapse`
undoes one. A box with a child named `script` is a script: give it the
text `nudge`, put a box named `dx` with the text `50` in it or above
it, choose something, and press the script's green knob.

Open the same address in a second window: both are in one world, and
each sees what the other has chosen. The world is kept in
`things.world` (`bin/vault things.world` prints it as an outline).

From a headset on your network:

    $ bin/vault --web --listen 0.0.0.0 things.world

Open the address there and press `Enter VR`. Reach into a box and pinch
to take it; a panel of buttons floats low in front. There is no
keyboard in there: on the desk's page choose `follow: headset`, and
`rename` and `text` there give words to whatever the headset has
chosen. This has been run against an emulated headset only, so say
what a real one does ([vault](docs/vault.md)).

## When something is slow or odd

- A launcher that takes a second to start instead of an instant has a
  stale heap dump. `bin/heist-dump --stale` says which, and
  `bin/heist-compile all` remakes everything.
- `HEIST_NO_DUMP=1 bin/s7st` runs a program from its source, dumps or no.
- Each program's design note in `docs/` says what it cannot do yet.
