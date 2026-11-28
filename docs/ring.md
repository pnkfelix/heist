# ring: graphs laid out under constraints

ring draws a graph (boxes, and the arrows between them) as an SVG
image, and takes constraints on where things go. It has three layouts
(in rows, as a tree, by distance), and groups of nodes in boxes of their
own in each. It is an
FX-26 package: a directory of module files, `ring/ring.fx` the one a
program loads. A second module, `ring/pure.fx`, is for graphs of
bare dots and lines, drawn to show their symmetry ("Pure graphs").

The user's direction (2026-11-27): a graph rendering library as an
FX-26 package, with constraints on the layout in whatever constraint
language makes sense. It replaces blueprint's first graph layout
(`docs/blueprint.md`), and draws with blueprint's `svg.fx`.
`docs/research/graph-layout.md` is the survey it was chosen from.
Groups, the tree layout and the layout by distance were added on
2026-11-28, in that order, by the user's agreement to that plan.

```scheme
(define svg (load-module "blueprint/svg.fx"))
(define ring (load-module "ring/ring.fx"))
(import-with-syntax ring)

((with svg show!)
 (graph-chart "With constraints"
   ((rd "read") (ck "check") (rn "run") (no "refuse") (ok "value"))
   (edge rd ck "forms") (edge ck rn "typed") (dashed-edge ck no "an error") (edge rn ok "")
   (state no) (state ok)
   (same-row no ok)            ; both ends at one height
   (left-of ok no)
   (same-column rd ok)         ; the way through, straight down
   (x>= no ck 120)))           ; the refusal well to the right
```

As in blueprint's charts, the names are variables (a mistyped one is
refused when the program is checked), the items are expressions of type
`item`, and `(graph-svg title nodes items)` is the same from lists.

## The constraint language

**One form underneath: a difference of two coordinates.**

    (x>= b a n)      x(b) >= x(a) + n
    (y>= b a n)      y(b) >= y(a) + n

of the nodes' middles, in pixels, y downwards. `n` may be negative,
which bounds how far `b` may be before `a`. Two of them are an equality
or a range. Everything else is written in it:

| item | means |
| --- | --- |
| `(left-of a b)` | `x(b) >= x(a) +` what keeps the two boxes clear |
| `(above a b)` | the same, of y |
| `(same-column a b)` | `x(a) = x(b)`: two differences of 0 |
| `(same-row a b)` | `y(a) = y(b)` |
| `(top a)`, `(bottom a)`, `(leftmost a)`, `(rightmost a)` | a difference of 0 against every other node |

and `downward` (the default) or `rightward` says which way the arrows
flow.

**Why this language.** Three reasons, in order of weight:

1. It is what a layered layout already is. "An arrow's head is a row
   below its tail" is `rank(v) - rank(u) >= 1`. "Neighbours in a row do
   not overlap" is `x(b) - x(a) >= half their widths + a gap`. "Rows do
   not overlap" is the same of the rows. So the user's constraints are
   more of what the layout solves anyway, not a second mechanism beside
   it.
2. It is solved exactly, in whole numbers, by a short procedure
   (`ring/solve.fx`, 100 lines): a set of differences has a solution
   exactly when no cycle of them adds to more than 0, and then has a
   least solution above any lower bounds (Bellman-Ford) and a greatest
   below any upper bounds. No floating point, no search.
3. The middle of two solutions is a solution. So a layout can be pulled
   towards where it would look best (`near`, or the middle of several
   one-sided layouts) and still keep every constraint. This is the idea
   of the constraint-based layouts in the survey (separation
   constraints, Dwyer and others), with their quadratic programme
   replaced by medians and averaging.

**What it cannot say:** "either left of or right of" (a choice),
"between", "inside this box", distances that are not along an axis, and
"as close as possible". Those need a different solver (casing's or
combo's could find an order; neither is used here).

## Groups

    (group "kit" (list a b c))

The nodes are drawn in a box of their own, named, with no other node in
it, and no two boxes over each other. A node is in one group at most
(a second `group` naming it is a conflict, reported as such); groups do
not nest.

A group is more differences, which is why it could be added without a
new solver. Each box has two unknowns on an axis, its low edge and its
high one. "Its nodes are inside" is a difference of each node against
each edge; "as wide as its name" is one between the edges; "this node
is outside, on this side" is one against one edge. What a difference
cannot say is which side, and that is chosen first, by the layout:

- **In rows and as a tree**, the order of each row chooses it. A
  group's nodes are kept together in every row, and the groups are in
  one order in all rows (by the middle of where their nodes are, as far
  as the constraints allow), so what is beside a group in a row is to
  one side of it. A group with nothing in a row between its first and
  last has a place there all the same, so that the row's nodes go
  round. An arrow between two nodes of one group passes inside it.
  Along the flow, the rows a group begins and ends at are moved apart
  for its box and name.
- **By distance**, where the nodes have settled chooses it (below).

`graph-boxes` gives each group's label with its box in the picture.

## Three layouts

| item | layout |
| --- | --- |
| `in-rows` (unless said) | rows, each arrow to a row further on; fewest crossings sought |
| `as-tree` | rows, each node over the middle of what is under it |
| `by-distance` | no rows: two nodes as far apart on the page as in the graph |

`link` is an arrow without a head, for a graph with no direction.

**As a tree.** A node is under the tail of the first arrow to it; other
arrows are drawn and shape nothing. The rows are in the order a walk of
the tree meets them, so none of the tree's arrows cross. Then the tidy
layout (Reingold and Tilford's, without their threads): bottom up, each
node's children are put as near each other as their outlines allow, and
the node over the middle of the first and last. That gives a place
wanted for every node, and the drawing is the solver's nearest to it
(the middle of the least solution above and the greatest below), so a
tree with no constraints is exactly the tidy one, and one with
constraints or groups keeps them and is as tidy as they allow. It is
the rows' machinery with a different order and a different wish, about
150 lines.

**By distance** (`ring/stress.fx`). For a graph with no flow: an
instance of a model, a network. Each arrow has a length wanted (its
ends' sizes and its words); two nodes' distance wanted is the shortest
way between them, and the layout's stress is how far the page is from
that over all pairs, near pairs counting most. A round moves each node
in turn to where the others would have it, then puts each axis back
within the constraints with the solver, so the constraints hold after
every round (the scheme of Dwyer, Koren and Marriott's constrained
stress majorization, with their projection replaced by `near`). 200
rounds, in whole pixels.

- It finds the nearest good layout to where it begins, so it begins
  twice (where rows would put the nodes; and round a square in the order
  a walk meets them) and keeps the result with less stress. With one
  beginning, a ring with a chord stayed twisted.
- Two nodes of one group are wanted no further apart than the longest
  arrow; two not of one group, 60 further than the graph has them.
- Then nodes and groups' boxes are moved clear of each other, which is
  a choice of side for each pair and so not a difference until chosen.
  Along x, each pair too near is kept in the order it is in, if apart
  along x is the lesser move; then along y, every pair still over one
  another across. Each is one solve; if the user's constraints forbid
  some of those (two nodes in one column cannot be parted along x), the
  ones that can be added are, in turn, and the rest are left to y.
- Arrows are straight lines between the boxes. `downward` and
  `rightward` mean nothing here.

## Pure graphs

`ring/pure.fx` is for graphs with nothing written on them: vertices
that are numbers, edges that are pairs, drawn as dots and lines. Here
the picture's shape is all there is to read, so the layout's work is to
show the graph's structure, above all a symmetry it has that the way it
was made does not show.

```scheme
(define pure (load-module "ring/pure.fx"))
(import pure petersen symmetric draw)
(draw "Petersen's graph" (petersen) (symmetric (petersen)))   ; an SVG
```

**Making them** follows Knuth (TAOCP 4A, the introduction to section
7), from memory of it and not checked against the book: the families
`complete`, `path-graph`, `cycle`, `complete-bipartite`, `cube`,
`circulant`, `kneser`, `petersen`; and the algebra `complement`,
`beside` (his sum), `join`, `line-graph`, and the four products
`cartesian`, `direct`, `strong`, `lexicographic`. `graph-of` takes any
edges. `petersen` is `(kneser 5 2)`, the pairs out of five things, two
joined where they share nothing: a making with no pentagon in it.

**Three layouts**, each giving places (in tenths of a pixel) for `draw`:

- `on-circle`: the vertices in their order round a circle.
- `in-grid g across`: in rows; a product's own shape, if `across` is
  its second graph's number of vertices.
- `symmetric`: searches for a turn. A turn by 1/k is an automorphism
  whose cycles are all k long, but for at most one vertex it leaves
  alone. Such a one can be drawn exactly: each cycle a regular k-gon
  about the centre, the vertex left alone at the centre, and the
  picture is then the same turned by 1/k of the way round. `turns`
  lists the k a graph has; `(turned g k)` draws one of them.

The search is by backtracking, a cycle at a time: each new image must
keep the distance (the shortest way in the graph) to every vertex
given an image so far. Keeping only edges and non-edges was not enough:
a 6 by 5 torus then ran out of steps without finding its turns by 30,
15, 10 or 6. It stops after 500,000 images tried, and then says there
is none.

A turn has several pictures. Its powers have the same cycles walked in
another order (a pentagon, or its star), and each cycle can be put at
any of 2k angles (half steps). The cycles go on circles from the
outside in, those with the shortest edges of their own outermost; each
is turned to where the picture so far has the fewest crossings, then
the least length of edges. Of the k from the most down to 3, the one
with the fewest crossings is drawn, the larger of two as good.

**Mirrors** are for a graph with no turn by a third or less. `mirror`
finds an automorphism that is its own undoing (pairs swapped, the rest
left alone), by the same search with cycles of 2, asking first for none
left alone, then two more at a time: so the one found leaves the
fewest. `mirrored-by` draws it: the vertices left alone on an upright
line, each pair level and as far to each side. A mirror does not fix
the places as a turn does, so they are found by distance (`stress.fx`),
the pairs held level by constraints and the whole folded back onto the
mirror after every ten rounds (x halved between a vertex and its
image's other side). A graph with neither turn nor mirror is laid out
by distance alone.

**Parts.** A turn or a mirror of the whole graph says nothing of a
part's own symmetry: a triangle and a pentagon together have a mirror
and no turn, though each has its own.

- Parts not joined at all are each drawn alone and put side by side.
  (Before this a triangle and a pentagon, apart, came out with the
  pentagon twisted over itself.)
- `(in-parts g most)` also cuts (the user's suggestion, 2026-11-28): a
  part with no turn that can be cut in two by taking out `most` edges
  or fewer is drawn as its two pieces, each drawn the same way
  (so cut again, if it can be), then put side by side, each turned
  and one flipped or not, to where the whole has the fewest crossings
  and then the shortest edges.
- A piece is told its ports, the vertices by which it is joined to
  the other: it puts a cycle with a port in it outermost, and the
  first turn tried points its ports straight at the other piece (the
  rest are twenty-fourths). This was the user's remark (2026-11-28):
  the pieces' own symmetries showed, but not the symmetry between
  pieces, because each piece chose its rings and its angle knowing
  nothing of the other. Two of Petersen's graph joined by an edge had
  the edge's end on the star in one and tilted in both; now each has
  it on the pentagon, pointed at the other, and the two are one
  picture and its reflection, to a fifth of a pixel (tested).
  A turn that leaves a vertex alone puts it at the centre, where it
  cannot be outermost: so the turn sought first is one that moves
  every port. K 4 by thirds is a triangle about a fourth vertex, and
  which is the fourth is free: three K 4 in a chain now have the
  middle one's two ports both on its triangle, and no crossing
  (there was one, an edge between pieces passing over a piece). `symmetric` is
  `in-parts` with `most` 0.
- `cut` finds the cut: the fewest edges, each piece of three vertices
  or more (or every leaf would be cut off), the smaller piece as
  large as may be. It tries every set of 1 edges, then 2, up to
  `most`: the work grows as the edges to the power `most`, and it
  stops after 200,000 sets.
- A cut is taken only if both pieces then have a turn to show (or can
  be cut into pieces that do). Without that rule a ladder became a
  square and a shorter ladder, a tree lost its mirror, and a 4 by 3
  grid came out sheared; with it they are left whole.

`ring/examples/parts.fx`: two 3-cubes joined by two edges come out as
two squares in squares, side by side; two of Petersen's graph joined
by an edge as two pentagons and stars, each the other's reflection;
three K 4 in a chain as three triangles about a centre, joined corner
to corner.

An irregular graph (`ring/examples/states.fx`, the user's question,
2026-11-28): the 48 states that touch, joined where they share a
border (105 edges). No turn, no mirror; a cut of three edges exists
(New York and New England) but its pieces have no turn, so the graph
is left whole and laid out by distance. It comes out without a
crossing, and in the shape of the map (turned on its side, Maine at
the end of a tail), though nothing was told where a state is.

What the examples show (`ring/examples/symmetry.fx`): Petersen's graph
comes out as the pentagon and star, with its 5 crossings, and by thirds
on request; the 3-cube as a square in a square; a pentagon times an
edge as two pentagons, though it has a turn by tenths too (which
crosses); K 3,3 as a hexagon and its diagonals; the octahedron (the
line graph of K 4) as a triangle in a triangle, without a crossing.
By mirrors: a ladder, a tree, a 5-cycle with a tail and a 4 by 3 grid,
each exactly symmetric about its line.

Constraints are not taken here: a turn fixes every place but the
circles' sizes and angles.

## In space

`ring/space.fx` (the user's question, 2026-11-28: can the browser show
a graph in three dimensions, to turn and move through?). Two
procedures:

- `spread3` puts a pure graph's vertices in space by distance, as
  `stress.fx` does on the page, in floating point. A cube's graph
  comes out a cube and the dodecahedron's a dodecahedron, from
  distances alone; the 4-cube comes out as a cube in a cube, skewed.
- `space-page` makes a whole HTML page of the graph (nothing fetched,
  ASCII only, about 4 KB with the points): dots and lines on a canvas,
  the nearer darker and larger. Dragging turns it, the wheel brings it
  nearer or further, the arrow keys turn it, a click on a dot turns
  the graph about that dot from then on and marks its neighbours, a
  double click goes back to the whole.

```sh
fixpt/target/release/fixpt run ring/examples/solid.fx > dodecahedron.html
```

`space-model` is the graph as a 3D model (a ball for each vertex, a
rod for each edge), the literal `#Lglb"…"`, which the console's page
and the editor's show with Heist's viewer: orbit, pan, zoom
(docs/front.md, "3D models"). This is the way to look at a graph in
space now; the page above is what was there first. `spread3-after g
rounds` is the layout part way, for `ring/demo/settling.fx`, which
shows it settling:

```sh
bin/heist-run --web ring/demo/settling.fx
```

`space-literal` is the same page as an `#Lhtml` literal, which the
editor (in a browser) shows in the text once its user has said such
literals may run: `M-x literals-in-frames` (docs/front.md, the
literal policy). As an image it is only a note that it is there.

What was seen: stills taken by headless Chrome of five graphs, at
angles given in the address (`#turn=30,20`, and `about=3`); the
script passes `node --check`. And in the editor, in a frame: a cube
shown, a real mouse dragged across it (Chrome's DevTools), and the
cube turned. The wheel, the click on a dot and the arrow keys were
not exercised.

## Constraints must hold; arrows give way

- A constraint holds in every drawing ring makes. If they cannot all
  hold, there is no drawing. `graph-drawing` gives `(#:conflict text)`,
  the text being the first constraint, as it was written, that could
  not be added to those before it; `graph-svg` is then a picture that
  says so. (`ring/examples/constrained.fx`, the fourth.)
- An arrow is a wish. Each in turn asks that its head be a row after
  its tail; if that cannot hold with the constraints and the arrows
  before it, the arrow is bent: drawn going round, against the flow.
  So an arrow that closes a cycle is bent, and so is one a constraint
  contradicts (`(above b a)` with an arrow from a to b). Which arrow of
  a cycle bends is decided by their order: the last.
- One refusal is not of the user's making: two nodes that a constraint
  puts in one column, in an order of their row the layout chose and
  cannot keep. It is reported as "the constraints across the flow, with
  the order found for the rows". `(same-row a b) (same-column a b)` is
  the plain case: two boxes in one place.

## The method

1. **Rows.** The constraints along the flow, then each arrow as above;
   a node is in the first row it may be in (the least solution).
2. **Places for long arrows.** An arrow over several rows has a place
   in each row between, a node without a box, so it bends round what is
   between. Its first place has room for its words.
3. **Order in each row.** From the nodes' own order, eight sweeps, down
   and up in turn: a row is put in the order of the middle of what each
   node joins in the row before. A node that a constraint puts before
   another stays before it. The order with the fewest crossings is
   kept.
4. **Across the flow.** The differences are: neighbours in a row clear
   of each other, and the user's. Four layouts are made, each one-sided:
   every node at the median of what it joins above (or below), unless
   its neighbours push it right (or left). Each keeps chains straight on
   its side. The drawing is the middle of the four, which is a solution
   too and leans no way. (The four-layout idea is Brandes and Köpf's;
   their alignment into blocks is replaced by the solver.)
5. **Along the flow.** Each row clear of the one before, and any
   distance the user gave (`y>=`), which moves rows apart.
6. **Arrows.** With the flow: straight, or through its places. Bent:
   out of its tail's far end, along a lane past every row, and in at its
   head's near end, through the gaps between rows, where no box is. To
   its own node: a loop, with room kept for it and its words.

The steps above are the layout in rows. As a tree, step 3 is the walk
and step 4's wish is the tidy tree. By distance, none of them: see
above.

`graph-places` gives each node's label with its middle in the picture,
for a program that draws over a graph, and for tests.

## Tests

`ring/tests/run.sh` (the tests `ring::NAME`):

- `solve-test.fx`: the solver (least, greatest, near, cycles, rounding).
- `ring-test.fx`: where nodes are put (`graph-places`): that each kind
  of constraint holds where the arrows alone would not have it so, that
  an arrow gives way to a constraint, and that each conflict names the
  constraint that could not be added. Groups, in each layout, with and
  without constraints: every node of a group in its box, no other node
  in it, no two boxes over each other, no two nodes over each other. A
  tree: each node over the middle of its children. By distance: the
  constraints hold and nodes are clear.
- `examples/NAME.fx`: what each prints, compared with `NAME.out`:
  `pipeline.fx` (a cycle, a long arrow, a loop), `constrained.fx` (one
  graph four ways), `modules.fx` (22 nodes from lists, across the page), `groups.fx` (the
  same graph with three groups, down and across), `tree.fx` (a parse
  tree; and across, with a group and an arrow not of the tree),
  `distance.fx` (a ring with a chord, a grid, an instance of a model
  with three groups, and that with constraints), `symmetry.fx`
  (seventeen pure graphs), `parts.fx` (nine, apart and cut), `states.fx` (the 48 states),
  `solid.fx` (a page: the dodecahedron in space).
- `space-test.fx`: a cube's graph in space has its edges one length,
  its face diagonals one, its long diagonals one (to 2 in 100).
- `pure-test.fx`: the families' and the algebra's edge counts; the
  turns of Petersen's graph (5, 3), the cubes, K 3,3, a cycle, a torus,
  and of the least graph with no symmetry (none); that the symmetric
  picture of Petersen's graph has 5 crossings and those of planar
  graphs none; mirrors (a path's is end for end; the fewest left
  alone), and that a mirrored picture has each pair level and as far
  to each side, to the tenth of a pixel; parts (a triangle and a
  pentagon apart, without a crossing; where `cut` cuts and where it
  finds nothing; that a ladder is left whole).

The pictures were looked at as PNGs made from the SVGs (headless Chrome).
None was seen in the editor or in a terminal emulator, though the
editor shows any `#Lsvg"…"` the same way (`ui-web::blueprint`).

## Measured

`fixpt run`, start to end, from the `.fasl`s: `ring/examples/pipeline.fx`
(7 nodes, 9 arrows) 0.10 s; `modules.fx` (22 nodes, 21 arrows) 0.09 s
(0.13 s since groups: the checks for them are made of a graph without
any). `groups.fx` (that graph twice, with groups) 0.14 s; `tree.fx`
0.13 s; `distance.fx` (four graphs, 2 to 15 nodes, each settled twice
for 200 rounds) 0.16 s. The stress rounds are in arrays; the rest is
lists.
`symmetry.fx` (seventeen pure graphs, 6 to 16 vertices) 0.14 s. Singly,
with `turns` as well: the 5-cube (32 vertices, 80 edges) 0.20 s, a 6
by 5 torus 0.15 s, the Kneser graph of pairs out of 7 (21 vertices, 105
edges) 0.19 s. `states.fx` (48 vertices, 105 edges): 0.24 s with
nothing cut, 0.31 s at `most` 2, 1.1 s at `most` 3 (as written). It is
the largest tried. `solid.fx` (20 vertices in space, 300 rounds, and
the page written) 0.32 s, as were a 4-cube and a 6 by 6 torus.
`parts.fx` (nine graphs, 8 to 20 vertices) 0.35 s. Cutting, singly:
two 4-cubes joined by three edges (32 vertices, 67 edges), `most` 3,
0.78 s; six K 4 in a chain (cut five times over), 0.38 s. Where
nothing can be cut the whole search is paid for: a 5-cube with two
edges more (82 edges) 0.19 s at `most` 2 and 1.0 s at `most` 3; a
4-cube with two more (34 edges) 0.15 s at 3 and 0.36 s at 4. At 82
edges `most` 4 would be 1.7 million sets, so it stops at the 200,000
and may miss a cut. The cutting again of pieces costs little: the
pieces are smaller, and the search is the edges to a power.
From source (no `.fasl`s), `modules.fx` is 0.34 s, most of it loading.
The layout keeps its tables as lists, read by walking them, so its time
will grow faster than the graph; nothing larger was measured. Arrays
inside a `letregion`, as the solver has, would be the fix.

## Not yet

- **In space**: by distance only. No symmetry is sought there (the
  turns and mirrors are of the page), no constraints, no groups, no
  labels; nothing larger than 36 vertices was tried; only the drag
  was ever driven by a mouse, and that by hand-run script, not a test
  of the suite.
- **Cutting: symmetry between pieces** is exact only for two pieces.
  A piece joined to two others (the middle K 4 of three in a chain)
  has both its ports outermost, but is turned to suit the one it was
  cut from last, and a pair once put together is moved as a whole: so
  the chain is bent where its ports are a third of the way round from
  each other, and the three are not one picture repeated. Where every
  turn of a piece leaves a port alone, it stays at the centre. Nothing asks
  whether the pieces are alike, so nothing makes them the same size
  or the same way up but the ports.
- **Cutting.** Only the one cut `cut` likes best is tried: if its
  pieces have no turn, no other cut of as few edges is. Pieces are
  put side by side as wholes, so with three or more an edge between
  two can cross a third, and the
  picture grows by a whole circle for each piece. Pieces that share a
  vertex (a triangle and a pentagon at one corner) are not cut apart:
  only edges are taken out. A piece's size is not suited to how many
  vertices it has.
- **Pure graphs: one symmetry at a time.** A turn, or else a mirror:
  never both sought together (a turn's picture often has mirrors too,
  by the half steps, but that is not asked for), nor a symmetry of a
  part. A mirror is not tried for a graph that has a turn, though it
  may be the clearer (`mirrored-by` draws it on request). A turn by a
  half is found but not drawn. Of several turns by the same k, or
  mirrors leaving as few alone, only the first found is drawn. A
  mirrored picture is as good as the layout by distance: whole
  pixels, so a path is a shallow arc and a grid's lines are a pixel
  off straight. Fewest crossings is not always clearest: the 4-cube is drawn
  by quarters (four nested squares, crowded) where its picture by
  eighths, with more crossings, is the familiar one; `turned` gets it.
  The circles' sizes are fixed, so a cycle's vertex can lie near
  another's edge (a 6 by 5 torus has no clean picture). No vertex
  labels or colours, no directed edges, no layout that shows a product
  of two pictures other than the grid.

- **Groups in groups**, a node in two groups, and constraints on a
  group itself (`(left-of g h)`): a group's edges are unknowns like any
  other, so the last is small.
- **Groups make the rows wide**: a group's nodes are pulled to what
  they join outside it, and the box is round all of them
  (`groups.fx`, "front"). Nothing draws a group's nodes together in
  rows.
- **A tree's wish knows nothing of groups or constraints**, so with
  them it is bent out of shape more than it need be (`tree.fx`, the
  second: a child not level with its parent).
- **By distance, an arrow may pass over a box or a group** it has
  nothing to do with, and its words may lie on another arrow: lines are
  straight and nothing routes them.
- **By distance, pairs kept clear are chosen once**, from where the
  nodes settled; the stress is not lowered again after.
- **By distance on a large graph**: every pair is weighed every round
  (the square of the nodes, 200 times, twice). Nothing over 15 nodes
  was measured.
- **Words on a short arrow have no room of their own**, so two can
  overlap, or lie on an arrow. (`dot`'s way: a place for each label.)
- **Two arrows between the same nodes** are drawn on each other; so are
  two bent arrows into one node, where they enter.
- **A bent arrow within one row** goes over the row and may cross a
  long arrow's place there.
- **Rows are as early as may be**, so a node with one late use sits far
  from it (network simplex would shorten those arrows).
- **Which arrow bends** is by order alone; fewest bent is not sought.
- **Other shapes of layout**: a circle, a radial tree, orthogonal
  routes. The survey has them; none is built.
- **Three dimensions**: nothing.
- **Constraints that are choices** (see above).
