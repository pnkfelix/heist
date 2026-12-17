# vault: boxes in boxes, in space

vault is consender (github.com/pnkfelix/consender, the user's own; read
at 5acb8f1d07) in three dimensions, as a program of Heist's: a world of
boxes in boxes, kept by a server and shown and changed in web browsers
(the user's request, 2026-11-28: a 3D version, apart from the others,
with a `--web` way in for a headset). The user means to work out a new
interface for a Vision Pro, and this is a place to try one: on the web
first, to find out how far that goes.

    bin/vault --web [--port N] [--listen ADDR] [--open] [FILE]
    bin/vault FILE                  the world in FILE, as an outline

`--listen 0.0.0.0` is for a browser on another machine (a headset's):
docs/front.md, "Who may connect", says what that risks.

## What a box is

- **A space of its own.** Seen from its parent's space it is a volume
  there, with a place, a size and (where allowed) a turn; what is in it
  is seen through its walls and cut off by them. **Enter** it and its
  space is the surroundings: no walls, its children anywhere. Each page
  is in a space of its own choosing (`here`): two pages may be in
  different boxes of one world.
- **Shut, a token**: a small cube of one size with its name on it.
- **Its name is its parent's name for it.** A box is configured by its
  children, by their names, as consender's are. The page reads:

  | a child named | its text | what it does | inherited |
  |---|---|---|---|
  | `scale` | a number | what is in the box is drawn at that scale (a miniature: `0.25`) | no: the box's own inside only |
  | `backgroundColor` (or `colour`) | colour words, or a CSS colour; or a child `oklch` with `l`, `c`, `h` | the box's colour; several are blended | yes |
  | `textColor` | the same | the colour of its words | yes |
  | `arrows` | `shown` | an arrow from each child to the next, in their order | yes |
  | `turn` | `free` | boxes may be turned: a dial on the box chosen; in a headset, by the hand | yes |
  | `grab` | `ray` | in a headset, things are taken from afar by a ray, not by reaching in | yes (read of the space one is in) |
  | `view` | `space`, `list`, `many`, `narrow` | when its children are a stack of cards and not in space (below) | yes |
  | `render` | `model`, `graph`, `svg` | how the box's own text is shown (below) | no |
  | `script` | (none) | the box's own text is words to run (below) | no |
  | `portal` | (none) | the box's own text is an address: it is a door | no |
  | `dx` `dy` `dz` `dwidth` `dheight` `ddepth` `dturn` `dorder` | a number | how far `nudge` goes | looked up from a script |

  The server knows nothing of these: they are boxes like any other,
  and are seen as boxes.
- **Its children are in an order**, the order the server lists them
  in, apart from where they are (`<` and `>` move one earlier or later).
- **An alias is a portal** onto another box (the user, 2026-11-28: "I
  want portals"): drawn with a dashed outline, and through that
  outline the other box's space is seen from where one stands, going
  on past the alias's far walls, with nothing of this room behind it.
  `enter` on an alias steps through, into the box it names. Nothing
  can be put in an alias, and there is no alias of an alias. What is
  seen through one cannot be taken hold of there.
- **Where a page is, is a trail**: the spaces it came through. Through
  a portal, `leave` goes to the other box's own surroundings, which is
  not where one was; `back` goes back. The trail is in the address
  (`#at=0.5.12`) as the browser's history has it, so the browser's
  Back and Forward work, an address copied is a place, and a page
  opened twice is in two places. This is what the work on web servers
  and continuations says a page is (Queinnec; Graunke, Krishnamurthi,
  Findler and Felleisen): a point one may come back to more than
  once. The user raised that reading; it is taken for where one is,
  not yet for what a portal names.
- **Agents.** Each page open is an agent with a name (`?name=…` in
  the address; else `desk`, or `headset` while in VR) and the box it
  has chosen, which every other page shows (an amber outline and the
  name). A page can **follow** another: what the other chooses is
  chosen here. That is how a box in a headset is given words: follow
  the headset from a page with a keyboard, and use `rename` and `text`
  there. A program is an agent the same way: the messages are lines of
  text (`vault.fx`'s header).

## Five things of consender's (the user's choice, 2026-11-28)

Asked what of consender had a natural place here and was not built,
the user took four that were offered and added the fifth.

**1. Several chosen; grouped; collapsed.** Ctrl-click, or the `select`
switch (for a hand), adds a box to those chosen or takes it away.
`group` puts those chosen (of one box) in a new box round them, each
where it was in the room. `collapse` does away with the box chosen:
what was in it is its parent's, where it was, and its text is added
to its parent's. `delete`, `open` and `shut` are of all chosen. A
click on one of several chooses it alone; a drag of one leaves the
several chosen. (The server: `g PARENT ID…`, `x ID`.)

**2. Scripts.** A box with a child named `script` is a script: its
own text is words, done one after another when its knob (a green
cone at its corner) is pressed. Pressing the knob does not choose
the script: a script does things to what is chosen. A word is

- a command: `iconify`, `windowify`, `clear-selection`, `nudge`
  (consender's `nudgeBox`), `link`, `help` (consender's), and `group`,
  `collapse`, `enter`, `leave`, `back`, `fit`, `undo`, `redo`; or
- the name of another script in scope: a child, by that name, of the
  script's own box or of the nearest box above that has one. So a
  subroutine is a script in another box, and scope is nesting: what
  consender's design notes ask for and its code has not yet.

`nudge` moves, sizes, turns and reorders what is chosen by `dx`,
`dy`, `dz`, `dwidth`, `dheight`, `ddepth`, `dturn`, `dorder`: each a
number in a box of that name, looked for from the script up, the
nearest winning (consender's lookup, with depth and turn added). A
box whose own name is a command is a script of that one word.
Scripts run in the page that pressed the knob, which asks the server
as a person would.

**3. Token values and colours.** A token whose text is one word, and
which holds nothing, says its name and value (`dx: 50`). Colours are
consender's (`color.ts`, carried over): words ("deep blue", "pale
pink", "bluish green"), in OKLCH, several blended in OKLab.

**4. `render`.** A child named `render` says how the box's own text
is shown: `model` (the text is a `.glb` as base64, or the `#Lglb"…"`
a Heist program writes: shown in the box, fitted to it), `graph` (the
text is edges, `a-b b-c` or `a b` a line: laid out in the box by
distance), `svg` (a picture, on a pane in the box). The 3D kinds are
what vault can do that consender cannot.

**5. Not in space.** A box's children as a stack of cards, in their
order, one under another, whatever their places (consender's stack,
which it shows on a narrow screen). A card says its name, the start
of its text and how many it holds; dragged up or down it changes its
place in the order; double-clicked, one goes into it. When: a child
named `view` says, for the box and all in it: `list` always, `space`
never, `many` when it has more than eight children, `narrow` (as it
is unless said, and consender's rule) when the page is under 700
pixels across and not in a headset.

## What it has of consender, and what it has not

| consender | vault |
|---|---|
| a box: text, a place and size in its parent, shown as a window or an icon | the same with depth; open, or a token |
| a child's title is its parent's name for it; a box is configured by named children (`render`, `backgroundColor`, `textColor`, `script`) | names likewise; the children read are `scale`, `colour`, `arrows`, `turn`, `grab` |
| zooming into a box makes it the world; its window clips what is in it | `enter` and `leave`; walls clip |
| pointer boxes (a box that refers to another) | aliases |
| children in an order | the same |
| changes are ops, undone and redone, each box with a stack of its own | changes are messages to the server; undo is of the whole world (200 kept) |
| kept in the browser | kept by the server, in a file; every page open is in the one world, as an agent |
| several selected; group, ungroup, collapse | the same (ungroup is collapse) |
| wrap the world in a parent | not there |
| `render`: text as SVG or markdown, with a switch to the raw text | `model`, `graph`, `svg`; no markdown, no switch |
| colours by words and OKLCH, blended; an alias to a colour box | the same, but for the alias |
| an icon shows `name: value` | a token does |
| scripts: a `script` child, eight commands, `nudgeBox` with parameters looked up through the boxes above | the same, with depth and turn; and scripts that call scripts by name, by scope |
| a stack of cards on a narrow screen | the same, and a `view` child that says when |
| cursors in a box's text, one for each agent; text as words | an agent's chosen box is shown; text is one string |
| receivers and producers, activation records, dialogue (designed there, not built) | not there |

The left column is what was read of consender's source (at
5acb8f1d07), not a claim to have run it.

## What three dimensions change (settled with the user, 2026-11-28)

The first cut shared consender's shell and not its model. Before the
model was made over, the user settled what three dimensions change.
Their answers, and after each what is built of it now:

1. **A box is a doorway into a space of its own**, at its own scale,
   not a smaller thing inside a bigger. Zooming into a box makes its
   space the surroundings. *Built:* `enter`; the same scale inside as
   outside unless a child named `scale` says otherwise (the user took
   that default: it is consender's).
2. **A box is a volume**, not a panel. Where its text then goes is
   left to settle. *Built:* a volume; its text floats at its top, a
   picture that faces the reader, for now.
3. **Shut, it is a small token of one size**, whatever is in it (as
   consender's icon). *Built.*
4. **Children have an order of their own, a list**, apart from where
   they are; perhaps a switch that draws arrows from each to the next.
   *Built:* the order; `arrows`.
5. **An alias is a window onto what it points at**, as in consender;
   in space, a window with depth: seen from another angle it shows
   another part. *Built:* a portal (below, "How a portal is drawn").
6. **Whether a box may be turned freely is an attribute, inherited**
   down the boxes as consender's are. *Built:* `turn`.
7. **Zoomed into a box, there are no walls**: its space goes on for
   ever and children go anywhere. Seen from outside, a box shows its
   inside clipped at its walls, as consender's window does. *Built.*
8. **Reaching in and taking hold is the usual way**; looking and
   pinching from afar instead is an inherited attribute too. *Built:*
   reaching in; `grab` said `ray`; the ray also when the hand is in
   nothing.
9. **Immersive is the usual way in**, so text must be entered there:
   a keyboard, or dictation. *Built:* the immersive mode, on the web
   (the user: "let's try"), with a panel of buttons in it. No keys
   there: a page that follows the headset gives the words.
10. **Sizes are abstract**; values may come to carry units. *Built:*
    abstract. In a headset the space one is in is made to fit before
    the eyes: a millimetre a unit, less if it would be over a metre and
    a half across.
11. **AI agents are to be in the world too.** (The user's "true end
    goal", said half in jest: a programmable Blood on the Clocktower.
    Taken seriously that asks for what each agent may see, which
    nothing here has.) *Built:* agents: named, their choices shown,
    followed; a program can be one.
12. **Holding Heist's things** (an instance, a graph, a buffer) is to
    be tried, though programming FX-26 in it is not expected to be
    reasonable. *Not begun.*

## How a portal is drawn

The other box's space is put where the alias is (its corner at the
alias's corner, at its own scale), so it is seen with true depth from
any side. After the room is drawn, for each portal, the furthest
first:

1. its outline is marked in the stencil (the faces towards the eye,
   and only where the room does not hide them);
2. what is behind the outline is wiped (colour, and depth to the
   furthest);
3. the other space is drawn where the mark is, cut by the walls the
   eye looks in through and by no others. A point is past the
   doorway exactly when it is on the inner side of every wall that
   faces the eye (a ray into a box crosses each such wall once,
   inwards, and is in when it has crossed the last): so those walls
   are the clipping planes, and they are chosen again at every
   picture as the eye moves;
4. the outline's depth is put back.

Up to four portals; more are drawn as before, the other box's
contents within the alias's own walls. What is seen through a portal
does not itself show portals.

**What a portal names.** Two kinds of door (the user, 2026-11-28, of
making a portal a link to "another web page": "go for it"):

- an **alias**: the server's own, naming a box of its world by number
  (so it holds when that box is renamed or moved);
- a box with a child named **`portal`**: its own text is then an
  address (as a child named `script` makes a consender box's text a
  program). The page's `portal...` button asks the address and adds
  the child.

  | address | leads to |
  |---|---|
  | `/notes/plans` | a box of this world, by names from the world down: each its parent's name for it |
  | `http://HOST:PORT/?t=TOKEN` | another vault's world: the address that vault said |
  | `http://HOST:PORT/?t=TOKEN#/far/room` | a box of that world, by names |

The page joins the other vault as an agent of its own there (named
`desk (looking in)`), so what is seen through the door is that world
as it is now, and changes as it changes. `enter` on the door goes
through: the page is then in the other world, what it asks is asked
of that vault, and its status says where. `back` (the browser's Back)
returns. The server knows nothing of any of this: a door to another
world is a box with text and a child.

A door to another vault holds that vault's token in its text, so
whoever can read the box can go there and change that world: a link
is a capability, as the address itself is. The page does not write a
door's address on it. Each world's page code is its own vault's: the
page that came from A draws B's boxes with A's code, and takes
nothing from B but the world as data.

Where one is across worlds is kept in the browser's history and the
page's memory, not in the address (which is of one vault): `#at=…`
while one has not left the first world, `#elsewhere` after. So a
copied address is a place only within the first world.

## The parts

- `vault/vault.fx`: the server (front's library: docs/front.md). The
  world is a list of boxes, a parent before its children, children in
  their order. A page sends a line and every page is sent the world
  after; what cannot be is not done and nothing is sent (the file's
  header has every message). It knows boxes, aliases, turns, order and
  agents; it knows nothing of what a child's name means.
- `vault/vault.html`: the page. three.js (front/viewer/three: the
  files the 3D viewer has, nothing fetched from elsewhere). The scene
  is made again from each world sent (the boxes are few); walls are
  clipping planes, made again when a box moves.
- FILE: a line for each box. Written after every change.

## The page, on a desk

- A box is taken by its name (an open box is seen through, so not
  otherwise in the pointer's way) or by any of it (a token). Click:
  chosen. Drag: moved, on the plane through where it was taken that
  faces the reader. Let go with its middle in another open box: put
  in that box, where it is in the room.
- The box chosen has a ball at its far corner (drag: its size) and,
  where `turn` is `free`, a dial at its near low corner (drag across:
  turned about its upright).
- Double click: open or shut. Buttons: `+ box`, `alias`, `open`/`shut`,
  `rename`, `text`, `<` `>`, `delete`, `enter`, `leave`, `undo`,
  `redo`, `fit`, `follow`. Ctrl-Z, Ctrl-Y, Delete.
- Elsewhere: drag to orbit, right or shift drag to pan, the wheel to
  zoom.
- A drag is shown on its own page as it goes, and sent when let go.

## In a headset

Where the browser offers an immersive session (WebXR), `Enter VR`:

- The space one is in is before the eyes, at room size.
- **Reach in and pinch** to take the box the pinch closes in (the
  innermost; of two side by side, the smaller); carry it; let go. Let
  go inside another open box: put in it. The ball at the chosen box's
  corner, pinched: its size. Where `turn` is `free`, the box turns as
  the hand does.
- A thing is taken where the pinch closes (between the thumb's end and
  the first finger's) and carried by the wrist: closing and opening
  the fingers moves the pinch's place by centimetres, and must not
  move the box. It is left where the hand was 120 ms before it let go.
- **From afar**: if the pinch closes in nothing, or `grab` is `ray`,
  the hand's ray takes what it meets, and carries it at that distance.
- **A panel** floats low in front: `+ box`, `alias`, `open/shut`,
  `enter`, `leave`, `<`, `>`, `delete`, `undo`, `redo`, `leave VR`,
  pressed by a pinch on a word or a ray to it. The space one is in and
  the box chosen are named over it.
- No keys: a page elsewhere that follows `headset` gives a box its
  name and text.

**What has been seen of this.** Not a headset. The page's own code
was run against IWER, a WebXR device written in JavaScript
(`vault/tests/iwer`), in headless Chrome: a session begun, the world
placed, a controller and then a hand with fingers reaching in,
carrying (12 cm of hand moved a box 120 units: exact), dropping a box
into another, pressing the panel, taking by the ray, a portal made
and drawn, leaving. That
shows the page does the right thing with what a headset would tell
it. It does not show Safari on a Vision Pro telling it that: whether
it offers the session, gives the hands' joints, fires `select` on a
pinch, or draws fast enough. The user is to say.

Four bugs the emulator found, which no desk test could: nothing
nearer than five metres was drawn (the nearest distance seen was the
desk's, in the world's units: in a headset everything in reach was
cut away, and the first pictures were black); a ray could not meet
the words that face the reader (it must be told whose eyes they
face); the finger's end moves as it pinches, so a box jumped when
taken (now taken at the pinch, carried by the wrist); and of two boxes
side by side the larger was taken.

## Tests

- `web::vault` (in the suite): the server by its protocol: each
  message, what is refused, aliases, turns, order, agents, undo and
  redo, two pages, the file, the outline, starting again on the file,
  the token.
- `vault/tests/browser.sh` (by hand: Chrome with WebGL; a real mouse
  and keys): move, size, a token dragged out of its box, double
  click, rename by typing, add, undo and redo; enter and leave; walls
  cutting (6 planes for what is in a box, none in the open); `scale`
  and `arrows` by a child's name; an alias; `turn` and the dial; a
  second page that follows the first and gives its box words; a
  portal (what is seen through it; cut by the walls looked in
  through, not six); through it and back, by the page's `back` and
  the browser's Back and Forward.
- `vault/tests/xr.sh` (by hand: Chrome with WebGL, and IWER): the
  headset mode, as above.
- `vault/tests/consender.sh` (by hand: Chrome with WebGL): the five
  above: Ctrl-click and the `select` switch; group and collapse, each
  box where it was; a script moving what is chosen by a `dx` in the
  box above it, a script calling it twice by name, a nearer `dx`
  winning; a token; `deep blue`, and blue with red blended; a graph;
  a model made by a Heist program, loaded and shown; cards by `view`
  `list`, a card dragged to another place in the order, `space`, and
  a narrow page.
- `vault/tests/worlds.sh` (by hand: Chrome with WebGL; two vaults):
  a door by names; a door to the other vault's address, made by the
  button and typed; the other world joined and seen through it; a box
  added there by a program seen at once; through it, where a new box
  is the other world's; back, and the browser's Forward.

## Not yet

- **A real headset.** Everything under "In a headset".
- Of consender: wrapping the world in a parent; `render` as markdown
  and the switch to the raw text; an alias to a colour box; cursors
  and text as words; undo for each box; the clickable path; where a
  new box is put; `toolbarPolicy`; what stands in the way made faint.
- Scripts: a command that makes or removes boxes is not seen by the
  script's later words (the server answers after); a script runs in
  one page, not for all; nothing of consender's designed evaluator
  (a stack, receivers and producers, activation records).
- `render`: a model is fetched from the box's own text, so a large
  one is sent with every change of the world; a graph has no arrows
  and no constraints (ring's layouts are not used: only by distance).
- A stack of cards in a headset is taken by the hand as boxes are,
  but none of that was run there or in the emulator.
- What is seen through a portal cannot be taken hold of; a portal
  seen through a portal is an empty frame; a name over a doorway can
  be wiped by it; there are at most four.
- A door made by `portal...` cannot be made a plain box again from
  the page (its `portal` child is inside it, unseen): delete it. A
  path's names may not have `/` in them. An address to another vault
  is not checked: `https` and a vault behind a proxy were not tried,
  and a vault that is gone shows as an empty door that says so.
- In a headset there is no way to type an address: doors are made at
  a desk.
- Depth on a desk: a drag is on a plane facing the reader, so to move
  a box towards you, orbit first. (In a headset the hand goes where it
  goes.)
- A box's text is a picture of at most 8 lines of 46 characters, and
  where it belongs in a volume is not settled.
- Insides are drawn four boxes deep, and walls cut three deep.
- The whole world is sent at each change, and a drag only at its end:
  fine for tens of boxes and a few pages. Two agents on one box: the
  last message wins.
- In a headset: no keyboard or dictation; the panel does not follow
  the user; no way to turn or move the whole space but by re-entering.
- Who may see what (agents all see all).
- Heist's own things in a box.
