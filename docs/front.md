# front: Heist's programs in a web browser

`front/` is a web server library in FX-26, and with it each program of
the suite can be used from a browser in place of a terminal (the user's
request, 2026-11-27): the same keys, drawn by a page, with the mouse.

    bin/heist-edit --web [--port N] [--open] [FILE]     the editor
    bin/combo --web ARG…    (casing, ratfink, s7st, cfa alike)
    bin/heist-web [--port N] [--open] PROGRAM [ARG…]    either, by name

Each says an address, `http://127.0.0.1:PORT/?t=TOKEN`, and serves until
it is ended (the page's Quit, the editor's C-x C-c, or Ctrl-C in the
terminal that started it). `--open` opens the address in the browser.

## The parts

| File | What it is |
| --- | --- |
| `front/relay.py` | TCP, for an FX-26 program: it listens, and carries bytes as lines of hexadecimal on its standard input and output |
| `front/wire.fx` | hexadecimal, SHA-1, base64, a string as JSON, `%XX` and UTF-8 decoded |
| `front/http.fx` | HTTP/1.1 requests parsed and responses made; WebSocket's handshake and frames (RFC 6455) |
| `front/server.fx` | the server: the relay run as a child, its lines made into events (`request`, `opened`, `message`, `closed`) |
| `front/console.fx`, `console.html` | a command-line program as a page: `bin/heist-web` |
| `editor/web.fx`, `web.html` | the editor's own web mode |
| `front/viewer/viewer.js` | the 3D viewer: the element `<heist-model>`, which both pages use |
| `front/viewer/three/` | three.js 0.187.0, the files the viewer imports, unchanged (its README says from where; `SHA256SUMS`) |
| `front/supervise.py` | the console's server run under it, so that Ctrl-C ends everything it started |
| `kit/scene.fx`, `kit/glb.fx` | a scene of meshes; it written as binary glTF, and as the literal `#Lglb"…"` |

**Why a relay.** Fixpt has no sockets. An FX-26 program can run a child
and talk to it without waiting (`process-start`, `process-output`,
`process-write`, and `process-news` in a `pselect`), so the sockets are a
child's: `relay.py`, 150 lines of Python's standard library, which knows
nothing of HTTP. Everything a web server decides is in FX-26. The cost is
python3 on the machine, and each byte sent as two. A request to Fixpt for
sockets is in `docs/requests/fixpt-sockets.md`.

**The library is a value and a poll.** `start` gives a `server`. `poll`
takes what the relay has said since, never waiting, and gives the server
after and the events. The program answers a `request` with `respond!`,
sends a WebSocket text with `send!`. It waits, when it has nothing to do,
on `process-news`. So it fits a program with a loop of its own, as the
editor has. Bytes are strings of characters below 256. What goes to a
browser is kept ASCII (`json-string` escapes the rest), and what a page
sends is ASCII too (`encodeURIComponent`, or hexadecimal).

## Who may connect

The editor can run programs, and the console runs one, so who reaches
the server matters.

- **127.0.0.1 only, unless asked.** The relay listens on no other
  address, unless `--listen ADDR` says one (the user's decision,
  2026-11-28, for a browser on another machine of a network they
  trust: a headset, say). `--listen 0.0.0.0` is every address of this
  machine. It is an option of `bin/heist-web`, `bin/heist-edit --web`
  and `bin/heist-run --web`; for a launcher's own `--web`, the same by
  the environment (`HEIST_LISTEN=0.0.0.0 bin/casing --web FILE`). The
  address said then has this machine's name (`hostname`'s, or
  `HEIST_HOST`), and the launcher warns on its standard error. The
  token is asked for as before, and is then all that keeps anyone on
  that network out: nothing is encrypted, so whoever can see the
  traffic can read the token.
- **A token.** The relay makes 32 random hex digits (Python's `secrets`)
  when it starts. The page is served only to a request that brings them
  (`?t=`), and so is the WebSocket. Any web page open in the same
  browser can try a WebSocket to 127.0.0.1; without the token it gets
  403. The token is in the address the program prints: whoever has the
  address has the program.
- **Not there:** TLS (so `--listen` is not for a network with
  strangers on it), and any notion of users. Another user of the same
  machine who learns the address is in. Do not put it behind a public
  proxy.

## 3D models

A program shows a 3D model by writing it, as it shows a picture: a
tagged literal, `#Lglb"…"`, the base64 of a binary glTF file (the
user's direction, 2026-11-28: `--web` as the main way to look at 3D
output, to orbit, pan and zoom; three.js on WebGL; geometry as GLB;
nothing from a CDN). `bin/heist-run --web FILE.fx` runs any FX-26
program in the console; `ring/demo/settling.fx` is one that writes a
model again and again.

**What plugs in where.** There are two layers, and a renderer is a
piece of the second:

1. *What a program writes*: `#Ltag"…"`, a kind of thing by its tag
   (`img`, `svg`, `html`, `glb`). This is all a program knows.
2. *How a front end shows each kind.* The editor's terminal draws
   images by `heist-image`; its page and the console's page make an
   element for each kind. For `glb` both pages make the same element,
   `<heist-model src=ADDRESS>` (front/viewer/viewer.js), and are told
   only an address where the `.glb` is.

So another renderer is another answer to "how does this front end
show a `glb`": a terminal that draws into a framebuffer (the model
drawn to pixels, then as any image is), an iTerm2 pane opened on the
viewer's address, Apple's `<model>`. None changes what a program
writes, nor the other front ends. The editor's six-procedure
`front-end` (below) is not the place: it is a screen of character
cells, and a model is something shown *in* one.

**The viewer** (`<heist-model>`):

- drag: orbit; right drag or shift drag: pan; wheel or pinch: zoom,
  towards the pointer; double click, the Fit button, `f`: the whole in
  view; arrow keys, `+`, `-` when it has the keys.
- It is the page's own script showing data: nothing in a model runs,
  so there is no literal policy for it.
- `src` given again: the new model is fetched and put in the old
  one's place without the page loading again, and the camera stays
  where its reader left it (it is the element's, not the model's).
- A browser gives a page about 16 WebGL pictures at once. The viewer
  holds at most 8 renderers: one out of view gives its up (its model
  and view kept) and takes one again when seen.
- No WebGL: it says so in the model's place.

**Live updates.** A scene has a name (the glTF scene's). In the
console a model of a name already shown takes that one's place (the
element's `merge`); in the editor a model literal that changes keeps
its element. The news comes by the WebSocket each page already has
(the console's output, the editor's screen), not a second channel.

**The console keeps models out of its text.** A whole line
`#Lglb"…"` is kept by the server as model N and sent on as
`#Lmodel"N"`; the page asks `/model/N?t=TOKEN`. So megabytes of
base64 are not in what is kept for a page opened later, nor sent
twice. The viewer's files are at `/viewer/…`, given without the token
(they are the same for everyone, and a script that imports another
cannot bring it), and only those nine files, by name.

**No binary to embed in.** Heist's programs are FX-26 source and
heap dumps, so "the assets in the binary" is the assets in the
repository: `front/viewer/three/` is three.js's own files at one
version, with npm's integrity checked when fetched and a checksum of
each file kept. It is 2.5 MB (three.js ships no minified build now).
The relay sends them itself (`respond-file!`).

**Ending.** `bin/heist-web` runs the server under `front/supervise.py`.
An FX-26 program cannot catch a signal, and what it starts is in
process groups of its own; before this, Ctrl-C ended the server and
the relay (the port closed) and left the command the page had started
running. Now Ctrl-C, SIGTERM and SIGHUP end all of them (asked, then
after two seconds made to). To end when the last page goes: the server
has the open sockets (`#:sockets`); it is one test where a socket
closes. Not built.

**USDZ and Apple's `<model>`**: tried, not seen working. Where the
browser has `HTMLModelElement`, the viewer shows a button, "System
viewer", that writes the scene as USDZ in the page (three's
`USDZExporter`, kept with the rest) and gives it to a `<model>`
element in the canvas's place. No such browser was to hand, so
nothing of it has run but the test for the element, which was false.
Whether `<model>` takes a `blob:` address is not known. A USDZ
written here, in FX-26, from the same scene (kit/scene.fx is not
glTF's) would be the surer way, and is not written.

Checked in Chrome with WebGL (`front/tests/viewer.sh`, by hand: real
mouse and wheel): orbit, both pans, zoom, Fit, a model changed ten
times under a view that stayed, two models on a page, the editor's
literal turned without the editor's cursor or text moving, no page
errors, and Ctrl-C with a busy program. In the suite: `web::model`
and `ui-web::model` (the `.glb` well made: lengths, bounds, unit
normals, every triangle facing out; the addresses and the token).

Not yet: a terminal shows a blank place for a model (the editor) or
its text (a program's output); the model is one colour a mesh, with
no labels, lines or textures; nothing is said to a page when a model
is slow to come; the editor's own Ctrl-C (`heist-edit --web`) is not
under the supervisor.

## The console (`bin/heist-web`, each launcher's `--web`)

The page shows what the program writes as it comes, and has a line to
type to it, with a terminal line's keys (Enter, Ctrl-C, Ctrl-D, Ctrl-A/E,
Ctrl-K/U/W/Y, Ctrl-P/N and the arrows for lines typed before, Ctrl-L).
Buttons interrupt it, end its input, clear the page and stop the server.
The arguments are in a box: change them and press Run (or Enter) to run
the program again. A click in the output goes to the input line, unless
it selected text, which the browser copies as usual.

The program starts when the first page opens. Every page sees the one
run. What was written is kept (the last megabyte) for a page opened
later, with how the run ended.

## The editor (`bin/heist-edit --web`)

**A front end is an interface** (frame.fx's `front-end`), and the editor
has two: the terminal (`terminal.fx`) and the page (`web.fx`). It is a
record of six procedures:

| | |
| --- | --- |
| `start`, `stop` | made ready to show and read; put back as it was |
| `size` | the screen's rows and columns |
| `next` | the next input, waited for up to a time: a key, the mouse (pressed at one cell, let go at another), a new size; or `news` (a process has some), or `none` |
| `paint` | the screen changed from the one shown last to a new one: its text, and the images over it |
| `settled` | told the editor has no more to do for now |

`main.fx` chooses one from its arguments and is written against the
record: it has no other mention of a terminal or a page. Each input
becomes a message for the frame and is queued, so keys, the mouse and a
new size apply in the order they came. The painter calls `paint`;
frame.fx no longer makes escape sequences. What was the terminal's in
main.fx (raw mode, bytes read, the size looked at when a wait ends with
nothing typed, `--report-idle`) is terminal.fx's.

`settled` is for what drives the editor. The terminal says it only with
`--report-idle`, with the bytes it has read; the page is always sent
`{"t":"settled","messages":N}`, N the messages that page has sent. A
page, or a driver, that has sent N waits for that, not for a quiet:
`ui-web::edit` does. A message that is no input, and a page just opened, make the
editor say it again.

A third front end is those six procedures. A terminal's mouse would be
terminal.fx's alone: asking for the reports, and reading them as `mouse`
inputs.

The page draws the editor's screen, rows of text with faces, as the
painter gives them: only the rows that changed are sent. Faces are CSS
classes, in a dark and a light theme (the browser's setting chooses).

- **Keys** go as the bytes a terminal would send (`C-x` is 24, an arrow
  is `ESC [ A`, Alt is an `ESC` first), and web.fx reads them with the
  reader terminal.fx uses (keys.fx), into `key` inputs. So every binding
  is the same.
- **The page's size** in rows and columns is sent when it changes, and
  the editor lays out again at once. `A-` and `A+` change the text's
  size.
- **The mouse** is new to the editor (frame.fx's `mouse`): a click
  selects the window clicked and puts point there; a drag puts the mark
  where it began and point where it is; the wheel moves point by lines.
  A click on a mode line selects its window. The position under a cell
  is the view's to say (`position-at`: tabs, a sideways scroll and
  wrapped lines taken into account).
- **Working.** The page says `working` in its top bar from a message it
  sent until the editor says it has settled having had it, once that has
  lasted 300 ms (the editor waits 100 ms after a key before it settles,
  so a plain key shows nothing). It covers what the editor awaits an
  answer for (s7st, the flow analysis, Claude), not what a shell or a
  compile may yet write.
- **Paste** (the browser's) types the text in.
- **Every page shows the one editor**, at the size the last page said.
  Closing the tab loses nothing: the editor runs on, and the address
  shows it again.

## Images

An image file (`.png`, `.jpg`, `.jpeg`, `.gif`, `.bmp`, `.webp`) opened
in the editor is shown as an image, filling its window (the user's
request, 2026-11-27). The editor's part is the layout; drawing is handed
to whatever the front end's display can do.

- **In the screen:** a screen has, beside its rows, `#:images`: each a
  file and a rectangle of cells (screen.fx's `image-place`). frame.fx's
  `draw` gives a window of an image's buffer one, over its text rows.
  The rows under it are blank. A front end fits the image in the
  rectangle, its shape kept, and centres it.
- **An image's buffer has no text** and is not edited: a command that
  would change it does nothing ("An image is shown, not edited"), and
  C-x C-s writes nothing, which would empty the file.
- **The page** is told each image's rectangle and a number, and gets the
  file at `/image/N` (with the token). A page can ask for no other file:
  the number is of the files shown. It is an `<img>` over the cells,
  fitted by the browser. The relay reads and sends the file itself
  (`respond-file!`), so it does not cross as hexadecimal.
- **The terminal** runs a program for each image, `heist-image`
  (`tools/heist-image`, in Rust, the one program of Heist's that is:
  decoding images is not FX-26's yet), and writes the bytes it gives.
  It takes the best way the terminal has, as ratatui-image's ladder:

  | way | what the terminal is given | who decodes |
  | --- | --- | --- |
  | `kitty` | the PNG (another format made a PNG first), in pieces of base64 | the terminal |
  | `iterm2` | the file as it is | the terminal |
  | `sixel` | pixels: resized, in a palette of 216 colours, dithered | heist-image |
  | `halfblocks` | text: each cell `▀` in two colours, two pixels | heist-image |

  Which way is the environment's to say (`HEIST_IMAGES`, else
  `KITTY_WINDOW_ID`, `TERM`, `TERM_PROGRAM`, `LC_TERMINAL`; half-blocks
  if nothing says more: `heist-image`'s header has the table). A cell's
  size in pixels, which fitting needs, is asked of the terminal's device
  (`HEIST_TTY`, which `bin/heist-edit` sets); 10 by 20 if it does not
  say.
- **An image is no part of a terminal's text**: it stays until its cells
  are written over, and kitty's until it is deleted. So while the images
  shown and their places are the same, terminal.fx writes only the text
  that changed, as before. When they change at all (a window split, a
  buffer switched, the terminal resized) it clears the screen, has
  kitty's images deleted, writes the whole screen, and then each image.

### Tagged literals, and images as two of them

**The rule** (`kit/literals.fx`): `#L`, a tag, and a string:
`#Ltag"text"`. It is how a text holds a value of a kind its language's
syntax has no form for. The tag (letters, digits, `-`) says what kind;
the text is written as a string is, on one line; what it means is the
tag's to say.

- **Why a marker.** `#` and a letter already mean things: `#f"x"` is
  false and then a string, and `#e`, `#x`, `#b`, `#o`, `#d`, `#i` begin
  numbers. After `#L` (or `#l`: a reader that folds case reads them
  alike) every name is a tag's, and nothing before it changes.
- **Read without knowing the tag.** Any reader can read a literal and
  write it back as it was. s7st does (`s7st::literals`): a tag it knows
  makes its value; any other makes a *literal*, a datum of its tag and
  text (`literal?`, `literal-tag`, `literal-text`, `make-literal`),
  `equal?` to another of the same two.
- **One thing in the editor**, whatever its tag, in a buffer whose
  language reads them (a Scheme file, s7st's REPL: buffer.fx's
  `literals-shown?`, `settle-literals`):
  - point does not rest inside one: C-f and C-b pass it in one step,
    and so does C-M-f;
  - a command that takes part of one takes all of it (DEL after it, C-d
    or M-d or C-M-k at its start), as one change, which undo puts back;
  - `M-x toggle-literals` makes them plain text everywhere, to edit one
    by hand (an SVG's text), and back.
  The same holds in an FX-26 buffer. In a buffer of no language (a
  text file) a literal is text.
- **The spelling is what is drawn.** The editor draws `#Ltag"text"`
  where it stands in a text, and a program that wants a value drawn
  prints it in that spelling. What a reader makes of it is the
  language's own matter: Fixpt (since 9025322f, Heist's request,
  `docs/requests/fixpt-tagged-literals.md`) reads it as the expression
  `(literal:tag #utf8"text")`, a use of the name `literal:tag`, which
  the editor never shows or draws. Whether that name is bound is the
  checker's to say, not the display's. Not yet: Heist binds no
  `literal:img` or `literal:svg` in FX-26.

**Images are the tags `img` and `svg`.** An image can be in a text: `#Limg"…"`, the base64 of an image's file (the
user's direction, 2026-11-27: DrRacket's images in programs, kept as
text). It is printable, so a file with pictures stays a text file that
any tool reads, compares and merges; a front end that draws none shows
the form.

- **An SVG image has a literal of its own: `#Lsvg"…"`**, whose text is the
  SVG itself, written as a string is (`\"` for a quote, `\\` for a
  backslash, `\n` for a newline: on one line). So a picture a program
  made is readable where its file is read as text, and a change to it
  shows as a change in a comparison. It is the same kind of value as
  `#Limg`'s: an image whose file is an SVG is written `#Lsvg`, any other
  `#Limg`. `svg->image` makes one of text, `image->svg` gives its text:
  with them a program draws by putting strings together.
  - Its size is its `width` and `height`, else its `viewBox`'s, else 300
    by 150 (kit/images.fx's `svg-dimensions`).
  - The page is sent the SVG's text (`image/svg+xml`) and shows it as an
    `<img>`, never as part of the page: a script in it does not run.
  - A terminal has no way of its own with one: `heist-image` draws it
    (the `resvg` crate) at the size it is shown at, and shows that as a
    picture of pixels, by whichever way the terminal has.
  - `M-x insert-image` of an SVG file inserts it as `#Lsvg`.
- **A page has a literal too: `#Lhtml"…"`**, an HTML page's text (the
  user's direction, 2026-11-28: arbitrary interactive output). It has a
  place in the text as a picture has, of the size its `<html>` element
  asks for (`data-width`, `data-height`; else 480 by 320). A terminal
  shows nothing in that place.
- **The literal policy: how a page shows SVG and HTML literals is its
  user's choice**, made late (when the literal is there to be looked
  at), for all literals at once, and not kept between runs:

  | M-x | SVG | HTML | A script in it |
  |---|---|---|---|
  | `literals-as-images` (how it starts) | an `<img>` | a note that it is there | does not run |
  | `literals-in-frames` | a frame | a frame | runs, kept from the editor |
  | `literals-cleaned` | in the page | in the page | is taken out |
  | `literals-direct` | in the page | in the page | runs as the editor's own |

  - In a frame: an `<iframe sandbox="allow-scripts">` given the text as
    its `srcdoc`, so it has no origin, no address of ours, and no
    referrer. Checked in Chrome (`editor/tests/literals.sh`): its script
    runs, a real click reaches it, the editor's cursor does not move,
    and nothing the script can read (its address, its referrer, the
    parent's address) has the token.
  - Cleaned: parsed, and every element that is or holds a script or
    fetches (`script`, `iframe`, `object`, `foreignObject`, `img`,
    `use`, `animate`, forms, …), every `on…` attribute, every `href`
    that is not a `#…`, and every style with a `url(` taken out; what is
    left is put in a shadow root, so its styles are its own. It is a
    list of what to take out, written here, not a library's: it has not
    been attacked. For text not trusted, the frame is the safe one.
  - Direct: its styles become the editor's page's and its scripts run
    in it. Checked: such a script reads the token. The echo area says so
    in capitals. For text you wrote.
  - The page's text is sent as `text/plain`: asked for by its address
    it would otherwise be a page of the editor's own origin.
  - A frame takes the keys when it is clicked: click the text to give
    them back to the editor.
  - Found on the way: the page made every picture's element again at
    every screen sent (the grid's children were counted, pictures among
    them). An `<img>` hid that; a frame was loaded again at every key.
- **In s7st it is a datum** (read.fx, print.fx, value.fx): `#Limg"…"`
  reads as an image, evaluates to itself, can be in quoted data, and is
  written as it was read, so `read` of what `write` wrote is `equal?` to
  it. `image?`, `image-width`, `image-height` (from the file's first
  bytes: kit/images.fx), `read-image` of a file, `image->bytevector` and
  `bytevector->image`. Nothing decodes or makes a picture yet: there is
  no `circle` or `beside`.
- **The editor shows the literal as the picture**, where literals are
  things (above) and the buffer is not wrapped (view.fx, "image
  literals"). In its line, the literal's place
  is as many columns as the picture is wide, and the line as many rows
  as it is high, its text in the first. A click on the picture goes to
  the literal's start.
  - A cell is taken to be 10 by 20 pixels. A picture higher than its
    window less two rows, or wider than it, is shown smaller. (12 rows
    at most, before blueprint's diagrams, which need to be read.) When
    the view recentres, a picture's line just above stays whole if there
    is room, so what a REPL has just shown is in view.
  - One to a line: a second literal in a line shows as text. A literal
    whose base64 does not begin an image's file is text too.
  - The view reports where the pictures are (the reporter's last
    argument), the frame puts them on the screen (`image-place`, its
    `#:data` the base64), and each front end draws them as it draws a
    file's: the page asks for `/image/N`, and `heist-image` is given the
    base64 to read.
- **`M-x insert-image`** reads a file name and inserts the file at point
  as a literal.
- **The REPL** (`M-x run-s7st`): a result that is an image is written as
  its literal, which `*s7st*` shows as the picture, as DrRacket's
  interactions do.

Not yet, of literals:

- **A picture library**: `circle`, `beside`, `above`. `svg->image` is what
  one would be written with, in Scheme.
- **An `#Lsvg` literal over several lines** is read by s7st, but shown as
  text: the view finds a literal in one line. `write` and `insert-image`
  make them of one line.
- **In FX-26 source**: asked of Fixpt (above). Until then a literal in an
  `.fx` buffer is text.
- **Other tags shown as what they are** (a colour's swatch, a date): the
  rule and the atomic editing are there for any tag, a way to draw only
  for the two images.
- **A picture inside a line of other values** is on that line's rows, but
  a list of two pictures shows the second as text.
- **Cut at the window's bottom**, a picture is fitted in what is left of
  it, smaller, not cropped.
- **A long literal is long text**: the line it is in is copied and
  searched at each layout (not measured for a picture of megabytes), and
  the syntax's analysis reads it as a token.
- `bin/s7st`'s own REPL in a terminal, and its page (`--web`), print the
  literal's text.

**Checked:** in Chrome (a screen taken); and for the terminal, by
reading what is written as a terminal would, since no terminal emulator
runs here: kitty's and iTerm2's data is the file, at the fitted place
and size; the sixels and the half-blocks, decoded, are the picture
(compared at points by the tests, and looked at whole by hand).
**It has not been seen in a real terminal.**

Not yet, of images:

- **A terminal is not asked what it can do** (no escape sequence sent
  and waited for): one that draws sixels and does not say so in `TERM`
  needs `HEIST_IMAGES=sixel`. Half-blocks assume 24-bit colour.
- **Inside tmux or screen**, kitty's and iTerm2's ways need a
  passthrough this does not write. `HEIST_IMAGES=halfblocks` works
  there.
- **Only a whole file in a window**: no image inside a text, none in a
  listing, no zoom or scroll. An animated GIF shows its first picture in
  a terminal.
- **Each change of the images runs heist-image again** for each, which
  reads and decodes the file again (some milliseconds for a small one;
  not measured for a large).
- If `heist-image` is not built, an image's window in a terminal is
  blank, and nothing says why.

## Not yet

- **The region is not drawn**, in a page or a terminal, so a drag shows
  only the cursor moving. Drawing it between the mark and point would
  light up after every `M-<` too: it needs the mark to be active or not,
  which this editor does not have.
- **The system clipboard**: a kill does not reach it, and the page has no
  way to copy the editor's text but by killing and pasting elsewhere.
- **Keys the browser keeps** in a tab (Ctrl-W, Ctrl-T, Ctrl-N) never
  reach the page. An app window (`chromium --app=ADDRESS`) leaves them
  to it. The page's `?` says so.
- **Composed input** (an IME) is not sent.
- **The wheel moves point**, since a window here shows where point is.
- **The command-line programs have no such interface**: the console
  wraps a program as it is, by its pipes.
- **A terminal's mouse.**
- **The console's page draws a picture**: a line a program writes that
  is an SVG literal, `#Lsvg"…"`, whole, is shown as the picture (an
  `<img>`: no script in it runs; no literal policy there, and no
  `#Lhtml`). `casing --draw` writes such lines. Seen once in headless
  Chrome; the suite's `web::console` does not run the page.
- **The console's page** shows no colour: escape sequences are taken
  out. It splits arguments at spaces, with no quoting.
- **An interrupt** in the console is SIGINT to the launcher's process.
  s7st's REPL ends on it.
- The pages are not run by the suite's tests (no browser there): they
  speak the protocol. For the editor's page there is a check to run by
  hand, `editor/tests/browser.sh`: headless Chrome, driven by its
  DevTools protocol, presses real keys and the mouse in the page and
  watches `working` during a slow command. The console's page was looked
  at only in screens taken headless.

## Tests

- `front::wire`, `front::http` (`front/tests/unit.sh`): the encodings
  against the RFCs' examples; requests, responses and frames.
- `web::listen`: which addresses answer with and without `--listen`
  (it needs this machine to have an address other than 127.0.0.1 to
  try: its own on a network, or Linux's 127.0.1.1).
- `web::refusals`, `web::console` (`front/tests/web.sh`): a launcher run
  with `--web`, and a client of Python's sockets (`wsclient.py`, a
  WebSocket by hand): what is refused without the token, a run's output,
  a second page, running again, typing to s7st's REPL, an interrupt.
- `image::helper` (`tools/heist-image/tests/run.sh`): which way each
  environment chooses; fitting; and each way's bytes read as a terminal
  would: the data is the file, the sixels and half-blocks are the
  picture's colours.
- `ui-image::terminal` (`editor/tests/images.sh`): an image file in the
  editor in a pseudo-terminal: what is written as windows are split,
  switched and closed, and that typing elsewhere writes no image again.
- `kit::literals`, `s7st::literals`: the rule: a literal found in a text,
  read and written, of a tag unknown; `#f"x"` still false and a string.
- `s7st::images`: a literal read, written, compared, quoted, asked its
  size, and to and from a file and bytes.
- `kit::images`: base64 both ways, and sizes from each format's first
  bytes.
- `ui-web::literal`: a Scheme file with literals in a page: the screen,
  where the pictures are; a literal as one thing (C-f, C-b, C-M-f over
  it; DEL, C-d, M-d, C-M-k taking it whole; undo); the mouse; edits that
  move one; `toggle-literals`; the same text in an `.fx` and a `.txt`
  buffer, shown as text; `insert-image`; and the REPL printing one.
- `ui-image::literal`: the same file in a pseudo-terminal: the picture
  written from the literal's base64 where the literal is, again when it
  moves, and not when other text changes.
- `s7st::svg`, `ui-web::svg`, `ui-image::svg`: an `#Lsvg` literal read,
  written and made by a program; shown in a page (which gets its text)
  and in a pseudo-terminal (drawn at its size, the colours where they
  should be); inserted from a file; printed by the REPL.
- `ui-web::image`: where the page is told to show it, the file as the
  page gets it, what is refused, and that its buffer is not edited.
- `ui-web::edit` (`editor/tests/web.sh`): the editor through its page's
  protocol: the screen and its faces, keys, an arrow's escape sequence,
  the size, a click, a drag then C-w, M-x, save, and C-x C-c.
