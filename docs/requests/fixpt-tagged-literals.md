# Request to Fixpt: tagged literals, `#Ltag"text"`

From Heist, 2026-11-27. A matter of the language's design, so asked, not
changed in Heist's copy.

Status: answered, Fixpt 9025322f (pulled 2026-11-27). `#Ltag"text"` reads
as the list `(literal:tag #utf8"text")`: a use of the name `literal:tag`,
found as any name is (a module gives its tags, an import brings them, a
`let` may bind one). A procedure bound to it runs where the literal is
evaluated, and its result's type is the literal's; a macro runs at
expansion. A tag bound nowhere is refused as an unbound name
(``unbound variable `literal:nope` ``, at the literal). Every writer
writes the list back as `#Ltag"text"`. Fixpt's `docs/fx26.md`, "Tagged
literals". Not yet there: a maker's refusal placed inside the text, and a
pure procedure run at check time for a constant. What follows is the
request as it was sent.

## What it is for

A text that holds a value of a kind the syntax has no form for. Heist's
first two are images: `#Limg"…"`, the base64 of an image's file, and
`#Lsvg"…"`, an SVG image's text. The editor shows either as the picture,
in the program, and s7st reads them as images (`docs/front.md`, "Tagged
literals"). Others the same rule would carry: a colour, a date, a
regular expression, a casing model shown as its diagram.

## The rule Heist uses

`#L`, a tag, a string: `#Ltag"text"`.

- **`#L`** (or `#l`) is a marker. It is there because `#` and a letter
  already mean things: Fixpt has `#t`, `#f`, `#u`, `#u8"…"`, `#utf8"…"`,
  `#f64x…`, and Scheme has `#f"x"` as false and then a string. After the
  marker every name is a tag's, and no syntax there is now changes.
- **The tag** is letters, digits and `-`, at least one.
- **The text** is a string, with a string's escapes. Written, it is on
  one line.
- **A reader need not know the tag** to read the literal and write it
  back as it was.

It is in `kit/literals.fx` (found in a text, unescaped, written) and in
s7st's reader and printer.

## What Fixpt does with one today

`fixpt check` of

```
(define p string #Limg"iVBORw0KGgo=")
```

says ``unknown `#` syntax: `#L```, at the literal (Fixpt e98d0c82). So
`#L` is free in Fixpt's syntax, and an FX-26 file cannot hold a literal
yet. Heist's editor shows literals as things only in Scheme buffers.
(Without the marker, `#img"…"` was read as two things, a token and a
string, and the `define` refused for its shape: the marker also makes
the refusal a plain one.)

## What is asked

1. **The reader reads `#Ltag"text"` as one datum**: a tagged literal, of
   its tag and its text, printed back as it was read. This alone lets
   every tool of Fixpt's read a file that has them.

2. **What a literal means in FX-26.** Heist's suggestion, for Fixpt to
   better: `#Ltag"text"` is the application of a literal's maker bound
   for that tag to the text.
   - **Bound how:** by a name found as any name is, through scope and
     modules, so a module gives the tags it defines and an import brings
     them. A form such as `(define-literal img (subr pure (string) image)
     …)`, or a name of a fixed shape (`literal:img`), would do.
   - **Its type** is the maker's result's: this answers what type
     `#Limg"…"` has, which a rule of the reader's alone cannot.
   - **A tag not bound** is refused as an unbound name is, at the
     literal.
   - **When it is made.** At check time, if the maker is pure and can be
     run then: the text is then checked once, a bad one refused at its
     place in the literal, and the value a constant. Else where it is
     evaluated. Which of the two Fixpt can offer is the main question
     here.

3. **Not asked:** anything of how a literal is shown. That is an
   editor's, and Heist's has it.

## What Heist would do with it

- Show literals as things in `.fx` buffers, as it does in Scheme ones.
- Give FX-26 an `image` type and the two tags, in kit.
- For casing, a tag whose text is a model and whose picture is an
  instance of it.
