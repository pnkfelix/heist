"""SVG image literals, `#Lsvg"…"`, in web mode: shown as the picture; the page gets the SVG's text; one inserted from
a file; and one a program made, printed by the REPL."""
import os, sys, tempfile
from wsclient import *
d = tempfile.mkdtemp()
svg = "<svg xmlns='http://www.w3.org/2000/svg' width='120' height=\"60\">\n  <rect width='120' height='60' fill='navy'/>\n</svg>\n"
open(d + "/flag.svg", "w").write(svg)
open(d + "/a.scm", "w").write(''';; an SVG
(define mark #Lsvg"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 40 40'><circle cx='20' cy='20' r='18' fill=\\"gold\\"/></svg>") ; after
(define (square n) (svg->image (string-append "<svg xmlns='http://www.w3.org/2000/svg' width='" (number->string n) "' height='" (number->string n) "'><rect width='100%' height='100%'/></svg>")))
;; not one: #Lsvg"not svg"
''')
p, c = launch(["heist-edit", "--web", "a.scm"], d)
c.open()
s = Screen(c)
s.send("r 16 60"); s.take()
for r in range(0, 5): print("%s|" % s.rows[r][0][:60].ljust(60))
print("images (number, row, column, rows, columns, in a text):", s.images)
status, body = c.get("/image/0?t=" + c.token)
print("the page gets:", status, body.decode())
s.keys(b"\x0e", b"\x05"); print("C-n C-e: cursor", s.cursor)
s.keys(b"\x1b>", b"\x1bx", "insert-image", b"\r", b"\x01\x0b", d + "/flag.svg", b"\r")
print("M-x insert-image flag.svg:", [i[1:5] for i in s.images])
s.keys(b"\x18\x13")
last = open(d + "/a.scm").read().rstrip().split("\n")[-1]
print("saved, its last line:", last)
status, body = c.get("/image/1?t=" + c.token)
print("the page gets the file's text:", body.decode() == svg)
s.keys(b"\x1bx", "run-s7st", b"\r", '(load "%s/a.scm")' % d, b"\r")
time.sleep(0.5)
s.keys("(square 60)", b"\r")
end = time.time() + 10
while time.time() < end and len(s.images) < 2:
    s.send("r 16 60"); s.take()
    time.sleep(0.1)
print("in *s7st*: what (load …) gave, the file's last value, and (square 60):", [i[1:5] for i in s.images])
print("the square, as the page gets it:", c.get("/image/%d?t=%s" % (s.images[-1][0], c.token))[1].decode() if s.images else None)
s.keys(b"\x18\x03"); print("ended:", p.wait(timeout=10))
