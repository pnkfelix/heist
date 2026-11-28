"""The editor through its web page's protocol: the screen as the page is sent it, keys as a terminal's bytes,
the page's size, and the mouse."""
import os, sys, tempfile
from wsclient import *
d = tempfile.mkdtemp()
open(d + "/a.fx", "w").write("(define x int 1)\n(define y int (+ x 2))\n;; a comment here\n")
p, c = launch(["heist-edit", "--web", "a.fx"], d)
print("page:", c.get("/?t=" + c.token)[0], "| without the token:", c.get("/")[0], "| WebSocket without it:", c.open(token=""))
print("opened:", c.open())
s = Screen(c)
s.send("r 8 44"); s.take()
s.show("as opened, at the page's size")
print("faces: (define", s.face_at(0, 1), "| x", s.face_at(0, 8), "| int", s.face_at(0, 10), "| the comment", s.face_at(2, 3),
      "| the mode line", s.face_at(6, 0))
s.keys(b"\x05", " ; typed", b"\x1b[B")                 # C-e, text, down: an arrow's escape sequence
s.show("C-e, text typed, the down arrow")
s.send("m 1 8 1 8"); s.take()
print("== a click at row 1, column 8: cursor %d,%d" % s.cursor)
s.send("m 2 3 2 10"); s.take()                          # a drag: the mark at column 3, point at 10
s.keys(b"\x17")                                         # C-w: the region killed
s.show("a drag over `a comme`, then C-w")
s.send("m 200 200 200 200"); s.send("m -1 0 0 0"); s.send("m x"); s.send("nonsense"); s.take()
print("== cells off the screen, and nonsense: cursor %d,%d" % s.cursor)
s.send("r 6 30"); s.take()
s.show("the page made smaller")
s.keys(b"\x1bx", "goto-line", b"\r", "2", b"\r")       # M-x, as ESC x
print("== M-x goto-line 2: cursor %d,%d" % s.cursor)
s.keys(b"\x18\x13")                      # C-x C-s
s.keys(b"\x18\x03")                                   # C-x C-c
print("the page told the editor ended:", s.ended, "| it ended:", p.wait(timeout=10))
print(open(d + "/a.fx").read(), end="")
