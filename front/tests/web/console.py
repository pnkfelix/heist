"""A program in the console: its output, a line typed to it, its input ended, run again, interrupted."""
import sys, tempfile
from wsclient import *
d = tempfile.mkdtemp()
open(d + "/abs.scm", "w").write("(define (my-abs x) (if (< x 0) (- x) x))\n(define-proof (abs-positive)\n  (let ((x (any-integer)))\n    (assert (> (my-abs x) 0))))\n")
p, c = launch(["ratfink", "--web", "--solver", "combo", "abs.scm"], d)
print("opened:", c.open())
def show(ms):
    for m in ms:
        if m["t"] == "hello": print("hello", m["command"], "|", m["arguments"], "|", m["running"])
        elif m["t"] == "out": print(m["text"], end="")
        elif m["t"] == "start": print("start |", m["arguments"])
        else: print(m["t"], m.get("how", ""))
show(messages(c, "exit"))
# A second page sees what the first did.
c2 = Client("http://%s:%d/?t=%s" % (c.host, c.port, c.token)); c2.open()
m = messages(c2, "hello")[0]
print("a page opened later: running", m["running"], "| text ends", repr(m["text"][-22:]))
c2.close()
# Run again, with other arguments.
c.send("r--solver%20combo%20--proof%20none%20abs.scm")
show(messages(c, "exit"))
c.send("q"); messages(c, "bye")
print("ended:", p.wait(timeout=10))

# A program that reads: s7st's REPL, typed to, with a character past ASCII; then interrupted and ended.
p, c = launch(["s7st", "--web"], d)
c.open()
messages(c, "start")
c.send("i" + "(string-length%20%22%CE%BBx%22)")
c.send("i(%2B%201%202)")
c.send("d")
text = "".join(m.get("text", "") for m in messages(c, "exit"))
print("the REPL said 2:", "2" in text, "| and 3:", "3" in text)
c.send("r")
messages(c, "start")
c.send("i(let%20loop%20()%20(loop))")
c.send("c")
ms = messages(c, "exit", timeout=5)
print("an interrupt ends it:", [m["how"] for m in ms if m["t"] == "exit"])
c.send("q"); messages(c, "bye")
print("ended:", p.wait(timeout=10))
