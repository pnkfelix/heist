"""alibi in the console: a program's answer sets, then run again for the best one."""
import tempfile
from wsclient import *
d = tempfile.mkdtemp()
open(d + "/seats.alibi", "w").write("(guest (each #:ann #:bob #:cy))\n(table (.. 1 2))\n(:- (= (choose (for (at g t) (table t))) 1) (guest g))\n(never (at #:ann t) (at #:bob t))\n(show at 2)\n")
open(d + "/prefer.alibi", "w").write("(minimize (for [1 t] (at #:cy t) (at #:bob t)))\n")
p, c = launch(["alibi", "--web", "seats.alibi", "0"], d)
print("opened:", c.open())
def show(ms):
    for m in ms:
        if m["t"] == "hello": print("hello", m["command"], "|", m["arguments"], "|", m["running"])
        elif m["t"] == "out": print("".join(l.replace(d + "/", "") + "\n" for l in m["text"].splitlines() if not l.startswith("Time")), end="")
        elif m["t"] == "start": print("start |", m["arguments"])
        else: print(m["t"], m.get("how", ""))
show(messages(c, "exit"))
# Run again, with what costs.
c.send("rseats.alibi%20prefer.alibi")
show(messages(c, "exit"))
c.send("q"); messages(c, "bye")
print("ended:", p.wait(timeout=10))
