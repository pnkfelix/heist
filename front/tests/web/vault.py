"""vault (bin/vault --web FILE): the world sent to a page that opens; each message a page sends changes it, for
every page; what cannot be is not done; aliases, turns and the order of children; agents (who is here, by what
name, with what chosen); undo and redo; the file written after each change and read at the next start; the
outline; and the token."""
import json, os, subprocess, sys, tempfile, time, urllib.parse
from wsclient import *
d = tempfile.mkdtemp()
p, c = launch(["vault", "--web", "w.world"], d)
print("opened:", c.open(), "| without the token:", Client("http://%s:%d/" % (c.host, c.port)).get("/")[0],
      "| three.js, without it:", c.get("/viewer/three/build/three.module.js")[0])
def world(client=None):
    """The next world sent (who is here is told too: passed over)."""
    while True:
        m = json.loads((client or c).recv(10))
        if m["t"] == "world": return m
def agents(client=None):
    while True:
        m = json.loads((client or c).recv(10))
        if m["t"] == "agents": return m
def show(m):
    by = {b["id"]: b for b in m["boxes"]}
    def line(b): return "%s%s%s %d,%d,%d %dx%dx%d%s%s%s" % (b["title"], "" if b["open"] else " (shut)", " -> " + by[b["to"]]["title"] if b["to"] >= 0 else "",
                                                           b["x"], b["y"], b["z"], b["w"], b["h"], b["d"],
                                                           " turned %d,%d,%d" % (b["rx"], b["ry"], b["rz"]) if b["rx"] or b["ry"] or b["rz"] else "",
                                                           " in " + by[b["parent"]]["title"] if b["parent"] > 0 else "", ": " + b["text"] if b["text"] else "")
    print("  v%d undo %d redo %d | %s" % (m["version"], m["undo"], m["redo"], " | ".join(line(b) for b in m["boxes"])))
show(world())
def do(text, what):
    c.send(text); print(what); m = world(); show(m); return m
do("a 0 100 100 100", "a box added to the world:")
do("a 1 40 40 40", "one in it:")
do("n 1 " + urllib.parse.quote("notes & plans"), "named, with a character that must be escaped:")
do("t 2 " + urllib.parse.quote("café, two\nlines"), "a text past ASCII, of two lines:")
do("m 2 60 70 80", "moved:")
do("s 1 900 600 500", "sized:")
do("o 2 0", "shut:")
do("a 0 1000 100 100", "a third:")
do("p 2 3 10 20 30", "the second put in the third:")
do("e 3 0 90 450", "turned (450 is 90):")
do("l 1 3 200 20 20", "an alias of the first, in the third (it is box 4):")
do("a 3 50 50 50", "another box in the third (box 5): last of its children")
do("k 5 0", "made the first of them:")
do("k 5 99", "and the last again (an index past the end):")
# A second page: the same world; a change by one is sent to both.
c2 = Client("http://%s:%d/?t=%s" % (c.host, c.port, c.token)); c2.open()
print("a second page is sent the same:", world(c2)["version"])
c2.send("m 3 1100 150 100"); m1, m2 = world(), world(c2)
print("a change by the second: both are sent version", m1["version"], m2["version"])
# Agents: each page is one; its name and what it has chosen are told to all.
c.send("i " + urllib.parse.quote("the desk")); c2.send("i headset"); c2.send("c 3")
for k in range(3): a = agents()
print("agents:", sorted((x["name"], x["chosen"]) for x in a["agents"]), "| told which it is:", [x["name"] for x in a["agents"] if x["id"] == a["you"]])
c2.close()
print("one gone:", [x["name"] for x in agents()["agents"]])
# What cannot be: nothing is sent, so the next change's version is one more than the last.
for text in ["p 3 2 0 0 0", "m 0 5 5 5", "d 0", "m 99 1 1 1", "s 2 x y z", "nonsense", "a 0 1 2", "a 4 0 0 0", "l 4 0 0 0 0", "p 5 4 0 0 0"]: c.send(text)
m = do("s 2 10 10 10", "after ten messages that cannot be (a box into its own inside, the world moved or taken away, no such box, no numbers, a box in an alias, an alias of an alias): a size too small, made the least")
print("  nothing else was done:", m["version"] == m1["version"] + 1)
do("g 3 2 5", "two of the third's children grouped: a new box round them, each where it was in the room (the shut one counted as a token)")
do("t 6 " + urllib.parse.quote("words of the group"), "the group given words:")
do("x 6", "the group collapsed: its children its parent's again, where they were; its words added to its parent's")
for text in ["g 3 2 1", "g 3", "x 0", "x 4"]: c.send(text)
do("m 5 51 50 50", "after four that cannot be (a group of what is not all one box's, of nothing; the world or an alias collapsed), a move:")
do("d 1", "the first taken away: its alias goes too")
do("u", "undo:")
do("d 3", "the third taken away, with what is in it:")
do("u", "undo:")
do("u", "undo:")
do("r", "redo:")
c.send("q"); print("stopped:", json.loads(c.recv(10))["t"], "| ended:", p.wait(timeout=10))
print("the file:"); print("".join("  " + l for l in open(d + "/w.world").read().splitlines(True)), end="")
print("the outline (bin/vault FILE):")
print("".join("  " + l for l in subprocess.run([os.path.join(HEIST, "bin", "vault"), "w.world"], cwd=d, capture_output=True, text=True).stdout.splitlines(True)), end="")
# Started again on the file: the world as it was left, and a new box's id not one in use.
p, c = launch(["vault", "--web", "w.world"], d)
c.open(); m = world()
print("started again: %d boxes, undo %d" % (len(m["boxes"]), m["undo"]))
c.send("a 0 0 0 0"); m = world(); print("a new box's id is new:", len({b["id"] for b in m["boxes"]}) == len(m["boxes"]), "| its title:", m["boxes"][-1]["title"])
c.send("q"); c.recv(10); print("ended:", p.wait(timeout=10))
