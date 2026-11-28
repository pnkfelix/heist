"""A diagram of blueprint's, in web mode: an FX-26 program shows it (svg.fx's `show!` prints `#Lsvg"…"`), and
Fixpt's REPL buffer, *fxpt*, draws it where it was printed."""
import os, sys, tempfile, time
from wsclient import *
ex = os.path.join(HEIST, "blueprint", "examples")
p, c = launch(["heist-edit", "--web", os.path.join(ex, "key.fx")], tempfile.mkdtemp())
c.open()
s = Screen(c)
s.send("r 30 90"); s.take()
print("key.fx, an FX-26 file: line 1:", s.rows[0][0].strip()[:40])
s.keys(b"\x1bx", "run-fxpt", b"\r")
for line in ['(define svg (load-module "../svg.fx"))',
             '(define seq (load-module "../sequence.fx"))',
             '(import-with-syntax seq)',
             '((with svg show!) (sequence-chart "t" ((a "a") (b "b")) (message a b "hello") (reply b a "ok")))']:
    s.keys(line, b"\r")
end = time.time() + 30
while time.time() < end and not s.images:
    s.send("r 30 90"); s.take()
    time.sleep(0.1)
# The chart is 176 by 150 pixels: 18 columns by 8 rows of 10 by 20.
print("in *fxpt*, the chart shows:", [i[3:] for i in s.images])
data = c.get("/image/%d?t=%s" % (s.images[0][0], c.token))[1] if s.images else b""
print("the page gets SVG:", data.startswith(b"<svg"), "| with both names and the words:",
      all(w in data for w in [b">a<", b">b<", b">hello<", b">ok<"]))
s.keys(b"\x18\x03"); print("ended:", p.wait(timeout=10))
