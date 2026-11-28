"""A 3D model literal, `#Lglb"…"`, in the editor's web mode: it has a place in the text as a picture has; the page is
told it is a model (kind 3: its viewer shows it); and the model is sent as a .glb, well made."""
import os, socket, subprocess, sys, tempfile
from wsclient import *
from glbcheck import glb_summary
d = tempfile.mkdtemp()
gen = '''(define pure (load-module "%(h)s/ring/pure.fx"))
(define space (load-module "%(h)s/ring/space.fx"))
(import pure cube (type graph))
(import space spread3 space-model)
(tagcase (write-out (string-append "; a cube\\n(define solid " (space-model "The 3-cube" (cube 3) (spread3 (cube 3))) ")\\n; not one: #Lglb\\"aGVsbG8=\\"\\n")) (#:done u #u) (#:failed e #u))
''' % {"h": HEIST}
open(d + "/gen.fx", "w").write(gen)
open(d + "/a.fx", "w").write(subprocess.run([os.path.join(HEIST, "fixpt/target/release/fixpt"), "run", d + "/gen.fx"], capture_output=True, text=True).stdout)
p, c = launch(["heist-edit", "--web", "a.fx"], d)
c.open()
s = Screen(c)
s.send("r 26 70"); s.take()
print("images (number, row, column, rows, columns, in a text):", s.images, "| kinds:", s.kinds)
sock = socket.create_connection((c.host, c.port)); sock.settimeout(5)
sock.sendall(("GET /image/%d?t=%s HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" % (s.images[0][0], c.token)).encode())
data = b""
while b"\r\n\r\n" not in data:
    chunk = sock.recv(65536)
    if not chunk: break
    data += chunk
sock.close()
print("it is sent as:", [l for l in data.partition(b"\r\n\r\n")[0].decode().split("\r\n") if l.lower().startswith("content-type")],
      "|", glb_summary(c.get("/image/%d?t=%s" % (s.images[0][0], c.token))[1]))
print("the viewer's script, from the editor, without the token:", c.get("/viewer/viewer.js")[0], "| another file there:", c.get("/viewer/secret")[0])
s.keys(b"\x1bx", "toggle-literals", b"\r"); print("M-x toggle-literals:", len(s.images), "pictures")
s.keys(b"\x18\x03"); print("ended:", p.wait(timeout=10))
