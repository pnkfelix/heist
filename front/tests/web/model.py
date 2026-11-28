"""3D models in the console: a program that writes `#Lglb"…"` lines (two of one name, one of another). The page is
sent each as a number, not the model; the model is had by its number, with the token, and is a well-made .glb;
and the viewer's own files (front/viewer) are had without the token, and nothing else under that address."""
import os, sys, tempfile
from wsclient import *
from glbcheck import glb_summary
d = tempfile.mkdtemp()
open(d + "/models.fx", "w").write('''(define pure (load-module "%(h)s/ring/pure.fx"))
(define space (load-module "%(h)s/ring/space.fx"))
(import pure cube complete (type graph))
(import space spread3 space-model)
(define say (subr (io stdout) (string) unit) (lambda (s) (tagcase (write-out (string-append s "\\n")) (#:done u #u) (#:failed e #u))))
(say "a cube:")
(say (space-model "solid" (cube 3) (spread3 (cube 3))))
(say "the same name:")
(say (space-model "solid" (cube 2) (spread3 (cube 2))))
(say "another:")
(say (space-model "one edge" (complete 2) (spread3 (complete 2))))
(say "#Lglb\\"not a whole line")
''' % {"h": HEIST})
p, c = launch(["heist-run", "--web", "models.fx"], d)
print("opened:", c.open())
text = "".join(m["text"] for m in messages(c, "exit", 30) if m["t"] == "out")
print(text, end="")
print("the page was sent no model's bytes:", "Z2xURg" not in text)
for n in range(3):
    status, body = c.get("/model/%d?t=%s" % (n, c.token))
    print("/model/%d: %d," % (n, status), glb_summary(body))
print("/model/0 without the token:", c.get("/model/0")[0], "| /model/7:", c.get("/model/7?t=" + c.token)[0])
status, body = c.get("/viewer/viewer.js")
print("/viewer/viewer.js without the token:", status, "| it begins:", body[:13].decode())
for name in ["three/build/three.module.js", "three/build/three.core.js", "three/addons/controls/OrbitControls.js", "three/addons/loaders/GLTFLoader.js"]:
    status, body = c.get("/viewer/" + name)
    print("/viewer/%s: %d, the file as it is in the repository: %s" % (name, status, body == open(os.path.join(HEIST, "front", "viewer", name), "rb").read()))
print("under /viewer, what is not the viewer's:", [c.get(path)[0] for path in ["/viewer/", "/viewer/three/README.md", "/viewer/../console.fx", "/viewer/viewer.js/x"]])
# A page opened later is told the same numbers.
c2 = Client("http://%s:%d/?t=%s" % (c.host, c.port, c.token)); c2.open()
m = messages(c2, "hello")[0]
print("a page opened later:", m["text"].count("#Lmodel"), "models by number,", len(m["text"]), "characters in all")
c2.close()
c.send("q"); messages(c, "bye")
print("ended:", p.wait(timeout=10))
