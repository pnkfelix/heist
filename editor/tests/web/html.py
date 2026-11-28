"""HTML literals, `#Lhtml"…"`, and the literal policy, in web mode: an HTML page in a text has a place as a picture
has, at the size it asks for; the page is told what each literal is (0 an image's bytes, 1 SVG text, 2 an HTML page)
and how its user will have them shown (0 as images, 1 in frames, 2 cleaned, 3 as they are), which the M-x commands
change; and the page's text is sent as text, never as a page."""
import os, socket, sys, tempfile
from wsclient import *
d = tempfile.mkdtemp()
html = "<!DOCTYPE html><html data-width=\\\"200\\\" data-height=\\\"60\\\"><body><p id='p'>hello</p><script>document.getElementById('p').textContent='ran'</script></body></html>"
open(d + "/a.fx", "w").write('; a page, a picture, and a page of no size\n(define page #Lhtml"%s")\n(define mark #Lsvg"<svg xmlns=\'http://www.w3.org/2000/svg\' width=\\"40\\" height=\\"20\\"><rect width=\'40\' height=\'20\'/></svg>")\n(define plain #Lhtml"<html><body>x</body></html>")\n; not one: #Lhtml"no page"\n' % html)
p, c = launch(["heist-edit", "--web", "a.fx"], d)
c.open()
s = Screen(c)
s.send("r 30 70"); s.take()
print("images (number, row, column, rows, columns, in a text):", s.images)
print("kinds:", s.kinds, "| policy:", s.policy)
sock = socket.create_connection((c.host, c.port)); sock.settimeout(5)
sock.sendall(("GET /image/%d?t=%s HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" % (s.images[0][0], c.token)).encode())
data = b""
while b"\r\n\r\n" not in data:
    chunk = sock.recv(65536)
    if not chunk: break
    data += chunk
head = data.partition(b"\r\n\r\n")[0]; sock.close()
print("the page's text is sent as:", [l for l in head.decode().split("\r\n") if l.lower().startswith("content-type")],
      "|", c.get("/image/%d?t=%s" % (s.images[0][0], c.token))[1].decode()[:46] + "...")
for name in ["literals-in-frames", "literals-cleaned", "literals-direct", "literals-as-images"]:
    s.keys(b"\x1bx", name, b"\r")
    print("M-x %s: policy %d | kinds %s | %s" % (name, s.policy, s.kinds, s.rows[s.size[0] - 1][0].strip()))
s.keys(b"\x1bx", "toggle-literals", b"\r"); print("M-x toggle-literals:", len(s.images), "pictures")
s.keys(b"\x18\x03"); print("ended:", p.wait(timeout=10))
