"""Image literals, `#Limg"…"`, in a text, in web mode: shown as the image in the text's place, the line as many
rows as it; the cursor, the mouse and edits around one; one inserted from a file; and one the REPL prints."""
import base64, os, sys, tempfile
from wsclient import *
sys.path.insert(0, os.path.join(HEIST, "tools", "heist-image", "tests"))
from imagetest import png
d = tempfile.mkdtemp()
big = png(160, 100, lambda x, y: (40, 90, 200))      # 16 by 5 cells of 10 by 20
small = png(10, 20, lambda x, y: (200, 40, 40))      # one cell
open(d + "/pic.png", "wb").write(big)
b64 = lambda data: base64.b64encode(data).decode()
open(d + "/a.scm", "w").write(';; a picture\n(define logo #Limg"%s") ; after\n(define dot #Limg"%s")\n(define text #Limg"aGVsbG8=")\n(newline)\n'
                              % (b64(big), b64(small)))
p, c = launch(["heist-edit", "--web", "a.scm"], d)
c.open()
s = Screen(c)
s.send("r 16 50"); s.take()
s.show("a Scheme file with two image literals, and one whose base64 is no image")
print("images (number, row, column, rows, columns, in a text):", s.images)
print("the page gets them:", [c.get("/image/%d?t=%s" % (n, c.token))[1] == data for n, data in [(0, big), (1, small)]],
      "| another number:", c.get("/image/2?t=" + c.token)[0])
print("faces on the picture's line: (define", s.face_at(1, 1), "| under the picture", s.face_at(1, 20), "| the comment after it", s.face_at(1, 33))

# A literal is one thing: point does not rest inside it, and what takes part of it takes it all.
line = lambda r: s.rows[r][0].rstrip()
s.keys(b"\x0e", b"\x06" * 13); print("C-n, C-f 13 times (to the literal): cursor", s.cursor)
s.keys(b"\x06"); print("C-f (over it, in one): cursor", s.cursor)
s.keys(b"\x02"); print("C-b (back over it): cursor", s.cursor)
s.keys(b"\x05", b"\x02" * 9); print("C-e, C-b 9 times (to just after it): cursor", s.cursor)
s.keys(b"\x7f"); print("DEL there: the pictures are", [i[1:5] for i in s.images], "| line:", line(1))
s.keys(b"\x18u"); print("undone: the pictures are", [i[1:5] for i in s.images], "| line:", line(1))
s.keys(b"\x01", b"\x06" * 13, b"\x04"); print("C-d at its start:", line(1), "| pictures:", len(s.images))
s.keys(b"\x18u")
s.keys(b"\x01", b"\x06" * 13, b"\x1b\x06"); print("C-M-f at its start (past it as one expression): cursor", s.cursor)
s.keys(b"\x01", b"\x06" * 13, b"\x1b\x0b"); print("C-M-k at its start:", line(1), "| pictures:", len(s.images))
s.keys(b"\x18u")
s.keys(b"\x01", b"\x06" * 13, b"\x1bd"); print("M-d at its start:", line(1), "| pictures:", len(s.images))
s.keys(b"\x18u")
s.keys(b"\x01", b"\x0e"); print("C-a C-n (the next line, five rows down): cursor", s.cursor)
s.send("m 3 20 3 20"); s.take(); print("a click on the picture, below its first row: cursor", s.cursor)
s.send("m 1 31 1 31"); s.take(); print("a click after it, on its row: cursor", s.cursor)
s.keys(b"\x01", "xx"); print("xx typed at the line's start: the picture is at", s.images[0][1:5], "| line:", line(1))
s.keys(b"\x1b<", b"\x0f"); print("a line opened above: the pictures are at", [i[1:3] for i in s.images])
# As text, to edit by hand; and back.
s.keys(b"\x1bx", "toggle-literals", b"\r"); print("M-x toggle-literals:", len(s.images), "pictures | line:", line(2)[:36] + "...")
s.keys(b"\x0e\x0e", b"\x01", b"\x06" * 17); print("C-f 17 times on it, now text: cursor", s.cursor)
s.keys(b"\x1bx", "toggle-literals", b"\r"); print("again:", len(s.images), "pictures | cursor", s.cursor)

# Only where the language reads them: FX-26 does (Fixpt 9025322f); the same text in a file of no language is text.
for name in ["b.fx", "notes.txt"]:
    open(d + "/" + name, "w").write('(define logo #Limg"%s")\n' % b64(small))
    s.keys(b"\x18\x06", b"\x01\x0b", d + "/" + name, b"\r")
    print("%s: %d pictures | its line: %s..." % (name, len(s.images), line(0)[:30]))
    s.keys(b"\x06" * 20); print("  C-f 20 times: cursor", s.cursor)
s.keys(b"\x18b", "a.scm", b"\r")

# One inserted from a file, at the end.
s.keys(b"\x1b>", b"\x1bx", "insert-image", b"\r", b"\x01\x0b", d + "/pic.png", b"\r")
print("M-x insert-image pic.png at the end:", len(s.images), "images, the last the file:", s.images[-1][0] == 0)
s.keys(b"\x1bx", "insert-image", b"\r", b"\x01\x0b", d + "/a.scm", b"\r")
print("M-x insert-image a.scm:", s.rows[s.size[0] - 1][0].strip().replace(d, "TMP"))
s.keys(b"\x18\x13")
text = open(d + "/a.scm").read()
print("saved: the file has %d literals, the last the file's base64: %s" % (text.count('#Limg"'), text.rstrip().endswith('#Limg"%s"' % b64(big))))

# The REPL: an image is printed as its literal, which shows as the picture.
s.keys(b"\x1bx", "run-s7st", b"\r", '(read-image "%s/pic.png")' % d, b"\r")
end = time.time() + 10
while time.time() < end and not s.images:
    s.send("r 16 50"); s.take()
    time.sleep(0.1)
print("in *s7st*, (read-image …) shows:", [i[1:] for i in s.images], "| the line above it:", s.rows[s.images[0][1] - 1][0][:22] if s.images else None)
s.keys(b"\x18\x03"); print("ended:", p.wait(timeout=10))
