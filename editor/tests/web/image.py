"""An image file opened in the editor, in web mode: where the page is told to show it, the file as the page
gets it, and that its buffer is not edited or written."""
import os, sys, tempfile
from wsclient import *
sys.path.insert(0, os.path.join(HEIST, "tools", "heist-image", "tests"))
from imagetest import halves
d = tempfile.mkdtemp()
pic = d + "/halves.png"; open(pic, "wb").write(halves())
p, c = launch(["heist-edit", "--web", "halves.png"], d)
c.open()
s = Screen(c)
s.send("r 12 60"); s.take()
s.show("an image file, opened")
print("images (number, row, column, rows, columns):", s.images)
status, body = c.get("/image/0?t=" + c.token)
print("the page gets /image/0:", status, "| it is the file:", body == halves())
print("without the token:", c.get("/image/0")[0], "| another number:", c.get("/image/1?t=" + c.token)[0],
      "| a path:", c.get("/image/../" + pic + "?t=" + c.token)[0], "| no number:", c.get("/image/?t=" + c.token)[0])
s.keys("x"); print("typing in it:", s.rows[11][0].strip(), "| modified:", s.rows[10][0].startswith("-**-"))
s.keys(b"\x18\x13"); print("C-x C-s:", s.rows[11][0].strip(), "| the file is as it was:", open(pic, "rb").read() == halves())
s.keys(b"\x182"); print("C-x 2:", s.images)
s.keys(b"\x18b\r"); print("C-x b (the upper window shows another buffer):", s.images)
s.keys(b"\x18\x03"); print("ended:", p.wait(timeout=10))
