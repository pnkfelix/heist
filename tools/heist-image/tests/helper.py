"""heist-image: which way the environment chooses; and for each way, that what it writes shows the image:
at the place and size that fit it in its rectangle, and with its pixels (or the file, where the terminal decodes)."""
import os, tempfile
from imagetest import *
d = tempfile.mkdtemp()
pic = d + "/halves.png"; open(pic, "wb").write(halves())          # 80 by 40 pixels: 8 by 2 cells of 10 by 20
RED, BLUE = (220, 30, 30), (30, 30, 220)

for env in [{}, {"TERM": "xterm-256color"}, {"KITTY_WINDOW_ID": "3"}, {"TERM": "xterm-kitty"}, {"TERM_PROGRAM": "WezTerm"},
            {"TERM_PROGRAM": "ghostty"}, {"TERM_PROGRAM": "iTerm.app"}, {"LC_TERMINAL": "iTerm2"}, {"TERM": "foot"},
            {"TERM": "xterm-sixel"}, {"HEIST_IMAGES": "none", "KITTY_WINDOW_ID": "3"}, {"HEIST_IMAGES": "sixel", "TERM_PROGRAM": "iTerm.app"}]:
    print("%-58s %s" % (env, helper(None, "protocol", env=env)[1].decode().strip()))

print("== fitting 80 by 40 pixels (cells 10 by 20) in a rectangle at row 3, column 5")
for rows, columns in [(2, 8), (10, 40), (4, 8), (2, 30), (1, 2), (10, 4)]:
    _, out, _ = helper("kitty", "show", 3, 5, rows, columns, pic)
    where, keys, data = kitty_images(out)[0]
    print("%2d rows by %2d columns: at row %d, column %2d, over %s rows by %s columns" % (rows, columns, where[0], where[1], keys["r"], keys["c"]))

print("== kitty")
_, out, _ = helper("kitty", "show", 0, 0, 4, 16, pic)
where, keys, data = kitty_images(out)[0]
print("keys:", ",".join("%s=%s" % kv for kv in sorted(keys.items())), "| the data is the PNG:", data == open(pic, "rb").read())
big = d + "/big.png"; open(big, "wb").write(png(300, 200, lambda x, y: ((x * 7 + y * 13) % 256, (x * 31) % 256, (y * 17) % 256)))
_, out, _ = helper("kitty", "show", 0, 0, 10, 40, big)
print("an image of %d bytes: in pieces, each at most 4096 of base64: %s | whole: %s" % (
    len(open(big, "rb").read()), all(len(c) <= 4096 for c in re.findall(rb"\x1b_G[^;]*;([^\x1b]*)\x1b\\", out)),
    kitty_images(out)[0][2] == open(big, "rb").read()))
print("clear:", helper("kitty", "clear")[1])

print("== iterm2")
_, out, _ = helper("iterm2", "show", 3, 5, 4, 30, pic)
m = re.match(rb"\x1b\[(\d+);(\d+)H\x1b\]1337;File=([^:]*):(.*)\x07$", out, re.S)
print("at row %d, column %d:" % (int(m.group(1)) - 1, int(m.group(2)) - 1), m.group(3).decode(), "| the data is the file:", base64.b64decode(m.group(4)) == open(pic, "rb").read())
print("clear:", helper("iterm2", "clear")[1])

print("== sixel")
_, out, _ = helper("sixel", "show", 3, 5, 4, 30, pic)
w, h, px = sixel_pixels(out)
print("at", at(out), "| %d by %d pixels, every one drawn: %s" % (w, h, len(px) == w * h))
print("left is red:", near(px[(w // 4, h // 2)], RED), "| right is blue:", near(px[(3 * w // 4, h // 2)], BLUE), "| ends ESC \\:", out.endswith(b"\x1b\\"))

print("== halfblocks")
_, out, _ = helper("halfblocks", "show", 3, 5, 4, 30, pic)
cells = halfblock_cells(out)
rows, cols = sorted({r for r, c in cells}), sorted({c for r, c in cells})
print("rows %d to %d, columns %d to %d, %d cells" % (rows[0], rows[-1], cols[0], cols[-1], len(cells)))
left, right = cells[(rows[0], cols[0])], cells[(rows[-1], cols[-1])]
print("left is red:", near(left[0], RED) and near(left[1], RED), "| right is blue:", near(right[0], BLUE) and near(right[1], BLUE), "| ends with a reset:", out.endswith(b"\x1b[0m"))

print("== an SVG image: drawn here, then shown as a picture of pixels is")
svg = ("<svg xmlns='http://www.w3.org/2000/svg' width='80' height='40'><rect width='40' height='40' fill='rgb(220,30,30)'/>"
       "<rect x='40' width='40' height='40' fill='rgb(30,30,220)'/></svg>")
open(d + "/halves.svg", "w").write(svg)
_, out, _ = helper("sixel", "show", 3, 5, 4, 30, d + "/halves.svg")
w, h, px = sixel_pixels(out)
print("a file, as sixels: at", at(out), "| %d by %d pixels | left is red: %s | right is blue: %s" % (w, h, near(px[(w // 4, h // 2)], RED), near(px[(3 * w // 4, h // 2)], BLUE)))
def given(protocol, text):
    """heist-image show … - with `text` on its standard input."""
    e = {k: v for k, v in os.environ.items() if k not in ("HEIST_TTY", "KITTY_WINDOW_ID", "TERM_PROGRAM", "LC_TERMINAL", "TERM")}
    e["HEIST_IMAGES"] = protocol
    r = subprocess.run([HELPER, "show", "3", "5", "4", "30", "-"], input=text.encode(), capture_output=True, env=e)
    return r.returncode, r.stdout, r.stderr.decode()
_, out, _ = given("kitty", svg)
where, keys, data = kitty_images(out)[0]
print("its text given to read, for kitty: at", where, "over %s rows by %s columns | a PNG of %d by %d pixels" % (
    keys["r"], keys["c"], struct.unpack(">I", data[16:20])[0], struct.unpack(">I", data[20:24])[0]))
_, out, _ = given("iterm2", svg)
m = re.match(rb"\x1b\[(\d+);(\d+)H\x1b\]1337;File=([^:]*):(.*)\x07$", out, re.S)
print("for iterm2: a PNG, not the SVG:", base64.b64decode(m.group(4))[:4])
print("for halfblocks:", len(halfblock_cells(given("halfblocks", svg)[1])), "cells")
_, out, _ = given("sixel", base64.b64encode(svg.encode()).decode())
print("its base64 given to read: %d by %d pixels" % sixel_pixels(out)[:2])
status, out, err = given("kitty", "<svg nonsense")
print("no SVG after all:", status, out, err.strip()[:40])

print("== none, and what cannot be shown")
print("none:", helper("none", "show", 0, 0, 4, 16, pic)[:2])
open(d + "/not.png", "w").write("this is no image")
for args in [("show", 0, 0, 4, 16, d + "/missing.png"), ("show", 0, 0, 4, 16, d + "/not.png"), ("show", 0, 0), ("frobnicate",)]:
    status, out, err = helper("kitty", *args)
    print(status, out, err.strip().replace(d, "TMP"))
