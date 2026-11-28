"""An SVG image literal in a text, in a terminal (a pseudo-terminal of 50 by 14 cells of 10 by 20 pixels): drawn by
heist-image at the size it is shown at."""
import fcntl, os, pty, select, struct, sys, tempfile, termios, time
from imagetest import *
d = tempfile.mkdtemp()
open(d + "/a.scm", "w").write(''';; an SVG
(define halves #Lsvg"<svg xmlns='http://www.w3.org/2000/svg' width='160' height='100'><rect width='80' height='100' fill='rgb(220,30,30)'/><rect x='80' width='80' height='100' fill=\\"rgb(30,30,220)\\"/></svg>")
(newline)
''')
def edit(protocol):
    pid, fd = pty.fork()
    if pid == 0:
        os.environ.update(TERM="xterm", HEIST_IMAGES=protocol)
        os.execv(os.path.join(HEIST, "bin", "heist-edit"), ["heist-edit", "--report-idle", d + "/a.scm"])
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 14, 50, 500, 280))
    out, end = b"", time.time() + 10
    while time.time() < end:
        if select.select([fd], [], [], 0.05)[0]:
            try: out += os.read(fd, 1 << 20)
            except OSError: break
        if re.search(rb"\x1b\]7777;idle;(\d+)\x07", out): break
    os.write(fd, b"\x18\x03")
    time.sleep(0.2)
    try: os.kill(pid, 9)
    except OSError: pass
    os.waitpid(pid, 0)
    return out
where, keys, data = kitty_images(edit("kitty"))[0]
print("kitty: at row %d, column %d, over %s rows by %s columns: a PNG of %d by %d pixels" % (
    where[0], where[1], keys["r"], keys["c"], struct.unpack(">I", data[16:20])[0], struct.unpack(">I", data[20:24])[0]))
w, h, px = sixel_pixels(edit("sixel"))
print("sixel: %d by %d pixels, left red %s, right blue %s" % (w, h, near(px[(w // 4, h // 2)], (220, 30, 30)), near(px[(3 * w // 4, h // 2)], (30, 30, 220))))
o = edit("halfblocks")
cells = halfblock_cells(o[o.index(b"\x1b[38;2") - 12:])
left, right = cells[(min(r for r, c in cells), min(c for r, c in cells))], cells[(max(r for r, c in cells), max(c for r, c in cells))]
print("halfblocks: %d cells, left red %s, right blue %s" % (len(cells), near(left[0], (220, 30, 30)), near(right[0], (30, 30, 220))))
