"""An image literal in a text, in a terminal (a pseudo-terminal of 50 by 14 cells of 10 by 20 pixels): the image
is written where the literal is, from its base64; again when it moves, and not when text elsewhere changes."""
import base64, fcntl, os, pty, select, struct, sys, tempfile, termios, time
from imagetest import *
d = tempfile.mkdtemp()
pic = png(160, 100, lambda x, y: (220, 30, 30) if x < 80 else (30, 30, 220))     # 16 by 5 cells
open(d + "/a.scm", "w").write(';; a picture\n(define logo #Limg"%s")\n(newline)\n' % base64.b64encode(pic).decode())

def edit(protocol, keys):
    pid, fd = pty.fork()
    if pid == 0:
        os.environ.update(TERM="xterm", HEIST_IMAGES=protocol)
        os.execv(os.path.join(HEIST, "bin", "heist-edit"), ["heist-edit", "--report-idle", d + "/a.scm"])
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 14, 50, 500, 280))
    sent = 0
    def settled():
        out, end = b"", time.time() + 10
        while time.time() < end:
            if select.select([fd], [], [], 0.05)[0]:
                try: out += os.read(fd, 1 << 20)
                except OSError: break
            marks = re.findall(rb"\x1b\]7777;idle;(\d+)\x07", out)
            if marks and int(marks[-1]) >= sent: return out
        return out + b"(not settled)"
    outs = [settled()]
    for k in keys:
        os.write(fd, k); sent += len(k)
        outs.append(settled())
    os.write(fd, b"\x18\x03n")
    time.sleep(0.2)
    try: os.kill(pid, 9)
    except OSError: pass
    os.waitpid(pid, 0)
    return outs

steps = ["as opened", "x typed at the end of the last line", "M-<, C-o (a line opened above)", "xx typed before the literal, on its line"]
outs = edit("kitty", [b"\x1b>x", b"\x1b<\x0f", b"\x0e\x0e\x01xx"])
print("== kitty")
for step, o in zip(steps, outs):
    shown = ["row %d, column %d: %s rows by %s columns, the literal's PNG %s" % (w[0], w[1], k["r"], k["c"], data == pic) for w, k, data in kitty_images(o)]
    print("%s\n    images: %s%s" % (step, shown or "none written", " (not settled)" if b"(not settled)" in o else ""))
o = edit("sixel", [])[0]
w, h, px = sixel_pixels(o)
print("== sixel\n    %d by %d pixels, left red %s, right blue %s" % (w, h, near(px[(w // 4, h // 2)], (220, 30, 30)), near(px[(3 * w // 4, h // 2)], (30, 30, 220))))
o = edit("halfblocks", [])[0]
cells = halfblock_cells(o[o.index(b"\x1b[38;2") - 12:])
print("== halfblocks\n    %d cells, rows %d to %d, columns %d to %d" % (len(cells), min(r for r, c in cells), max(r for r, c in cells), min(c for r, c in cells), max(c for r, c in cells)))
