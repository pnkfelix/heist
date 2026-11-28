"""An image file opened in the editor, in a terminal (a pseudo-terminal here, of 60 by 12 cells of 10 by 20
pixels): what is written for the image, as windows change. The image is 80 by 40 pixels."""
import fcntl, os, pty, select, struct, sys, tempfile, termios, time
from imagetest import *
d = tempfile.mkdtemp()
pic = d + "/halves.png"; open(pic, "wb").write(halves())
open(d + "/notes.txt", "w").write("some text\n")

def edit(protocol, keys):
    """The editor run on the image, each of `keys` typed once it has settled: what it wrote at first, and after each."""
    pid, fd = pty.fork()
    if pid == 0:
        os.environ.update(TERM="xterm", HEIST_IMAGES=protocol)
        os.execv(os.path.join(HEIST, "bin", "heist-edit"), ["heist-edit", "--report-idle", pic])
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 12, 60, 600, 240))
    sent = 0
    def settled():
        """What it writes until it says it has settled having read all that was sent."""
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
    os.write(fd, b"\x18\x03")
    time.sleep(0.2)
    try: os.kill(pid, 9)
    except OSError: pass
    os.waitpid(pid, 0)
    return outs

def said(o):
    return "cleared " + str(b"\x1b[2J" in o) + " | kitty's deleted " + str(b"\x1b_Ga=d" in o)

steps = ["as opened (one window of 11 rows)", "C-x 2 (two windows of it)", "C-x o, C-x C-f notes.txt (the lower shows text)",
         "a typed in the text", "C-x o, a typed in the image's buffer", "C-x 1 (the image's window alone)", "C-x b (no image shown)"]
outs = edit("kitty", [b"\x182", b"\x18o\x18\x06\x01\x0b" + (d + "/notes.txt").encode() + b"\r", b"a", b"\x18oa", b"\x181", b"\x18b\r"])
print("== kitty")
for step, o in zip(steps, outs):
    shown = ["row %d, column %d: %s rows by %s columns, the PNG %s" % (w[0], w[1], k["r"], k["c"], data == halves()) for w, k, data in kitty_images(o)]
    print("%s\n    %s | images: %s%s" % (step, said(o), shown or "none written", " (not settled)" if b"(not settled)" in o else ""))
print("the image's buffer is not edited:", b"An image is shown, not edited" in outs[4])

for protocol in ["sixel", "halfblocks", "iterm2", "none"]:
    o = edit(protocol, [])[0]
    if protocol == "sixel":
        w, h, px = sixel_pixels(o)
        what = "%d by %d pixels at %s, left red %s, right blue %s" % (w, h, at(o[o.index(b"\x1bPq") - 12:][o[o.index(b"\x1bPq") - 12:].index(b"\x1b["):]), near(px[(w // 4, h // 2)], (220, 30, 30)), near(px[(3 * w // 4, h // 2)], (30, 30, 220)))
    elif protocol == "halfblocks":
        cells = halfblock_cells(o[o.index(b"\x1b[38;2") - 12:])
        what = "%d cells, rows %d to %d" % (len(cells), min(r for r, c in cells), max(r for r, c in cells))
    elif protocol == "iterm2":
        m = re.search(rb"\x1b\]1337;File=([^:]*):([^\x07]*)\x07", o)
        what = m.group(1).decode() + ", the file " + str(base64.b64decode(m.group(2)) == halves())
    else:
        what = "image bytes written: " + str(b"\x1b_G" in o or b"\x1bPq" in o or b"\x1b]1337" in o or "▀".encode() in o)
    print("== %s\n    %s" % (protocol, what))
