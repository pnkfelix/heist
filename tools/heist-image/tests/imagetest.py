"""For the tests of images: a PNG made by hand, and what a terminal would make of heist-image's bytes.
The standard library alone."""
import base64, os, re, struct, subprocess, zlib

HEIST = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
HELPER = os.path.join(HEIST, "target", "release", "heist-image")

def png(width, height, pixel):
    """A PNG of width by height, pixel(x, y) its colour (r, g, b)."""
    raw = b"".join(b"\x00" + b"".join(bytes(pixel(x, y)) for x in range(width)) for y in range(height))
    def chunk(kind, data):
        return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
            + chunk(b"IDAT", zlib.compress(raw)) + chunk(b"IEND", b""))

def halves(width=80, height=40):
    """Red on the left, blue on the right."""
    return png(width, height, lambda x, y: (220, 30, 30) if x < width // 2 else (30, 30, 220))

def helper(protocol, *args, env=None):
    """heist-image run as in a terminal of that protocol, with no HEIST_TTY (so cells are 10 by 20): (status, stdout, stderr)."""
    e = {k: v for k, v in os.environ.items()
         if k not in ("HEIST_IMAGES", "HEIST_TTY", "KITTY_WINDOW_ID", "TERM_PROGRAM", "LC_TERMINAL", "TERM")}
    if protocol: e["HEIST_IMAGES"] = protocol
    if env: e.update(env)
    r = subprocess.run([HELPER] + [str(a) for a in args], capture_output=True, env=e)
    return r.returncode, r.stdout, r.stderr.decode()

def at(out):
    """Where the bytes first put the cursor: (row, column), from 0."""
    m = re.match(rb"\x1b\[(\d+);(\d+)H", out)
    return (int(m.group(1)) - 1, int(m.group(2)) - 1)

def kitty_images(out):
    """Each image of kitty's in the bytes: (where, its keys, its data)."""
    got = []
    for m in re.finditer(rb"\x1b\[(\d+);(\d+)H((?:\x1b_G[^\x1b]*\x1b\\)+)", out):
        chunks = re.findall(rb"\x1b_G([^;\x1b]*);([^\x1b]*)\x1b\\", m.group(3))
        keys = dict(kv.split(b"=") for kv in chunks[0][0].split(b","))
        if keys.get(b"a") != b"T": continue
        got.append(((int(m.group(1)) - 1, int(m.group(2)) - 1), {k.decode(): v.decode() for k, v in keys.items()},
                    base64.b64decode(b"".join(c[1] for c in chunks))))
    return got

def sixel_pixels(out):
    """The pixels a sixel image in the bytes draws: (width, height, {(x, y): (r, g, b)}), colours 0-255."""
    m = re.search(rb'\x1bPq"1;1;(\d+);(\d+)(.*?)\x1b\\', out, re.S)
    width, height, body = int(m.group(1)), int(m.group(2)), m.group(3).decode()
    palette, pixels, colour, x, y, i = {}, {}, 0, 0, 0, 0
    while i < len(body):
        c = body[i]
        if c == "#":
            n = re.match(r"#(\d+)(?:;2;(\d+);(\d+);(\d+))?", body[i:])
            colour = int(n.group(1))
            if n.group(2) is not None:
                palette[colour] = tuple(int(v) * 255 // 100 for v in n.group(2, 3, 4))
            i += len(n.group(0)); continue
        if c == "$": x = 0
        elif c == "-": x = 0; y += 6
        else:
            count = 1
            if c == "!":
                n = re.match(r"!(\d+)", body[i:]); count = int(n.group(1)); i += len(n.group(0)); c = body[i]
            bits = ord(c) - 63
            for _ in range(count):
                for k in range(6):
                    if bits >> k & 1: pixels[(x, y + k)] = palette[colour]
                x += 1
        i += 1
    return width, height, pixels

def halfblock_cells(out):
    """The cells half-blocks in the bytes colour: {(row, column): (top colour, bottom colour)}."""
    cells, row, col = {}, 0, 0
    for m in re.finditer(rb"\x1b\[(\d+);(\d+)H|\x1b\[38;2;(\d+);(\d+);(\d+)m\x1b\[48;2;(\d+);(\d+);(\d+)m\xe2\x96\x80", out):
        if m.group(1): row, col = int(m.group(1)) - 1, int(m.group(2)) - 1
        else:
            cells[(row, col)] = (tuple(int(v) for v in m.group(3, 4, 5)), tuple(int(v) for v in m.group(6, 7, 8)))
            col += 1
    return cells

def near(a, b, by=40):
    return all(abs(x - y) <= by for x, y in zip(a, b))
