"""A WebSocket client for front's tests: the standard library alone.

    c = Client(url)            url as heist-web printed it (http://127.0.0.1:PORT/?t=TOKEN)
    c.get(path)                (status, body) of an HTTP GET
    c.open(path)               a WebSocket opened on path (the token added)
    c.send(text)               a text message
    c.recv(timeout)            the next message's text, or None
"""
import base64, hashlib, os, socket, struct, time, urllib.parse

class Client:
    def __init__(self, url):
        u = urllib.parse.urlparse(url.strip())
        self.host, self.port = u.hostname, u.port
        self.token = urllib.parse.parse_qs(u.query).get("t", [""])[0]
        self.sock = None
        self.buf = b""

    def get(self, path):
        s = socket.create_connection((self.host, self.port))
        s.sendall(("GET %s HTTP/1.1\r\nHost: %s:%d\r\nConnection: close\r\n\r\n" % (path, self.host, self.port)).encode())
        s.settimeout(5)
        data = b""
        while b"\r\n\r\n" not in data:
            chunk = s.recv(65536)
            if not chunk: break
            data += chunk
        head, _, body = data.partition(b"\r\n\r\n")
        status = int(head.split()[1])
        length = 0
        for l in head.split(b"\r\n")[1:]:
            if l.lower().startswith(b"content-length:"): length = int(l.split(b":")[1])
        while len(body) < length:
            chunk = s.recv(65536)
            if not chunk: break
            body += chunk
        s.close()
        return status, body

    def open(self, path="/ws", token=None, origin=None):
        token = self.token if token is None else token
        s = socket.create_connection((self.host, self.port))
        key = base64.b64encode(os.urandom(16)).decode()
        s.sendall(("GET %s?t=%s HTTP/1.1\r\nHost: %s:%d\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                   "Sec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n%s\r\n"
                   % (path, token, self.host, self.port, key, ("Origin: %s\r\n" % origin) if origin else "")).encode())
        s.settimeout(5)
        data = b""
        while b"\r\n\r\n" not in data:
            chunk = s.recv(65536)
            if not chunk: break
            data += chunk
        head, _, rest = data.partition(b"\r\n\r\n")
        status = int(head.split()[1])
        if status != 101:
            s.close()
            return status
        want = base64.b64encode(hashlib.sha1((key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode()).digest())
        assert want in head, "wrong Sec-WebSocket-Accept"
        self.sock, self.buf = s, rest
        return 101

    def send(self, text, opcode=1):
        data = text.encode()
        mask = os.urandom(4)
        n = len(data)
        head = bytes([0x80 | opcode]) + (bytes([0x80 | n]) if n < 126 else bytes([0x80 | 126]) + struct.pack(">H", n) if n < 65536
                                         else bytes([0x80 | 127]) + struct.pack(">Q", n))
        self.sock.sendall(head + mask + bytes(b ^ mask[i % 4] for i, b in enumerate(data)))

    def recv(self, timeout=5.0):
        """The next text message; None if none comes in time, or the socket closed."""
        end = time.time() + timeout
        while True:
            m = self._frame()
            if m is not None:
                op, payload = m
                if op == 1: return payload.decode()
                if op == 8: return None
                continue
            left = end - time.time()
            if left <= 0: return None
            self.sock.settimeout(left)
            try:
                chunk = self.sock.recv(65536)
            except socket.timeout:
                return None
            if not chunk: return None
            self.buf += chunk

    def _frame(self):
        b = self.buf
        if len(b) < 2: return None
        n = b[1] & 127
        at = 2
        if n == 126:
            if len(b) < 4: return None
            n = struct.unpack(">H", b[2:4])[0]; at = 4
        elif n == 127:
            if len(b) < 10: return None
            n = struct.unpack(">Q", b[2:10])[0]; at = 10
        if len(b) < at + n: return None
        self.buf = b[at + n:]
        return b[0] & 15, b[at:at + n]

    def close(self):
        if self.sock: self.sock.close(); self.sock = None


import json, subprocess, sys

HEIST = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

def launch(argv, cwd):
    """A launcher of bin/ started in web mode: its process, and a Client of the address it says."""
    p = subprocess.Popen([os.path.join(HEIST, "bin", argv[0])] + argv[1:], cwd=cwd, stdin=subprocess.DEVNULL,
                         stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    url = p.stdout.readline()
    if not url.startswith("http://127.0.0.1:"):
        print("no address: " + url + p.stdout.read())
        sys.exit(1)
    return p, Client(url)

def messages(c, until, timeout=10.0):
    """The console's messages, as (kind, text) pairs, up to and with the first of kind `until`."""
    got = []
    end = time.time() + timeout
    while time.time() < end:
        m = c.recv(end - time.time())
        if m is None: break
        m = json.loads(m)
        got.append(m)
        if m["t"] == until: break
    return got

class Screen:
    """The editor's screen, as its page keeps it; and a driver of the editor that waits for it to settle."""
    def __init__(self, c):
        self.c, self.rows, self.cursor, self.size, self.ended, self.sent, self.images = c, {}, None, None, False, 0, []
        self.kinds, self.policy = [], 0

    def send(self, text):
        """A message of the page's sent (not waited for: `take` does)."""
        self.c.send(text)
        self.sent += 1

    def take(self, timeout=10.0):
        """Messages taken until the editor says it has settled having had all that was sent, or has ended."""
        end = time.time() + timeout
        while time.time() < end:
            m = self.c.recv(end - time.time())
            if m is None: break
            m = json.loads(m)
            if m["t"] == "bye": self.ended = True; return
            if m["t"] == "screen":
                if self.size != (m["h"], m["w"]): self.rows = {}
                self.size = (m["h"], m["w"])
                for r, text, spans in m["rows"]: self.rows[r] = (text, spans)
                self.cursor = tuple(m["cursor"])
                self.images = m.get("images", [])
                self.kinds, self.policy = m.get("kinds", []), m.get("policy", 0)
            if m["t"] == "settled" and m["messages"] >= self.sent: return
        print("(the editor did not settle in %g s)" % timeout)

    def keys(self, *bs):
        """Keys typed, each a str (its UTF-8) or bytes; then settled."""
        for b in bs:
            self.send("k " + (b.encode() if isinstance(b, str) else b).hex())
        self.take()

    def show(self, title):
        print("== " + title)
        for r in range(self.size[0]):
            print("%s|" % self.rows.get(r, ("", []))[0].ljust(self.size[1]))
        print("cursor %d,%d" % self.cursor)

    def face_at(self, r, c):
        for s, e, face in self.rows.get(r, ("", []))[1]:
            if s <= c < e: return face
        return "default"
