#!/usr/bin/env python3
"""TCP for an FX-26 program, which has no sockets of its own: front's
server (server.fx) runs this as a child, and they talk in lines.

    relay.py [PORT]        PORT 0 (the default): any free port

It listens on 127.0.0.1 alone, unless the environment's HEIST_LISTEN names
another address of this machine (0.0.0.0: all of them), which the
launchers' --listen sets: then whoever can reach that address and has the
token is in, and nothing is encrypted. It carries bytes; HTTP and WebSocket are
the program's own (http.fx). Bytes cross as hexadecimal, so that a line
is always text.

What it writes (its standard output):
    L PORT TOKEN    it listens on PORT; TOKEN is 32 random hex digits,
                    for the program to demand of its clients
    E MESSAGE       it could not listen; it ends
    O ID            connection ID opened
    D ID HEX        connection ID sent these bytes
    C ID            connection ID closed (by its client, or as asked)

What it reads (its standard input):
    D ID HEX        send these bytes on connection ID
    F ID HEX        send the bytes of the file whose path HEX says (UTF-8),
                    after what was sent before: a file need not cross as
                    hexadecimal. Nothing, if it cannot be read (the
                    program says how many bytes to expect, and should
                    then close the connection)
    C ID            close connection ID, once what was sent is written

It ends when its standard input does.
"""
import os, secrets, selectors, socket, sys

port = int(sys.argv[1]) if len(sys.argv) > 1 else 0
out = sys.stdout

def say(line):
    out.write(line + "\n")
    out.flush()

try:
    listener = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    listener.bind((os.environ.get("HEIST_LISTEN") or "127.0.0.1", port))
    listener.listen(16)
except OSError as e:
    say("E " + str(e))
    sys.exit(1)
listener.setblocking(False)

sel = selectors.DefaultSelector()
sel.register(listener, selectors.EVENT_READ, "listener")
os.set_blocking(0, False)
sel.register(0, selectors.EVENT_READ, "stdin")

conns = {}      # id -> socket
pending = {}    # id -> bytes not yet written
closing = set() # ids to close once their pending bytes are written
next_id = 1
stdin_buffer = b""

def watch(i):
    events = selectors.EVENT_READ | (selectors.EVENT_WRITE if pending.get(i) else 0)
    sel.modify(conns[i], events, i)

def drop(i):
    s = conns.pop(i, None)
    if s is None:
        return
    pending.pop(i, None)
    closing.discard(i)
    try:
        sel.unregister(s)
    except (KeyError, ValueError):
        pass
    s.close()
    say("C %d" % i)

def command(line):
    parts = line.split()
    if len(parts) >= 2 and parts[1].isdigit():
        i = int(parts[1])
        if i not in conns:
            return
        if parts[0] == "D" and len(parts) == 3:
            try:
                pending[i] = pending.get(i, b"") + bytes.fromhex(parts[2])
            except ValueError:
                return
            watch(i)
        elif parts[0] == "F" and len(parts) == 3:
            try:
                with open(bytes.fromhex(parts[2]).decode("utf-8"), "rb") as f:
                    pending[i] = pending.get(i, b"") + f.read()
            except (ValueError, OSError):
                return
            watch(i)
        elif parts[0] == "C":
            if pending.get(i):
                closing.add(i)
            else:
                drop(i)

say("L %d %s" % (listener.getsockname()[1], secrets.token_hex(16)))

running = True
while running:
    for key, events in sel.select():
        who = key.data
        if who == "listener":
            try:
                s, _ = listener.accept()
            except OSError:
                continue
            s.setblocking(False)
            s.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
            i = next_id
            next_id += 1
            conns[i] = s
            sel.register(s, selectors.EVENT_READ, i)
            say("O %d" % i)
        elif who == "stdin":
            try:
                data = os.read(0, 1 << 16)
            except BlockingIOError:
                continue
            if not data:
                running = False
                break
            stdin_buffer += data
            while b"\n" in stdin_buffer:
                line, stdin_buffer = stdin_buffer.split(b"\n", 1)
                command(line.decode("ascii", "replace"))
        else:
            i = who
            s = conns.get(i)
            if s is None:
                continue
            if events & selectors.EVENT_READ:
                try:
                    data = s.recv(1 << 16)
                except BlockingIOError:
                    data = None
                except OSError:
                    data = b""
                if data == b"":
                    drop(i)
                    continue
                if data:
                    say("D %d %s" % (i, data.hex()))
            if events & selectors.EVENT_WRITE and pending.get(i):
                try:
                    n = s.send(pending[i])
                except BlockingIOError:
                    n = 0
                except OSError:
                    drop(i)
                    continue
                pending[i] = pending[i][n:]
                if not pending[i] and i in closing:
                    drop(i)
                    continue
                watch(i)
