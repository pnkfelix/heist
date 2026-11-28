"""--listen: the address a server listens on. As it is without it, only 127.0.0.1 answers; with --listen 0.0.0.0,
another address of this machine answers too, the address said has this machine's name (HEIST_HOST here), the
token is still asked for, and the launcher warns. For the console, for a launcher's own --web by the environment,
and for the editor."""
import os, socket, subprocess, sys, tempfile, time
from wsclient import *

def others():
    """Addresses of this machine that are not 127.0.0.1: its own on the network, if it has one; 127.0.1.1 (Linux)."""
    found = []
    try:
        s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.connect(("192.0.2.1", 9)); found.append(s.getsockname()[0]); s.close()
    except OSError: pass
    return [a for a in found if not a.startswith("127.")] + ["127.0.1.1"]

def answers(host, port):
    s = socket.socket(); s.settimeout(1)
    try: return s.connect_ex((host, port)) == 0
    finally: s.close()

def started(argv, cwd, env):
    """A launcher started: its process, the address it said, and what it said besides (its warning)."""
    e = dict(os.environ); e.update(env)
    p = subprocess.Popen([os.path.join(HEIST, "bin", argv[0])] + argv[1:], cwd=cwd, env=e, stdin=subprocess.DEVNULL,
                         stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    url = p.stdout.readline().strip()
    return p, url

def report(name, argv, env, cwd):
    p, url = started(argv, cwd, env)
    host, port = url.split("//")[1].split("/")[0].rsplit(":", 1); port = int(port); token = url.split("t=")[1]
    c = Client("http://127.0.0.1:%d/?t=%s" % (port, token))
    elsewhere = any(answers(a, port) for a in others())
    # (On a machine with no other address to try, this cannot be told: said to be as expected.)
    print("%s: the address said is at %s | 127.0.0.1 answers: %s | another address answers: %s | without the token: %d | with it: %d"
          % (name, host, answers("127.0.0.1", port), elsewhere, c.get("/")[0], c.get("/?t=" + token)[0]))
    p.terminate()
    try: p.wait(timeout=10)
    except subprocess.TimeoutExpired: p.kill()
    warned = p.stderr.read()
    print("  warned:", "nothing is encrypted" in warned)

d = tempfile.mkdtemp()
open(d + "/hello.scm", "w").write("(display 1)\n")
report("the console, as it is", ["heist-web", "s7st", "hello.scm"], {}, d)
report("the console, --listen 0.0.0.0", ["heist-web", "--listen", "0.0.0.0", "s7st", "hello.scm"], {"HEIST_HOST": "this-machine"}, d)
report("a launcher's --web, HEIST_LISTEN=0.0.0.0", ["s7st", "--web", "hello.scm"], {"HEIST_LISTEN": "0.0.0.0", "HEIST_HOST": "this-machine"}, d)
report("heist-run --web --listen 0.0.0.0", ["heist-run", "--web", "--listen", "0.0.0.0", "hello.scm"], {"HEIST_HOST": "this-machine"}, d)
report("the editor, as it is", ["heist-edit", "--web", "hello.scm"], {}, d)
report("the editor, --listen 0.0.0.0", ["heist-edit", "--web", "--listen", "0.0.0.0", "hello.scm"], {"HEIST_HOST": "this-machine"}, d)
