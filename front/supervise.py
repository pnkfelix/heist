#!/usr/bin/env python3
"""supervise.py COMMAND ARG...: COMMAND run, and ended cleanly with all it started.

bin/heist-web runs the console's server under this. An FX-26 program cannot
catch a signal, and what it starts (the relay, the command the page runs)
is in process groups of its own, which a terminal's Ctrl-C does not reach:
so Ctrl-C alone would end the server and leave the command running. Here
the server is started in a session of its own, so that Ctrl-C (SIGINT),
SIGTERM and SIGHUP come to this process only; it then finds everything the
server started (its descendants, looked up before anything is ended), asks
each to end (SIGTERM), waits up to two seconds, and ends what is left
(SIGKILL). Its exit status is the command's, or 130 after Ctrl-C.
"""
import os, signal, subprocess, sys, time

def descendants(root):
    """Every process under `root`, by `ps` (which Linux and macOS both have)."""
    out = subprocess.run(["ps", "-A", "-o", "pid=,ppid="], capture_output=True, text=True).stdout
    children = {}
    for line in out.split("\n"):
        parts = line.split()
        if len(parts) == 2:
            children.setdefault(int(parts[1]), []).append(int(parts[0]))
    found, todo = [], [root]
    while todo:
        for c in children.get(todo.pop(), []):
            found.append(c); todo.append(c)
    return found

def alive(pid):
    try:
        os.kill(pid, 0)
        return True
    except OSError:
        return False

def main():
    if len(sys.argv) < 2:
        sys.stderr.write("usage: supervise.py COMMAND ARG...\n"); return 2
    child = subprocess.Popen(sys.argv[1:], start_new_session=True)
    asked = []
    def end(signum, frame):
        asked.append(signum)
    for s in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
        signal.signal(s, end)
    while child.poll() is None and not asked:
        try:
            child.wait(timeout=0.2)
        except subprocess.TimeoutExpired:
            pass
    if child.poll() is not None and not asked:
        return child.returncode if child.returncode >= 0 else 128 - child.returncode
    everyone = [child.pid] + descendants(child.pid)
    for pid in everyone:
        try: os.kill(pid, signal.SIGTERM)
        except OSError: pass
    limit = time.time() + 2.0
    while time.time() < limit and (child.poll() is None or any(alive(p) for p in everyone[1:])):
        time.sleep(0.05)
    for pid in everyone:
        if pid == child.pid and child.poll() is not None: continue
        if alive(pid):
            try: os.kill(pid, signal.SIGKILL)
            except OSError: pass
    try: child.wait(timeout=1)
    except subprocess.TimeoutExpired: pass
    return 130 if asked[0] == signal.SIGINT else 143

sys.exit(main())
