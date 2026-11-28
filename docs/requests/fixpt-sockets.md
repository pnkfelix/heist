# Request to Fixpt: TCP sockets a program can wait on

From Heist, 2026-11-27. Not urgent: Heist has a way round it.

**What needed it.** `front/` (docs/front.md), a web server in FX-26, so
that the editor and the other programs can be used from a browser. A
server has to listen on a port, accept connections, and read and write
them without waiting on any one.

**What Heist does instead.** A child process, `front/relay.py` (Python's
standard library), listens and carries the bytes: each chunk is a line
of hexadecimal on its standard output, and what to send a line on its
standard input. The FX-26 side uses `process-start`, `process-output`,
`process-write`, and waits with `process-news` in a `pselect`. This
works, and was measured only by use (an editor's screen, a few kilobytes
a key). Its costs:

- python3 must be on the machine;
- every byte crosses as two characters, through a string each way;
- a process more to start (about 30 ms) and to end.

**What would replace it.** On the model of the process primitives (F4),
with the same split of a kind that never waits from one that does:

- `tcp-listen : (string int) -> (sumof (listening int) (failed io-error))`:
  an address and a port (0: any), giving a listener;
- `tcp-port : (int) -> int`, the port a listener got;
- `tcp-accept : (int) -> (sumof (connection int) (none unit))`, never
  waiting;
- `tcp-read : (int) -> (sumof (data (bytesof r)) (closed unit))`, what
  has come since last asked, never waiting;
- `tcp-write : (int (bytesof r)) -> (sumof (done unit) (failed io-error))`;
- `tcp-close : (int) -> unit`;
- a wait usable as a `pselect` arm, as `process-news` is: ready when any
  listener has a connection or any connection has data.

Bytes as `bytesof`, not strings: `front/` uses strings of characters
below 256 only because that is what a process's output is.

**Also noticed:** there is no source of random bytes (the relay makes
the token with Python's `secrets`), and none of the working directory
(the editor reads `HEIST_DIR` from the environment). Both would be asked
for with sockets, since a server needs the first.
