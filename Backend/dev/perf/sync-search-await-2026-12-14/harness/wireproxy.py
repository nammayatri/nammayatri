"""TCP proxy in front of local Postgres and Redis: logs every SQL statement / Redis command with a timestamp, and
delays each client->server chunk by the number of ms in DELAY_FILE (re-read every 0.5 s), i.e. one extra round trip
of network distance per request, like prod-sim/latency_proxy.py.

Usage: python3 -I wireproxy.py LOG_JSONL DELAY_FILE SPEC...
  SPEC = LISTEN:TARGET:pg | LISTEN:TARGET:redis | LISTEN:TARGET:cluster
"cluster" rewrites node ports in CLUSTER/MOVED replies to the matching LISTEN ports so the client stays on the proxy.
Each log line: {"t": epoch_s, "port": LISTEN, "c": conn_no, "kind": "sql"|"redis", "op": ..., "q": text}.
"""
import asyncio, json, struct, sys, time

LOG = open(sys.argv[1], "a", buffering=1)
DELAY_FILE = sys.argv[2]
DELAY = [0.0]
conn_no = [0]


def log(port, c, kind, op, q):
    LOG.write(json.dumps({"t": round(time.time(), 6), "port": port, "c": c, "kind": kind, "op": op, "q": q[:400]}) + "\n")


class PgParser:
    """Frontend stream: untyped startup/SSL messages first, then typed messages."""
    def __init__(self, port, c):
        self.buf, self.started, self.port, self.c = b"", False, port, c

    def feed(self, data):
        self.buf += data
        while True:
            if not self.started:
                if len(self.buf) < 8: return
                n, code = struct.unpack("!ii", self.buf[:8])
                if len(self.buf) < n: return
                self.buf = self.buf[n:]
                if code == 196608: self.started = True  # StartupMessage (SSL/GSS requests keep us in this state)
                continue
            if len(self.buf) < 5: return
            t = self.buf[:1]; n = struct.unpack("!i", self.buf[1:5])[0]
            if len(self.buf) < 1 + n: return
            body, self.buf = self.buf[5:1 + n], self.buf[1 + n:]
            if t == b"Q":
                log(self.port, self.c, "sql", "Q", body.rstrip(b"\0").decode("utf8", "replace"))
            elif t == b"P":
                parts = body.split(b"\0")
                log(self.port, self.c, "sql", "P", parts[1].decode("utf8", "replace") if len(parts) > 1 else "")


class RespParser:
    """Client RESP stream: arrays of bulk strings."""
    def __init__(self, port, c):
        self.buf, self.port, self.c = b"", port, c

    def feed(self, data):
        self.buf += data
        while self.buf:
            r = self._one(self.buf)
            if r is None: return
            args, used = r
            self.buf = self.buf[used:]
            if args:
                cmd = args[0].decode("latin1").upper()
                log(self.port, self.c, "redis", cmd, " ".join(a.decode("utf8", "replace")[:160] for a in args[1:4]))

    @staticmethod
    def _one(b):
        if b[:1] != b"*":
            i = b.find(b"\r\n")  # inline command
            return None if i < 0 else ([b.split(b"\r\n")[0]], i + 2)
        i = b.find(b"\r\n")
        if i < 0: return None
        n, pos, args = int(b[1:i]), i + 2, []
        for _ in range(n):
            j = b.find(b"\r\n", pos)
            if j < 0 or b[pos:pos + 1] != b"$": return None
            ln = int(b[pos + 1:j]); s = j + 2
            if len(b) < s + ln + 2: return None
            args.append(b[s:s + ln]); pos = s + ln + 2
        return args, pos


async def delayed_upstream(reader, writer, parser):
    loop = asyncio.get_running_loop()
    q = asyncio.Queue()

    async def receive():
        while data := await reader.read(65536):
            parser.feed(data)
            q.put_nowait((loop.time() + DELAY[0] / 1000.0, data))
        q.put_nowait(None)

    async def send():
        while item := await q.get():
            due, data = item
            if (w := due - loop.time()) > 0: await asyncio.sleep(w)
            writer.write(data); await writer.drain()
    await asyncio.gather(receive(), send())


async def downstream(reader, writer, rewrites):
    while data := await reader.read(65536):
        for old, new in rewrites: data = data.replace(old, new)
        writer.write(data); await writer.drain()


async def serve(listen, target, kind, rewrites):
    async def handle(cr, cw):
        conn_no[0] += 1
        c = conn_no[0]
        sr, sw = await asyncio.open_connection("127.0.0.1", target)
        parser = PgParser(listen, c) if kind == "pg" else RespParser(listen, c)
        tasks = [asyncio.create_task(delayed_upstream(cr, sw, parser)), asyncio.create_task(downstream(sr, cw, rewrites if kind == "cluster" else []))]
        await asyncio.wait(tasks, return_when=asyncio.FIRST_COMPLETED)
        for t in tasks: t.cancel()
        sw.close(); cw.close()
    server = await asyncio.start_server(handle, ["127.0.0.1", "::1"], listen)
    async with server: await server.serve_forever()


async def watch_delay():
    while True:
        try: DELAY[0] = float(open(DELAY_FILE).read().strip() or 0)
        except (OSError, ValueError): pass
        await asyncio.sleep(0.5)


async def main():
    specs = [s.split(":") for s in sys.argv[3:]]
    pairs = [(int(l), int(t)) for l, t, k in specs if k == "cluster"]
    rewrites = [(f":{t}\r\n".encode(), f":{l}\r\n".encode()) for l, t in pairs] + [(f":{t} ".encode(), f":{l} ".encode()) for l, t in pairs] + \
               [(f":{t}@".encode(), f":{l}@".encode()) for l, t in pairs]
    # CLUSTER SLOTS replies carry ports as RESP integers (":30001\r\n"); MOVED replies as "127.0.0.1:30001"
    await asyncio.gather(watch_delay(), *(serve(int(l), int(t), k, rewrites) for l, t, k in specs))

asyncio.run(main())
