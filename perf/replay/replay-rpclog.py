#!/usr/bin/env python3
"""Replay the client side of a csharp-ls `--rpclog` session against a fresh server.

The client's messages (READ lines) are re-sent with their original relative timing, so an
editor session, with its keystrokes, cancels and concurrent diagnostics polls, can be
re-run against another build. See perf/README.md.

- Client replies to server requests are not replayed: the bench answers server requests
  itself, `workspace/configuration` with the recorded reply, anything else with null.
- `previousResultIds` / `previousResultId` are rewritten with the resultIds this server
  returned, as the real client would send them.
- The replay waits at the point the recorded session finished loading the solution until
  the new server has loaded it too.
- With --from, notifications before it are fast-forwarded to rebuild document state, one
  full `workspace/diagnostic` sweep warms the server up, and only requests from --from
  to --to are replayed and measured.
"""
import argparse, json, os, re, subprocess, threading, time
from datetime import datetime, timezone

ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
ap.add_argument("log", help="a csharp-ls --rpclog file")
ap.add_argument("--server", required=True, help="path to the CSharpLanguageServer executable")
ap.add_argument("--out", required=True, help="directory for the server's logs and requests.json")
ap.add_argument("--from", dest="t_from", help="window start, HH:MM:SS.fff as in the log")
ap.add_argument("--to", dest="t_to", help="window end, HH:MM:SS.fff as in the log")
ap.add_argument("--drop", action="append", default=[], help="a client method not to replay in the window")
ap.add_argument("--no-warmup", action="store_true", help="skip the warm-up workspace/diagnostic sweep")
ap.add_argument("--server-arg", action="append", default=[], help="extra server argument")
args = ap.parse_args()

hdr = re.compile(r"(\d\d):(\d\d):(\d\d\.\d+) \+\d+ms (READ|WRITE) +")
def secs(h, m, s): return int(h) * 3600 + int(m) * 60 + float(s)
def parse_t(t): h, m, s = t.split(":"); return secs(h, m, s)

# --- read the recorded session -------------------------------------------------------
data = open(args.log, encoding="utf-8", errors="replace").read()
heads = list(hdr.finditer(data))
client, load_end_t, config_req_id, config_result = [], None, None, None
for k, m in enumerate(heads):
    body = data[m.end(): heads[k + 1].start() if k + 1 < len(heads) else len(data)].strip()
    try:
        msg = json.loads(body)
    except ValueError:
        continue
    t = secs(m[1], m[2], m[3])
    if m[4] == "READ":
        if "method" in msg:
            client.append((t, msg))
        elif config_req_id is not None and msg.get("id") == config_req_id and config_result is None:
            config_result = msg.get("result")
    elif msg.get("method") == "workspace/configuration" and config_req_id is None:
        config_req_id = msg.get("id")
    elif load_end_t is None and msg.get("method") == "$/progress":
        v = msg["params"].get("value") or {}
        if v.get("kind") == "end" and (v.get("message") or "").startswith("Loaded"):
            load_end_t = t

t_from = parse_t(args.t_from) if args.t_from else None
t_to = parse_t(args.t_to) if args.t_to else None
os.makedirs(args.out, exist_ok=True)
server_log = os.path.join(args.out, "server-rpc.log")

# --- the server and its reader -------------------------------------------------------
proc = subprocess.Popen(
    [args.server, "--rpclog", server_log] + args.server_arg,
    stdin=subprocess.PIPE, stdout=subprocess.PIPE,
    stderr=open(os.path.join(args.out, "server-stderr.log"), "wb"))
wlock = threading.Lock()
sent, done = {}, {}          # id -> (t_sent, method) / (t_done, error?)
result_ids = {}              # uri -> resultId, as this server reported them
wsdiag_ids, docdiag_uri = set(), {}
loaded, init_done = threading.Event(), threading.Event()

sent_at = []                 # wall-clock time of every message sent, in order

def send(msg):
    b = json.dumps(msg).encode()
    with wlock:
        sent_at.append(time.time())
        proc.stdin.write(b"Content-Length: %d\r\n\r\n" % len(b) + b)
        proc.stdin.flush()

def note_reports(items):
    for it in items or []:
        if it.get("resultId"): result_ids[it["uri"]] = it["resultId"]

def reader():
    f = proc.stdout
    while True:
        line, n = f.readline(), None
        if not line: return
        while line not in (b"\r\n", b""):
            if line.lower().startswith(b"content-length:"): n = int(line.split(b":")[1])
            line = f.readline()
        msg = json.loads(f.read(n))
        now = time.monotonic()
        if "method" in msg and "id" in msg:              # server -> client request
            result = config_result if msg["method"] == "workspace/configuration" else None
            send({"jsonrpc": "2.0", "id": msg["id"], "result": result})
        elif msg.get("method") == "$/progress":
            v = msg["params"].get("value") or {}
            if v.get("kind") == "end" and (v.get("message") or "").startswith("Loaded"): loaded.set()
            if "items" in v: note_reports(v["items"])
        elif "id" in msg:                                # response
            r = msg.get("result")
            if msg["id"] in wsdiag_ids and isinstance(r, dict): note_reports(r.get("items"))
            if msg["id"] in docdiag_uri and isinstance(r, dict) and r.get("resultId"):
                result_ids[docdiag_uri[msg["id"]]] = r["resultId"]
            done[msg["id"]] = (now, "error" in msg)
            if msg["id"] == 0: init_done.set()
threading.Thread(target=reader, daemon=True).start()

def request(id_, meth, params):
    sent[id_] = (time.monotonic(), f"{meth} (warm-up)")
    send({"jsonrpc": "2.0", "id": id_, "method": meth, "params": params})
    while id_ not in done: time.sleep(0.05)
    return (done[id_][0] - sent[id_][0])

# --- replay --------------------------------------------------------------------------
init = client[0][1]
init["params"]["processId"] = None                   # the recorded editor is gone
sent[0] = (time.monotonic(), "initialize")
send(init)
init_done.wait(120)

start, t0_orig, shift = time.monotonic(), client[0][0], 0.0
in_window = t_from is None
window_start_utc = None
for t, msg in client[1:]:
    is_req, meth = "id" in msg, msg["method"]
    if load_end_t and t >= load_end_t and not loaded.is_set():
        w0 = time.monotonic(); loaded.wait(600); shift += time.monotonic() - w0
        print(f"solution loaded after {time.monotonic() - start:.1f}s", flush=True)
    if t_to and t > t_to: break
    if not in_window:
        if t < t_from:
            if not is_req and (meth.startswith("textDocument/did") or meth == "initialized"):
                send(msg)
            continue
        loaded.wait(600)
        if not args.no_warmup:
            wsdiag_ids.add("warmup")
            took = request("warmup", "workspace/diagnostic", {"previousResultIds": []})
            print(f"warm-up workspace/diagnostic sweep {took:.1f}s, {len(result_ids)} uris with diagnostics", flush=True)
        time.sleep(3)
        in_window, start, t0_orig, shift = True, time.monotonic(), t, 0.0
    if window_start_utc is None: window_start_utc = datetime.now(timezone.utc)
    if meth in args.drop: continue
    d = start + (t - t0_orig) + shift - time.monotonic()
    if d > 0: time.sleep(d)
    p = msg.get("params") or {}
    if meth == "workspace/diagnostic":
        wsdiag_ids.add(msg["id"])
        p["previousResultIds"] = [{"uri": u, "value": v} for u, v in result_ids.items()]
    elif meth == "textDocument/diagnostic":
        u = p["textDocument"]["uri"]; docdiag_uri[msg["id"]] = u
        p.pop("previousResultId", None)
        if u in result_ids: p["previousResultId"] = result_ids[u]
    if is_req: sent[msg["id"]] = (time.monotonic(), meth)
    send(msg)
time.sleep(3)
proc.terminate()

# --- report --------------------------------------------------------------------------
rows = [(meth, (done[i][0] - ts) * 1000 if i in done else None, done[i][1] if i in done else None, i)
        for i, (ts, meth) in sent.items()]
json.dump(rows, open(os.path.join(args.out, "requests.json"), "w"))

def pct(xs, p): return xs[min(len(xs) - 1, int(len(xs) * p))] if xs else float("nan")
by = {}
for meth, ms, err, _ in rows: by.setdefault(meth, []).append((ms, err))
print(f"{'method':38} {'n':>4} {'ok':>4} {'p50':>7} {'p90':>7} {'p99':>7} {'max':>7}  (ms, answered-ok only)")
for meth in sorted(by, key=lambda k: -len(by[k])):
    ok = sorted(x for x, e in by[meth] if x is not None and not e)
    print(f"{meth:38} {len(by[meth]):4} {len(ok):4} {pct(ok,.5):7.0f} {pct(ok,.9):7.0f} {pct(ok,.99):7.0f} {(ok[-1] if ok else float('nan')):7.0f}")

# Read delay: how long each message waited between being sent and the server taking it
# off its input (the rpc log stamps a READ then). Messages arrive in send order on one pipe,
# so the server's READs pair up with `sent_at` one to one. A gap in the server's own log
# is no measure: the recorded timestamps keep the bursts in which the recorded server read
# its input, and the replay sends them as bursts again.
def utc_secs(t):
    d = datetime.fromtimestamp(t, timezone.utc)
    return d.hour * 3600 + d.minute * 60 + d.second + d.microsecond / 1e6

reads = [secs(m[1], m[2], m[3]) for m in hdr.finditer(open(server_log, encoding="utf-8", errors="replace").read())
         if m[4] == "READ"]
w0 = window_start_utc.timestamp() if window_start_utc else 0
delays = sorted((r - utc_secs(t)) * 1000 for t, r in zip(sent_at, reads) if t >= w0)
slow = [d for d in delays if d > 250]
print(f"read delay in the window (ms): p50 {pct(delays, .5):.1f}, p99 {pct(delays, .99):.1f}, "
      f"max {(delays[-1] if delays else float('nan')):.1f}; {len(slow)} of {len(delays)} messages waited > 250 ms")
