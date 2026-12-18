# rpclog replay bench

Re-runs a real editor session against a fresh csharp-ls build and measures what the user
waited for. Where the [scenario harness](../README.md#scenario-harness) types scripted text,
this replays what an editor actually sent: keystrokes, cancels, and the diagnostics polls
running alongside them. That makes it the bench for interactive latency under background
work.

Needs Python 3 only; runs anywhere the server does.

## Recording a session

Start the server with `--rpclog <file>` from the editor (for VS Code, set the server path to a
wrapper script that adds the flag) and work as usual. Each message is logged with its time:

```
08:20:22.972 +0ms READ  {"jsonrpc":"2.0","id":333,"method":"textDocument/completion",...}
```

The log holds the code you typed and file paths, so keep logs of private code out of this
repository. Copy the log before replaying it: a live server keeps appending to it.

## Running

```sh
perf/build-snapshot.sh baseline $P/builds
python3 perf/replay/replay-rpclog.py $P/session.log \
  --server $P/builds/baseline/CSharpLanguageServer \
  --out $P/runs/baseline --from 08:20:15.000 --to 08:21:45.000
```

The workspace in the recorded `initialize` must exist on this machine, restored.

- The client's messages are re-sent with their original relative timing. The bench answers
  server requests itself: `workspace/configuration` with the recorded reply, others with null.
- `previousResultIds` and `previousResultId` are rewritten with the resultIds this server
  returned, as the client would send them. Replaying the recorded ones would make every poll
  a full sweep.
- The replay waits at the point where the recorded session finished loading the solution
  until the new server has loaded it too.
- With `--from`, notifications before it are fast-forwarded to rebuild document state, one full
  `workspace/diagnostic` sweep warms the server up (`--no-warmup` skips it), and only the
  window from `--from` to `--to` is replayed and measured. Without the warm-up, the first
  requests in the window pay for building compilations cold.
- `--drop <method>` leaves a client method out of the window, e.g.
  `--drop workspace/diagnostic` to measure the latency floor without background sweeps.

## Output

Per method: count, answered without error, and p50/p90/p99/max latency in ms, from request
sent to response read. Then the **read delay** in the window: for every message, the time
from the bench sending it to the server taking it off its input (the rpc log stamps a READ
then), with the number that waited more than 250 ms. A server busy elsewhere shows here;
a slow handler shows in its method's latency instead. (Gaps in the server's own log are no
measure: the recorded timestamps keep the bursts in which the recorded server read its
input, and the replay sends them as bursts again. The server logs whole milliseconds, so the
median can read slightly below zero.)

`--out` gets the new server's `server-rpc.log` and `server-stderr.log`, and `requests.json`
(method, latency, error, id per request) for further analysis.

## Comparing builds

Run each build on the same slice, a few times each, alternating builds: one run takes the
load time, the warm-up sweep and the window. Run the baseline twice first to see how much
the numbers move by chance on the machine.
