#!/usr/bin/env python3
"""csharp-ls performance harness.

  run      Run scenarios against one or more server builds (A/B interleaved) and
           write every run's measurements to a JSON file.
  compare  Compare two builds from a results file: medians, change, confidence
           interval, Mann-Whitney p-value, and whether the responses matched.
  profile  Run one scenario in a loop while `perfectionist attach` captures a
           trace, then write perfectionist's analyses next to the trace.

See perf/README.md.
"""

from __future__ import annotations

import argparse
import itertools
import json
import os
import random
import statistics
import subprocess
import sys
import threading
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from lsp_client import LspClient, path_to_uri  # noqa: E402
from scenarios import SCENARIOS, Recorder, Session  # noqa: E402

CLK_TCK = os.sysconf("SC_CLK_TCK")
PAGE = os.sysconf("SC_PAGE_SIZE")


# ---------------------------------------------------------------------------
# /proc sampling
# ---------------------------------------------------------------------------


def _proc_table() -> dict[int, tuple[int, float]]:
    """pid -> (ppid, cpu seconds) for every process."""
    table = {}
    for entry in os.listdir("/proc"):
        if not entry.isdigit():
            continue
        try:
            with open(f"/proc/{entry}/stat") as f:
                raw = f.read()
        except OSError:
            continue
        rest = raw[raw.rindex(")") + 2 :].split()
        table[int(entry)] = (int(rest[1]), (int(rest[11]) + int(rest[12])) / CLK_TCK)
    return table


def tree_cpu(root: int) -> tuple[float, float]:
    """(cpu seconds of root, cpu seconds of root and all its descendants)."""
    table = _proc_table()
    children: dict[int, list[int]] = {}
    for pid, (ppid, _) in table.items():
        children.setdefault(ppid, []).append(pid)
    total, stack = 0.0, [root]
    while stack:
        pid = stack.pop()
        if pid in table:
            total += table[pid][1]
        stack.extend(children.get(pid, []))
    return table.get(root, (0, 0.0))[1], total


def mem_mb(pid: int) -> dict[str, float]:
    out = {}
    try:
        with open(f"/proc/{pid}/status") as f:
            for line in f:
                key, _, value = line.partition(":")
                if key in ("VmHWM", "VmRSS"):
                    out[key] = int(value.split()[0]) / 1024.0
    except OSError:
        pass
    return {"peak_rss_mb": out.get("VmHWM", 0.0), "rss_mb": out.get("VmRSS", 0.0)}


# ---------------------------------------------------------------------------
# Server session
# ---------------------------------------------------------------------------


def server_command(server: str, solution: str) -> list[str]:
    p = Path(server).resolve()
    if p.is_dir():
        p = p / "CSharpLanguageServer"
    if p.suffix == ".dll":
        return ["dotnet", str(p), "-s", solution, "-l", "warning"]
    return [str(p), "-s", solution, "-l", "warning"]


def client_capabilities() -> dict:
    return {
        "workspace": {
            "configuration": True,
            "workspaceFolders": True,
            "diagnostics": {"refreshSupport": False},
            "symbol": {},
            "semanticTokens": {"refreshSupport": False},
            "inlayHint": {"refreshSupport": False},
        },
        "textDocument": {
            "synchronization": {"didSave": True},
            "completion": {
                "completionItem": {
                    "snippetSupport": True,
                    "documentationFormat": ["markdown", "plaintext"],
                    "resolveSupport": {"properties": ["documentation", "detail", "additionalTextEdits"]},
                    "labelDetailsSupport": True,
                },
                "contextSupport": True,
            },
            "hover": {"contentFormat": ["markdown", "plaintext"]},
            "signatureHelp": {"signatureInformation": {"documentationFormat": ["markdown", "plaintext"]}},
            "documentSymbol": {"hierarchicalDocumentSymbolSupport": True},
            "semanticTokens": {
                "requests": {"full": {"delta": False}, "range": True},
                "tokenTypes": [],
                "tokenModifiers": [],
                "formats": ["relative"],
            },
            "inlayHint": {},
            "codeLens": {},
            "foldingRange": {},
            "diagnostic": {"relatedDocumentSupport": False},
            "publishDiagnostics": {},
        },
        "window": {"workDoneProgress": True},
    }


def start_session(server: str, workload: dict, analyzers: bool, log_path: Path) -> tuple[Session, dict]:
    root = Path(workload["root"])
    settings = {
        "csharp": {
            "analyzersEnabled": analyzers,
            "debug": {"holdWorkspaceDiagnosticPolls": False},
        }
    }
    env = {
        "MSBUILDDISABLENODEREUSE": "1",
        "DOTNET_CLI_TELEMETRY_OPTOUT": "1",
        "DOTNET_NOLOGO": "1",
    }
    t0 = time.perf_counter()
    client = LspClient(server_command(server, workload["solution"]), str(root), settings, str(log_path), env)
    _, init_ms = client.request(
        "initialize",
        {
            "processId": os.getpid(),
            "rootUri": path_to_uri(root),
            "capabilities": client_capabilities(),
            "initializationOptions": settings,
            "workspaceFolders": [{"uri": path_to_uri(root), "name": root.name}],
        },
        timeout=120,
    )
    initialized_at = time.perf_counter()
    client.notify("initialized", {})
    session = Session(client, root, workload, Recorder())
    # csharp-ls loads the solution lazily, on the first request that needs it: do what an
    # editor does on start-up, open a file and pull its diagnostics.
    doc = session.open(workload["typing"]["file"])
    session.client.request("textDocument/diagnostic", {"textDocument": {"uri": doc.uri}}, timeout=900)
    first_diag_at = time.perf_counter()
    loaded_at = client.wait_progress_end("Loading", initialized_at, timeout=5)
    setup = {
        "spawn_to_initialized_ms": round((initialized_at - t0) * 1000, 1),
        "initialize_ms": round(init_ms, 1),
        "solution_load_ms": round((loaded_at - initialized_at) * 1000, 1) if loaded_at else None,
        "first_diagnostic_ms": round((first_diag_at - initialized_at) * 1000, 1),
    }
    return session, setup


# ---------------------------------------------------------------------------
# run
# ---------------------------------------------------------------------------


def run_once(server_name: str, server: str, scenario_name: str, workload: dict, rep: int, logs: Path) -> dict:
    scenario = SCENARIOS[scenario_name]
    log_path = logs / f"{scenario_name}-{server_name}-{rep}.stderr.log"
    session, setup = start_session(server, workload, scenario.analyzers, log_path)
    client = session.client
    try:
        t = time.perf_counter()
        scenario.setup(session)
        setup["scenario_setup_ms"] = round((time.perf_counter() - t) * 1000, 1)
        setup_ops = {k: v for k, v in session.rec.ops.items()}
        session.rec = Recorder()
        cpu_server0, cpu_tree0 = tree_cpu(client.pid)
        t = time.perf_counter()
        for i in range(scenario.iterations):
            session.rec.prefix = "first:" if i == 0 and scenario.iterations > 1 else ""
            scenario.measure(session)
        wall_ms = (time.perf_counter() - t) * 1000
        cpu_server1, cpu_tree1 = tree_cpu(client.pid)
        mem = mem_mb(client.pid)
        _, setup_cpu_tree = tree_cpu(client.pid)
        return {
            "scenario": scenario_name,
            "server": server_name,
            "rep": rep,
            "setup": setup,
            "setup_ops": setup_ops,
            "measured_wall_ms": round(wall_ms, 1),
            "measured_cpu_ms": round((cpu_tree1 - cpu_tree0) * 1000, 1),
            "measured_cpu_server_ms": round((cpu_server1 - cpu_server0) * 1000, 1),
            "total_cpu_tree_ms": round(setup_cpu_tree * 1000, 1),
            **mem,
            "ops": session.rec.ops,
            "errors": session.rec.errors,
            "slow": session.rec.slow,
            "digests": session.rec.digests(),
            "server_requests": dict(client.server_requests),
            "exit_code": client.proc.poll(),
        }
    finally:
        client.shutdown()


def cmd_run(args: argparse.Namespace) -> None:
    workload = json.loads(Path(args.workload).read_text())
    servers = [tuple(s.split("=", 1)) for s in args.server]
    scenarios = args.scenarios.split(",") if args.scenarios else list(SCENARIOS)
    for sc in scenarios:
        if sc not in SCENARIOS:
            sys.exit(f"unknown scenario {sc}; known: {', '.join(SCENARIOS)}")
    out = Path(args.out)
    logs = out.with_suffix("").with_name(out.stem + "-logs")
    logs.mkdir(parents=True, exist_ok=True)
    results = json.loads(out.read_text()) if out.exists() and args.append else {"runs": []}
    results["workload"] = workload.get("name")
    results["servers"] = dict(servers)
    for rep in range(args.reps):
        for sc in scenarios:
            # ABBA ordering so slow drift (thermal, page cache) hits both builds alike
            order = servers if rep % 2 == 0 else list(reversed(servers))
            for name, path in order:
                t = time.perf_counter()
                try:
                    run = run_once(name, path, sc, workload, rep, logs)
                except Exception as exc:  # keep going; record the failure
                    run = {"scenario": sc, "server": name, "rep": rep, "failed": repr(exc)}
                results["runs"].append(run)
                out.write_text(json.dumps(results, indent=1))
                status = run.get("failed") or (
                    f"wall {run['measured_wall_ms']:.0f} ms, cpu {run['measured_cpu_ms']:.0f} ms, "
                    f"load {run['setup'].get('solution_load_ms')} ms, errors {sum(run['errors'].values())}"
                )
                print(f"[rep {rep}] {sc:32s} {name:10s} {time.perf_counter() - t:6.1f}s  {status}", flush=True)


# ---------------------------------------------------------------------------
# compare
# ---------------------------------------------------------------------------


def mann_whitney_p(a: list[float], b: list[float]) -> float:
    """Two-sided Mann-Whitney U p-value; exact by enumeration for small samples."""
    n1, n2 = len(a), len(b)
    if n1 == 0 or n2 == 0:
        return 1.0

    def u_stat(x: list[float], y: list[float]) -> float:
        return sum(1.0 if xi > yi else 0.5 if xi == yi else 0.0 for xi in x for yi in y)

    u = u_stat(a, b)
    mean_u = n1 * n2 / 2
    pooled = a + b
    if n1 + n2 <= 16:
        count = extreme = 0
        for idx in itertools.combinations(range(n1 + n2), n1):
            chosen = set(idx)
            x = [pooled[i] for i in idx]
            y = [pooled[i] for i in range(n1 + n2) if i not in chosen]
            count += 1
            if abs(u_stat(x, y) - mean_u) >= abs(u - mean_u) - 1e-9:
                extreme += 1
        return extreme / count
    sd = (n1 * n2 * (n1 + n2 + 1) / 12) ** 0.5
    z = (abs(u - mean_u) - 0.5) / sd
    return 2 * (1 - 0.5 * (1 + __import__("math").erf(z / 2**0.5)))


def bootstrap_ratio_ci(a: list[float], b: list[float], n: int = 4000) -> tuple[float, float]:
    rng = random.Random(1234)
    ratios = []
    for _ in range(n):
        ma = statistics.median(rng.choices(a, k=len(a)))
        mb = statistics.median(rng.choices(b, k=len(b)))
        if ma > 0:
            ratios.append(mb / ma)
    ratios.sort()
    if not ratios:
        return (float("nan"), float("nan"))
    return ratios[int(0.025 * len(ratios))], ratios[int(0.975 * len(ratios)) - 1]


def p95(values: list[float]) -> float:
    s = sorted(values)
    return s[min(len(s) - 1, int(round(0.95 * (len(s) - 1))))]


def run_metrics(run: dict) -> dict[str, float]:
    """Flatten one run into named metrics (lower is better for all of them)."""
    m: dict[str, float] = {
        "measured wall ms": run["measured_wall_ms"],
        "measured cpu ms (process tree)": run["measured_cpu_ms"],
        "peak rss mb": run["peak_rss_mb"],
    }
    for key in ("solution_load_ms", "first_diagnostic_ms"):
        if run["setup"].get(key) is not None:
            m[f"setup: {key}"] = run["setup"][key]
    for op, values in run.get("setup_ops", {}).items():
        m[f"setup: {op} ms"] = statistics.median(values)
    for op, values in run["ops"].items():
        if op.endswith(":reports"):
            continue
        m[f"{op} p50"] = statistics.median(values)
        if len(values) >= 5:
            m[f"{op} p95"] = p95(values)
    return m


def cmd_compare(args: argparse.Namespace) -> None:
    results = json.loads(Path(args.results).read_text())
    runs = [r for r in results["runs"] if "failed" not in r]
    failed = [r for r in results["runs"] if "failed" in r]
    base, cand = args.base, args.cand
    lines = [f"# {base} vs {cand}", ""]
    if failed:
        lines.append(f"**{len(failed)} failed runs:** " + "; ".join(f"{r['scenario']}/{r['server']}#{r['rep']}: {r['failed']}" for r in failed))
        lines.append("")
    verdicts = {"faster": 0, "slower": 0}
    for sc in dict.fromkeys(r["scenario"] for r in runs):
        a_runs = [r for r in runs if r["scenario"] == sc and r["server"] == base]
        b_runs = [r for r in runs if r["scenario"] == sc and r["server"] == cand]
        if not a_runs or not b_runs:
            continue
        lines += [f"## {sc}  (n={len(a_runs)} vs {len(b_runs)})", ""]
        a_dig = {json.dumps(r["digests"], sort_keys=True) for r in a_runs}
        b_dig = {json.dumps(r["digests"], sort_keys=True) for r in b_runs}
        if a_dig != b_dig:
            ops = sorted(
                {op for r in a_runs + b_runs for op in r["digests"]
                 if len({x["digests"].get(op) for x in a_runs + b_runs}) > 1}
            )
            same_within = len(a_dig) == 1 and len(b_dig) == 1
            lines.append(
                f"**Responses differ** ({'deterministic within each build' if same_within else 'also vary between runs of one build'}): {', '.join(ops)}"
            )
            lines.append("")
        errs_a = sum(sum(r["errors"].values()) for r in a_runs)
        errs_b = sum(sum(r["errors"].values()) for r in b_runs)
        if errs_a or errs_b:
            lines += [f"Errors: {base} {errs_a}, {cand} {errs_b}", ""]
        lines += [
            f"| metric | {base} median | {cand} median | change | 95% CI of ratio | p | verdict |",
            "|---|---:|---:|---:|---|---:|---|",
        ]
        a_metrics = [run_metrics(r) for r in a_runs]
        b_metrics = [run_metrics(r) for r in b_runs]
        names = list(dict.fromkeys(k for m in a_metrics for k in m))
        for name in names:
            a = [m[name] for m in a_metrics if name in m]
            b = [m[name] for m in b_metrics if name in m]
            if not a or not b:
                continue
            ma, mb = statistics.median(a), statistics.median(b)
            change = (mb / ma - 1) * 100 if ma else float("nan")
            lo, hi = bootstrap_ratio_ci(a, b)
            p = mann_whitney_p(a, b)
            verdict = ""
            if p < args.alpha and abs(change) >= args.min_change:
                verdict = "faster" if mb < ma else "slower"
                if "rss" in name:
                    verdict = "less memory" if mb < ma else "more memory"
                verdicts["faster" if mb < ma else "slower"] += 1
            lines.append(
                f"| {name} | {ma:,.1f} | {mb:,.1f} | {change:+.1f}% | {lo:.2f}-{hi:.2f} | {p:.3f} | {verdict} |"
            )
        lines.append("")
    lines.insert(2, f"Significant (p < {args.alpha}, |change| >= {args.min_change}%): {verdicts['faster']} better, {verdicts['slower']} worse.\n")
    text = "\n".join(lines)
    print(text)
    if args.out:
        Path(args.out).write_text(text)


# ---------------------------------------------------------------------------
# profile
# ---------------------------------------------------------------------------

ANALYSES = {
    "hotspots": ["hotspots", "--limit", "60", "--no-user-code-only"],
    "hotspots-user": ["hotspots", "--limit", "60", "--source-namespace", "CSharpLanguageServer"],
    "allocations": ["allocations", "--limit", "60", "--no-user-code-only"],
    "allocations-by-stack": ["allocations", "--limit", "60", "--by", "stack", "--no-user-code-only"],
    "gc": ["gc", "--limit", "100"],
    "contention": ["contention", "--limit", "40", "--no-user-code-only"],
    "exceptions": ["exceptions", "--limit", "40"],
    "blocking": ["blocking", "--limit", "40", "--no-user-code-only"],
    "async": ["async", "--limit", "40", "--no-user-code-only"],
    "report": ["report"],
}


def cmd_profile(args: argparse.Namespace) -> None:
    workload = json.loads(Path(args.workload).read_text())
    scenario = SCENARIOS[args.scenario]
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)
    trace = out / "trace.nettrace"
    session, setup = (None, None)
    if args.scenario == "load":
        # capture from process start: attach as soon as the server answers initialize
        session_box: dict = {}

        def start():
            session_box["v"] = start_session(args.server, workload, scenario.analyzers, out / "server.stderr.log")

        th = threading.Thread(target=start)
        th.start()
        procs: list[int] = []
        while not procs and th.is_alive():
            time.sleep(0.05)
            procs = _children(os.getpid())
        pid = procs[0] if procs else None
        attach = subprocess.Popen(["perfectionist", "attach", str(pid), "-d", f"{args.duration}s", "-o", str(trace)])
        th.join()
        session, setup = session_box["v"]
        scenario.setup(session)
        attach.wait()
    else:
        session, setup = start_session(args.server, workload, scenario.analyzers, out / "server.stderr.log")
        scenario.setup(session)
        print(f"setup done: {setup}; attaching for {args.duration}s", flush=True)
        attach = subprocess.Popen(
            ["perfectionist", "attach", str(session.client.pid), "-d", f"{args.duration}s", "-o", str(trace)]
        )
        time.sleep(2.0)  # let the EventPipe session start before driving load
        rounds = 0
        while attach.poll() is None:
            session.rec.prefix = ""
            scenario.measure(session)
            rounds += 1
        print(f"scenario rounds captured: {rounds}", flush=True)
    (out / "latencies.json").write_text(
        json.dumps({"setup": setup, "ops": session.rec.ops, "errors": session.rec.errors, "slow": session.rec.slow}, indent=1)
    )
    session.client.shutdown()
    if attach.returncode != 0 or not trace.exists():
        sys.exit(f"perfectionist attach failed ({attach.returncode})")
    analyze(out)


def analyze(out: Path) -> None:
    trace = out / "trace.nettrace"
    for name, argv in ANALYSES.items():
        for fmt in ("json", "md"):
            res = subprocess.run(["perfectionist", *argv, str(trace), "--format", fmt], capture_output=True, text=True)
            if res.returncode != 0:
                print(f"perfectionist {name} failed ({res.returncode}): {res.stderr.strip().splitlines()[:2]}", flush=True)
            (out / f"{name}.{fmt}").write_text(res.stdout if res.returncode == 0 else res.stdout + res.stderr)
    print(f"trace and analyses in {out}")


def cmd_analyze(args: argparse.Namespace) -> None:
    analyze(Path(args.dir))


def _children(pid: int) -> list[int]:
    return [p for p, (pp, _) in _proc_table().items() if pp == pid]


# ---------------------------------------------------------------------------


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)

    r = sub.add_parser("run", help="measure scenarios against server builds")
    r.add_argument("--workload", required=True)
    r.add_argument("--server", action="append", required=True, help="NAME=PATH to the server build output dir or binary")
    r.add_argument("--scenarios", help=f"comma-separated; default all: {','.join(SCENARIOS)}")
    r.add_argument("--reps", type=int, default=5)
    r.add_argument("--out", required=True)
    r.add_argument("--append", action="store_true", help="add runs to an existing results file")
    r.set_defaults(func=cmd_run)

    c = sub.add_parser("compare", help="compare two builds in a results file")
    c.add_argument("results")
    c.add_argument("--base", required=True)
    c.add_argument("--cand", required=True)
    c.add_argument("--alpha", type=float, default=0.05)
    c.add_argument("--min-change", type=float, default=3.0, help="ignore changes smaller than this percentage")
    c.add_argument("--out")
    c.set_defaults(func=cmd_compare)

    p = sub.add_parser("profile", help="capture a perfectionist trace of one scenario")
    p.add_argument("--workload", required=True)
    p.add_argument("--server", required=True)
    p.add_argument("--scenario", required=True, choices=list(SCENARIOS))
    p.add_argument("--duration", type=int, default=30)
    p.add_argument("--out", required=True)
    p.set_defaults(func=cmd_profile)

    a = sub.add_parser("analyze", help="rerun perfectionist's analyses on a profile directory's trace")
    a.add_argument("dir")
    a.set_defaults(func=cmd_analyze)

    args = ap.parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
