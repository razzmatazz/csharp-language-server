"""Editor-session scenarios for the csharp-ls performance harness.

A scenario has two parts. `setup` brings a freshly loaded server to the point
the scenario starts from (files open, first diagnostics computed). `measure`
replays one round of editor traffic and leaves the server's documents as it
found them, so a round can be repeated: the harness records `iterations`
rounds, and the profiler loops rounds for as long as the trace runs.

Latencies of round 0 are recorded under `first:<op>` (first use after load,
caches cold) and later rounds under `<op>` (steady state).
"""

from __future__ import annotations

import hashlib
import json
import os
import re
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Callable

from lsp_client import LspClient, LspError, path_to_uri

KEYWORDS = set(
    """abstract as base bool break byte case catch char checked class const continue decimal default
    delegate do double else enum event explicit extern false finally fixed float for foreach goto if
    implicit in int interface internal is lock long namespace new null object operator out override
    params private protected public readonly ref return sbyte sealed short sizeof stackalloc static
    string struct switch this throw true try typeof uint ulong unchecked unsafe ushort using virtual
    void volatile while var async await get set init record required nameof when where yield value
    global partial file let select from orderby group into join equals on by ascending descending""".split()
)

IDENT = re.compile(r"\b[A-Za-z_][A-Za-z0-9_]*\b")

# PERF_DUMP_RESPONSES=<dir>: also write every canonical response, one file per op, to find
# what makes two digests differ.
DUMP_DIR = os.environ.get("PERF_DUMP_RESPONSES")

# Response fields that legitimately differ between runs or builds.
VOLATILE_KEYS = {"resultId", "data"}


def utf16_len(s: str) -> int:
    return len(s.encode("utf-16-le")) // 2


def canonical(value: Any) -> Any:
    if isinstance(value, dict):
        return {k: canonical(v) for k, v in sorted(value.items()) if k not in VOLATILE_KEYS}
    if isinstance(value, list):
        items = [canonical(v) for v in value]
        # Lists of objects (locations, diagnostics, completion items) can come back in
        # whatever order parallel work finished; the digest checks the answers, not the order.
        if items and all(isinstance(v, dict) for v in items):
            items.sort(key=lambda v: json.dumps(v, sort_keys=True))
        return items
    return value


class Recorder:
    """Collects per-op latencies, errors and a digest of every response."""

    def __init__(self) -> None:
        self.ops: dict[str, list[float]] = {}
        self.errors: dict[str, int] = {}
        self._digests: dict[str, Any] = {}
        self.prefix = ""
        self.result_sizes: dict[str, int] = {}
        # requests slower than SLOW_MS, with where they were made, to attribute outliers
        self.slow: list[dict] = []

    def add(self, op: str, ms: float, result: Any = None) -> None:
        name = self.prefix + op
        self.ops.setdefault(name, []).append(round(ms, 3))
        h = self._digests.setdefault(op, hashlib.sha256())
        text = json.dumps(canonical(result), sort_keys=True, separators=(",", ":"))
        h.update(text.encode())
        if DUMP_DIR:
            with open(os.path.join(DUMP_DIR, op.replace("/", "_") + ".jsonl"), "a") as f:
                f.write(text + "\n")
        if isinstance(result, list):
            self.result_sizes[op] = self.result_sizes.get(op, 0) + len(result)

    def error(self, op: str) -> None:
        name = self.prefix + op
        self.errors[name] = self.errors.get(name, 0) + 1

    def digests(self) -> dict[str, str]:
        return {k: v.hexdigest()[:16] for k, v in sorted(self._digests.items())}


@dataclass
class OpenDoc:
    path: Path
    uri: str
    text: str
    version: int = 1

    @property
    def lines(self) -> list[str]:
        return self.text.split("\n")


@dataclass
class Session:
    client: LspClient
    root: Path
    workload: dict
    rec: Recorder
    docs: dict[str, OpenDoc] = field(default_factory=dict)
    timeout: float = 600.0

    # -- documents ---------------------------------------------------------

    def open(self, rel: str) -> OpenDoc:
        if rel in self.docs:
            return self.docs[rel]
        path = self.root / rel
        text = path.read_text(encoding="utf-8-sig")
        doc = OpenDoc(path, path_to_uri(path), text)
        self.client.notify(
            "textDocument/didOpen",
            {"textDocument": {"uri": doc.uri, "languageId": "csharp", "version": 1, "text": text}},
        )
        self.docs[rel] = doc
        return doc

    def close(self, rel: str) -> None:
        doc = self.docs.pop(rel)
        self.client.notify("textDocument/didClose", {"textDocument": {"uri": doc.uri}})

    def save(self, doc: OpenDoc) -> None:
        self.client.notify("textDocument/didSave", {"textDocument": {"uri": doc.uri}})

    def change(self, doc: OpenDoc, line: int, char: int, end_line: int, end_char: int, text: str) -> None:
        doc.version += 1
        self.client.notify(
            "textDocument/didChange",
            {
                "textDocument": {"uri": doc.uri, "version": doc.version},
                "contentChanges": [
                    {
                        "range": {
                            "start": {"line": line, "character": char},
                            "end": {"line": end_line, "character": end_char},
                        },
                        "text": text,
                    }
                ],
            },
        )

    # -- requests ----------------------------------------------------------

    def call(self, op: str, method: str, params: Any, record: bool = True) -> Any:
        try:
            result, ms = self.client.request(method, params, timeout=self.timeout)
        except (LspError, TimeoutError):
            self.rec.error(op)
            return None
        if record:
            self.rec.add(op, ms, result)
            if ms >= SLOW_MS:
                self.rec.slow.append(_slow_entry(self, op, ms, params, result))
        return result

    def call_many(self, calls: list[tuple[str, str, Any]]) -> float:
        """Send several requests at once, as an editor does after opening a file.
        Records each latency and returns the time until the last one answered."""
        started = time.perf_counter()
        handles = [(op, method, self.client.request_async(method, params)) for op, method, params in calls]
        for op, method, handle in handles:
            try:
                result, ms = self.client.wait(method, handle, self.timeout)
                self.rec.add(op, ms, result)
            except (LspError, TimeoutError):
                self.rec.error(op)
        return (time.perf_counter() - started) * 1000.0

    def diagnostic(self, doc: OpenDoc, op: str = "textDocument/diagnostic") -> Any:
        return self.call(op, "textDocument/diagnostic", {"textDocument": {"uri": doc.uri}})


SLOW_MS = 1000.0


def _slow_entry(s: "Session", op: str, ms: float, params: Any, result: Any) -> dict:
    entry: dict[str, Any] = {"op": s.rec.prefix + op, "ms": round(ms, 1)}
    if isinstance(params, dict):
        uri = (params.get("textDocument") or {}).get("uri")
        pos = params.get("position")
        if uri:
            entry["file"] = next((rel for rel, d in s.docs.items() if d.uri == uri), uri)
        if pos:
            entry["line"], entry["character"] = pos["line"], pos["character"]
            doc = next((d for d in s.docs.values() if d.uri == uri), None)
            if doc is not None:
                text = doc.lines[pos["line"]]
                m = IDENT.search(text, max(0, pos["character"] - 1))
                entry["word"] = m.group(0) if m else None
        if "query" in params:
            entry["query"] = params["query"]
    if isinstance(result, list):
        entry["result_count"] = len(result)
    return entry


def td(doc: OpenDoc) -> dict:
    return {"textDocument": {"uri": doc.uri}}


def tdp(doc: OpenDoc, line: int, char: int) -> dict:
    return {"textDocument": {"uri": doc.uri}, "position": {"line": line, "character": char}}


def full_range(doc: OpenDoc) -> dict:
    lines = doc.lines
    return {"start": {"line": 0, "character": 0}, "end": {"line": len(lines) - 1, "character": utf16_len(lines[-1])}}


def identifier_positions(doc: OpenDoc, count: int) -> list[tuple[int, int, str]]:
    """Evenly spaced identifier occurrences in code lines: deterministic for a given file."""
    found: list[tuple[int, int, str]] = []
    in_block_comment = False
    for line_no, line in enumerate(doc.lines):
        stripped = line.strip()
        if in_block_comment:
            if "*/" in stripped:
                in_block_comment = False
            continue
        if stripped.startswith("/*"):
            in_block_comment = "*/" not in stripped
            continue
        if not stripped or stripped.startswith(("//", "using ", "namespace ", "#", "[")):
            continue
        code = re.sub(r'"(?:\\.|[^"\\])*"', lambda m: " " * len(m.group(0)), line.split("//")[0])
        for m in IDENT.finditer(code):
            word = m.group(0)
            if word in KEYWORDS or len(word) < 3:
                continue
            found.append((line_no, utf16_len(line[: m.start()]) + 1, word))
    if len(found) <= count:
        return found
    step = len(found) / count
    return [found[int(i * step)] for i in range(count)]


def find_anchor(doc: OpenDoc, anchor: str) -> int:
    matches = [i for i, line in enumerate(doc.lines) if anchor in line]
    if len(matches) != 1:
        raise ValueError(f"anchor {anchor!r} matches {len(matches)} lines in {doc.path}")
    return matches[0]


# ---------------------------------------------------------------------------
# Scenarios
# ---------------------------------------------------------------------------


@dataclass
class Scenario:
    name: str
    description: str
    setup: Callable[[Session], None]
    measure: Callable[[Session], None]
    iterations: int = 3
    analyzers: bool = False


def _setup_primary(s: Session) -> None:
    """The session start already opened the primary file and pulled its diagnostics."""


# -- open-burst ---------------------------------------------------------------


def _open_burst_measure(s: Session) -> None:
    """Open each file and fire the requests an editor sends on open, concurrently."""
    for rel in s.workload["openFiles"]:
        doc = s.open(rel)
        total = s.call_many(
            [
                ("documentSymbol", "textDocument/documentSymbol", td(doc)),
                ("foldingRange", "textDocument/foldingRange", td(doc)),
                ("semanticTokens/full", "textDocument/semanticTokens/full", td(doc)),
                ("codeLens", "textDocument/codeLens", td(doc)),
                ("inlayHint", "textDocument/inlayHint", {**td(doc), "range": full_range(doc)}),
                ("diagnostic", "textDocument/diagnostic", td(doc)),
            ]
        )
        s.rec.add("open:all-answered", total)
        s.close(rel)


# -- typing -------------------------------------------------------------------


def _typing_measure(s: Session) -> None:
    """Type one statement into a method body keystroke by keystroke, then undo it.

    Completion on '.' and at the start of each word (re-requested while the
    list is incomplete), signature help on '(' and ',', and the diagnostics and
    semantic tokens an editor pulls at word boundaries."""
    cfg = s.workload["typing"]
    doc = s.open(cfg["file"])
    line = find_anchor(doc, cfg["anchor"])
    indent = doc.lines[line][: len(doc.lines[line]) - len(doc.lines[line].lstrip())]
    s.change(doc, line, 0, line, 0, indent + "\n")
    col = utf16_len(indent)
    incomplete = False
    prev = " "
    for ch in cfg["text"]:
        s.change(doc, line, col, line, col, ch)
        col += utf16_len(ch)
        is_ident = ch.isalnum() or ch == "_"
        if ch == ".":
            result = s.call(
                "completion:trigger",
                "textDocument/completion",
                {**tdp(doc, line, col), "context": {"triggerKind": 2, "triggerCharacter": "."}},
            )
            incomplete = bool(isinstance(result, dict) and result.get("isIncomplete"))
            _resolve_first(s, result)
        elif is_ident and (not (prev.isalnum() or prev == "_") or incomplete):
            result = s.call(
                "completion:word",
                "textDocument/completion",
                {**tdp(doc, line, col), "context": {"triggerKind": 3 if incomplete else 1}},
            )
            incomplete = bool(isinstance(result, dict) and result.get("isIncomplete"))
        elif not is_ident:
            incomplete = False
        if ch in "(,":
            s.call(
                "signatureHelp",
                "textDocument/signatureHelp",
                {**tdp(doc, line, col), "context": {"triggerKind": 2, "triggerCharacter": ch, "isRetrigger": ch == ","}},
            )
        if ch in " .();":
            s.diagnostic(doc, "typing:diagnostic")
            s.call("typing:semanticTokens/full", "textDocument/semanticTokens/full", td(doc))
        prev = ch
    s.call("typing:hover", "textDocument/hover", tdp(doc, line, col - 2))
    s.call("typing:inlayHint", "textDocument/inlayHint", {**td(doc), "range": full_range(doc)})
    # undo the whole line, save, and check the file is clean again
    s.change(doc, line, 0, line + 1, 0, "")
    s.save(doc)
    s.diagnostic(doc, "typing:diagnostic-after-save")


def _resolve_first(s: Session, result: Any) -> None:
    items = result.get("items") if isinstance(result, dict) else result
    if items:
        s.call("completionItem/resolve", "completionItem/resolve", items[0])


# -- navigation -----------------------------------------------------------------


def _navigation_measure(s: Session) -> None:
    per_file = s.workload.get("navigationSamplesPerFile", 12)
    for rel in s.workload["navigationFiles"]:
        doc = s.open(rel)
        for line, char, _word in identifier_positions(doc, per_file):
            pos = tdp(doc, line, char)
            s.call("hover", "textDocument/hover", pos)
            s.call("definition", "textDocument/definition", pos)
            s.call("documentHighlight", "textDocument/documentHighlight", pos)
            s.call("references", "textDocument/references", {**pos, "context": {"includeDeclaration": True}})
            s.call("implementation", "textDocument/implementation", pos)
        s.close(rel)


# -- workspace diagnostics ------------------------------------------------------


def _workspace_diagnostics_measure(s: Session) -> None:
    """A full workspace/diagnostic poll, then the follow-up poll that sends back
    every resultId and should find nothing changed."""
    report = s.call("workspace/diagnostic:full", "workspace/diagnostic", {"previousResultIds": []})
    items = (report or {}).get("items") or []
    s.rec.add("workspace/diagnostic:reports", float(len(items)))
    previous = [{"uri": i["uri"], "value": i["resultId"]} for i in items if i.get("resultId")]
    s.call("workspace/diagnostic:unchanged", "workspace/diagnostic", {"previousResultIds": previous})


# -- workspace symbols -----------------------------------------------------------


def _workspace_symbol_measure(s: Session) -> None:
    """Symbol search as the user types each query, one prefix at a time."""
    for query in s.workload["symbolQueries"]:
        for n in range(1, len(query) + 1):
            s.call("workspace/symbol", "workspace/symbol", {"query": query[:n]})


# -- cross-project edit -----------------------------------------------------------


def _cross_edit_setup(s: Session) -> None:
    cfg = s.workload["crossProjectEdit"]
    s.diagnostic(s.open(cfg["file"]), "setup:textDocument/diagnostic")
    for rel in cfg["dependents"]:
        s.diagnostic(s.open(rel), "setup:textDocument/diagnostic")


def _cross_edit_measure(s: Session) -> None:
    """Change a public member in a shared project, then pull diagnostics in the
    projects that depend on it; undo and pull again."""
    cfg = s.workload["crossProjectEdit"]
    doc = s.docs[cfg["file"]]
    line = find_anchor(doc, cfg["anchor"])
    s.change(doc, line, 0, line, 0, cfg["insert"] + "\n")
    s.diagnostic(doc, "edit:diagnostic-edited-file")
    for rel in cfg["dependents"]:
        s.diagnostic(s.docs[rel], "edit:diagnostic-dependent")
    hover_doc = s.docs[cfg["dependents"][0]]
    for line_no, char, _ in identifier_positions(hover_doc, 4):
        s.call("edit:hover-dependent", "textDocument/hover", tdp(hover_doc, line_no, char))
    s.change(doc, line, 0, line + 1, 0, "")
    s.save(doc)
    s.diagnostic(doc, "undo:diagnostic-edited-file")
    for rel in cfg["dependents"]:
        s.diagnostic(s.docs[rel], "undo:diagnostic-dependent")


# -- large file -------------------------------------------------------------------


def _large_file_measure(s: Session) -> None:
    rel = s.workload["largeFile"]
    doc = s.open(rel)
    s.call("large:documentSymbol", "textDocument/documentSymbol", td(doc))
    s.call("large:foldingRange", "textDocument/foldingRange", td(doc))
    s.call("large:semanticTokens/full", "textDocument/semanticTokens/full", td(doc))
    s.call("large:diagnostic", "textDocument/diagnostic", td(doc))
    lines = doc.lines
    mid = len(lines) // 2
    s.call(
        "large:inlayHint-viewport",
        "textDocument/inlayHint",
        {**td(doc), "range": {"start": {"line": mid, "character": 0}, "end": {"line": min(mid + 60, len(lines) - 1), "character": 0}}},
    )
    s.close(rel)


def _noop(_s: Session) -> None:
    pass


SCENARIOS: dict[str, Scenario] = {
    sc.name: sc
    for sc in [
        Scenario(
            "load",
            "Start the server, load the solution, time to first answers (setup metrics only)",
            _setup_primary,
            _noop,
            iterations=0,
        ),
        Scenario("open-burst", "Open files and fire the on-open request burst", _setup_primary, _open_burst_measure, 2),
        Scenario("typing", "Type a statement with completion, signature help and diagnostics", _setup_primary, _typing_measure, 3),
        Scenario("navigation", "Hover, definition, highlights, references, implementation", _setup_primary, _navigation_measure, 2),
        Scenario("workspace-diagnostics", "Full workspace/diagnostic poll, then an unchanged poll", _noop, _workspace_diagnostics_measure, 2),
        Scenario(
            "workspace-diagnostics-analyzers",
            "workspace-diagnostics with analyzers enabled",
            _noop,
            _workspace_diagnostics_measure,
            2,
            analyzers=True,
        ),
        Scenario("workspace-symbol", "workspace/symbol for each prefix of typed queries", _setup_primary, _workspace_symbol_measure, 2),
        Scenario("cross-project-edit", "Edit a shared project, re-diagnose dependents", _cross_edit_setup, _cross_edit_measure, 3),
        Scenario("large-file", "Whole-document requests on a very large file", _setup_primary, _large_file_measure, 3),
    ]
}
