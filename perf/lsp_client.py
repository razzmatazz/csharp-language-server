"""Minimal stdio LSP client used by the csharp-ls performance harness.

Speaks Content-Length framed JSON-RPC to a server process, answers the
server->client requests csharp-ls makes (workspace/configuration, progress
creation, capability registration, refreshes) and records $/progress and
publishDiagnostics notifications with timestamps.
"""

from __future__ import annotations

import json
import os
import subprocess
import threading
import time
from pathlib import Path
from typing import Any


class LspError(Exception):
    def __init__(self, method: str, error: dict):
        super().__init__(f"{method}: {error.get('code')} {error.get('message')}")
        self.method = method
        self.error = error


class _Pending:
    __slots__ = ("event", "result", "error", "done_at")

    def __init__(self) -> None:
        self.event = threading.Event()
        self.result: Any = None
        self.error: dict | None = None
        self.done_at = 0.0


def path_to_uri(path: str | Path) -> str:
    return Path(path).resolve().as_uri()


class LspClient:
    def __init__(
        self,
        server_cmd: list[str],
        cwd: str,
        settings: dict,
        stderr_path: str,
        env: dict | None = None,
    ) -> None:
        self.settings = settings
        self._stderr = open(stderr_path, "wb")
        full_env = dict(os.environ)
        full_env.update(env or {})
        self.proc = subprocess.Popen(
            server_cmd,
            cwd=cwd,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=self._stderr,
            env=full_env,
        )
        self.pid = self.proc.pid
        self._write_lock = threading.Lock()
        self._next_id = 1
        self._pending: dict[int, _Pending] = {}
        self._pending_lock = threading.Lock()
        self.progress: list[tuple[float, Any, dict]] = []  # (t, token, value)
        self.progress_titles: dict[Any, str] = {}
        self.progress_changed = threading.Condition()
        self.published_diagnostics: dict[str, tuple[float, list]] = {}
        self.server_requests: dict[str, int] = {}
        self.closed = False
        self._reader = threading.Thread(target=self._read_loop, name="lsp-reader", daemon=True)
        self._reader.start()

    # ---- transport -------------------------------------------------------

    def _send(self, msg: dict) -> None:
        body = json.dumps(msg, separators=(",", ":")).encode("utf-8")
        header = f"Content-Length: {len(body)}\r\n\r\n".encode("ascii")
        with self._write_lock:
            assert self.proc.stdin is not None
            self.proc.stdin.write(header + body)
            self.proc.stdin.flush()

    def _read_message(self) -> dict | None:
        stdout = self.proc.stdout
        assert stdout is not None
        length = None
        while True:
            line = stdout.readline()
            if not line:
                return None
            line = line.strip()
            if not line:
                break
            name, _, value = line.decode("ascii").partition(":")
            if name.lower() == "content-length":
                length = int(value.strip())
        if length is None:
            return None
        data = stdout.read(length)
        return json.loads(data)

    def _read_loop(self) -> None:
        while True:
            try:
                msg = self._read_message()
            except Exception:
                msg = None
            if msg is None:
                break
            now = time.perf_counter()
            if "id" in msg and "method" not in msg:
                with self._pending_lock:
                    pending = self._pending.pop(msg["id"], None)
                if pending is not None:
                    pending.result = msg.get("result")
                    pending.error = msg.get("error")
                    pending.done_at = now
                    pending.event.set()
            elif "method" in msg and "id" in msg:
                self._on_server_request(msg)
            elif "method" in msg:
                self._on_notification(msg, now)
        self.closed = True
        with self._pending_lock:
            for pending in self._pending.values():
                pending.error = {"code": -1, "message": "server closed the connection"}
                pending.done_at = time.perf_counter()
                pending.event.set()
            self._pending.clear()
        with self.progress_changed:
            self.progress_changed.notify_all()

    def _on_server_request(self, msg: dict) -> None:
        method = msg["method"]
        self.server_requests[method] = self.server_requests.get(method, 0) + 1
        result: Any = None
        if method == "workspace/configuration":
            items = msg.get("params", {}).get("items", [])
            result = [self.settings.get(i.get("section") or "", None) for i in items]
        self._send({"jsonrpc": "2.0", "id": msg["id"], "result": result})

    def _on_notification(self, msg: dict, now: float) -> None:
        method = msg["method"]
        params = msg.get("params") or {}
        if method == "$/progress":
            token = params.get("token")
            value = params.get("value") or {}
            if value.get("kind") == "begin":
                self.progress_titles[token] = value.get("title", "")
            with self.progress_changed:
                self.progress.append((now, token, value))
                self.progress_changed.notify_all()
        elif method == "textDocument/publishDiagnostics":
            self.published_diagnostics[params.get("uri")] = (now, params.get("diagnostics") or [])

    # ---- requests --------------------------------------------------------

    def request_async(self, method: str, params: Any) -> tuple[int, _Pending, float]:
        with self._pending_lock:
            req_id = self._next_id
            self._next_id += 1
            pending = _Pending()
            self._pending[req_id] = pending
        started = time.perf_counter()
        self._send({"jsonrpc": "2.0", "id": req_id, "method": method, "params": params})
        return req_id, pending, started

    def wait(self, method: str, handle: tuple[int, _Pending, float], timeout: float) -> tuple[Any, float]:
        req_id, pending, started = handle
        if not pending.event.wait(timeout):
            self.notify("$/cancelRequest", {"id": req_id})
            raise TimeoutError(f"{method} timed out after {timeout:.0f}s")
        if pending.error is not None:
            raise LspError(method, pending.error)
        return pending.result, (pending.done_at - started) * 1000.0

    def request(self, method: str, params: Any, timeout: float = 300.0) -> tuple[Any, float]:
        """Send a request and wait. Returns (result, latency_ms)."""
        return self.wait(method, self.request_async(method, params), timeout)

    def notify(self, method: str, params: Any) -> None:
        self._send({"jsonrpc": "2.0", "method": method, "params": params})

    # ---- progress --------------------------------------------------------

    def wait_progress_end(self, title_prefix: str, since: float, timeout: float) -> float | None:
        """Wait until a progress token whose title starts with title_prefix ends after `since`."""
        deadline = time.perf_counter() + timeout
        with self.progress_changed:
            while True:
                for t, token, value in self.progress:
                    if (
                        t >= since
                        and value.get("kind") == "end"
                        and self.progress_titles.get(token, "").startswith(title_prefix)
                    ):
                        return t
                remaining = deadline - time.perf_counter()
                if remaining <= 0 or self.closed:
                    return None
                self.progress_changed.wait(remaining)

    # ---- lifecycle -------------------------------------------------------

    def shutdown(self, timeout: float = 20.0) -> None:
        try:
            if not self.closed:
                self.request("shutdown", None, timeout=timeout)
                self.notify("exit", None)
        except Exception:
            pass
        try:
            self.proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            self.proc.kill()
            self.proc.wait()
        self._stderr.close()
