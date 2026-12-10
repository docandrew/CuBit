#!/usr/bin/env python3
"""
cubit-mcp: Model Context Protocol (MCP) JSON-RPC 2.0 stdio bridge for CuBit.

Connects an AI agent on the host to a CuBit machine's `ccl-remote` endpoint
over mTLS (`cubit_remote.py`). All actions execute inside CuBit's unspoofable
Compositor Agent Consent Card and dedicated Agent Trust Domain:
  - No ambient access to Personal/Vault secrets or host system files
  - Scoped to the approved workspace, read-only logs/metrics/proc, builds, and
    user-approved screen capture
  - Optional `--read-only` client guard and `--audit-log` JSONL trail

Python 3 standard library only (zero external dependencies).
"""

from __future__ import annotations

import argparse
import base64
import io
import json
import os
import sys
import tempfile
import time
from typing import Any

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cubit_remote as cr  # noqa: E402

MCP_PROTOCOL_VERSION = "2024-11-05"
SERVER_INFO = {"name": "cubit-mcp", "version": "0.1.0"}

MUTATING_TOOLS = frozenset({"cubit_write_file", "cubit_rm", "cubit_build"})

TOOLS: list[dict[str, Any]] = [
    {
        "name": "cubit_hello",
        "description": (
            "Check connectivity to the CuBit ccl-remote endpoint and inspect "
            "currently approved grants in the Agent Trust Domain."
        ),
        "inputSchema": {"type": "object", "properties": {}, "additionalProperties": False},
    },
    {
        "name": "cubit_ps",
        "description": "List running processes on the CuBit device via (proc.list).",
        "inputSchema": {"type": "object", "properties": {}, "additionalProperties": False},
    },
    {
        "name": "cubit_logs",
        "description": (
            "Read structured logstore records for a CuBit service "
            "(optional monotonic millisecond window)."
        ),
        "inputSchema": {
            "type": "object",
            "properties": {
                "service": {"type": "string", "description": "Service name, e.g. 'desktop', 'netstack', 'tls'"},
                "from_ms": {"type": "integer", "minimum": 0},
                "to_ms": {"type": "integer", "minimum": 0},
            },
            "required": ["service"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_metrics_series",
        "description": "List metrics.svc series matching an optional name/prefix and source.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "name": {"type": "string", "default": ""},
                "source": {"type": "string", "default": ""},
            },
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_metrics_window",
        "description": "Compute count, rate, and p50/p90/p99/p999 latency statistics for a metric series.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "series": {"type": "string", "description": "Exact series name or prefix ending with *"},
                "source": {"type": "string", "default": ""},
                "last_seconds": {"type": "number", "minimum": 0.1, "default": 60.0},
            },
            "required": ["series"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_eval",
        "description": (
            "Evaluate a typed CCL expression on the CuBit device within the "
            "Agent Trust Domain's granted interfaces."
        ),
        "inputSchema": {
            "type": "object",
            "properties": {
                "source": {"type": "string", "description": "CCL expression, e.g. '(clock.monotonic-ms)'"},
            },
            "required": ["source"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_ls",
        "description": "List files in a remote place (workspace, to-device, to-host, captures).",
        "inputSchema": {
            "type": "object",
            "properties": {
                "path": {"type": "string", "default": ""},
                "place": {
                    "type": "string",
                    "enum": ["workspace", "to-device", "to-host", "captures"],
                    "default": "workspace",
                },
            },
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_read_file",
        "description": "Download and read a UTF-8 text file from the CuBit workspace (SHA-256 verified).",
        "inputSchema": {
            "type": "object",
            "properties": {
                "name": {"type": "string", "description": "Relative path in place"},
                "place": {
                    "type": "string",
                    "enum": ["workspace", "to-device", "to-host", "captures"],
                    "default": "workspace",
                },
                "max_bytes": {"type": "integer", "minimum": 1, "maximum": 1048576, "default": 262144},
            },
            "required": ["name"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_write_file",
        "description": "Upload a UTF-8 text file into the CuBit workspace (atomic staging + SHA-256 verified).",
        "inputSchema": {
            "type": "object",
            "properties": {
                "name": {"type": "string", "description": "Relative path in workspace"},
                "content": {"type": "string", "description": "UTF-8 file content"},
                "place": {
                    "type": "string",
                    "enum": ["workspace", "to-device"],
                    "default": "workspace",
                },
            },
            "required": ["name", "content"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_stat",
        "description": "Stat a file in the CuBit workspace (size and type).",
        "inputSchema": {
            "type": "object",
            "properties": {
                "name": {"type": "string"},
                "place": {
                    "type": "string",
                    "enum": ["workspace", "to-device", "to-host", "captures"],
                    "default": "workspace",
                },
            },
            "required": ["name"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_rm",
        "description": "Remove a file from the CuBit workspace.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "name": {"type": "string"},
                "place": {"type": "string", "enum": ["workspace", "to-device"], "default": "workspace"},
            },
            "required": ["name"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_build",
        "description": "Run ccl-build on a component inside the CuBit workspace and stream build output.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "component": {"type": "string", "description": "Workspace component path"},
            },
            "required": ["component"],
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_screenshot",
        "description": (
            "Capture one PNG screenshot of the CuBit display (requires user-approved "
            "'Allow screen capture' on the Desktop Agent Consent Card)."
        ),
        "inputSchema": {
            "type": "object",
            "properties": {
                "output": {"type": "integer", "minimum": 0, "default": 0},
                "save_path": {"type": "string", "description": "Optional local path to save the PNG"},
            },
            "additionalProperties": False,
        },
    },
    {
        "name": "cubit_system_generations",
        "description": "Inspect CuBit system generations and currently active service pins.",
        "inputSchema": {"type": "object", "properties": {}, "additionalProperties": False},
    },
]


class CubitMCPServer:
    def __init__(
        self,
        host: cr.Host,
        read_only: bool = False,
        audit_log: str | None = None,
    ) -> None:
        self.host = host
        self.read_only = read_only
        self.audit_log = audit_log

    def _audit(self, tool: str, args: dict[str, Any], ok: bool, summary: str) -> None:
        if not self.audit_log:
            return
        safe_args = {
            k: (f"<{len(v)} chars>" if k == "content" and isinstance(v, str) else v)
            for k, v in args.items()
        }
        entry = {
            "ts": round(time.time(), 3),
            "host": f"{self.host.address}:{self.host.port}",
            "tool": tool,
            "args": safe_args,
            "ok": ok,
            "summary": summary[:200],
        }
        with open(self.audit_log, "a", encoding="utf-8") as f:
            f.write(json.dumps(entry, separators=(",", ":")) + "\n")

    def call_tool(self, name: str, args: dict[str, Any]) -> dict[str, Any]:
        if self.read_only and name in MUTATING_TOOLS:
            msg = f"tool '{name}' refused: cubit-mcp is running in --read-only mode"
            self._audit(name, args, False, msg)
            return {"content": [{"type": "text", "text": msg}], "isError": True}

        try:
            result = self._dispatch(name, args)
            self._audit(name, args, True, "ok")
            return result
        except (cr.RemoteError, cr.CaptureRefused, cr.AppRefused, cr.GenerationRefused, ValueError, OSError) as exc:
            msg = str(exc)
            self._audit(name, args, False, msg)
            return {"content": [{"type": "text", "text": f"CuBit remote error: {msg}"}], "isError": True}

    def _text(self, text: str) -> dict[str, Any]:
        return {"content": [{"type": "text", "text": text}], "isError": False}

    def _dispatch(self, name: str, args: dict[str, Any]) -> dict[str, Any]:
        h = self.host
        if name == "cubit_hello":
            grants, chunk_bytes, server_label, notes = cr.hello_full(h)
            info = {
                "host": h.name,
                "address": h.address,
                "port": h.port,
                "server": server_label,
                "chunk_bytes": chunk_bytes,
                "grants": cr.grant_names(grants),
                "notes": notes,
                "read_only_client": self.read_only,
                "tls": bool(h.tls),
            }
            return self._text(json.dumps(info, indent=2))

        if name == "cubit_ps":
            ok, text = cr.evaluate_whole(h, "(proc.list)")
            if not ok:
                raise cr.RemoteError(text)
            return self._text(text)

        if name == "cubit_logs":
            service = args["service"]
            start = args.get("from_ms")
            end = args.get("to_ms")
            if (start is None) != (end is None):
                raise ValueError("from_ms and to_ms must either both be provided or both omitted")
            expr = cr.logs_expression(service, start, end)
            ok, text = cr.evaluate_whole(h, expr)
            if not ok:
                raise cr.RemoteError(text)
            return self._text(cr.render_logs(text))

        if name == "cubit_metrics_series":
            expr = cr.series_expression(args.get("name", ""), args.get("source", ""))
            ok, text = cr.evaluate_whole(h, expr)
            if not ok:
                raise cr.RemoteError(text)
            return self._text(cr.render_series(text))

        if name == "cubit_metrics_window":
            last_s = float(args.get("last_seconds", 60.0))
            ok_clk, clk_text = cr.evaluate(h, "(clock.monotonic-ms)")
            if not ok_clk:
                raise cr.RemoteError(clk_text)
            now_us = int(clk_text.strip()) * 1000
            start_us = max(0, now_us - int(last_s * 1_000_000))
            expr = cr.window_expression(args["series"], args.get("source", ""), start_us, now_us)
            ok, text = cr.evaluate_whole(h, expr)
            if not ok:
                raise cr.RemoteError(text)
            return self._text(cr.render_window(text))

        if name == "cubit_eval":
            ok, text = cr.evaluate_whole(h, args["source"])
            if not ok:
                raise cr.RemoteError(text)
            return self._text(text)

        if name == "cubit_ls":
            place = args.get("place", "workspace")
            path = args.get("path", "")
            if path and not cr.valid_name(path):
                raise ValueError(f"invalid remote path: {path!r}")
            body = cr.exchange(h.address, h.port, h.token, "list", place, cr.name_field(path), tls=h.tls)
            return self._text(body.decode("utf-8", errors="replace"))

        if name == "cubit_stat":
            place = args.get("place", "workspace")
            rname = args["name"]
            if not cr.valid_name(rname):
                raise ValueError(f"invalid remote name: {rname!r}")
            size, digest = cr.remote_stat(h, place, rname)
            return self._text(
                json.dumps({"name": rname, "place": place, "size": size, "sha256": digest.hex()})
            )

        if name == "cubit_read_file":
            place = args.get("place", "workspace")
            rname = args["name"]
            max_bytes = int(args.get("max_bytes", 262144))
            if not cr.valid_name(rname):
                raise ValueError(f"invalid remote name: {rname!r}")
            with tempfile.TemporaryDirectory(prefix="cubit-mcp-get-") as tmp:
                local = os.path.join(tmp, "file.bin")
                cr.get_file(h, place, rname, local)
                with open(local, "rb") as f:
                    raw = f.read()
            if len(raw) > max_bytes:
                raw = raw[:max_bytes]
                note = f"\n[truncated to {max_bytes} bytes]"
            else:
                note = ""
            return self._text(raw.decode("utf-8", errors="replace") + note)

        if name == "cubit_write_file":
            place = args.get("place", "workspace")
            rname = args["name"]
            content = args["content"]
            if not cr.valid_name(rname):
                raise ValueError(f"invalid remote name: {rname!r}")
            with tempfile.TemporaryDirectory(prefix="cubit-mcp-put-") as tmp:
                local = os.path.join(tmp, "upload.bin")
                with open(local, "wb") as f:
                    f.write(content.encode("utf-8"))
                cr.put_file(h, place, local, rname)
            return self._text(f"wrote {len(content.encode('utf-8'))} bytes to {place}:{rname}")

        if name == "cubit_rm":
            place = args.get("place", "workspace")
            rname = args["name"]
            if not cr.valid_name(rname):
                raise ValueError(f"invalid remote name: {rname!r}")
            cr.exchange(h.address, h.port, h.token, "remove", place, cr.name_field(rname), tls=h.tls)
            return self._text(f"removed {place}:{rname}")

        if name == "cubit_build":
            comp = args["component"]
            if not cr.valid_name(comp):
                raise ValueError(f"invalid component name: {comp!r}")
            body = cr.exchange(h.address, h.port, h.token, "build_start", "workspace", cr.name_field(comp), tls=h.tls)
            if len(body) != 4:
                raise cr.RemoteError("malformed build_start reply")
            (job,) = cr.struct.unpack(">I", body)
            buf = io.StringIO()
            rc = cr.follow_build(h, job, buf)
            text = f"job={job} exit_code={rc}\n{buf.getvalue()}"
            return {"content": [{"type": "text", "text": text}], "isError": rc != 0}

        if name == "cubit_screenshot":
            output = int(args.get("output", 0))
            save_path = args.get("save_path")
            with tempfile.TemporaryDirectory(prefix="cubit-mcp-shot-") as tmp:
                local = save_path if save_path else os.path.join(tmp, "screen.png")
                width, height, size, digest_hex = cr.screenshot(h, local, output=output)
                with open(local, "rb") as f:
                    png = f.read()
            b64 = base64.b64encode(png).decode("ascii")
            summary = (
                f"captured {width}x{height} PNG "
                f"({size} bytes, sha256={digest_hex[:16]}...)"
            )
            return {
                "content": [
                    {"type": "text", "text": summary},
                    {"type": "image", "data": b64, "mimeType": "image/png"},
                ],
                "isError": False,
            }

        if name == "cubit_system_generations":
            lines, current = cr.system_generations(h)
            return self._text(json.dumps({"current": current, "generations": lines}, indent=2))

        raise ValueError(f"unknown tool: {name}")

    def handle_request(self, req: dict[str, Any]) -> dict[str, Any] | None:
        req_id = req.get("id")
        method = req.get("method", "")
        params = req.get("params") or {}

        # Notifications have no id and expect no reply.
        if req_id is None:
            return None

        if method == "initialize":
            return {
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {
                    "protocolVersion": MCP_PROTOCOL_VERSION,
                    "capabilities": {"tools": {}},
                    "serverInfo": SERVER_INFO,
                },
            }

        if method == "ping":
            return {"jsonrpc": "2.0", "id": req_id, "result": {}}

        if method == "tools/list":
            tools = (
                [t for t in TOOLS if t["name"] not in MUTATING_TOOLS]
                if self.read_only
                else TOOLS
            )
            return {"jsonrpc": "2.0", "id": req_id, "result": {"tools": tools}}

        if method == "tools/call":
            tname = params.get("name", "")
            targs = params.get("arguments") or {}
            if not isinstance(targs, dict):
                return {
                    "jsonrpc": "2.0",
                    "id": req_id,
                    "error": {"code": -32602, "message": "arguments must be an object"},
                }
            return {"jsonrpc": "2.0", "id": req_id, "result": self.call_tool(tname, targs)}

        return {
            "jsonrpc": "2.0",
            "id": req_id,
            "error": {"code": -32601, "message": f"method not found: {method}"},
        }


def read_mcp_message(stdin: io.BufferedReader) -> tuple[dict[str, Any] | None, str]:
    """Read either newline-delimited JSON-RPC or Content-Length framed JSON-RPC."""
    while True:
        line = stdin.readline()
        if not line:
            return None, "jsonl"
        stripped = line.strip()
        if not stripped:
            continue
        if stripped.startswith(b"{"):
            return json.loads(stripped.decode("utf-8")), "jsonl"
        # Content-Length framing
        headers: dict[str, str] = {}
        while True:
            if b":" in line:
                k, v = line.decode("ascii", errors="ignore").split(":", 1)
                headers[k.strip().lower()] = v.strip()
            line = stdin.readline()
            if not line or line in (b"\r\n", b"\n"):
                break
        clen = int(headers.get("content-length", "0"))
        if clen <= 0:
            return None, "lsp"
        body = stdin.read(clen)
        return json.loads(body.decode("utf-8")), "lsp"


def write_mcp_message(stdout: io.BufferedWriter, msg: dict[str, Any], mode: str) -> None:
    payload = json.dumps(msg, separators=(",", ":")).encode("utf-8")
    if mode == "lsp":
        stdout.write(f"Content-Length: {len(payload)}\r\n\r\n".encode("ascii") + payload)
    else:
        stdout.write(payload + b"\n")
    stdout.flush()


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        prog="cubit-mcp",
        description="MCP JSON-RPC 2.0 stdio bridge for CuBit ccl-remote (Agent Trust Domain).",
    )
    ap.add_argument("--host", default=None, help="Paired CuBit host name from ~/.config/cubit-remote/hosts.json")
    ap.add_argument("--address", default=None, help="Explicit device host/IP (overrides paired store)")
    ap.add_argument("--port", type=int, default=cr.DEFAULT_PORT, help="Device ccl-remote port")
    ap.add_argument("--token", default=None, help="Explicit pairing token (testing/automation)")
    ap.add_argument("--ca", default=None, help="mTLS CA certificate path")
    ap.add_argument("--cert", default=None, help="mTLS client certificate path")
    ap.add_argument("--key", default=None, help="mTLS client private key path")
    ap.add_argument("--read-only", action="store_true", help="Disable all mutating tools (write/rm/build)")
    ap.add_argument("--audit-log", default=None, help="Append JSONL audit trail of every tool call")
    args = ap.parse_args(argv)

    if args.address and args.token:
        tls = (
            {"ca": args.ca, "cert": args.cert, "key": args.key}
            if (args.ca or args.cert or args.key)
            else None
        )
        host = cr.Host(
            name=args.host or args.address,
            address=args.address,
            port=args.port,
            token=cr.decode_token_text(args.token),
            tls=tls,
        )
    else:
        ns = argparse.Namespace(
            host=args.host, ca=args.ca, cert=args.cert, key=args.key, insecure=False
        )
        host = cr.selected_host(ns)

    server = CubitMCPServer(host=host, read_only=args.read_only, audit_log=args.audit_log)
    stdin = sys.stdin.buffer
    stdout = sys.stdout.buffer

    while True:
        req, mode = read_mcp_message(stdin)
        if req is None:
            break
        resp = server.handle_request(req)
        if resp is not None:
            write_mcp_message(stdout, resp, mode)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
