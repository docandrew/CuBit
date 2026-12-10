#!/usr/bin/env python3
"""Hosted end-to-end tests for cubit-mcp (MCP JSON-RPC 2.0 stdio bridge)."""

import base64
import io
import json
import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cubit_mcp as mcp  # noqa: E402
import cubit_remote as cr  # noqa: E402
import test_cubit_remote as tcr  # noqa: E402


class CubitMCPTests(unittest.TestCase):
    def setUp(self):
        self.token = bytes(range(16))
        self.standin = tcr.StandIn(self.token, grants=0b11111)
        self.standin.lists["(proc.list)"] = (
            "List<Process>",
            ['(Process pid => 1 name => "procmgr.svc")'],
            False,
        )
        self.standin.values["(clock.monotonic-ms)"] = "12345"
        self.host = cr.Host(
            name="test-cubit",
            address="127.0.0.1",
            port=self.standin.port,
            token=self.token,
            tls=None,
        )

    def tearDown(self):
        self.standin.server.close()

    def test_initialize_and_tools_list(self):
        srv = mcp.CubitMCPServer(self.host)
        r = srv.handle_request({"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {}})
        self.assertEqual(r["result"]["protocolVersion"], mcp.MCP_PROTOCOL_VERSION)
        self.assertEqual(r["result"]["serverInfo"]["name"], "cubit-mcp")

        r2 = srv.handle_request({"jsonrpc": "2.0", "id": 2, "method": "tools/list"})
        names = {t["name"] for t in r2["result"]["tools"]}
        self.assertIn("cubit_hello", names)
        self.assertIn("cubit_logs", names)
        self.assertIn("cubit_screenshot", names)
        self.assertIn("cubit_write_file", names)
        self.assertEqual(len(names), 14)

    def test_hello_ps_eval_files_screenshot_build_and_audit(self):
        with tempfile.TemporaryDirectory() as tmp:
            audit = os.path.join(tmp, "audit.jsonl")
            srv = mcp.CubitMCPServer(self.host, audit_log=audit)

            # hello
            res = srv.call_tool("cubit_hello", {})
            self.assertFalse(res["isError"], res)
            info = json.loads(res["content"][0]["text"])
            self.assertEqual(info["host"], "test-cubit")
            self.assertIn("diagnose", info["grants"])
            self.assertIn("capture", info["grants"])

            # ps & eval
            ps = srv.call_tool("cubit_ps", {})
            self.assertFalse(ps["isError"], ps)
            self.assertIn("procmgr.svc", ps["content"][0]["text"])

            ev = srv.call_tool("cubit_eval", {"source": "(clock.monotonic-ms)"})
            self.assertFalse(ev["isError"], ev)
            self.assertEqual(ev["content"][0]["text"], "12345")

            # write -> stat -> ls -> read -> rm
            wr = srv.call_tool("cubit_write_file", {"name": "hello.ccl", "content": "(+ 20 22)\n"})
            self.assertFalse(wr["isError"], wr)

            st = srv.call_tool("cubit_stat", {"name": "hello.ccl"})
            self.assertFalse(st["isError"], st)
            st_obj = json.loads(st["content"][0]["text"])
            self.assertEqual(st_obj["size"], 10)
            self.assertEqual(len(st_obj["sha256"]), 64)

            ls = srv.call_tool("cubit_ls", {})
            self.assertFalse(ls["isError"], ls)
            self.assertIn("hello.ccl", ls["content"][0]["text"])

            rd = srv.call_tool("cubit_read_file", {"name": "hello.ccl"})
            self.assertFalse(rd["isError"], rd)
            self.assertEqual(rd["content"][0]["text"], "(+ 20 22)\n")

            rm = srv.call_tool("cubit_rm", {"name": "hello.ccl"})
            self.assertFalse(rm["isError"], rm)

            # screenshot (returns text + base64 PNG image block)
            shot = srv.call_tool("cubit_screenshot", {"output": 0})
            self.assertFalse(shot["isError"], shot)
            self.assertEqual(shot["content"][1]["type"], "image")
            self.assertEqual(shot["content"][1]["mimeType"], "image/png")
            self.assertEqual(base64.b64decode(shot["content"][1]["data"]), self.standin.capture_png)

            # screenshot refusal when Consent Card capture toggle is off
            self.standin.capture_result = 2  # Capture_Off
            denied = srv.call_tool("cubit_screenshot", {"output": 0})
            self.assertTrue(denied["isError"])
            self.assertIn("screen capture is off", denied["content"][0]["text"])

            # build
            bld = srv.call_tool("cubit_build", {"component": "userspace/apps/hello"})
            self.assertFalse(bld["isError"], bld)
            self.assertIn("exit_code=0", bld["content"][0]["text"])

            # system generations
            gen = srv.call_tool("cubit_system_generations", {})
            self.assertFalse(gen["isError"], gen)

            # audit log written and file content redacted
            with open(audit, encoding="utf-8") as af:
                lines = [json.loads(ln) for ln in af]
            self.assertEqual(len(lines), 12)
            wr_log = [e for e in lines if e["tool"] == "cubit_write_file"][0]
            self.assertEqual(wr_log["args"]["content"], "<10 chars>")

    def test_read_only_mode_blocks_mutations(self):
        srv = mcp.CubitMCPServer(self.host, read_only=True)
        listed = srv.handle_request({"jsonrpc": "2.0", "id": 1, "method": "tools/list"})
        names = {t["name"] for t in listed["result"]["tools"]}
        self.assertNotIn("cubit_write_file", names)
        self.assertNotIn("cubit_rm", names)
        self.assertNotIn("cubit_build", names)

        res = srv.call_tool("cubit_write_file", {"name": "x.txt", "content": "nope"})
        self.assertTrue(res["isError"])
        self.assertIn("read-only", res["content"][0]["text"])

    def test_stdio_framing_jsonl_and_lsp(self):
        msg = {"jsonrpc": "2.0", "id": 7, "method": "ping"}
        raw_in = io.BufferedReader(io.BytesIO(json.dumps(msg).encode("utf-8") + b"\n"))
        parsed, mode = mcp.read_mcp_message(raw_in)
        self.assertEqual((parsed, mode), (msg, "jsonl"))

        payload = json.dumps(msg).encode("utf-8")
        lsp_bytes = f"Content-Length: {len(payload)}\r\n\r\n".encode("ascii") + payload
        parsed2, mode2 = mcp.read_mcp_message(io.BufferedReader(io.BytesIO(lsp_bytes)))
        self.assertEqual((parsed2, mode2), (msg, "lsp"))

        out_buf = io.BytesIO()
        out = io.BufferedWriter(out_buf)
        mcp.write_mcp_message(out, {"jsonrpc": "2.0", "id": 7, "result": {}}, "lsp")
        self.assertTrue(out_buf.getvalue().startswith(b"Content-Length: "))


if __name__ == "__main__":
    unittest.main()
