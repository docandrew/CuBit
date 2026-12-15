#!/usr/bin/env python3
"""Hosted unit tests for CuBit Bridge GitOps CLI (cubit_bridge.py)."""
import io
import json
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import cubit_bridge as cb  # noqa: E402


SAMPLE_SAAS_CCL = """
# 2-tier headless service blueprint
(system-config v1
  (setting "trust.zone.10-api-worker"
    (Trust_Zone label => "API-Worker" principal => Zone_Principal.Standard_User
      color => (Zone_RGB red => 56 green => 189 blue => 248)
      storage => (Zone_Storage home => "@system/zones/api-worker")
      network => (Zone_Net profile => Zone_Network.Public_Web lan => false listen_first => 8080 listen_last => 8080 max_conn => 64)
      shielded => true headless => true
      workload => "sleep.app" restart => "always"
      roles => "filesystem network-stack tls config"))
  (setting "trust.zone.20-data-store"
    (Trust_Zone label => "Data-Store" principal => Zone_Principal.Standard_User
      color => (Zone_RGB red => 167 green => 139 blue => 250)
      storage => (Zone_Storage home => "@system/zones/data-store")
      network => (Zone_Net profile => Zone_Network.None lan => false listen_first => 5432 listen_last => 5432)
      unlock => (Zone_Unlock auth => Zone_Auth.Hardware_Key)
      shielded => true headless => true
      roles => "filesystem config"))
)
"""


class FakeBridgeClient:
    def __init__(self, topo):
        self.topo = topo
        self.calls = []

    def request_json(self, method, path, payload=None):
        self.calls.append((method, path, payload))
        if method == "GET" and path == "/api/topology":
            return 200, self.topo
        if method == "POST" and path == "/api/zones/spawn":
            return 200, {"ok": True, "domain": "0x0001000000000099", "persisted": True, "workload_ok": True, "workload_id": 1}
        if method == "POST" and path == "/api/workloads":
            return 200, {"ok": True, "id": 2, "pid": "0x0000000000000055"}
        return 200, {"ok": True}


class CubitBridgeTests(unittest.TestCase):
    def test_parse_and_roundtrip_ccl(self):
        parsed = cb.parse_blueprint_ccl(SAMPLE_SAAS_CCL)
        self.assertTrue(parsed["ok"], parsed["errors"])
        self.assertEqual(len(parsed["zones"]), 2)
        api = parsed["zones"][0]
        self.assertEqual(api["label"], "API-Worker")
        self.assertEqual(api["network_mode"], "web")
        self.assertTrue(api["shielded"] and api["headless"])
        self.assertEqual(api["listen_first"], 8080)
        self.assertEqual(api["workload"], "sleep.app")
        self.assertEqual(api["restart"], "always")
        db = parsed["zones"][1]
        self.assertEqual(db["network_mode"], "none")
        self.assertTrue(db["require_hw"])

        # Round-trip through serializer -> parser
        ccl_out = cb.serialize_blueprint_ccl({"uptime_ms": 5000, "zones": parsed["zones"], "workloads": []})
        reparsed = cb.parse_blueprint_ccl(ccl_out)
        self.assertTrue(reparsed["ok"])
        self.assertEqual([z["label"] for z in reparsed["zones"]], ["API-Worker", "Data-Store"])
        self.assertEqual(reparsed["zones"][0]["workload"], "sleep.app")

    def test_drc_clean_and_error_rules(self):
        parsed = cb.parse_blueprint_ccl(SAMPLE_SAAS_CCL)
        drc = cb.run_drc(parsed["zones"], parsed["errors"])
        self.assertEqual(drc["error_count"], 0)
        self.assertEqual(drc["warn_count"], 0)

        # DRC-001: Agent + writable + WAN -> error
        bad_agent = cb.normalize_zone({
            "label": "Agent-X", "principal": "agent", "network_mode": "web", "allow_write": True,
        })
        drc_bad = cb.run_drc([bad_agent])
        rules = [f["rule"] for f in drc_bad["findings"]]
        self.assertIn("DRC-001", rules)
        self.assertGreaterEqual(drc_bad["error_count"], 1)

        # DRC-002: Non-owner inbound listener without shielded+headless -> error
        bad_web = cb.normalize_zone({
            "label": "Exposed-App", "principal": "user", "network_mode": "web",
            "listen_first": 8080, "shielded": False, "headless": False,
        })
        drc_web = cb.run_drc([bad_web])
        self.assertIn("DRC-002", [f["rule"] for f in drc_web["findings"]])

    def test_plan_and_apply_convergence(self):
        parsed = cb.parse_blueprint_ccl(SAMPLE_SAAS_CCL)
        live_zones = [
            {"id": "0x0001000000000001", "label": "System", "principal": "system"},
            {"id": "0x0001000000000002", "label": "Home", "principal": "owner"},
            {"id": "0x0001000000000003", "label": "Data-Store", "principal": "user", "frozen": False},
        ]
        plan = cb.compute_plan(parsed["zones"], live_zones, live_workloads=[])
        self.assertEqual([z["label"] for z in plan["spawns"]], ["API-Worker"])
        self.assertEqual(plan["total_actions"], 1)

        client = FakeBridgeClient({"zones": live_zones, "workloads": []})
        res = cb.apply_plan(client, plan, default_parent="0x0001000000000002")
        self.assertEqual(len(res), 1)
        self.assertEqual(res[0]["action"], "spawn")
        self.assertEqual(client.calls[0][1], "/api/zones/spawn")
        self.assertEqual(client.calls[0][2]["workload"], "sleep.app")
        self.assertEqual(client.calls[0][2]["restart"], "always")
        self.assertTrue(client.calls[0][2]["persist"])

        # Once API-Worker and sleep.app are live, plan converges to 0 actions!
        converged_zones = live_zones + [{"id": "0x0001000000000099", "label": "API-Worker", "principal": "user", "frozen": False}]
        converged_wls = [{"id": 1, "domain": "0x0001000000000099", "program": "sleep.app", "state": "running"}]
        plan2 = cb.compute_plan(parsed["zones"], converged_zones, converged_wls)
        self.assertTrue(plan2["in_sync"])
        self.assertEqual(plan2["total_actions"], 0)

    def test_cli_lint_command(self):
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "good.ccl"
            p.write_text(SAMPLE_SAAS_CCL, encoding="utf-8")
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = cb.main(["--json", "lint", str(p)])
            self.assertEqual(rc, 0)
            out = json.loads(buf.getvalue())
            self.assertTrue(out["ok"])
            self.assertEqual(out["zones"], 2)

    def test_chunked_upload_and_streamed_download(self):
        import hashlib
        payload = (b"CuBit-Bridge-Chunked-Payload-" * 3000)  # ~87 KiB (> 2x 32 KiB)

        class FakeFileClient:
            def __init__(self):
                self.buf = bytearray()
                self.committed = False
                self.sha = ""

            def request_raw(self, method, path, body=b"", content_type=""):
                if method == "PUT" and path.startswith("/api/files"):
                    self.buf.extend(body)
                    if "commit=1" in path:
                        self.committed = True
                        self.sha = path.split("sha256=")[1]
                    return 200, {}, b'{"ok":true}'
                if method == "GET" and path.startswith("/api/files?mode=read"):
                    return 200, {"x-sha256": hashlib.sha256(bytes(self.buf)).hexdigest()}, bytes(self.buf)
                return 404, {}, b""

        fc = FakeFileClient()
        res = cb.upload_file_chunked(fc, "big.bin", payload, chunk_size=32_768)
        self.assertTrue(res["ok"] and fc.committed)
        self.assertEqual(res["chunks"], 3)
        self.assertEqual(bytes(fc.buf), payload)
        got, got_sha = cb.download_file_streamed(fc, "big.bin")
        self.assertEqual(got, payload)
        self.assertEqual(got_sha, res["sha256"])


if __name__ == "__main__":
    unittest.main()
