#!/usr/bin/env python3
"""Live KVM mTLS 1.3 + Compositor Consent Card + Agent Trust Domain test driver.

Usage: remote_mtls.py SERIAL_LOG MONITOR_SOCKET TIMEOUT_SECONDS PORT CERT_DIR

Drives a live CuBit Desktop + ccl-remote instance with provisioned ECDSA P-256
X.509 mTLS credentials in @system/tls/:
  1. Verifies ccl-remote starts in strict TLS 1.3 mTLS mode.
  2. Verifies an untrusted rogue client cert is rejected at the TLS 1.3 handshake.
  3. Verifies a plaintext TCP connection is rejected.
  4. Connects with the trusted Agent client cert (CN=claude-dev.agent.cubit.local)
     -> triggers Desktop's unspoofable Compositor Consent Card -> presses Esc
     via QEMU HMP monitor -> verifies zero-grant-before-consent (Unauthorized).
  5. Connects again with the trusted Agent client cert -> presses Enter via QEMU
     HMP monitor -> verifies procmgr mints an isolated Autonomous_Agent Trust
     Domain, hello succeeds over TLS 1.3 mTLS, and a follow-up CCL evaluation
     reuses the active Agent Zone without re-prompting.
  6. Presses Super+Shift+P (Pause / Dom.Freeze) -> verifies requests are denied
     while frozen -> presses Super+Shift+P (Resume / Dom.Unfreeze) -> verifies
     requests succeed again -> presses Super+Shift+W (Wipe / Dom.Revoke) ->
     verifies the Agent Zone is revoked.
"""
import http.client
import json
import os
import socket
import ssl
import sys
import threading
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / "tools" / "cubit-remote"))
sys.path.insert(0, str(HERE.parents[1] / "tools" / "cubit-bridge"))
import cubit_remote as cr  # noqa: E402
import cubit_bridge as cb  # noqa: E402
import tempfile  # noqa: E402

serial, monitor, timeout, port, cert_dir = (
    sys.argv[1], sys.argv[2], float(sys.argv[3]), int(sys.argv[4]), Path(sys.argv[5])
)
deadline = time.monotonic() + timeout
failures = 0


def check(condition, what):
    global failures
    print(("PASS: " if condition else "FAIL: ") + what, flush=True)
    if not condition:
        failures += 1


def hmp(command):
    with socket.socket(socket.AF_UNIX) as s:
        s.settimeout(3)
        s.connect(monitor)
        s.sendall((command + "\n").encode())
        time.sleep(0.05)


def keys(*names, pause=0.35):
    for name in names:
        hmp("sendkey " + name)
        time.sleep(pause)


def serial_bytes():
    try:
        return Path(serial).read_bytes()
    except OSError:
        return b""


def wait_for_serial(marker, seconds=15, count=1):
    end = min(deadline, time.monotonic() + seconds)
    while serial_bytes().count(marker) < count and time.monotonic() < end:
        time.sleep(0.2)
    return serial_bytes().count(marker) >= count


def main():
    # Wait for Desktop + ccl-remote TLS 1.3 mTLS listener
    while time.monotonic() < deadline:
        data = serial_bytes()
        if (b"TLS 1.3 mTLS active on port" in data
                and b"ccl-remote: listening on " in data
                and b"ccl-remote: ready" in data):
            break
        if b"CUBIT KERNEL PANIC" in data:
            break
        time.sleep(0.5)
    data = serial_bytes()
    ready = (b"TLS 1.3 mTLS active on port" in data
             and b"ccl-remote: listening on " in data
             and b"ccl-remote: ready" in data)
    check(ready, "ccl-remote booted in strict TLS 1.3 mTLS mode on CuBit Desktop")
    if not ready:
        return
    time.sleep(2.0)  # let Desktop finish initial paint

    ca = str(cert_dir / "remote-ca.pem")
    agent_tls = {
        "ca": ca,
        "cert": str(cert_dir / "agent-client.pem"),
        "key": str(cert_dir / "agent-client.key.pem"),
        "server_name": "cubit.local",
    }
    rogue_tls = {
        "ca": ca,
        "cert": str(cert_dir / "rogue-client.pem"),
        "key": str(cert_dir / "rogue-client.key.pem"),
        "server_name": "cubit.local",
    }
    zero_tok = bytes(cr.TOKEN_BYTES)

    # 1. Untrusted rogue client cert MUST be rejected at TLS 1.3 handshake
    rogue_rejected = False
    try:
        cr.exchange("127.0.0.1", port, zero_tok, "hello", timeout=10, tls=rogue_tls)
    except (OSError, cr.RemoteError):
        rogue_rejected = True
    check(rogue_rejected, "untrusted rogue X.509 client cert rejected at TLS 1.3 handshake")

    # 2. Plaintext TCP MUST be rejected when mTLS is active
    plain_rejected = False
    try:
        cr.exchange("127.0.0.1", port, zero_tok, "hello", timeout=5, tls=None)
    except (OSError, cr.RemoteError):
        plain_rejected = True
    check(plain_rejected, "plaintext TCP request rejected when mTLS is enabled")

    # 2b. Unauthenticated TLS 1.3 browser client: static Bridge UI loads (200),
    #     operational APIs (/api/topology, /api/eval, /api/sessions/revoke) fail closed (401)!
    def https_req(method, path, body=b"", client_cert=None, client_key=None):
        ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
        ctx.minimum_version = ssl.TLSVersion.TLSv1_3
        ctx.verify_mode = ssl.CERT_REQUIRED
        ctx.check_hostname = True
        ctx.load_verify_locations(cafile=ca)
        if client_cert and client_key:
            ctx.load_cert_chain(certfile=client_cert, keyfile=client_key)
        raw = socket.create_connection(("127.0.0.1", port), timeout=10)
        raw.settimeout(15)
        sock = ctx.wrap_socket(raw, server_hostname="cubit.local")
        try:
            hdrs = [f"{method} {path} HTTP/1.1", f"Host: cubit.local:{port}", "Connection: close"]
            if body:
                hdrs.append("Content-Type: application/json")
                hdrs.append(f"Content-Length: {len(body)}")
            sock.sendall(("\r\n".join(hdrs) + "\r\n\r\n").encode("ascii") + body)
            resp = http.client.HTTPResponse(sock)
            resp.begin()
            return resp.status, resp.read()
        finally:
            sock.close()

    try:
        st_idx, body_idx = https_req("GET", "/")
        st_bp, body_bp = https_req("GET", "/blueprint.js")
        st_drc, body_drc = https_req("GET", "/drc.js")
        st_auth, body_auth = https_req("GET", "/api/auth/status")
        st_topo, _ = https_req("GET", "/api/topology")
        st_eval, _ = https_req("POST", "/api/eval", b'{"source":"(+ 1 2)"}')
        st_spawn, _ = https_req("POST", "/api/zones/spawn", b'{"label":"Rogue"}')
        st_rev, _ = https_req("POST", "/api/sessions/revoke", b'{"fp":"0000000000000000"}')
        st_wl, _ = https_req("GET", "/api/workloads")
        st_bp_api, _ = https_req("GET", "/api/blueprint")
        st_str, _ = https_req("GET", "/api/stream?topic=topology")
        auth_json = json.loads(body_auth.decode("utf-8", "replace"))
        check(st_idx == 200 and b"CuBit Bridge" in body_idx and st_bp == 200 and b"BlueprintCanvas" in body_bp and st_drc == 200 and b"runDRC" in body_drc,
              "unauthenticated TLS 1.3 serves CuBit Bridge Blueprint HTML, blueprint.js, and drc.js (200)")
        check(st_auth == 200 and auth_json.get("authenticated") is False,
              "unauthenticated TLS 1.3 GET /api/auth/status reports authenticated=false")
        check(st_topo == 401 and st_eval == 401 and st_spawn == 401 and st_rev == 401 and st_wl == 401 and st_bp_api == 401 and st_str == 401,
              "unauthenticated operational Bridge APIs (/api/topology, /api/eval, /api/zones/spawn, /api/sessions/revoke, /api/workloads, /api/blueprint, /api/stream) fail closed (401)")
    except Exception as exc:
        check(False, f"unauthenticated Bridge HTTPS gate check raised {exc!r}")

    # 2c. Config-driven read-only Auditor cert (CN=auditor.local -> bridge.principal.30-auditor):
    #     authenticates headless, can observe topology & logs, gets 403 on all mutations!
    aud_cert = str(cert_dir / "auditor-client.pem")
    aud_key = str(cert_dir / "auditor-client.key.pem")
    auditor_fp = ""
    try:
        st_at, body_at = https_req("GET", "/api/topology", client_cert=aud_cert, client_key=aud_key)
        aud_topo = json.loads(body_at.decode("utf-8", "replace")) if st_at == 200 else {}
        aud_v = aud_topo.get("viewer", {})
        auditor_fp = aud_topo.get("peer", {}).get("fp", "")
        aud_zones = aud_topo.get("zones", [])
        aud_procs = aud_topo.get("processes", [])
        aud_home = next((z for z in aud_zones if z.get("label") == "Home"), None)
        aud_rem = next((p for p in aud_procs if "ccl-remote" in p.get("name", "")), None)
        check(st_at == 200 and aud_v.get("can_observe") is True
              and aud_v.get("visibility") == "host"
              and aud_v.get("can_mutate_zones") is False
              and aud_v.get("can_deploy") is False
              and aud_v.get("can_files") is False
              and aud_v.get("can_builds") is False,
              f"config-driven auditor.local authenticated read-only headless via mTLS (fp={auditor_fp}, vis={aud_v.get('visibility')})")
        check(aud_home is not None and "storage_root" in aud_home and isinstance(aud_home.get("roles"), dict) and aud_home.get("principal") == "owner",
              f"host-wide auditor.local sees Home Zone with 5-W Op_Domain_Authority capability wires ({aud_home.get('storage_root') if aud_home else 'missing'})")
        check(aud_rem is not None and "8445" in (aud_rem.get("net_summary") or "") and "@nvme:0" in (aud_rem.get("fs_summary") or ""),
              f"host-wide auditor.local sees per-process Network & FS layer scopes (net={aud_rem.get('net_summary') if aud_rem else '?'}, fs={aud_rem.get('fs_summary') if aud_rem else '?'})")
        st_al, _ = https_req("GET", "/api/logs?service=procmgr", client_cert=aud_cert, client_key=aud_key)
        st_as, _ = https_req("POST", "/api/zones/spawn", b'{"label":"AuditRogue"}', client_cert=aud_cert, client_key=aud_key)
        st_ar, _ = https_req("POST", "/api/sessions/revoke", b'{"fp":"deadbeefdeadbeef"}', client_cert=aud_cert, client_key=aud_key)
        st_af, _ = https_req("GET", "/api/files", client_cert=aud_cert, client_key=aud_key)
        check(st_al == 200 and st_as == 403 and st_ar == 403 and st_af == 403,
              f"auditor.local allowed /api/logs (200) and denied mutations/files (spawn={st_as}, revoke={st_ar}, files={st_af})")
    except Exception as exc:
        check(False, f"config-driven auditor.local check raised {exc!r}")

    # 3. Trusted Agent cert -> Consent Card opens -> Esc DENY -> Unauthorized
    deny_result = {}

    def call_hello(out_dict):
        try:
            host = cr.Host("mtls-agent", "127.0.0.1", port, zero_tok, tls=agent_tls)
            out_dict["res"] = cr.hello_full(host)
        except Exception as exc:
            out_dict["err"] = exc

    t1 = threading.Thread(target=call_hello, args=(deny_result,))
    t1.start()
    opened1 = wait_for_serial(b"desktop: agent consent card opened for claude-dev.agent.cubit.local", seconds=15, count=1)
    check(opened1, "trusted mTLS agent cert opened unspoofable Desktop Consent Card")
    if opened1:
        time.sleep(0.5)
        keys("esc")
    t1.join(timeout=20)
    denied_log = wait_for_serial(b"desktop: agent consent DENIED", seconds=8, count=1)
    check(denied_log and isinstance(deny_result.get("err"), cr.RemoteError)
          and deny_result["err"].status == 2,
          "Esc denied Consent Card and enforced zero-grant-before-consent (Unauthorized)")

    # 4. Trusted Agent cert -> Consent Card opens -> '2' (uncheck Upgrade_Apps) + Enter
    #    -> Zone-Scoped Autonomous_Agent Trust Domain minted!
    approve_result = {}
    t2 = threading.Thread(target=call_hello, args=(approve_result,))
    t2.start()
    opened2 = wait_for_serial(b"desktop: agent consent card opened for claude-dev.agent.cubit.local", seconds=15, count=2)
    check(opened2, "second connection re-opened Desktop Consent Card")
    if opened2:
        time.sleep(0.5)
        keys("2", "ret")
    t2.join(timeout=20)
    approved_log = wait_for_serial(b"desktop: agent consent APPROVED -> Agent Zone minted", seconds=8, count=1)
    check(approved_log and "res" in approve_result,
          "Enter approved Consent Card, minted Autonomous_Agent Trust Domain, and mTLS hello succeeded (%r)"
          % (approve_result.get("res") or approve_result.get("err"),))
    if "res" not in approve_result:
        return

    # 5. Follow-up CCL eval over persistent TLS 1.3 mTLS reuses BOTH the active
    #    Agent Zone (no re-prompt) AND the single TLS 1.3 connection!
    host = cr.Host("mtls-agent", "127.0.0.1", port, zero_tok, tls=agent_tls)
    try:
        cr.hello(host)
        sock_before = host._sock
        ok, text = cr.evaluate(host, "(proc.list)")
        sock_after = host._sock
        eval_ok = ok and "desktop.svc" in text
        reused_tls = sock_before is not None and sock_before is sock_after
    except Exception as exc:
        eval_ok, reused_tls, text = False, False, repr(exc)
    check(eval_ok, "follow-up mTLS CCL eval succeeded reusing active Agent Zone (no re-prompt)")
    check(reused_tls, "persistent TLS 1.3 mTLS reused one connection across hello + eval")
    host.close()

    # 5b. Authenticated mTLS Bridge HTTPS JSON APIs — Zone-Scoped isolation!
    #     Default Consent Card Enter approves Build_Test ONLY (no Upgrade_Apps),
    #     so server-side SPARK Bridge_Policy enforces visibility="zone":
    #     sees System + own Agent Zone, MUST NOT see owner's Home Zone or auditor.local's session!
    try:
        topo = host.http_json("GET", "/api/topology")
        zones = topo.get("zones", [])
        procs = topo.get("processes", [])
        proc_names = [p.get("name", "") for p in procs]
        viewer = topo.get("viewer", {})
        sessions = topo.get("sessions", [])
        home_zone = next((z for z in zones if z.get("label") == "Home"), None)
        aud_in_sess = any(s.get("name") == "auditor.local" for s in sessions)
        check(len(zones) >= 2 and "desktop.svc" in proc_names and topo.get("peer", {}).get("auth") == "mtls",
              f"zone-scoped mTLS GET /api/topology returned System + Agent Trust Domains ({len(zones)} zones, {len(procs)} procs)")
        check(viewer.get("visibility") == "zone" and home_zone is None and not aud_in_sess,
              f"SPARK Bridge_Policy server-side Zone scoping hid Home Zone and auditor.local session (vis={viewer.get('visibility')}, sessions={len(sessions)})")
        # Non-elevated Agent must be denied POST /api/sessions/revoke (403)
        st_agent_rev, _ = https_req(
            "POST", "/api/sessions/revoke",
            json.dumps({"fp": auditor_fp}).encode("utf-8"),
            client_cert=agent_tls["cert"], client_key=agent_tls["key"],
        )
        check(st_agent_rev == 403,
              f"non-elevated zone-scoped Agent denied POST /api/sessions/revoke (HTTP {st_agent_rev})")
        ev = host.http_json("POST", "/api/eval", {"source": "(+ 20 22)"})
        check(ev.get("ok") is True and "42" in ev.get("result", ""),
              f"mTLS POST /api/eval returned typed CCL result ({ev!r})")
        ev_time = host.http_json("POST", "/api/eval", {"source": "time"})
        ev_zones = host.http_json("POST", "/api/eval", {"source": "zones"})
        ev_pipe = host.http_json("POST", "/api/eval", {"source": "ps |> count"})
        check(ev_time.get("ok") is True and "Integer:" in ev_time.get("result", ""),
              f"CCL Console Prelude `time` works over Bridge ({ev_time!r})")
        check(ev_zones.get("ok") is True and "System" in ev_zones.get("result", ""),
              f"CCL Console Prelude `zones` works over Bridge ({ev_zones.get('result', '')[:80]!r})")
        check(ev_pipe.get("ok") is True and "Integer:" in ev_pipe.get("result", ""),
              f"CCL Console Prelude pipeline `ps |> count` works over Bridge ({ev_pipe!r})")
        ev_ps = host.http_json("POST", "/api/eval", {"source": "ps"})
        ps_cid = ev_ps.get("cell_id", 0)
        ev_re = host.http_json("POST", "/api/eval", {"cell": str(ps_cid)}) if ps_cid else {}
        check(ps_cid > 0 and ev_ps.get("watch") == "processes" and ev_re.get("ok") is True and ev_re.get("cell_id") == ps_cid,
              f"reactive cell %{ps_cid} watch=processes + in-place re-eval works (changed={ev_re.get('changed')})")
    except Exception as exc:
        check(False, f"mTLS Bridge HTTPS API check raised {exc!r}")

    # 6. Pause (Super+Shift+P -> Dom.Freeze) -> denies requests; Resume -> restores; Wipe -> revokes
    keys("meta_l-shift-p")
    paused_log = wait_for_serial(b"desktop: agent zone PAUSED (Frozen)", seconds=8, count=1)
    check(paused_log, "Super+Shift+P paused/froze Agent Trust Domain (Dom.Freeze)")
    paused_denied = False
    try:
        cr.hello(host)
    except cr.RemoteError as e:
        paused_denied = (e.status == 2)
    check(paused_denied, "mTLS request denied while Agent Trust Domain is Paused/Frozen")

    keys("meta_l-shift-p")
    resumed_log = wait_for_serial(b"desktop: agent zone RESUMED (Unfrozen)", seconds=8, count=1)
    check(resumed_log, "Super+Shift+P resumed/unfroze Agent Trust Domain (Dom.Unfreeze)")
    resumed_ok = False
    try:
        cr.hello(host)
        resumed_ok = True
    except (OSError, cr.RemoteError):
        resumed_ok = False
    host.close()
    check(resumed_ok, "mTLS request succeeded after Agent Trust Domain resumed")

    keys("meta_l-shift-w")
    wiped_log = wait_for_serial(b"desktop: agent zone WIPED (Revoked)", seconds=8, count=1)
    check(wiped_log, "Super+Shift+W wiped/revoked Agent Trust Domain (Dom.Revoke)")

    # Verify post-Wipe connection requires fresh human consent (cannot reuse revoked Agent Zone).
    # Press 'ret' (keeping default Upgrade_Apps checked) to grant elevated host-wide approval and
    # test live POST /api/sessions/revoke immediately revoking auditor.local!
    post_wipe = {}
    t3 = threading.Thread(target=call_hello, args=(post_wipe,))
    t3.start()
    opened3 = wait_for_serial(b"desktop: agent consent card opened for claude-dev.agent.cubit.local", seconds=12, count=3)
    check(opened3, "post-Wipe connection required fresh Consent Card (revoked Agent Zone cannot be reused)")
    if opened3:
        time.sleep(0.4)
        keys("ret")
    t3.join(timeout=15)
    elev_ok = "res" in post_wipe
    check(elev_ok, "Consent Card Enter (with Upgrade_Apps checked) granted elevated scope")
    if elev_ok and auditor_fp:
        try:
            elev_host = cr.Host("mtls-elev", "127.0.0.1", port, zero_tok, tls=agent_tls)
            rev = elev_host.http_json("POST", "/api/sessions/revoke", {"fp": auditor_fp})
            st_post_rev, _ = https_req("GET", "/api/topology", client_cert=aud_cert, client_key=aud_key)
            topo2 = elev_host.http_json("GET", "/api/topology")
            elev_host.close()
            aud_sess = next((s for s in topo2.get("sessions", []) if s.get("fp") == auditor_fp), None)
            acts2 = [a.get("action") for a in topo2.get("activity", [])]
            check(rev.get("ok") is True and rev.get("revoked") is True and st_post_rev == 401
                  and topo2.get("viewer", {}).get("visibility") == "host"
                  and aud_sess is not None and aud_sess.get("revoked") is True
                  and "session.revoke" in acts2 and "auth.revoked" in acts2,
                  f"elevated POST /api/sessions/revoke revoked auditor.local (post-revoke HTTP={st_post_rev}, audit logged)")

            # 7. BRIDGE-002 Milestone 2: Live GitOps `cubit-bridge apply` + real workload supervision + config.svc persistence!
            bp_ccl = (
                '(system-config v1\n'
                '  (setting "trust.zone.10-api-worker"\n'
                '    (Trust_Zone label => "API-Worker" principal => Zone_Principal.Standard_User\n'
                '      color => (Zone_RGB red => 56 green => 189 blue => 248)\n'
                '      storage => (Zone_Storage home => "@system/zones/api-worker")\n'
                '      network => (Zone_Net profile => Zone_Network.Public_Web lan => false listen_first => 8080 listen_last => 8080)\n'
                '      shielded => true headless => true\n'
                '      workload => "sleep.app" restart => "always"\n'
                '      roles => "filesystem network-stack tls config"))\n'
                ')\n'
            )
            with tempfile.TemporaryDirectory() as td:
                bp_path = Path(td) / "service.ccl"
                bp_path.write_text(bp_ccl, encoding="utf-8")
                cli_base = [
                    "--host", "127.0.0.1", "--port", str(port),
                    "--tls-ca", ca, "--tls-cert", agent_tls["cert"], "--tls-key", agent_tls["key"],
                    "--server-name", "cubit.local",
                ]
                rc_apply = cb.main(cli_base + ["apply", str(bp_path)])
                check(rc_apply == 0, f"headless GitOps `cubit-bridge apply` converged API-Worker + sleep.app (rc={rc_apply})")

                # Verify live Zone + real running sleep.app inside API-Worker + config.svc persistence
                elev_host2 = cr.Host("mtls-elev2", "127.0.0.1", port, zero_tok, tls=agent_tls)
                topo3 = elev_host2.http_json("GET", "/api/topology")
                bp_store = elev_host2.http_json("GET", "/api/blueprint")
                api_zone = next((z for z in topo3.get("zones", []) if z.get("label") == "API-Worker"), None)
                api_dom = api_zone["id"] if api_zone else ""
                api_proc = next((p for p in topo3.get("processes", []) if p.get("name") == "sleep.app" and p.get("domain") == api_dom), None)
                api_wl = next((w for w in topo3.get("workloads", []) if w.get("zone") == "API-Worker" and w.get("program") == "sleep.app"), None)
                bp_entry = next((e for e in bp_store.get("entries", []) if "api-worker" in e.get("key", "")), None)
                check(api_zone is not None and api_proc is not None and api_wl is not None and api_wl.get("state") == "running",
                      f"live signed sleep.app is running & supervised inside spawned API-Worker Zone (dom={api_dom}, wl={api_wl})")
                check(bp_entry is not None and "workload=sleep.app" in bp_entry.get("spec", ""),
                      f"deployed Blueprint persisted durably in config.svc ({bp_entry})")

                # Second plan must report 0 changes (in_sync == True)!
                parsed_bp = cb.parse_blueprint_ccl(bp_ccl)
                plan_after = cb.compute_plan(parsed_bp["zones"], topo3.get("zones", []), topo3.get("workloads", []))
                check(plan_after["in_sync"] and plan_after["total_actions"] == 0,
                      f"post-apply `cubit-bridge plan` converged cleanly (0 changes)")

                # Clean up: revoke API-Worker (also stops supervised sleep.app and removes config.svc blueprint entry)
                if api_zone:
                    elev_host2.http_json("POST", "/api/zones/revoke", {"domain": api_dom, "label": "API-Worker"})
                    bp_after = elev_host2.http_json("GET", "/api/blueprint")
                    still_there = any("api-worker" in e.get("key", "") for e in bp_after.get("entries", []))
                    check(not still_there, "revoking API-Worker stopped workload and removed persisted config.svc Blueprint entry")
                elev_host2.close()

            # 8. BRIDGE-002 Milestone 3: Live netstack.svc sockets, CPU/RAM host_telemetry,
            #    SSE /api/stream, and >32 KiB chunked SHA-256 file upload + streamed download!
            bclient = cb.BridgeClient("127.0.0.1", port, ca, agent_tls["cert"], agent_tls["key"], "cubit.local")
            socks = topo3.get("sockets", [])
            ht = topo3.get("host_telemetry", {})
            has_8445 = any(s.get("local_port") == 8445 for s in socks)
            check(len(socks) >= 1 and has_8445,
                  f"live netstack.svc NM.Socket_List reported {len(socks)} socket(s) including TCP :8445")
            check(ht.get("cpu_available") is True and ht.get("ram_total_bytes", 0) > 0 and ht.get("active_sockets", 0) >= 1,
                  f"live host_telemetry reported CPU={ht.get('cpu_pct')}% ({ht.get('cpus')}), RAM={ht.get('ram_used_pct')}% of {ht.get('ram_total_bytes')}B, sockets={ht.get('active_sockets')}")

            st_sse, hdr_sse, body_sse = bclient.request_raw("GET", "/api/stream?topic=topology&count=1")
            sse_txt = body_sse.decode("utf-8", "replace")
            sse_data_line = next((ln[6:] for ln in sse_txt.splitlines() if ln.startswith("data: ")), "")
            sse_json = json.loads(sse_data_line) if sse_data_line else {}
            check(st_sse == 200 and "text/event-stream" in hdr_sse.get("content-type", "")
                  and "event: topology" in sse_txt and isinstance(sse_json.get("zones"), list),
                  f"live SSE GET /api/stream?topic=topology streamed valid text/event-stream ({len(body_sse)} bytes)")

            big_payload = (b"CuBit-Bridge-M3-Chunked-Transfer-Test-0123456789\n" * 1700)  # ~83 KiB (3 chunks)
            up_res = cb.upload_file_chunked(bclient, "m3-chunked.bin", big_payload, chunk_size=32_768)
            got_bytes, got_sha = cb.download_file_streamed(bclient, "m3-chunked.bin")
            check(up_res.get("ok") is True and up_res.get("chunks") == 3
                  and got_bytes == big_payload and got_sha == up_res.get("sha256"),
                  f"chunked HTTPS upload & streamed download verified {len(big_payload)} bytes (3 chunks, SHA-256={got_sha[:16]}...)")
        except Exception as exc:
            check(False, f"elevated session revocation check raised {exc!r}")


try:
    main()
finally:
    try:
        hmp("quit")
    except OSError:
        pass

sys.exit(1 if failures else 0)
