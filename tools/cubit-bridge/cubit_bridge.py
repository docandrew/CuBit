#!/usr/bin/env python3
"""CuBit Bridge — Headless GitOps CLI (lint / plan / apply / export / status).

Parity with the CuBit Bridge CAD Workbench (.ccl Blueprint round-trip,
DRC-001..DRC-009 architectural linter, declarative convergence plan, and
live TLS 1.3 mTLS apply with real workload supervision & config.svc persistence).
Zero external dependencies (Python 3 stdlib only).
"""
import argparse
import hashlib
import http.client
import json
import os
import re
import socket
import ssl
import sys
import urllib.parse
from pathlib import Path


def slugify_zone(label: str) -> str:
    s = re.sub(r"[^a-z0-9]+", "-", str(label or "zone").lower()).strip("-")
    return s or "zone"


def hex_to_rgb(hex_str: str):
    m = re.match(r"^#?([0-9a-fA-F]{6})$", str(hex_str or "").strip())
    if not m:
        return (37, 99, 235)
    n = int(m.group(1), 16)
    return ((n >> 16) & 255, (n >> 8) & 255, n & 255)


def rgb_to_hex(r: int, g: int, b: int) -> str:
    c = lambda v: max(0, min(255, int(v)))
    return f"#{c(r):02x}{c(g):02x}{c(b):02x}"


def is_system_zone(z: dict) -> bool:
    if not z:
        return False
    return bool(
        z.get("is_system")
        or str(z.get("label", "")).lower() == "system"
        or str(z.get("id", "")).lower() in ("0x0000000000000001", "0x0001000000000001")
    )


def net_mode_of(z: dict) -> str:
    if z.get("network_mode"):
        return str(z["network_mode"]).lower()
    if not z.get("allow_net", False):
        return "none"
    return "full" if z.get("allow_lan", False) else "web"


def _principal_enum(p: str) -> str:
    return {
        "owner": "Zone_Principal.Machine_Owner",
        "admin": "Zone_Principal.Admin_User",
        "agent": "Zone_Principal.Autonomous_Agent",
        "guest": "Zone_Principal.Ephemeral_Guest",
    }.get(str(p or "user").lower(), "Zone_Principal.Standard_User")


def _parse_principal_enum(tok: str) -> str:
    t = str(tok or "").lower()
    for k in ("owner", "admin", "agent", "guest"):
        if k in t:
            return k
    return "user"


def _network_enum(mode: str) -> str:
    if mode == "none":
        return "Zone_Network.None"
    if mode == "web":
        return "Zone_Network.Public_Web"
    return "Zone_Network.Full"


def normalize_zone(z: dict) -> dict:
    net_mode = net_mode_of(z)
    roles_in = z.get("roles") or {}
    headless = bool(z.get("headless") or z.get("allow_desktop") is False)
    return {
        "id": z.get("id", f"planned:{slugify_zone(z.get('label', 'zone'))}"),
        "parent": z.get("parent", "0x0000000000000001"),
        "label": str(z.get("label") or "Zone"),
        "color": str(z.get("color") or "#10b981"),
        "principal": str(z.get("principal") or "user").lower(),
        "auth_level": str(z.get("auth_level") or ("hwkey" if z.get("require_hw") else "none")).lower(),
        "network_mode": net_mode,
        "allow_net": net_mode != "none",
        "allow_lan": net_mode == "full",
        "allow_desktop": not headless,
        "headless": headless,
        "shielded": bool(z.get("shielded", False)),
        "ephemeral": bool(z.get("ephemeral", False)),
        "frozen": bool(z.get("frozen", False)),
        "allow_write": z.get("allow_write", True) is not False,
        "system_ro": z.get("system_ro", True) is not False,
        "require_hw": bool(z.get("require_hw", False)),
        "allow_debug": bool(z.get("allow_debug", False) or roles_in.get("debug", False)),
        "storage_root": str(z.get("storage_root") or f"@system/zones/{slugify_zone(z.get('label', 'zone'))}"),
        "sub_path": str(z.get("sub_path") or ""),
        "listen_first": int(z.get("listen_first") or 0),
        "listen_last": int(z.get("listen_last") or z.get("listen_first") or 0),
        "max_connections": int(z.get("max_connections") or (0 if net_mode == "none" else 64 if net_mode == "web" else 256)),
        "workload": str(z.get("workload") or "").strip(),
        "restart": str(z.get("restart") or "on-failure").strip().lower(),
        "roles": {
            "desktop": not headless,
            "filesystem": True,
            "netstack": net_mode != "none",
            "mixer": bool(roles_in.get("mixer", False)),
            "config": True,
            "secrets": bool(roles_in.get("secrets", False)),
            "printer": bool(roles_in.get("printer", False)),
            "debug": bool(roles_in.get("debug", False) or z.get("allow_debug", False)),
        },
    }


def _strip_comments(src: str) -> str:
    out = []
    in_str = False
    i = 0
    n = len(src)
    while i < n:
        ch = src[i]
        if ch == '"' and (i == 0 or src[i - 1] != "\\"):
            in_str = not in_str
            out.append(ch)
        elif ch == "#" and not in_str:
            while i < n and src[i] != "\n":
                i += 1
            if i < n:
                out.append("\n")
        else:
            out.append(ch)
        i += 1
    return "".join(out)


def parse_blueprint_ccl(text: str):
    """Parse declarative (Trust_Zone ...) declarations from a CuBit .ccl Blueprint."""
    clean = _strip_comments(text)
    errors = []
    zones = []

    depth = 0
    in_str = False
    for idx, ch in enumerate(clean):
        if ch == '"' and (idx == 0 or clean[idx - 1] != "\\"):
            in_str = not in_str
        elif not in_str:
            if ch == "(":
                depth += 1
            elif ch == ")":
                depth -= 1
                if depth < 0:
                    errors.append("Unmatched closing parenthesis ')' in .ccl Blueprint.")
                    break
    if depth > 0:
        errors.append(f"Unclosed parenthesis in .ccl Blueprint ({depth} open).")
    if in_str:
        errors.append("Unterminated string literal in .ccl Blueprint.")
    if errors:
        return {"ok": False, "zones": [], "errors": errors}

    # Extract balanced (Trust_Zone ...) forms
    pos = 0
    while True:
        m = re.search(r"\(\s*Trust_Zone\b", clean[pos:])
        if not m:
            break
        start = pos + m.start()
        d = 0
        s_in = False
        end = start
        while end < len(clean):
            c = clean[end]
            if c == '"' and (end == 0 or clean[end - 1] != "\\"):
                s_in = not s_in
            elif not s_in:
                if c == "(":
                    d += 1
                elif c == ")":
                    d -= 1
                    if d == 0:
                        break
            end += 1
        block = clean[start : end + 1]
        pos = end + 1

        def get_str(key, default=""):
            mm = re.search(rf'\b{re.escape(key)}\s*=>\s*"((?:[^"\\]|\\.)*)"', block)
            return mm.group(1) if mm else default

        def get_bool(key, default=False):
            mm = re.search(rf"\b{re.escape(key)}\s*=>\s*(true|false)\b", block, re.IGNORECASE)
            if not mm:
                return default
            return mm.group(1).lower() == "true"

        def get_num(key, default=0):
            mm = re.search(rf"\b{re.escape(key)}\s*=>\s*(\d+)\b", block)
            return int(mm.group(1)) if mm else default

        def get_enum(key, default=""):
            mm = re.search(rf"\b{re.escape(key)}\s*=>\s*([A-Za-z0-9_.-]+)", block)
            return mm.group(1) if mm else default

        label = get_str("label")
        if not label:
            errors.append("Trust_Zone block is missing required `label => \"...\"`.")
            continue

        r = get_num("red", 16)
        g = get_num("green", 185)
        b = get_num("blue", 129)
        net_enum = get_enum("profile", "Zone_Network.None").lower()
        lan = get_bool("lan", False)
        if "none" in net_enum:
            net_mode = "none"
        elif "public" in net_enum or "web" in net_enum:
            net_mode = "full" if lan else "web"
        else:
            net_mode = "full" if lan else "web"

        auth_enum = get_enum("auth", "").lower()
        require_hw = "hardware" in auth_enum or "hwkey" in auth_enum
        auth_level = (
            "hwkey" if require_hw
            else "mfa" if "mfa" in auth_enum
            else "password" if "password" in auth_enum
            else "none"
        )
        roles_str = get_str("roles", "")
        roles_set = set(roles_str.split())

        zones.append(normalize_zone({
            "label": label,
            "principal": _parse_principal_enum(get_enum("principal", "Zone_Principal.Standard_User")),
            "color": rgb_to_hex(r, g, b),
            "network_mode": net_mode,
            "shielded": get_bool("shielded", False),
            "headless": get_bool("headless", False),
            "frozen": get_bool("frozen", False),
            "ephemeral": get_bool("ephemeral", False),
            "allow_write": get_bool("write", True),
            "system_ro": get_bool("sys_ro", True),
            "require_hw": require_hw,
            "auth_level": auth_level,
            "allow_debug": get_bool("debug", False) or ("debug-session" in roles_set),
            "storage_root": get_str("home", f"@system/zones/{slugify_zone(label)}"),
            "sub_path": get_str("sub_path", ""),
            "listen_first": get_num("listen_first", 0),
            "listen_last": get_num("listen_last", get_num("listen_first", 0)),
            "max_connections": get_num("max_conn", 0 if net_mode == "none" else 64),
            "workload": get_str("workload", ""),
            "restart": get_str("restart", "on-failure"),
            "roles": {
                "desktop": not get_bool("headless", False),
                "filesystem": True,
                "netstack": net_mode != "none",
                "mixer": "mixer" in roles_set,
                "config": True,
                "secrets": "secrets" in roles_set,
                "printer": "printer" in roles_set,
                "debug": ("debug-session" in roles_set) or get_bool("debug", False),
            },
        }))

    seen = set()
    for z in zones:
        k = z["label"].lower()
        if k in seen:
            errors.append(f'Duplicate Trust_Zone label "{z["label"]}".')
        seen.add(k)

    return {"ok": len(errors) == 0, "zones": zones, "errors": errors}


def serialize_zone_ccl(z: dict, index: int = 10) -> str:
    d = normalize_zone(z)
    slug = slugify_zone(d["label"])
    r, g, b = hex_to_rgb(d["color"])
    key = f"trust.zone.{index:02d}-{slug}"

    st = [f'home => "{d["storage_root"]}"']
    if d["sub_path"]:
        st.append(f'sub_path => "{d["sub_path"]}"')
    if not d["allow_write"]:
        st.append("write => false")
    if not d["system_ro"]:
        st.append("sys_ro => false")
    if d["ephemeral"]:
        st.append("ephemeral => true")

    net = [f'profile => {_network_enum(d["network_mode"])}', f'lan => {"true" if d["allow_lan"] else "false"}']
    if d["listen_first"] > 0:
        net.append(f'listen_first => {d["listen_first"]}')
        net.append(f'listen_last => {d["listen_last"] or d["listen_first"]}')
    if d["max_connections"] > 0:
        net.append(f'max_conn => {d["max_connections"]}')

    unlock = []
    if d["require_hw"] or d["auth_level"] == "hwkey":
        unlock.append("auth => Zone_Auth.Hardware_Key")
    elif d["auth_level"] == "password":
        unlock.append("auth => Zone_Auth.Password")
    elif d["auth_level"] == "mfa":
        unlock.append("auth => Zone_Auth.Federated_MFA")

    flags = []
    if d["shielded"]:
        flags.append("shielded => true")
    if d["headless"]:
        flags.append("headless => true")
    if d["frozen"]:
        flags.append("frozen => true")
    if d["allow_debug"]:
        flags.append("debug => true")

    roles = []
    if d["roles"]["desktop"]:
        roles.append("desktop")
    roles.append("filesystem")
    if d["allow_net"]:
        roles.extend(["network-stack", "tls"])
    roles.append("config")
    if d["roles"]["secrets"]:
        roles.append("secrets")
    if d["roles"]["debug"]:
        roles.append("debug-session")

    lines = [
        f'  (setting "{key}"',
        f'    (Trust_Zone label => "{d["label"]}" principal => {_principal_enum(d["principal"])}',
        f"      color => (Zone_RGB red => {r} green => {g} blue => {b})",
        f'      storage => (Zone_Storage {" ".join(st)})',
        f'      network => (Zone_Net {" ".join(net)})',
    ]
    if unlock:
        lines.append(f'      unlock => (Zone_Unlock {" ".join(unlock)})')
    if flags:
        lines.append(f'      {" ".join(flags)}')
    if d["workload"]:
        lines.append(f'      workload => "{d["workload"]}" restart => "{d["restart"]}"')
    lines.append(f'      roles => "{" ".join(dict.fromkeys(roles))}"))')
    return "\n".join(lines)


def serialize_blueprint_ccl(topology: dict) -> str:
    zones = [z for z in topology.get("zones", []) if not is_system_zone(z)]
    workloads = topology.get("workloads", [])
    wl_by_dom = {w.get("domain"): w for w in workloads if w.get("state") in ("running", "restarting")}
    lines = [
        "# CuBit Declarative Architecture Blueprint (.ccl)",
        f'# Exported from live CuBit host (uptime {int(topology.get("uptime_ms", 0)) // 1000}s)',
        "(system-config v1",
        '  (setting "trust.policy" (Trust_Policy admin_min_auth => Policy_Auth.Password))',
        "",
    ]
    idx = 10
    for z in zones:
        merged = dict(z)
        w = wl_by_dom.get(z.get("id"))
        if w:
            merged["workload"] = w.get("program", "")
            merged["restart"] = w.get("policy", "on-failure")
        lines.append(serialize_zone_ccl(merged, idx))
        idx += 10
    lines.append(")")
    return "\n".join(lines) + "\n"


def run_drc(zones: list, parse_errors=None) -> dict:
    """Infrastructure Design Rule Check (parity with cubit-bridge-ui/drc.js)."""
    findings = []
    for i, err in enumerate(parse_errors or []):
        findings.append({"rule": "DRC-009", "severity": "error", "zone": "system", "title": "Invalid .ccl Declaration", "detail": err})

    counts = {}
    for z in zones:
        if is_system_zone(z):
            continue
        k = z["label"].lower()
        counts[k] = counts.get(k, 0) + 1

    for raw in zones:
        if is_system_zone(raw):
            continue
        z = normalize_zone(raw)
        label = z["label"]
        principal = z["principal"]
        is_agent = principal == "agent" or "agent" in label.lower()
        net_mode = z["network_mode"]
        has_wan = net_mode != "none"
        has_lan = net_mode == "full"
        has_write = z["allow_write"]
        has_secrets = z["roles"]["secrets"]
        has_debug = z["allow_debug"]
        has_listen = z["listen_first"] > 0

        if counts.get(label.lower(), 0) > 1:
            findings.append({"rule": "DRC-009", "severity": "error", "zone": label, "title": f'Duplicate Zone name "{label}"', "detail": "Two Trust Zones share the same label."})

        if is_agent and has_write and has_wan:
            findings.append({"rule": "DRC-001", "severity": "error", "zone": label, "title": f'Exfiltration Path on "{label}"', "detail": "Autonomous Agent zone combines writable storage with outbound WAN egress."})

        if has_listen and not z["shielded"] and not z["headless"] and principal != "owner":
            findings.append({"rule": "DRC-002", "severity": "error", "zone": label, "title": f'Unshielded Inbound Listener on "{label}"', "detail": f'Exposes inbound port :{z["listen_first"]} without headless+shielded isolation.'})

        if has_secrets and (is_agent or not z["shielded"]):
            findings.append({"rule": "DRC-003", "severity": "warn", "zone": label, "title": f'Secrets Vault Exposed in "{label}"', "detail": "Secrets role granted to an unshielded or agent zone."})

        if has_lan and has_debug and principal != "owner":
            findings.append({"rule": "DRC-004", "severity": "warn", "zone": label, "title": f'LAN + Debug Scope on "{label}"', "detail": "Combines LAN access with debug-session."})

        if z["frozen"]:
            findings.append({"rule": "DRC-005", "severity": "info", "zone": label, "title": f'Zone "{label}" is Frozen', "detail": "Zone is declared frozen."})

        if z["ephemeral"] and has_secrets:
            findings.append({"rule": "DRC-006", "severity": "warn", "zone": label, "title": f'Ephemeral Zone "{label}" holds Secrets', "detail": "Ephemeral zone requests secrets vault access."})

    errors = sum(1 for f in findings if f["severity"] == "error")
    warns = sum(1 for f in findings if f["severity"] == "warn")
    return {"findings": findings, "error_count": errors, "warn_count": warns}


def compute_plan(desired_zones: list, live_zones: list, live_workloads=None, prune: bool = False) -> dict:
    """Compute declarative convergence actions from desired .ccl vs. live CuBit."""
    live_user = [z for z in live_zones if not is_system_zone(z)]
    live_by_label = {str(z.get("label", "")).lower(): z for z in live_user}
    desired_by_label = {z["label"].lower(): z for z in desired_zones if not is_system_zone(z)}

    active_wl_keys = set()
    for w in live_workloads or []:
        if w.get("state") in ("running", "restarting"):
            active_wl_keys.add((str(w.get("domain", "")).lower(), str(w.get("program", ""))))

    spawns = []
    launches = []
    freezes = []
    unfreezes = []
    revokes = []

    for key, dz in desired_by_label.items():
        lz = live_by_label.get(key)
        if lz is None:
            spawns.append(dz)
        else:
            if bool(dz["frozen"]) != bool(lz.get("frozen", False)):
                (freezes if dz["frozen"] else unfreezes).append(lz)
            if dz["workload"]:
                if (str(lz.get("id", "")).lower(), dz["workload"]) not in active_wl_keys:
                    launches.append({"domain": lz["id"], "zone": lz["label"], "program": dz["workload"], "restart": dz["restart"]})

    if prune:
        for key, lz in live_by_label.items():
            if key not in desired_by_label and str(lz.get("principal", "")).lower() != "owner":
                revokes.append(lz)

    total = len(spawns) + len(launches) + len(freezes) + len(unfreezes) + len(revokes)
    return {
        "spawns": spawns,
        "launches": launches,
        "freezes": freezes,
        "unfreezes": unfreezes,
        "revokes": revokes,
        "total_actions": total,
        "in_sync": total == 0,
    }


class BridgeClient:
    """Strict TLS 1.3 mTLS HTTP/1.1 client for CuBit Bridge."""

    def __init__(self, host: str, port: int, ca: str, cert: str, key: str, server_name: str = "cubit.local", timeout: float = 15.0):
        self.host = host
        self.port = port
        self.server_name = server_name
        self.timeout = timeout
        self.ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
        self.ctx.minimum_version = ssl.TLSVersion.TLSv1_3
        self.ctx.verify_mode = ssl.CERT_REQUIRED
        self.ctx.check_hostname = True
        self.ctx.load_verify_locations(cafile=ca)
        self.ctx.load_cert_chain(certfile=cert, keyfile=key)

    def request_raw(self, method: str, path: str, body: bytes = b"", content_type: str = ""):
        raw = socket.create_connection((self.host, self.port), timeout=self.timeout)
        raw.settimeout(self.timeout)
        sock = self.ctx.wrap_socket(raw, server_hostname=self.server_name)
        try:
            hdrs = [f"{method} {path} HTTP/1.1", f"Host: {self.server_name}:{self.port}", "Connection: close"]
            if body:
                if content_type:
                    hdrs.append(f"Content-Type: {content_type}")
                hdrs.append(f"Content-Length: {len(body)}")
            sock.sendall(("\r\n".join(hdrs) + "\r\n\r\n").encode("ascii") + body)
            resp = http.client.HTTPResponse(sock)
            resp.begin()
            headers = {k.lower(): v for k, v in resp.getheaders()}
            return resp.status, headers, resp.read()
        finally:
            sock.close()

    def request_json(self, method: str, path: str, payload=None):
        body = json.dumps(payload).encode("utf-8") if payload is not None else b""
        st, _, raw = self.request_raw(method, path, body=body, content_type="application/json" if body else "")
        data = raw.decode("utf-8", "replace")
        try:
            parsed = json.loads(data) if data else {}
        except json.JSONDecodeError:
            parsed = {"raw": data}
        return st, parsed


def upload_file_chunked(client, remote_path: str, data: bytes, chunk_size: int = 32_768) -> dict:
    """Upload arbitrarily large files in <=32 KiB chunks with atomic SHA-256 Commit."""
    digest = hashlib.sha256(data).hexdigest()
    total = len(data)
    qp = urllib.parse.quote(remote_path, safe="/")
    if total == 0:
        st, _, raw = client.request_raw(
            "PUT", f"/api/files?path={qp}&offset=0&commit=1&size=0&sha256={digest}", b""
        )
        if st != 200:
            raise RuntimeError(f"upload failed (HTTP {st}): {raw.decode('utf-8', 'replace')}")
        return {"ok": True, "size": 0, "sha256": digest, "chunks": 1}

    chunks = 0
    off = 0
    while off < total:
        end = min(off + chunk_size, total)
        is_last = end >= total
        q = f"/api/files?path={qp}&offset={off}&commit={1 if is_last else 0}"
        if is_last:
            q += f"&size={total}&sha256={digest}"
        st, _, raw = client.request_raw("PUT", q, data[off:end], content_type="application/octet-stream")
        if st != 200:
            raise RuntimeError(f"chunk upload failed at offset {off} (HTTP {st}): {raw.decode('utf-8', 'replace')}")
        chunks += 1
        off = end
    return {"ok": True, "size": total, "sha256": digest, "chunks": chunks}


def download_file_streamed(client, remote_path: str):
    """Stream a workspace file of arbitrary size over HTTPS and verify X-SHA256."""
    qp = urllib.parse.quote(remote_path, safe="/")
    st, hdrs, data = client.request_raw("GET", f"/api/files?mode=read&path={qp}")
    if st != 200:
        raise RuntimeError(f"download failed (HTTP {st}): {data.decode('utf-8', 'replace')}")
    expected = hdrs.get("x-sha256", "").lower()
    actual = hashlib.sha256(data).hexdigest()
    if expected and expected != actual:
        raise RuntimeError(f"SHA-256 mismatch on download: expected {expected}, got {actual}")
    return data, actual


def apply_plan(client: BridgeClient, plan: dict, default_parent: str = "0x0000000000000001") -> list:
    results = []
    for dz in plan["spawns"]:
        payload = {
            "label": dz["label"],
            "parent": default_parent,
            "color": dz["color"],
            "network": dz["network_mode"],
            "shielded": dz["shielded"],
            "headless": dz["headless"],
            "ephemeral": dz["ephemeral"],
            "allow_write": dz["allow_write"],
            "require_hw": dz["require_hw"],
            "port_first": dz["listen_first"],
            "port_last": dz["listen_last"],
            "sub_path": dz["sub_path"],
            "persist": True,
        }
        if dz["workload"]:
            payload["workload"] = dz["workload"]
            payload["restart"] = dz["restart"]
        st, body = client.request_json("POST", "/api/zones/spawn", payload)
        results.append({"action": "spawn", "zone": dz["label"], "status": st, "response": body})
        if st != 200 or not body.get("ok"):
            raise RuntimeError(f'spawn zone "{dz["label"]}" failed (HTTP {st}): {body}')

    for wl in plan["launches"]:
        st, body = client.request_json("POST", "/api/workloads", wl)
        results.append({"action": "launch", "zone": wl["zone"], "program": wl["program"], "status": st, "response": body})
        if st != 200 or not body.get("ok"):
            raise RuntimeError(f'launch workload "{wl["program"]}" in "{wl["zone"]}" failed (HTTP {st}): {body}')

    for lz in plan["freezes"]:
        st, body = client.request_json("POST", "/api/zones/freeze", {"domain": lz["id"]})
        results.append({"action": "freeze", "zone": lz["label"], "status": st, "response": body})
        if st != 200 or not body.get("ok"):
            raise RuntimeError(f'freeze "{lz["label"]}" failed (HTTP {st}): {body}')

    for lz in plan["unfreezes"]:
        st, body = client.request_json("POST", "/api/zones/unfreeze", {"domain": lz["id"]})
        results.append({"action": "unfreeze", "zone": lz["label"], "status": st, "response": body})
        if st != 200 or not body.get("ok"):
            raise RuntimeError(f'unfreeze "{lz["label"]}" failed (HTTP {st}): {body}')

    for lz in plan["revokes"]:
        st, body = client.request_json("POST", "/api/zones/revoke", {"domain": lz["id"], "label": lz["label"]})
        results.append({"action": "revoke", "zone": lz["label"], "status": st, "response": body})
        if st != 200 or not body.get("ok"):
            raise RuntimeError(f'revoke "{lz["label"]}" failed (HTTP {st}): {body}')

    return results


def _make_client(args) -> BridgeClient:
    for opt in ("tls_ca", "tls_cert", "tls_key"):
        if not getattr(args, opt, None):
            raise SystemExit(f"cubit-bridge: --{opt.replace('_', '-')} is required for live TLS 1.3 mTLS commands")
    return BridgeClient(args.host, args.port, args.tls_ca, args.tls_cert, args.tls_key, args.server_name)


def _print_drc(drc: dict):
    if not drc["findings"]:
        print("DRC: PASS (0 errors, 0 warnings)")
        return
    for f in drc["findings"]:
        print(f'  [{f["severity"].upper():5s}] {f["rule"]} ({f["zone"]}): {f["title"]} — {f["detail"]}')
    print(f'DRC: {drc["error_count"]} error(s), {drc["warn_count"]} warning(s)')


def _print_plan(plan: dict):
    if plan["in_sync"]:
        print("Plan: 0 changes — live CuBit host is already converged with Blueprint.")
        return
    for z in plan["spawns"]:
        wl = f' + workload {z["workload"]} ({z["restart"]})' if z["workload"] else ""
        print(f'  + spawn zone "{z["label"]}" [net={z["network_mode"]} shielded={z["shielded"]} headless={z["headless"]}]{wl}')
    for w in plan["launches"]:
        print(f'  + launch workload "{w["program"]}" in zone "{w["zone"]}" (restart={w["restart"]})')
    for z in plan["freezes"]:
        print(f'  ~ freeze zone "{z["label"]}" ({z["id"]})')
    for z in plan["unfreezes"]:
        print(f'  ~ unfreeze zone "{z["label"]}" ({z["id"]})')
    for z in plan["revokes"]:
        print(f'  - revoke zone "{z["label"]}" ({z["id"]})')
    print(f'Plan: {plan["total_actions"]} action(s) to converge.')


def main(argv=None) -> int:
    p = argparse.ArgumentParser(prog="cubit-bridge", description="CuBit Bridge declarative GitOps CLI")
    p.add_argument("--host", default=os.environ.get("CUBIT_BRIDGE_HOST", "127.0.0.1"))
    p.add_argument("--port", type=int, default=int(os.environ.get("CUBIT_BRIDGE_PORT", "8445")))
    p.add_argument("--tls-ca", default=os.environ.get("CUBIT_BRIDGE_CA"))
    p.add_argument("--tls-cert", default=os.environ.get("CUBIT_BRIDGE_CERT"))
    p.add_argument("--tls-key", default=os.environ.get("CUBIT_BRIDGE_KEY"))
    p.add_argument("--server-name", default=os.environ.get("CUBIT_BRIDGE_SERVER_NAME", "cubit.local"))
    p.add_argument("--json", action="store_true", help="Emit machine-readable JSON output")

    sub = p.add_subparsers(dest="cmd", required=True)

    p_lint = sub.add_parser("lint", help="Offline parse + Infrastructure DRC lint a .ccl Blueprint")
    p_lint.add_argument("file", help="Path to .ccl Blueprint file")

    p_plan = sub.add_parser("plan", help="Diff a .ccl Blueprint against a live CuBit host")
    p_plan.add_argument("file", help="Path to .ccl Blueprint file")
    p_plan.add_argument("--prune", action="store_true", help="Include revoking undeclared non-owner zones")

    p_apply = sub.add_parser("apply", help="DRC-gate and converge a .ccl Blueprint onto a live CuBit host")
    p_apply.add_argument("file", help="Path to .ccl Blueprint file")
    p_apply.add_argument("--prune", action="store_true", help="Also revoke undeclared non-owner zones")

    p_exp = sub.add_parser("export", help="Export live CuBit host topology to a canonical .ccl Blueprint")
    p_exp.add_argument("-o", "--output", help="Write exported .ccl to file (default stdout)")

    sub.add_parser("status", help="Show live Zones, supervised Workloads, and active sessions")
    sub.add_parser("sockets", help="List live netstack.svc TCP/UDP sockets (ss -tunap equivalent)")

    p_put = sub.add_parser("put", help="Chunked SHA-256-verified HTTPS upload into workspace")
    p_put.add_argument("local", help="Local file path")
    p_put.add_argument("remote", help="Relative destination path in workspace")

    p_get = sub.add_parser("get", help="Streamed SHA-256-verified HTTPS download from workspace")
    p_get.add_argument("remote", help="Relative source path in workspace")
    p_get.add_argument("local", help="Local destination file path")

    p_str = sub.add_parser("stream", help="Read live SSE frames from GET /api/stream")
    p_str.add_argument("--topic", default="topology", choices=["topology", "logs", "jobs"])
    p_str.add_argument("--service", default="procmgr")
    p_str.add_argument("--count", type=int, default=1)

    args = p.parse_args(argv)

    if args.cmd == "lint":
        text = Path(args.file).read_text(encoding="utf-8")
        parsed = parse_blueprint_ccl(text)
        drc = run_drc(parsed["zones"], parsed["errors"])
        if args.json:
            print(json.dumps({"ok": drc["error_count"] == 0, "zones": len(parsed["zones"]), "drc": drc}, indent=2))
        else:
            print(f'Parsed {len(parsed["zones"])} Trust Zone(s) from {args.file}')
            _print_drc(drc)
        return 0 if drc["error_count"] == 0 else 2

    client = _make_client(args)

    if args.cmd == "export":
        st, topo = client.request_json("GET", "/api/topology")
        if st != 200:
            print(f"cubit-bridge: GET /api/topology failed (HTTP {st}): {topo}", file=sys.stderr)
            return 1
        ccl = serialize_blueprint_ccl(topo)
        if args.output:
            Path(args.output).write_text(ccl, encoding="utf-8")
        else:
            sys.stdout.write(ccl)
        return 0

    if args.cmd == "status":
        st, topo = client.request_json("GET", "/api/topology")
        if st != 200:
            print(f"cubit-bridge: GET /api/topology failed (HTTP {st}): {topo}", file=sys.stderr)
            return 1
        if args.json:
            print(json.dumps(topo, indent=2))
            return 0
        v = topo.get("viewer", {})
        print(f'CuBit Bridge · peer={topo.get("peer", {}).get("name")} · visibility={v.get("visibility", "host")} · uptime={topo.get("uptime_ms", 0) // 1000}s')
        print(f'Zones ({len(topo.get("zones", []))}):')
        for z in topo.get("zones", []):
            print(f'  - {z["label"]:16s} {z["id"]}  procs={z.get("processes", 0)}  net={net_mode_of(z):4s}  frozen={z.get("frozen", False)}')
        wls = topo.get("workloads", [])
        print(f'Supervised Workloads ({len(wls)}):')
        for w in wls:
            print(f'  - #{w["id"]} {w["program"]:16s} zone={w["zone"]}  state={w["state"]}  pid={w["pid"]}  restarts={w["restarts"]}')
        return 0

    if args.cmd == "sockets":
        st, topo = client.request_json("GET", "/api/topology")
        if st != 200:
            print(f"cubit-bridge: GET /api/topology failed (HTTP {st}): {topo}", file=sys.stderr)
            return 1
        socks = topo.get("sockets", [])
        ht = topo.get("host_telemetry", {})
        if args.json:
            print(json.dumps({"sockets": socks, "host_telemetry": ht}, indent=2))
            return 0
        print(f'Live netstack.svc sockets ({len(socks)}) · drops={ht.get("net_drops", 0)} · CPU={ht.get("cpu_pct", 0)}%')
        print(f'{"PROTO":5s} {"STATE":12s} {"LOCAL":22s} {"REMOTE":22s} {"PID":18s} DOMAIN')
        for s in socks:
            loc = f'{s.get("local_ip", "0.0.0.0")}:{s.get("local_port", 0)}'
            rem = f'{s.get("remote_ip", "0.0.0.0")}:{s.get("remote_port", 0)}' if s.get("remote_port") else "*:*"
            print(f'{s.get("proto", "tcp"):5s} {s.get("state", ""):12s} {loc:22s} {rem:22s} {s.get("pid", ""):18s} {s.get("domain", "")}')
        return 0

    if args.cmd == "put":
        raw_bytes = Path(args.local).read_bytes()
        res = upload_file_chunked(client, args.remote, raw_bytes)
        if args.json:
            print(json.dumps(res, indent=2))
        else:
            print(f'Uploaded {args.local} -> {args.remote} ({res["size"]} bytes, {res["chunks"]} chunk(s), sha256={res["sha256"][:16]}...)')
        return 0

    if args.cmd == "get":
        data, sha = download_file_streamed(client, args.remote)
        Path(args.local).write_bytes(data)
        if args.json:
            print(json.dumps({"ok": True, "size": len(data), "sha256": sha}, indent=2))
        else:
            print(f'Downloaded {args.remote} -> {args.local} ({len(data)} bytes, sha256={sha[:16]}...)')
        return 0

    if args.cmd == "stream":
        q = f"/api/stream?topic={args.topic}&service={urllib.parse.quote(args.service)}&count={args.count}"
        st, hdrs, raw = client.request_raw("GET", q)
        if st != 200:
            print(f"cubit-bridge: GET {q} failed (HTTP {st}): {raw.decode('utf-8', 'replace')}", file=sys.stderr)
            return 1
        sys.stdout.write(raw.decode("utf-8", "replace"))
        return 0

    # plan / apply
    text = Path(args.file).read_text(encoding="utf-8")
    parsed = parse_blueprint_ccl(text)
    drc = run_drc(parsed["zones"], parsed["errors"])
    st, topo = client.request_json("GET", "/api/topology")
    if st != 200:
        print(f"cubit-bridge: GET /api/topology failed (HTTP {st}): {topo}", file=sys.stderr)
        return 1
    plan = compute_plan(parsed["zones"], topo.get("zones", []), topo.get("workloads", []), prune=args.prune)

    if args.cmd == "plan":
        if args.json:
            print(json.dumps({"drc": drc, "plan": plan}, indent=2))
        else:
            _print_drc(drc)
            _print_plan(plan)
        return 0 if drc["error_count"] == 0 else 2

    if args.cmd == "apply":
        if drc["error_count"] > 0:
            if args.json:
                print(json.dumps({"ok": False, "error": "blocked by DRC errors", "drc": drc}, indent=2))
            else:
                _print_drc(drc)
                print("cubit-bridge apply REFUSED: resolve DRC errors before applying.", file=sys.stderr)
            return 2
        default_parent = next(
            (z["id"] for z in topo.get("zones", []) if not is_system_zone(z)),
            "0x0000000000000001",
        )
        results = apply_plan(client, plan, default_parent=default_parent)
        if args.json:
            print(json.dumps({"ok": True, "drc": drc, "applied": results}, indent=2))
        else:
            _print_drc(drc)
            print(f"Applied {len(results)} convergence action(s) to live CuBit host.")
            for r in results:
                print(f'  ✓ {r["action"]} {r.get("zone", "")} {r.get("program", "")} -> {r["response"]}')
        return 0

    return 1


if __name__ == "__main__":
    sys.exit(main())
