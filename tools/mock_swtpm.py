#!/usr/bin/env python3
"""Minimal QEMU tpm-emulator (swtpm control+data protocol) TPM 2.0 simulator.

Speaks the exact QEMU -tpmdev emulator Unix socket protocol (PTM_* ioctls +
SCM_RIGHTS datafd) so QEMU's real -device tpm-crb and -device tpm-tis hardware
models + OVMF EFI_TCG2_PROTOCOL + CuBit's native kernel TPM2 driver can be
tested live without requiring external swtpm binaries.
"""
import argparse
import hashlib
import os
import select
import signal
import socket
import struct
import sys

# QEMU backends/tpm/tpm_ioctl.h command codes
CMD_GET_CAPABILITY       = 0x01
CMD_INIT                 = 0x02
CMD_SHUTDOWN             = 0x03
CMD_GET_TPMESTABLISHED   = 0x04
CMD_SET_LOCALITY         = 0x05
CMD_HASH_START           = 0x06
CMD_HASH_DATA            = 0x07
CMD_HASH_END             = 0x08
CMD_CANCEL_TPM_CMD       = 0x09
CMD_STORE_VOLATILE       = 0x0A
CMD_RESET_TPMESTABLISHED = 0x0B
CMD_STOP                 = 0x0E
CMD_SET_DATAFD           = 0x10
CMD_SET_BUFFERSIZE       = 0x11

TPM_ST_NO_SESSIONS = 0x8001
TPM_ST_SESSIONS    = 0x8002
TPM_ALG_SHA256     = 0x000B
TPM_ALG_SHA384     = 0x000C

TPM_CC_SelfTest         = 0x00000143
TPM_CC_Startup          = 0x00000144
TPM_CC_Shutdown         = 0x00000145
TPM_CC_FlushContext     = 0x00000165
TPM_CC_PolicyAuthorize  = 0x0000016A
TPM_CC_StartAuthSession = 0x00000176
TPM_CC_GetCapability    = 0x0000017A
TPM_CC_GetRandom        = 0x0000017B
TPM_CC_PCR_Read         = 0x0000017E
TPM_CC_PolicyPCR        = 0x0000017F
TPM_CC_PCR_Extend       = 0x00000182
TPM_RC_VALUE            = 0x00000084


class TPM2State:
    def __init__(self, log_file=None):
        self.pcr_sha256 = [b"\x00" * 32 for _ in range(24)]
        self.pcr_sha384 = [b"\x00" * 48 for _ in range(24)]
        self.pcr_updates = 0
        self.sessions = {}
        self.next_session = 0x03000001
        self.log_file = log_file

    def _log(self, msg):
        if self.log_file:
            with open(self.log_file, "a", encoding="utf-8") as f:
                f.write(msg + "\n")

    def handle_command(self, req: bytes) -> bytes:
        if len(req) < 10:
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0x00000100)
        tag, size, cc = struct.unpack(">HII", req[:10])

        if cc in (TPM_CC_Startup, TPM_CC_SelfTest, TPM_CC_Shutdown):
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_StartAuthSession and len(req) >= 20:
            handle = self.next_session
            self.next_session += 1
            self.sessions[handle] = hashlib.sha256(b"").digest()
            nonce_tpm = os.urandom(32)
            body = struct.pack(">IH", handle, len(nonce_tpm)) + nonce_tpm
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_FlushContext and len(req) >= 14:
            handle = struct.unpack(">I", req[10:14])[0]
            self.sessions.pop(handle, None)
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_PolicyPCR and len(req) >= 26:
            handle = struct.unpack(">I", req[10:14])[0]
            dig_sz = struct.unpack(">H", req[14:16])[0]
            expected = req[16:16 + dig_sz]
            sel_off = 16 + dig_sz
            if handle not in self.sessions or sel_off + 10 > len(req):
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            halg, sz = struct.unpack(">HB", req[sel_off + 4:sel_off + 7])
            mask = req[sel_off + 7:sel_off + 7 + sz]
            concat = b""
            for pcr in range(min(24, sz * 8)):
                if mask[pcr // 8] & (1 << (pcr % 8)):
                    if halg == TPM_ALG_SHA256:
                        concat += self.pcr_sha256[pcr]
                    elif halg == TPM_ALG_SHA384:
                        concat += self.pcr_sha384[pcr]
            # Enforce exact live PCR value match (fail-closed TPM_RC_VALUE on tamper!)
            if dig_sz == 32 and expected != concat and expected != hashlib.sha256(concat).digest():
                self._log(f"POLICY_PCR REFUSED handle=0x{handle:08x}")
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            self.sessions[handle] = hashlib.sha256(self.sessions[handle] + concat).digest()
            self._log(f"POLICY_PCR OK handle=0x{handle:08x}")
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_PolicyAuthorize and len(req) >= 50:
            handle = struct.unpack(">I", req[10:14])[0]
            if handle not in self.sessions:
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, TPM_RC_VALUE)
            self._log(f"POLICY_AUTHORIZE OK handle=0x{handle:08x}")
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)

        if cc == TPM_CC_GetRandom and len(req) >= 12:
            n = min(struct.unpack(">H", req[10:12])[0], 48)
            rnd = os.urandom(n)
            body = struct.pack(">H", n) + rnd
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_GetCapability and len(req) >= 22:
            cap, prop, count = struct.unpack(">III", req[10:22])
            if cap == 5:  # TPM_CAP_PCRS
                # Advertise SHA-256 and SHA-384 active PCR banks (24 PCRs each)
                sels = struct.pack(">I", 2)
                sels += struct.pack(">HB3s", TPM_ALG_SHA256, 3, b"\xff\xff\xff")
                sels += struct.pack(">HB3s", TPM_ALG_SHA384, 3, b"\xff\xff\xff")
                body = struct.pack(">BI", 0, cap) + sels
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body
            if cap == 6:  # TPM_CAP_TPM_PROPERTIES
                props = {
                    0x100: 0x322E3000,  # PT_FAMILY_INDICATOR "2.0\0"
                    0x101: 0,           # PT_LEVEL
                    0x102: 159,         # PT_REVISION
                    0x103: 1,           # PT_DAY_OF_YEAR
                    0x104: 2026,        # PT_YEAR
                    0x105: 0x43554254,  # PT_MANUFACTURER "CUBT"
                    0x106: 0x43554254,  # PT_VENDOR_STRING_1
                    0x10B: 0x00010000,  # PT_FIRMWARE_VERSION_1
                    0x10C: 0x00000001,  # PT_FIRMWARE_VERSION_2
                    0x10D: 4096,        # PT_INPUT_BUFFER
                    0x111: 64,          # PT_HR_TRANSIENT_MIN
                    0x112: 64,          # PT_HR_PERSISTENT_MIN
                    0x113: 64,          # PT_HR_LOADED_MIN
                    0x114: 64,          # PT_ACTIVE_SESSIONS_MAX
                    0x115: 24,          # PT_PCR_COUNT
                    0x116: 3,           # PT_PCR_SELECT_MIN
                    0x11B: 4096,        # PT_MAX_COMMAND_SIZE
                    0x11C: 4096,        # PT_MAX_RESPONSE_SIZE
                    0x11D: 48,          # PT_MAX_DIGEST
                    0x200: 0,           # PT_PERMANENT
                    0x201: 0,           # PT_STARTUP_CLEAR
                }
                items = []
                for k in sorted(props.keys()):
                    if k >= prop and len(items) < max(1, count):
                        items.append((k, props[k]))
                if not items:
                    items = [(prop, 0)]
                payload = struct.pack(">BI", 0, cap) + struct.pack(">I", len(items))
                for k, v in items:
                    payload += struct.pack(">II", k, v)
                return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(payload), 0) + payload
            # Empty capability list for other caps (e.g. TPM_CAP_ALGS / COMMANDS)
            body = struct.pack(">BII", 0, cap, 0)
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PCR_Read and len(req) >= 14:
            sel_cnt = struct.unpack(">I", req[10:14])[0]
            pos = 14
            out_sels = []
            out_vals = []
            for _ in range(sel_cnt):
                if pos + 3 > len(req):
                    break
                halg, sz = struct.unpack(">HB", req[pos:pos + 3])
                pos += 3
                mask = bytearray(req[pos:pos + sz])
                pos += sz
                ret_mask = bytearray(sz)
                for pcr in range(min(24, sz * 8)):
                    if mask[pcr // 8] & (1 << (pcr % 8)):
                        if halg == TPM_ALG_SHA256:
                            out_vals.append(self.pcr_sha256[pcr])
                            ret_mask[pcr // 8] |= (1 << (pcr % 8))
                        elif halg == TPM_ALG_SHA384:
                            out_vals.append(self.pcr_sha384[pcr])
                            ret_mask[pcr // 8] |= (1 << (pcr % 8))
                out_sels.append((halg, bytes(ret_mask)))
            body = struct.pack(">II", self.pcr_updates, len(out_sels))
            for halg, rmask in out_sels:
                body += struct.pack(">HB", halg, len(rmask)) + rmask
            body += struct.pack(">I", len(out_vals))
            for d in out_vals:
                body += struct.pack(">H", len(d)) + d
            return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10 + len(body), 0) + body

        if cc == TPM_CC_PCR_Extend and tag == TPM_ST_SESSIONS and len(req) >= 22:
            pcr_handle = struct.unpack(">I", req[10:14])[0]
            auth_sz = struct.unpack(">I", req[14:18])[0]
            pos = 18 + auth_sz
            if pcr_handle < 24 and pos + 4 <= len(req):
                dig_cnt = struct.unpack(">I", req[pos:pos + 4])[0]
                pos += 4
                for _ in range(dig_cnt):
                    if pos + 2 > len(req):
                        break
                    halg = struct.unpack(">H", req[pos:pos + 2])[0]
                    pos += 2
                    if halg == TPM_ALG_SHA256 and pos + 32 <= len(req):
                        d = req[pos:pos + 32]
                        pos += 32
                        self.pcr_sha256[pcr_handle] = hashlib.sha256(
                            self.pcr_sha256[pcr_handle] + d
                        ).digest()
                    elif halg == TPM_ALG_SHA384 and pos + 48 <= len(req):
                        d = req[pos:pos + 48]
                        pos += 48
                        self.pcr_sha384[pcr_handle] = hashlib.sha384(
                            self.pcr_sha384[pcr_handle] + d
                        ).digest()
                    elif halg == 0x0004 and pos + 20 <= len(req):  # SHA1 (ignored)
                        pos += 20
                self.pcr_updates += 1
                self._log(
                    f"PCR_EXTEND pcr={pcr_handle} updates={self.pcr_updates} "
                    f"sha256={self.pcr_sha256[pcr_handle].hex()}"
                )
            # Minimal TPM_ST_SESSIONS response: header(10) + paramSize(4) + auth(5)
            body = struct.pack(">IHBH", 0, 0, 0, 0)
            return struct.pack(">HII", TPM_ST_SESSIONS, 10 + len(body), 0) + body

        # Default: succeed cleanly for OVMF TCG2 setup commands
        return struct.pack(">HII", TPM_ST_NO_SESSIONS, 10, 0)


def recv_exact(sock, n):
    buf = bytearray()
    while len(buf) < n:
        chunk = sock.recv(n - len(buf))
        if not chunk:
            return None
        buf.extend(chunk)
    return bytes(buf)


def serve(sock_path: str, log_file: str | None):
    if os.path.exists(sock_path):
        os.unlink(sock_path)
    srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    srv.bind(sock_path)
    srv.listen(4)
    state = TPM2State(log_file=log_file)

    running = True
    def _stop(_sig, _frm):
        nonlocal running
        running = False
    signal.signal(signal.SIGTERM, _stop)
    signal.signal(signal.SIGINT, _stop)

    while running:
        r, _, _ = select.select([srv], [], [], 0.2)
        if not r:
            continue
        ctrl, _ = srv.accept()
        data_sock = None
        try:
            while running:
                watch = [ctrl] + ([data_sock] if data_sock is not None else [])
                rd, _, _ = select.select(watch, [], [], 0.2)
                if not rd:
                    continue
                if ctrl in rd:
                    raw, ancdata, _, _ = ctrl.recvmsg(4096, socket.CMSG_SPACE(4))
                    if not raw:
                        break
                    if len(raw) < 4:
                        continue
                    cmd = struct.unpack(">I", raw[:4])[0]
                    if cmd == CMD_GET_CAPABILITY:
                        # Support INIT..SET_BUFFERSIZE
                        ctrl.sendall(struct.pack(">Q", 0x000000000001FFFF))
                    elif cmd == CMD_INIT:
                        ctrl.sendall(struct.pack(">I", 0))
                    elif cmd == CMD_SET_DATAFD:
                        fds = []
                        for cmsg_level, cmsg_type, cmsg_data in ancdata:
                            if cmsg_level == socket.SOL_SOCKET and cmsg_type == socket.SCM_RIGHTS:
                                fds.append(struct.unpack("i", cmsg_data[:4])[0])
                        if fds:
                            if data_sock is not None:
                                data_sock.close()
                            data_sock = socket.fromfd(fds[0], socket.AF_UNIX, socket.SOCK_STREAM)
                            os.close(fds[0])
                        ctrl.sendall(struct.pack(">I", 0))
                    elif cmd == CMD_SET_BUFFERSIZE:
                        ctrl.sendall(struct.pack(">IIII", 0, 4096, 1024, 4096))
                    elif cmd == CMD_GET_TPMESTABLISHED:
                        ctrl.sendall(struct.pack(">IB3x", 0, 0))
                    else:
                        ctrl.sendall(struct.pack(">I", 0))
                if data_sock is not None and data_sock in rd:
                    hdr = recv_exact(data_sock, 10)
                    if hdr is None:
                        data_sock.close()
                        data_sock = None
                        continue
                    _, cmd_sz, _ = struct.unpack(">HII", hdr)
                    rest = recv_exact(data_sock, max(0, cmd_sz - 10))
                    if rest is None:
                        data_sock.close()
                        data_sock = None
                        continue
                    resp = state.handle_command(hdr + rest)
                    data_sock.sendall(resp)
        finally:
            if data_sock is not None:
                data_sock.close()
            ctrl.close()
    srv.close()
    if os.path.exists(sock_path):
        os.unlink(sock_path)


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--socket", required=True)
    ap.add_argument("--log", default=None)
    args = ap.parse_args()
    serve(args.socket, args.log)
