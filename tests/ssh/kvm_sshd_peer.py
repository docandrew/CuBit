#!/usr/bin/env python3
"""
Host OpenSSH 10.5p1 peer for live CuBit KVM `--test ssh-pqc`.

1. Generates ephemeral ECDSA-P384 host key + Ed25519 client keypair.
2. Starts an unprivileged `sshd` on 127.0.0.1:<port> with PQC
   `KexAlgorithms mlkem768nistp256-sha256` and `Ciphers aes256-gcm@openssh.com`.
3. Atomically writes `<cfg_path>` (injected into guest `@nvme:0/Documents/ssh-test.cfg`):
     10.0.2.2 / <port> / <user> / ed25519 / <seed_hex> / self-test / <work_dir>
4. Waits until guest serial log emits `ssh.app: SELF-TEST PASS` (or timeout),
   verifies `<work_dir>/cubit_kvm_sftp.txt == "CuBit KVM PQC SSH+SFTP PASS!"`,
   and tears down `sshd`.
"""
import getpass
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from run_sshd_interop import (  # noqa: E402
    extract_ed25519_seed_from_openssh_key,
    find_free_port,
    find_sftp_server,
    find_sshd,
)


def main() -> int:
    if len(sys.argv) < 4:
        print("usage: kvm_sshd_peer.py <cfg_path> <serial_log> <timeout_s>", file=sys.stderr)
        return 2

    cfg_path = sys.argv[1]
    serial_log = sys.argv[2]
    timeout_s = float(sys.argv[3])

    sshd = find_sshd()
    sftp_server = find_sftp_server()
    port = find_free_port()
    user = getpass.getuser()

    with tempfile.TemporaryDirectory(prefix="cubit-kvm-sshd-") as tmp:
        os.chmod(tmp, 0o700)
        work_dir = os.path.join(tmp, "work")
        os.mkdir(work_dir)
        with open(os.path.join(work_dir, "hello_from_host.txt"), "w", encoding="utf-8") as f:
            f.write("host file visible to CuBit SFTP\n")

        host_ecdsa = os.path.join(tmp, "host_ecdsa_384")
        client_key = os.path.join(tmp, "client_ed25519")
        subprocess.run(
            ["ssh-keygen", "-q", "-t", "ecdsa", "-b", "384", "-N", "", "-f", host_ecdsa],
            check=True,
        )
        subprocess.run(
            ["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", client_key],
            check=True,
        )
        auth_keys = os.path.join(tmp, "authorized_keys")
        shutil.copyfile(client_key + ".pub", auth_keys)
        os.chmod(auth_keys, 0o600)

        seed_hex = extract_ed25519_seed_from_openssh_key(client_key)

        sshd_cfg = os.path.join(tmp, "sshd_config")
        pid_file = os.path.join(tmp, "sshd.pid")
        sshd_log = os.path.join(tmp, "sshd.log")
        with open(sshd_cfg, "w", encoding="utf-8") as f:
            f.write(
                f"Port {port}\n"
                f"ListenAddress 127.0.0.1\n"
                f"HostKey {host_ecdsa}\n"
                f"PidFile {pid_file}\n"
                f"AuthorizedKeysFile {auth_keys}\n"
                f"PubkeyAuthentication yes\n"
                f"PasswordAuthentication no\n"
                f"KbdInteractiveAuthentication no\n"
                f"UsePAM no\n"
                f"StrictModes no\n"
                f"KexAlgorithms mlkem768nistp256-sha256\n"
                f"Ciphers aes256-gcm@openssh.com\n"
                f"Subsystem sftp {sftp_server}\n"
                f"LogLevel INFO\n"
            )

        proc = subprocess.Popen(
            [sshd, "-D", "-e", "-f", sshd_cfg],
            stdout=subprocess.PIPE,
            stderr=open(sshd_log, "w", encoding="utf-8"),
        )
        try:
            # Wait for sshd to accept connections
            ready = False
            for _ in range(50):
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=0.2):
                        ready = True
                        break
                except OSError:
                    time.sleep(0.05)
            if not ready:
                print("kvm_sshd_peer: sshd did not start", file=sys.stderr)
                return 1

            # Atomically write guest config file so run.sh can inject it
            tmp_cfg = cfg_path + ".tmp"
            with open(tmp_cfg, "w", encoding="utf-8") as f:
                f.write(
                    f"10.0.2.2\n{port}\n{user}\ned25519\n{seed_hex}\nself-test\n{work_dir}\n"
                )
            os.replace(tmp_cfg, cfg_path)
            cfg_mtime = time.time()

            # Wait for QEMU to create/update serial_log after cfg_path was written
            # (a stale serial_log from an earlier run may already exist on disk).
            boot_wait = time.monotonic() + 180.0
            while time.monotonic() < boot_wait:
                if os.path.exists(serial_log) and os.path.getmtime(serial_log) > cfg_mtime:
                    break
                time.sleep(0.25)

            deadline = time.monotonic() + timeout_s + 10.0
            passed = False
            while time.monotonic() < deadline:
                if os.path.exists(serial_log):
                    data = open(serial_log, "rb").read()
                    if b"ssh.app: SELF-TEST PASS" in data:
                        passed = True
                        break
                    if b"ssh.app: SELF-TEST FAIL" in data or b"ssh.app: FAIL:" in data:
                        break
                time.sleep(0.2)

            if not passed:
                print("kvm_sshd_peer: guest did not reach SELF-TEST PASS", file=sys.stderr)
                if os.path.exists(sshd_log):
                    print(open(sshd_log, "r", encoding="utf-8", errors="replace").read(), file=sys.stderr)
                return 1

            sftp_file = os.path.join(work_dir, "cubit_kvm_sftp.txt")
            if not os.path.exists(sftp_file):
                print(f"kvm_sshd_peer: missing SFTP output file {sftp_file}", file=sys.stderr)
                return 1
            content = open(sftp_file, "r", encoding="utf-8").read()
            if content != "CuBit KVM PQC SSH+SFTP PASS!":
                print(f"kvm_sshd_peer: unexpected SFTP content: {content!r}", file=sys.stderr)
                return 1

            print(f"kvm_sshd_peer: PASS (OpenSSH 10.5p1 verified SFTP file {sftp_file!r})")
            return 0
        finally:
            proc.terminate()
            try:
                proc.wait(timeout=3)
            except subprocess.TimeoutExpired:
                proc.kill()


if __name__ == "__main__":
    raise SystemExit(main())
