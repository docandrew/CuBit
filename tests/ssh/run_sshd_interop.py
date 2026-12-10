#!/usr/bin/env python3
"""
CuBit SSH-2 + SFTP v3 real OpenSSH `sshd` loopback interop test.

Starts an unprivileged, ephemeral OpenSSH `sshd` on 127.0.0.1 with an
Ed25519 + ECDSA-P384 host key, a fresh Ed25519 client keypair, and runs
`tests/ssh/build/main --connect ...` to verify:
  1. Real FIPS/PQC handshake (mlkem768nistp256-sha256 or ecdh-sha2-nistp384
     + ecdsa-sha2-nistp384/ssh-ed25519 + aes256-gcm@openssh.com)
  2. RFC 8709 / FIPS 186-5 Ed25519 public-key user authentication
  3. Simultaneous multiplexed PTY shell + SFTP v3 subsystem over ONE TCP link
  4. SFTP INIT, REALPATH, OPENDIR, READDIR, OPEN, WRITE, CLOSE, STAT
"""
import base64
import getpass
import os
import shutil
import socket
import struct
import subprocess
import sys
import tempfile
import time


def ssh_string(b: bytes) -> bytes:
    return struct.pack(">I", len(b)) + b


def find_free_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def find_sshd() -> str:
    for p in (shutil.which("sshd"), "/usr/sbin/sshd", "/usr/bin/sshd"):
        if p and os.path.exists(p):
            return p
    raise RuntimeError("sshd not found in PATH or /usr/sbin/sshd")


def find_sftp_server() -> str:
    for p in (
        shutil.which("sftp-server"),
        "/usr/libexec/sftp-server",
        "/usr/lib/openssh/sftp-server",
        "/usr/lib/ssh/sftp-server",
    ):
        if p and os.path.exists(p):
            return p
    return "internal-sftp"


def derive_ed25519_pub_from_seed(seed_hex: str) -> bytes:
    """Use ssh-keygen on a constructed OpenSSH private key? Even simpler:
    generate keypair with ssh-keygen -t ed25519 -N '' and parse the 32-byte
    seed from the OpenSSH private key file!"""
    raise NotImplementedError


def extract_ed25519_seed_from_openssh_key(key_path: str) -> str:
    """Parse an unencrypted openssh-key-v1 Ed25519 private key and return
    its 32-byte seed as lowercase hex."""
    lines = [
        line.strip()
        for line in open(key_path, "r", encoding="utf-8")
        if line.strip() and not line.startswith("-----")
    ]
    raw = base64.b64decode("".join(lines))
    magic = b"openssh-key-v1\x00"
    assert raw.startswith(magic), "not openssh-key-v1"
    off = len(magic)

    def read_str() -> bytes:
        nonlocal off
        (n,) = struct.unpack(">I", raw[off : off + 4])
        off += 4
        b = raw[off : off + n]
        off += n
        return b

    cipher = read_str()
    kdf = read_str()
    _kdf_opts = read_str()
    assert cipher == b"none" and kdf == b"none"
    (nkeys,) = struct.unpack(">I", raw[off : off + 4])
    off += 4
    assert nkeys == 1
    _pub_blob = read_str()
    priv_blob = read_str()

    # Inside priv_blob: checkint1, checkint2, keytype, pub32, priv64 (seed||pub), comment, pad
    poff = 8

    def read_pstr() -> bytes:
        nonlocal poff
        (n,) = struct.unpack(">I", priv_blob[poff : poff + 4])
        poff += 4
        b = priv_blob[poff : poff + n]
        poff += n
        return b

    ktype = read_pstr()
    assert ktype == b"ssh-ed25519", f"unexpected key type {ktype}"
    _pub32 = read_pstr()
    priv64 = read_pstr()
    assert len(priv64) == 64
    return priv64[:32].hex()


def main() -> int:
    repo_root = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
    client_bin = os.path.join(repo_root, "tests", "ssh", "build", "main")
    if not os.path.exists(client_bin):
        print(f"ERROR: build {client_bin} first", file=sys.stderr)
        return 2

    sshd = find_sshd()
    sftp_server = find_sftp_server()
    port = find_free_port()
    user = getpass.getuser()

    with tempfile.TemporaryDirectory(prefix="cubit-sshd-") as tmp:
        os.chmod(tmp, 0o700)
        work_dir = os.path.join(tmp, "work")
        os.mkdir(work_dir)
        with open(os.path.join(work_dir, "hello.txt"), "w") as f:
            f.write("existing file\n")

        host_ecdsa = os.path.join(tmp, "host_ecdsa_384")
        host_ed25519 = os.path.join(tmp, "host_ed25519")
        client_key = os.path.join(tmp, "client_ed25519")

        subprocess.run(
            ["ssh-keygen", "-q", "-t", "ecdsa", "-b", "384", "-N", "", "-f", host_ecdsa],
            check=True,
        )
        subprocess.run(
            ["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", host_ed25519],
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

        for mode_name, extra_cfg in (
            ("FIPS-P384", ""),
            ("PQC-MLKEM768-P256", "KexAlgorithms mlkem768nistp256-sha256\n"),
        ):
            print(f"=== Testing OpenSSH 10.5p1 interop ({mode_name}) ===")
            port = find_free_port()
            written = os.path.join(work_dir, "cussh_test.txt")
            if os.path.exists(written):
                os.remove(written)
            sshd_cfg = os.path.join(tmp, f"sshd_config_{mode_name}")
            with open(sshd_cfg, "w") as f:
                f.write(
                    f"Port {port}\n"
                    f"ListenAddress 127.0.0.1\n"
                    f"HostKey {host_ecdsa}\n"
                    f"HostKey {host_ed25519}\n"
                    f"AuthorizedKeysFile {auth_keys}\n"
                    f"PasswordAuthentication no\n"
                    f"KbdInteractiveAuthentication no\n"
                    f"PubkeyAuthentication yes\n"
                    f"UsePAM no\n"
                    f"StrictModes no\n"
                    f"PidFile {os.path.join(tmp, f'sshd_{mode_name}.pid')}\n"
                    f"Subsystem sftp {sftp_server}\n"
                    f"LogLevel DEBUG1\n"
                    f"{extra_cfg}"
                )

            proc = subprocess.Popen(
                [sshd, "-D", "-e", "-f", sshd_cfg],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
            )
            try:
                deadline = time.time() + 5.0
                while time.time() < deadline:
                    if proc.poll() is not None:
                        out, err = proc.communicate()
                        print(f"sshd exited early:\n{out}\n{err}", file=sys.stderr)
                        return 1
                    try:
                        with socket.create_connection(("127.0.0.1", port), timeout=0.2):
                            break
                    except OSError:
                        time.sleep(0.05)

                res = subprocess.run(
                    [client_bin, "--connect", "127.0.0.1", str(port), user, "ed25519", seed_hex, work_dir],
                    capture_output=True,
                    text=True,
                    timeout=15,
                )
                print(res.stdout, end="")
                if res.stderr:
                    print(res.stderr, end="", file=sys.stderr)

                if res.returncode == 0:
                    assert os.path.exists(written), "SFTP written file missing!"
                    content = open(written, "r", encoding="utf-8").read()
                    assert content == "Hello from CuBit SPARK SSH+SFTP!", f"bad content: {content!r}"
                    print(f"PASS ({mode_name}): Verified file written over SFTP on server filesystem!")
                else:
                    proc.terminate()
                    _, err = proc.communicate(timeout=3)
                    print("--- sshd stderr ---\n" + err, file=sys.stderr)
                    return res.returncode
            finally:
                if proc.poll() is None:
                    proc.terminate()
                    try:
                        proc.wait(timeout=3)
                    except subprocess.TimeoutExpired:
                        proc.kill()
        return 0


if __name__ == "__main__":
    sys.exit(main())
