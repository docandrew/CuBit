#!/usr/bin/env python3
"""Prepare an offline Cargo vendor overlay for x86_64-unknown-cubit.

Symlinks every pinned crate from CUBIT_RUST_VENDOR and adds the minimal
target_os = "cubit" POSIX typedef/errno arm to `libc` needed by `rav1d`.
"""

import json
import os
import shutil
import sys
from pathlib import Path

CUBIT_ARM = """    } else if #[cfg(target_os = "cubit")] {
        mod primitives;
        pub use crate::primitives::*;

        pub type intptr_t = isize;
        pub type uintptr_t = usize;
        pub type ptrdiff_t = isize;
        pub type off_t = i64;
        pub type size_t = usize;
        pub type ssize_t = isize;

        pub const ENOENT: c_int = 2;
        pub const EIO: c_int = 5;
        pub const EAGAIN: c_int = 11;
        pub const ENOMEM: c_int = 12;
        pub const EINVAL: c_int = 22;
        pub const ERANGE: c_int = 34;
        pub const ENOPROTOOPT: c_int = 92;

        prelude!();
    } else {
        // non-supported targets: empty..."""


def main() -> None:
    if len(sys.argv) != 3:
        sys.exit(f"usage: {sys.argv[0]} <src_vendor_dir> <out_vendor_dir>")

    src_vendor = Path(sys.argv[1]).resolve()
    out_vendor = Path(sys.argv[2]).resolve()
    if out_vendor.exists():
        shutil.rmtree(out_vendor)
    out_vendor.mkdir(parents=True)

    for entry in sorted(src_vendor.iterdir()):
        dst = out_vendor / entry.name
        if entry.name.startswith("libc-0.2."):
            shutil.copytree(entry, dst, symlinks=False)
            for root, dirs, files in os.walk(dst):
                os.chmod(root, 0o755)
                for f in files:
                    os.chmod(os.path.join(root, f), 0o644)
            lib_rs = dst / "src" / "lib.rs"
            text = lib_rs.read_text(encoding="utf-8")
            needle = "    } else {\n        // non-supported targets: empty..."
            if needle not in text:
                sys.exit(f"unexpected libc src/lib.rs layout in {lib_rs}")
            lib_rs.write_text(text.replace(needle, CUBIT_ARM, 1), encoding="utf-8")
            chk = dst / ".cargo-checksum.json"
            if chk.exists():
                data = json.loads(chk.read_text(encoding="utf-8"))
                data["files"] = {}
                chk.write_text(json.dumps(data), encoding="utf-8")
        else:
            os.symlink(entry.resolve(), dst)


if __name__ == "__main__":
    main()
