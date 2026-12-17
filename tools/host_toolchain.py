"""Resolve cross binutils and optional Alire prefix for host build scripts."""
import os
import shutil


def binutils_tool(name):
    """Return $CUBIT_BINUTILS/bin/<name> when present, else <name>."""
    root = os.environ.get("CUBIT_BINUTILS")
    if root:
        candidate = os.path.join(root, "bin", name)
        if os.path.exists(candidate):
            return candidate
    return name


def alr_prefix():
    """Return ['alr', 'exec', '--'] on Linux when Alire is enabled, else []."""
    if os.environ.get("CUBIT_NO_ALIRE") == "1" or os.uname().sysname == "Darwin":
        return []
    if shutil.which("alr"):
        return ["alr", "exec", "--"]
    return []
