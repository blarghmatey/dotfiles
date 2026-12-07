"""Python CLI tools managed with ``uv tool``.

``uv-tools.json`` at the repo root declares each tool by name: its requirement,
and optionally the Python version, ``--with`` requirements, and prerelease
mode. uv has no freeze/thaw of its own, so ``dots freeze`` rebuilds the file
from the ``uv-receipt.toml`` uv writes into each tool environment.
"""

from __future__ import annotations

import json
import subprocess
import tomllib
from pathlib import Path

TOOLS_FILE = "uv-tools.json"

# Receipt keys that pin a tool to a checkout on this machine. Those tools (e.g.
# the editable dots install from bootstrap.sh) can't be restored elsewhere.
_LOCAL_SOURCE_KEYS = frozenset({"editable", "directory", "path"})
_PORTABLE_KEYS = frozenset({"name", "extras", "specifier", "marker"})


def load(repo_root: Path) -> dict[str, dict]:
    """Return the declared tools keyed by tool name."""
    return json.loads((repo_root / TOOLS_FILE).read_text())


def install_argv(entry: dict) -> list[str]:
    """Build the ``uv tool install`` argv for one declared tool."""
    argv = ["uv", "tool", "install", entry["requirement"]]
    if python := entry.get("python"):
        argv += ["--python", python]
    for req in entry.get("with", []):
        argv += ["--with", req]
    if prerelease := entry.get("prerelease"):
        argv += ["--prerelease", prerelease]
    return argv


def tool_dir() -> Path:
    """Return the directory uv installs tool environments into."""
    result = subprocess.run(["uv", "tool", "dir"], capture_output=True, text=True, check=True)
    return Path(result.stdout.strip())


def installed() -> set[str]:
    """Return the names of tools currently installed with ``uv tool``."""
    return {receipt.parent.name for receipt in tool_dir().glob("*/uv-receipt.toml")}


def _requirement_string(req: dict) -> str:
    unknown = req.keys() - _PORTABLE_KEYS
    if unknown:
        msg = f"Can't freeze requirement {req['name']!r} with source keys {sorted(unknown)}"
        raise ValueError(msg)
    extras = f"[{','.join(req['extras'])}]" if req.get("extras") else ""
    marker = f"; {req['marker']}" if req.get("marker") else ""
    return f"{req['name']}{extras}{req.get('specifier', '')}{marker}"


def freeze() -> tuple[dict[str, dict], list[str]]:
    """Read every installed tool's receipt into ``uv-tools.json`` entries.

    :returns: the entries keyed by tool name, and the names skipped because
        they are installed from a local checkout.
    :rtype: tuple[dict[str, dict], list[str]]
    """
    tools: dict[str, dict] = {}
    skipped: list[str] = []
    for receipt_path in sorted(tool_dir().glob("*/uv-receipt.toml")):
        name = receipt_path.parent.name
        with receipt_path.open("rb") as f:
            receipt = tomllib.load(f)["tool"]
        requirements = receipt["requirements"]
        if any(_LOCAL_SOURCE_KEYS & req.keys() for req in requirements):
            skipped.append(name)
            continue
        main = next(req for req in requirements if req["name"] == name)
        entry: dict = {"requirement": _requirement_string(main)}
        if python := receipt.get("python"):
            entry["python"] = python
        if extra := [_requirement_string(req) for req in requirements if req is not main]:
            entry["with"] = extra
        if prerelease := receipt.get("options", {}).get("prerelease"):
            entry["prerelease"] = prerelease
        tools[name] = entry
    return tools, skipped


def write(repo_root: Path, tools: dict[str, dict]) -> Path:
    """Write *tools* to ``uv-tools.json`` and return its path."""
    path = repo_root / TOOLS_FILE
    path.write_text(json.dumps(tools, indent=2, sort_keys=True) + "\n")
    return path
