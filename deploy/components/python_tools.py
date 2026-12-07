"""Pyinfra component: Python CLI tools via ``uv tool``.

Installs every tool declared in uv-tools.json that isn't already installed.
Tools that are present are left alone (``dots upgrade`` runs
``uv tool upgrade --all``), so an install never downgrades a tool that has
moved past the version uv-tools.json was frozen at.

Removals are driven by the dots CLI state diff: the CLI passes a
comma-separated ``remove_uv_tools`` data key containing tool names confirmed
by the user for removal. pyinfra has no uv operation, so both steps use
server.shell.
"""

from __future__ import annotations

import shlex
from pathlib import Path

from pyinfra import host
from pyinfra.api import deploy
from pyinfra.operations import server

from dots import uv_tools

_REPO_ROOT = Path(__file__).parent.parent.parent


def _parse_csv(value: str) -> list[str]:
    """Parse a comma-separated string into a stripped, non-empty list."""
    return [p.strip() for p in value.split(",") if p.strip()]


@deploy("Python CLI tools (uv tool)")
def install_python_tools() -> None:
    """Remove stale and install missing Python CLI tools from uv-tools.json."""
    for pkg in _parse_csv(host.data.get("remove_uv_tools", "")):
        server.shell(  # pyrefly: ignore [unexpected-keyword]
            name=f"Remove Python tool: {pkg}",
            commands=[shlex.join(["uv", "tool", "uninstall", pkg])],
        )

    for name, entry in uv_tools.load(_REPO_ROOT).items():
        receipt = f'"$(uv tool dir)"/{shlex.quote(name)}/uv-receipt.toml'
        server.shell(  # pyrefly: ignore [unexpected-keyword]
            name=f"uv tool install {name}",
            commands=[f"test -e {receipt} || {shlex.join(uv_tools.install_argv(entry))}"],
        )
