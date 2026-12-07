"""dots — dotfiles and system management CLI."""

from __future__ import annotations

import os
import tomllib
from pathlib import Path
from typing import Annotated, Literal

import cyclopts
from rich.console import Console

app = cyclopts.App(
    name="dots",
    help="Manage dotfiles and system setup.",
    version_flags=["--version", "-V"],
    version="0.1.0",
)

install = cyclopts.App(name="install", help="Install packages and tools.")
app.command(install, name="install")

repos = cyclopts.App(name="repos", help="Index a directory tree of git checkouts.")
app.command(repos, name="repos")

console = Console()
DEFAULT_PROFILE = "arch-wsl2"
# Mirrors worktrees.REMOVABLE; kept here so cyclopts can validate and list choices.
RemovableCategory = Literal["prunable", "merged", "closed", "stale"]
# Mirrors worktrees.DirtyMode, for the same reason.
DirtyChoice = Literal["keep", "salvage", "prompt"]


def _find_repo_root() -> Path:
    """Walk up from this file looking for manifest.toml (robust for editable installs)."""
    if repo := os.environ.get("DOTS_REPO"):
        return Path(repo).expanduser().resolve()
    candidate = Path(__file__).parent
    for _ in range(6):
        if (candidate / "manifest.toml").exists():
            return candidate
        candidate = candidate.parent
    msg = "Cannot locate dotfiles repo root. Set the DOTS_REPO environment variable."
    raise RuntimeError(msg)


REPO_ROOT = _find_repo_root()
HOME = Path.home()


def _validate_profile(profile: str) -> None:
    """Reject a profile the manifest doesn't define.

    Without this an unknown profile resolves to an empty dict at every lookup,
    so the command reports "nothing to do" and exits 0 rather than erroring.
    """
    with (REPO_ROOT / "manifest.toml").open("rb") as f:
        known = sorted(tomllib.load(f).get("profiles", {}))
    if profile not in known:
        console.print(
            f"[red]Unknown profile[/red] {profile!r} — manifest.toml defines: {', '.join(known)}"
        )
        raise SystemExit(2)


# ── top-level commands ────────────────────────────────────────────────────────


@app.command
def bootstrap(*, profile: str = DEFAULT_PROFILE) -> None:
    """Install prerequisite tooling for *profile* that `dots install` assumes exists.

    arch-wsl2: yay (AUR helper), a default rustup toolchain.
    windows: the WSL2 feature/kernel, and Scoop. Run natively on Windows —
    see bootstrap.ps1 to get `dots` installed there in the first place.
    """
    from .bootstrap import bootstrap as run_bootstrap

    _validate_profile(profile)
    run_bootstrap(profile)


@app.command
def sync(
    *,
    dry_run: Annotated[bool, cyclopts.Parameter(name=["--dry-run", "-n"])] = False,
    force: Annotated[bool, cyclopts.Parameter(name=["--force", "-f"])] = False,
) -> None:
    """Symlink all tracked dotfiles into ~/; render templates in-place."""
    from .sync import sync_all

    sync_all(REPO_ROOT, HOME, force=force, dry_run=dry_run)


@app.command
def status() -> None:
    """Audit all tracked dotfiles — show link/template/drift state."""
    from .status import print_status

    print_status(REPO_ROOT, HOME)


@app.command
def freeze() -> None:
    """Regenerate uv-tools.json from the tools currently installed with ``uv tool``."""
    from . import uv_tools

    tools, skipped = uv_tools.freeze()
    path = uv_tools.write(REPO_ROOT, tools)
    console.print(f"[green]✓[/green] Regenerated [bold]{path.name}[/bold] ({len(tools)} tools)")
    if skipped:
        console.print(f"[dim]Skipped local-checkout installs: {', '.join(skipped)}[/dim]")
    console.print(f"[dim]Review: git diff {path.name}[/dim]")


@app.command
def upgrade(*, profile: str = DEFAULT_PROFILE) -> None:
    """Upgrade all managed tools for *profile*: pacman or scoop, uv tools, npm globals, Claude Code, pi."""
    from .claude import upgrade_claude
    from .install import upgrade_all
    from .pi import upgrade_pi

    _validate_profile(profile)
    upgrade_all(profile)
    upgrade_claude()
    upgrade_pi()


@app.command
def diff(*, profile: str = DEFAULT_PROFILE) -> None:
    """Show what install would change — queries each package manager, no execution.

    Compares the manifest and uv-tools.json against actually installed packages and
    prints a per-category table of what is present vs missing.
    """
    from .claude import diff_claude
    from .diff import print_diff
    from .pi import diff_pi
    from .skills import diff_skills

    _validate_profile(profile)
    print_diff(REPO_ROOT, profile)
    diff_pi(REPO_ROOT)
    diff_claude(REPO_ROOT)
    diff_skills(REPO_ROOT)


@install.command(name="claude")
def claude_code() -> None:
    """Install the Claude Code CLI globally via npm."""
    from .claude import install_claude

    install_claude(REPO_ROOT)


@install.command(name="pi")
def pi_extensions() -> None:
    """Install the pi coding-agent CLI globally and all extensions from settings.json."""
    from .pi import install_pi

    install_pi(REPO_ROOT)


@install.command
def skills(
    *,
    yes: Annotated[bool, cyclopts.Parameter(name=["--yes", "-y"])] = False,
) -> None:
    """Install global agent skills from skills-lock.json via the Vercel Skills CLI."""
    from .skills import install_skills

    install_skills(REPO_ROOT, yes=yes)


@install.command
def packages(
    *,
    profile: str = DEFAULT_PROFILE,
    verbose: Annotated[bool, cyclopts.Parameter(name=["--verbose", "-v"])] = False,
) -> None:
    """Install system packages for *profile*.

    arch-wsl2: pacman + AUR via pyinfra. windows: Scoop, natively, no pyinfra.
    """
    from .install import install_packages

    _validate_profile(profile)
    install_packages(REPO_ROOT, profile, verbose=verbose)


@install.command(name="python")
def python_tools() -> None:
    """Install the Python CLI tools in uv-tools.json that aren't installed yet."""
    from .install import install_python

    install_python(REPO_ROOT)


@install.command
def node(*, profile: str = DEFAULT_PROFILE) -> None:
    """Install global npm packages."""
    from .install import install_node

    _validate_profile(profile)
    install_node(REPO_ROOT, profile)


@install.command(name="cargo")
def cargo_tools() -> None:
    """Install Rust/Cargo tools from manifest [cargo].tools."""
    from .install import install_cargo

    install_cargo(REPO_ROOT)


@install.command(name="go")
def go_tools() -> None:
    """Install Go tools from manifest [go].tools."""
    from .install import install_go

    install_go(REPO_ROOT)


@repos.command
def manifest(
    *,
    root: Annotated[Path | None, cyclopts.Parameter(name=["--root", "-r"])] = None,
) -> None:
    """Regenerate MANIFEST.yaml for ROOT: org/url/description/topics/worktrees per repo.

    Scans ROOT for git checkouts, pulls description and topics from GitHub
    (batched, github.com only), and writes ROOT/MANIFEST.yaml. Any `note` you've
    hand-written for a repo is preserved across regenerations.
    """
    from .repos import build_manifest, print_summary

    root = (root or Path.cwd()).expanduser().resolve()
    manifest_path = root / "MANIFEST.yaml"
    found = build_manifest(root, manifest_path)
    print_summary(found, manifest_path)


@repos.command
def worktrees(
    *,
    root: Annotated[Path | None, cyclopts.Parameter(name=["--root", "-r"])] = None,
    fetch: bool = True,
    stale_days: int = 30,
    as_json: Annotated[bool, cyclopts.Parameter(name="--json")] = False,
    remove: Annotated[
        list[RemovableCategory] | None,
        cyclopts.Parameter(name="--remove", consume_multiple=True, negative=()),
    ] = None,
    dirty: DirtyChoice = "keep",
    yes: Annotated[bool, cyclopts.Parameter(name=["--yes", "-y"])] = False,
) -> None:
    """Classify every git worktree under ROOT and optionally remove the dead ones.

    Fetches each repo, looks up each branch's PR on GitHub, and sorts worktrees
    into: prunable, merged (in the base branch, or PR merged with nothing local
    beyond it), closed, stale (no PR, idle STALE_DAYS), and keep categories
    (dirty, unanchored, merged+local, open, unknown, in-use, locked, active).
    Ignored files other than build and cache output count as dirty. A dirty
    worktree's reason says what its commits alone would make it.

    --remove takes categories from prunable/merged/closed/stale, e.g.
    `--remove merged prunable`. Branches of merged and closed worktrees are
    deleted too; stale branches are kept since their commits may exist nowhere else.

    --dirty decides what happens to a dirty worktree whose commits fall in a
    --remove category. keep (default) leaves it. salvage commits its changes,
    untracked files and kept ignored files on top of HEAD as
    refs/salvage/<dir>-<timestamp> in the main repo, then removes it. prompt
    shows its status and asks whether to salvage, discard, or keep each one.
    List salvaged work with `git for-each-ref refs/salvage`; restore one with
    `git worktree add --detach <path> <ref> && git -C <path> reset --soft HEAD^`.
    """
    from .worktrees import Category, DirtyMode, print_report, removal_candidates, scan, to_json
    from .worktrees import remove as remove_worktrees

    root = (root or Path.cwd()).expanduser().resolve()
    targets = {Category(c) for c in remove or []}
    dirty_mode = DirtyMode(dirty)
    with console.status("Scanning worktrees..."):
        wts = scan(root, fetch=fetch, stale_days=stale_days)
    if as_json:
        print(to_json(wts))
    else:
        print_report(wts, root)
    if not targets:
        return

    candidates = removal_candidates(wts, targets, dirty_mode)
    if not candidates:
        return
    note = ""
    if n_dirty := sum(1 for w in candidates if w.category == Category.DIRTY):
        how = (
            "changes saved under refs/salvage/ first"
            if dirty_mode == DirtyMode.SALVAGE
            else "asked one at a time"
        )
        note = f" ({n_dirty} dirty: {how})"
    question = f"Remove {len(candidates)} worktree(s) in {', '.join(sorted(targets))}{note}? [y/N] "
    if not yes and input(question).lower() != "y":
        return
    remove_worktrees(wts, targets, dirty_mode)


@install.command(name="all")
def install_all(
    *,
    profile: str = DEFAULT_PROFILE,
    verbose: Annotated[bool, cyclopts.Parameter(name=["--verbose", "-v"])] = False,
    yes: Annotated[bool, cyclopts.Parameter(name=["--yes", "-y"])] = False,
) -> None:
    """Run all install subcommands in order.

    arch-wsl2: packages → python → node → cargo → go → claude → pi → skills.
    windows: packages → claude → pi → skills. The python/node/cargo/go steps all
    go through pyinfra, whose Windows local connector is experimental, and uv tools/
    cargo/go aren't part of the native-Windows install to begin with.
    """
    _validate_profile(profile)
    packages(profile=profile, verbose=verbose)
    if profile != "windows":
        python_tools()
        node(profile=profile)
        cargo_tools()
        go_tools()
    claude_code()
    pi_extensions()
    skills(yes=yes)


if __name__ == "__main__":
    app()
