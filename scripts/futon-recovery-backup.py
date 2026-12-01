#!/usr/bin/env python3
"""Copy all Zone Git branches and per-worktree WIP to two recovery hubs.

Recovery refs are deliberately separate from publication refs.  Repositories
are discovered from every immediate Git checkout under ~/code (except storage
and lean4), then de-duplicated by Git common directory.  Linked worktrees from
any location are included by `git worktree list`.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import resource
import subprocess
import tempfile
import time
from datetime import datetime, timezone
from urllib.parse import urlparse

DEFAULT_HUBS = [
    "ssh://joe@172.236.108.82:2222",
    "ssh://joe@172.236.28.208:2222",
]
EXCLUDE = {"storage", "lean4"}
MAX_UNTRACKED_BYTES = 20 * 1024 * 1024
FULL_RECONCILE_SECONDS = 24 * 60 * 60
FULL_FINGERPRINT_SECONDS = 6 * 60 * 60


def cpu_time():
    """CPU seconds used here and by completed Git/SSH child processes."""
    self_usage = resource.getrusage(resource.RUSAGE_SELF)
    child_usage = resource.getrusage(resource.RUSAGE_CHILDREN)
    return (self_usage.ru_utime + self_usage.ru_stime
            + child_usage.ru_utime + child_usage.ru_stime)


def run(args, cwd=None, env=None, check=False):
    p = subprocess.run(args, cwd=cwd, env=env, text=True,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if check and p.returncode:
        raise RuntimeError(f"{' '.join(args)}: {p.stderr.strip()}")
    return p


def git(path: Path, *args, env=None, check=False):
    return run(["git", "-C", str(path), *args], env=env, check=check)


def git_add(path: Path, flag: str, names, env):
    """git add FLAG for NAMES, passed on stdin: a few thousand untracked
    files on the command line is "Argument list too long" and the whole
    worktree's snapshot was held."""
    p = subprocess.run(["git", "-C", str(path), "add", flag,
                        "--pathspec-from-file=-", "--pathspec-file-nul"],
                       input="\0".join(names), env=env, text=True,
                       stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if p.returncode:
        raise RuntimeError(f"git add {flag} ({len(names)} paths): {p.stderr.strip()}")


def discover(code: Path):
    groups = {}
    for path in sorted(code.iterdir()):
        # A symlink at the top of ~/code points out of it (since 2026-11-13:
        # apm-frames, data, planetmath -> ~/storage, LeanEuclid -> a reference
        # clone). ~/storage is excluded by name above; reached through a link
        # it was enumerated again as "apm-frames" and failed every run.
        if path.is_symlink() or not path.is_dir() or path.name in EXCLUDE:
            continue
        common = git(path, "rev-parse", "--path-format=absolute", "--git-common-dir")
        if common.returncode:
            continue
        bare = git(path, "rev-parse", "--is-bare-repository")
        # Match the former zone-git-backup scope: working checkouts under
        # ~/code, not bare mirrors which have no uncommitted work to recover.
        if bare.returncode or bare.stdout.strip() == "true":
            continue
        key = str(Path(common.stdout.strip()).resolve())
        groups.setdefault(key, path)
    return list(groups.values())


def worktree_records(repo: Path):
    out = git(repo, "worktree", "list", "--porcelain", check=True).stdout
    records = []
    for block in out.strip().split("\n\n"):
        fields = dict(line.split(" ", 1) for line in block.splitlines() if " " in line)
        if "worktree" in fields:
            records.append({"path": Path(fields["worktree"]), "head": fields.get("HEAD", "")})
    return records


def worktrees(repo: Path):
    return [record["path"] for record in worktree_records(repo)]


def worktree_index(path: Path):
    dotgit = path / ".git"
    if dotgit.is_dir():
        return dotgit / "index"
    try:
        marker = dotgit.read_text().strip()
    except (FileNotFoundError, OSError):
        return dotgit / "index"
    if marker.startswith("gitdir: "):
        gitdir = Path(marker[8:])
        return (gitdir if gitdir.is_absolute() else path / gitdir) / "index"
    return dotgit / "index"


def ref_key(path: Path):
    slug = re.sub(r"[^A-Za-z0-9._-]+", "-", path.name).strip("-") or "root"
    digest = hashlib.sha256(str(path.resolve()).encode()).hexdigest()[:12]
    return f"{slug}-{digest}"


def dirty(path: Path):
    env = dict(os.environ, GIT_OPTIONAL_LOCKS="0")
    return bool(git(path, "status", "--porcelain=v1", "-uall", env=env).stdout)


def recovery_fingerprint(repo: Path, hubs, cutoff: int):
    """Hash everything whose recovery image can change, without writing Git objects."""
    digest = hashlib.sha256()
    digest.update(json.dumps({"hubs": hubs, "cutoff": cutoff}, sort_keys=True).encode())
    refs = git(repo, "for-each-ref", "--format=%(refname)%00%(objectname)",
               "refs/heads", "refs/tags", check=True).stdout
    digest.update(refs.encode())
    env = dict(os.environ, GIT_OPTIONAL_LOCKS="0")
    for record in worktree_records(repo):
        wt = record["path"]
        digest.update(str(wt.resolve()).encode())
        digest.update(b"\0")
        if not wt.exists():
            digest.update(b"unavailable\0")
            continue
        status = git(wt, "status", "--porcelain=v1", "-z", "-uall",
                     env=env, check=True).stdout
        digest.update(status.encode())
        # This includes staged and unstaged tracked content.  Hashing the patch
        # reads WIP but does not populate the object store or a temporary index.
        patch = git(wt, "diff", "HEAD", "--binary", "--no-ext-diff",
                    env=env, check=True).stdout
        digest.update(patch.encode())
        untracked = git(wt, "ls-files", "-z", "-o", "--exclude-standard",
                        env=env, check=True).stdout
        for name in filter(None, untracked.split("\0")):
            candidate = wt / name
            if candidate.is_file() and candidate.stat().st_size <= cutoff:
                digest.update(name.encode())
                digest.update(b"\0")
                with candidate.open("rb") as stream:
                    for chunk in iter(lambda: stream.read(1024 * 1024), b""):
                        digest.update(chunk)
    return digest.hexdigest()


def recovery_stat_key(repo: Path, hubs, cutoff: int):
    """Cheap change key: Git metadata and file stats, never file contents/diffs."""
    digest = hashlib.sha256()
    digest.update(json.dumps({"hubs": hubs, "cutoff": cutoff}, sort_keys=True).encode())
    refs = git(repo, "for-each-ref", "--format=%(refname)%00%(objectname)",
               "refs/heads", "refs/tags", check=True).stdout
    digest.update(refs.encode())
    for record in worktree_records(repo):
        wt = record["path"]
        digest.update(str(wt.resolve()).encode())
        digest.update(b"\0")
        if not wt.exists():
            digest.update(b"unavailable\0")
            continue
        digest.update(record["head"].encode())
        index = worktree_index(wt)
        try:
            stat = index.stat()
            digest.update(f"index\0{stat.st_size}\0{stat.st_mtime_ns}\0".encode())
        except FileNotFoundError:
            digest.update(b"index-missing\0")
        names = git(wt, "ls-files", "-z", "-m", "-o", "--exclude-standard",
                    check=True).stdout
        for name in filter(None, names.split("\0")):
            digest.update(name.encode())
            digest.update(b"\0")
            try:
                stat = (wt / name).lstat()
                digest.update(f"{stat.st_size}\0{stat.st_mtime_ns}\0".encode())
            except FileNotFoundError:
                digest.update(b"missing\0")
    return digest.hexdigest()


def snapshot(path: Path, ref: str, cutoff: int):
    head = git(path, "rev-parse", "-q", "--verify", "HEAD")
    if head.returncode:
        return {"status": "held", "reason": "head-missing"}
    with tempfile.NamedTemporaryFile() as idx:
        env = dict(os.environ, GIT_INDEX_FILE=idx.name)
        git(path, "read-tree", "HEAD", env=env, check=True)
        changed_raw = git(path, "diff", "HEAD", "--name-only", "-z", check=True).stdout
        changed = list(filter(None, changed_raw.split("\0")))
        # Never ask Git to walk the whole working tree merely to update a
        # temporary index.  Some linked worktrees contain large ignored build
        # trees; explicit changed paths keep snapshot cost proportional to WIP.
        if changed:
            git_add(path, "-u", changed, env)
        raw = git(path, "ls-files", "-z", "-o", "--exclude-standard", check=True).stdout
        included, excluded = [], []
        for name in filter(None, raw.split("\0")):
            candidate = path / name
            if candidate.is_file() and candidate.stat().st_size <= cutoff:
                included.append(name)
            else:
                excluded.append(name)
        if included:
            git_add(path, "-f", included, env)
        tree = git(path, "write-tree", env=env, check=True).stdout.strip()
    old = git(path, "rev-parse", "-q", "--verify", ref)
    if old.returncode == 0:
        old_tree = git(path, "rev-parse", f"{old.stdout.strip()}^{{tree}}", check=True).stdout.strip()
        if old_tree == tree:
            return {"status": "unchanged", "ref": ref, "sha": old.stdout.strip(),
                    "included": len(included), "excluded": len(excluded)}
    message = f"zone wip snapshot {datetime.now(timezone.utc).isoformat()} {path}"
    made = subprocess.run(["git", "-C", str(path), "commit-tree", tree, "-p", head.stdout.strip()],
                          input=message + "\n", text=True, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, check=True).stdout.strip()
    git(path, "update-ref", ref, made, check=True)
    return {"status": "written", "ref": ref, "sha": made,
            "included": len(included), "excluded": len(excluded)}


def ensure_hub(hub: str, name: str):
    if "://" not in hub:
        bare = Path(hub) / f"{name}.git"
        if not bare.exists():
            run(["git", "init", "--bare", str(bare)], check=True)
        run(["git", "-C", str(bare), "config", "receive.shallowUpdate", "true"], check=True)
        return str(bare)
    u = urlparse(hub)
    target = f"{u.username + '@' if u.username else ''}{u.hostname}"
    port = str(u.port or 22)
    remote_dir = f"git/zone-backup/{name}.git"
    run(["ssh", "-o", "BatchMode=yes", "-p", port, target,
         f"[ -d {remote_dir} ] || git init -q --bare {remote_dir}; "
         f"git -C {remote_dir} config receive.shallowUpdate true"], check=True)
    return f"{hub}/~/git/zone-backup/{name}.git"


def backup_repo(repo: Path, hubs, cutoff, cached=None, force_full=False, now=None):
    name = repo.name
    now = now or datetime.now(timezone.utc)
    common = Path(git(repo, "rev-parse", "--path-format=absolute", "--git-common-dir",
                      check=True).stdout.strip())
    hook = common / "hooks" / "post-commit"
    fingerprint_wall_start = time.monotonic()
    fingerprint_cpu_start = cpu_time()
    stat_key = recovery_stat_key(repo, hubs, cutoff)
    try:
        full_at = datetime.fromisoformat(cached["full-fingerprint-at"])
    except (KeyError, TypeError, ValueError):
        full_at = None
    force_fingerprint = (force_full or full_at is None
                         or (now - full_at).total_seconds() >= FULL_FINGERPRINT_SECONDS)
    stat_hit = (not force_fingerprint and cached and cached.get("ok")
                and cached.get("stat-key") == stat_key)
    fingerprint = (cached["fingerprint"] if stat_hit
                   else recovery_fingerprint(repo, hubs, cutoff))
    if not stat_hit:
        full_at = now
    fingerprint_timing = {
        "wall-seconds": round(time.monotonic() - fingerprint_wall_start, 6),
        "cpu-seconds": round(cpu_time() - fingerprint_cpu_start, 6),
        "mode": "stat-key-hit" if stat_hit else "full",
    }
    if (not force_full and cached and cached.get("ok")
            and cached.get("fingerprint") == fingerprint):
        row = dict(cached["row"])
        row.update(path=str(repo))
        row["recovery-mode"] = "unchanged-skip"
        row["recovery-fingerprint"] = fingerprint
        row["recovery-stat-key"] = stat_key
        row["full-fingerprint-at"] = full_at.isoformat()
        row["post-commit-hook-installed"] = hook.exists() and os.access(hook, os.X_OK)
        row["timings"] = {"fingerprint": fingerprint_timing,
                          "push": {"wall-seconds": 0.0, "cpu-seconds": 0.0}}
        return row
    rows, active_refs = [], []
    legacy = git(repo, "rev-parse", "-q", "--verify", "refs/backup/wip")
    migrated_legacy = legacy.returncode == 0
    if migrated_legacy:
        git(repo, "update-ref", "refs/backup/wip-legacy", legacy.stdout.strip(), check=True)
        git(repo, "update-ref", "-d", "refs/backup/wip", check=True)
    for wt in worktrees(repo):
        row = {"path": str(wt), "key": ref_key(wt)}
        ref = f"refs/backup/wip/{row['key']}"
        if not wt.exists():
            row.update(status="unavailable")
        elif dirty(wt):
            try:
                row.update(snapshot(wt, ref, cutoff))
                active_refs.append(ref)
            except Exception as exc:
                row.update(status="held", reason="snapshot-failed", error=str(exc))
        else:
            git(repo, "update-ref", "-d", ref)
            row.update(status="clean")
        rows.append(row)
    outcomes = []
    tags = git(repo, "for-each-ref", "--format=%(refname)", "refs/tags",
               check=True).stdout.splitlines()
    readable_tags, excluded_tags = [], []
    for tag in tags:
        if git(repo, "cat-file", "-e", f"{tag}^{{}}").returncode == 0:
            readable_tags.append(tag)
        else:
            excluded_tags.append({"ref": tag, "reason": "target-object-unavailable"})
    specs = ["+refs/heads/*:refs/backup/branches/*",
             "+refs/backup/wip/*:refs/backup/wip/*",
             *[f"+{tag}:refs/backup/tags/{tag.removeprefix('refs/tags/')}"
               for tag in readable_tags]]
    push_wall_start = time.monotonic()
    push_cpu_start = cpu_time()
    for hub in hubs:
        try:
            remote = ensure_hub(hub, name)
            # A scalar refs/backup/wip and child refs cannot coexist.  An
            # earlier interrupted migration may have removed the local scalar
            # while leaving the remote one, so always free the remote name.
            legacy_local = git(repo, "rev-parse", "-q", "--verify",
                               "refs/backup/wip-legacy")
            migration_specs = [":refs/backup/wip"]
            if legacy_local.returncode == 0:
                migration_specs.insert(
                    0, "+refs/backup/wip-legacy:refs/backup/wip-legacy")
            git(repo, "push", "--no-verify", remote, *migration_specs)
            # Recovery copies bypass publication hooks by design: their refs
            # are private to the hubs and do not publish forbidden history.
            p = git(repo, "push", "--no-verify", "--prune", remote, *specs)
            outcomes.append({"hub": hub, "ok": p.returncode == 0,
                             "error": p.stderr.strip() if p.returncode else None})
        except Exception as exc:
            outcomes.append({"hub": hub, "ok": False, "error": str(exc)})
    push_timing = {
        "wall-seconds": round(time.monotonic() - push_wall_start, 6),
        "cpu-seconds": round(cpu_time() - push_cpu_start, 6),
    }
    return {"repo": name, "path": str(repo), "worktrees": rows,
            "hubs": outcomes,
            "ok": (all(x["ok"] for x in outcomes)
                   and not any(x["status"] == "held" for x in rows)),
            "untracked-cutoff-bytes": cutoff,
            "excluded-tags": excluded_tags,
            "legacy-wip-migrated": migrated_legacy,
            "recovery-mode": "full",
            "recovery-fingerprint": fingerprint,
            "recovery-stat-key": stat_key,
            "full-fingerprint-at": full_at.isoformat(),
            "timings": {"fingerprint": fingerprint_timing, "push": push_timing},
            "post-commit-hook-installed": hook.exists() and os.access(hook, os.X_OK)}


def read_cache(path: Path):
    try:
        return json.loads(path.read_text())
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        return {"repos": {}}


def write_cache(path: Path, report, last_full_at):
    state = {"version": 1, "last-full-at": last_full_at, "repos": {}}
    for row in report["repos"]:
        state["repos"][row["path"]] = {
            "fingerprint": row["recovery-fingerprint"],
            "stat-key": row["recovery-stat-key"],
            "full-fingerprint-at": row["full-fingerprint-at"],
            "ok": row["ok"],
            "row": row,
        }
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=path.parent, delete=False) as stream:
        json.dump(state, stream, indent=2, sort_keys=True)
        stream.write("\n")
        tmp = Path(stream.name)
    tmp.replace(path)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--code", type=Path, default=Path.home() / "code")
    ap.add_argument("--hub", action="append", dest="hubs")
    ap.add_argument("--receipt", type=Path)
    ap.add_argument("--state", type=Path,
                    default=Path.home() / ".local/state/futon-clean/recovery-cache.json")
    ap.add_argument("--full", action="store_true")
    ap.add_argument("--max-untracked-bytes", type=int, default=MAX_UNTRACKED_BYTES)
    args = ap.parse_args()
    hubs = args.hubs or DEFAULT_HUBS
    cache = read_cache(args.state)
    now = datetime.now(timezone.utc)
    try:
        last_full = datetime.fromisoformat(cache["last-full-at"])
    except (KeyError, TypeError, ValueError):
        last_full = None
    force_full = (args.full or last_full is None
                  or (now - last_full).total_seconds() >= FULL_RECONCILE_SECONDS)
    rows = [backup_repo(repo, hubs, args.max_untracked_bytes,
                        cache.get("repos", {}).get(str(repo)), force_full, now)
            for repo in discover(args.code)]
    report = {"ok": all(r["ok"] for r in rows),
              "at": now.isoformat(),
              "scope": "all-immediate-code-git-repositories-plus-linked-worktrees",
              "reconciliation": "full" if force_full else "incremental",
              "full-reconcile-seconds": FULL_RECONCILE_SECONDS,
              "full-fingerprint-seconds": FULL_FINGERPRINT_SECONDS,
              "repos": rows}
    write_cache(args.state, report,
                now.isoformat() if force_full else cache.get("last-full-at"))
    encoded = json.dumps(report, indent=2, sort_keys=True)
    if args.receipt:
        args.receipt.parent.mkdir(parents=True, exist_ok=True)
        args.receipt.write_text(encoded + "\n")
    print(encoded)
    raise SystemExit(0 if report["ok"] else 1)


if __name__ == "__main__":
    main()
