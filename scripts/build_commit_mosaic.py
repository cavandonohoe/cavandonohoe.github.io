#!/usr/bin/env python3
"""List every personal commit across public repos for the commit SHA mosaic page.

Writes data/commit-mosaic/commits.csv with one row per commit (sha, UTC author
timestamp, repo), oldest first. Reuses the repo discovery and author rules from
developer_year_in_review.py so both pages count the same commits.
"""
import argparse
import subprocess
import sys
import tempfile
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from developer_year_in_review import default_ref, git, personal_commit, public_repos  # noqa: E402


def read_commits(repo, branch=None):
    if git(repo, "rev-parse", "--is-shallow-repository").strip() == "true":
        raise ValueError(f"Full commit history is required: {repo}")
    ref = default_ref(repo, branch)
    log = git(repo, "log", ref, "-z", "--format=%H|%aI|%an|%ae|%cn|%ce|%s")
    for entry in log.split("\0"):
        if not entry.strip():
            continue
        sha, stamp, name, email, committer_name, committer_email, subject = entry.strip().split("|", 6)
        if personal_commit(name, email, committer_name, committer_email, subject):
            when = datetime.fromisoformat(stamp).astimezone(timezone.utc)
            yield sha, when.strftime("%Y-%m-%dT%H:%M:%SZ")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repository-override", action="append", default=[], metavar="OWNER/REPO=PATH",
                        help="Use a full local checkout instead of cloning that repository")
    parser.add_argument("--output", type=Path, default=Path("data/commit-mosaic/commits.csv"))
    args = parser.parse_args()
    overrides = dict(entry.split("=", 1) for entry in args.repository_override)

    rows, seen = [], set()
    with tempfile.TemporaryDirectory() as tmp:
        for meta in public_repos():
            name, branch = meta["full_name"], meta.get("default_branch")
            dest = overrides.get(name)
            if not dest:
                dest = str(Path(tmp) / meta["name"])
                # Fail instead of publishing a silently incomplete mosaic.
                subprocess.run(["git", "clone", "--quiet", "--bare", "--filter=blob:none",
                                meta["clone_url"], dest], check=True, timeout=300)
            for sha, when in read_commits(dest, branch):
                if sha not in seen:
                    seen.add(sha)
                    rows.append((sha, when, meta["name"]))

    rows.sort(key=lambda row: (row[1], row[0]))
    args.output.parent.mkdir(parents=True, exist_ok=True)
    new = "sha,authored_at,repo\n" + "".join(f"{s},{w},{r}\n" for s, w, r in rows)
    if args.output.exists() and args.output.read_text() == new:
        print(f"{len(rows)} commits (unchanged)")
        return
    args.output.write_text(new)
    print(f"{len(rows)} commits written to {args.output}")


if __name__ == "__main__":
    main()
