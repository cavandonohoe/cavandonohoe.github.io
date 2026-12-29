#!/usr/bin/env python3
"""Draw every personal commit across public repos as the README commit SHA mosaic.

Writes images/readme/commit-mosaic.svg: one square per commit, colored by the
first six hex characters of its SHA, grouped by year (newest first) so block
size shows volume. Reuses the repo discovery and author rules from
developer_year_in_review.py so it counts the same commits as the year in review.
"""
import argparse
import subprocess
import sys
import tempfile
import math
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from developer_year_in_review import default_ref, git, personal_commit, public_repos  # noqa: E402
from generated_output import write_svg_if_changed  # noqa: E402

COLS, CELL, GAP, LABEL_W, PAD = 60, 10, 2, 92, 20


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
            yield sha, when


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repository-override", action="append", default=[], metavar="OWNER/REPO=PATH",
                        help="Use a full local checkout instead of cloning that repository")
    parser.add_argument("--output", type=Path, default=Path("images/readme/commit-mosaic.svg"))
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
    years = {}
    for row in rows:
        years.setdefault(row[1].year, []).append(row)

    step = CELL + GAP
    width = PAD * 2 + LABEL_W + COLS * step - GAP
    y = PAD + 40
    parts = []
    for year in sorted(years, reverse=True):
        commits = years[year]
        n = len(commits)
        parts.append(f'<text x="{PAD}" y="{y + 10}" class="year">{year}</text>')
        parts.append(f'<text x="{PAD}" y="{y + 26}" class="count">{n:,} commit{"" if n == 1 else "s"}</text>')
        for i, (sha, when, repo) in enumerate(commits):
            cx = PAD + LABEL_W + (i % COLS) * step
            cy = y + (i // COLS) * step
            parts.append(
                f'<rect x="{cx}" y="{cy}" width="{CELL}" height="{CELL}" rx="2" fill="#{sha[:6]}">'
                f'<title>{sha[:7]} {repo} {when:%Y-%m-%d}</title></rect>'
            )
        y += max(math.ceil(n / COLS) * step, 32) + 16
    height = y + 14
    first = rows[0][1].strftime("%B %Y") if rows else ""
    svg = (
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" role="img" '
        f'aria-label="Commit SHA mosaic: {len(rows):,} commits, one square each, colored by SHA">'
        "<style>text{font-family:system-ui,-apple-system,sans-serif}"
        ".title{font-size:15px;font-weight:600;fill:#f9fafb}.year{font-size:14px;font-weight:700;fill:#f9fafb}"
        ".count,.note{font-size:11px;fill:#9ca3af}</style>"
        f'<rect width="{width}" height="{height}" rx="14" fill="#111827"/>'
        f'<text x="{PAD}" y="{PAD + 14}" class="title">{len(rows):,} commits to public repos since {first}</text>'
        f'{"".join(parts)}'
        f'<text x="{PAD}" y="{height - 12}" class="note">Generated {datetime.now(timezone.utc).date().isoformat()}</text>'
        "</svg>\n"
    )
    changed = write_svg_if_changed(str(args.output), svg)
    print(f"{len(rows)} commits{'' if changed else ' (unchanged)'} -> {args.output}")

if __name__ == "__main__":
    main()
