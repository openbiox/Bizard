#!/usr/bin/env python3
"""Generate release notes for site-release.yml.

Produces a structured Markdown body so a release is never just a bare
version line:

  - intro line
  - a PR list derived from the commits since the previous release tag
    (grouped: content / CI / other, with links and short titles)
  - a Links section (site, MCP package, full compare diff)

A curated file takes precedence — pass one to site-release.yml via its
`notes_file` input (e.g. `.github/release-notes/1.6.0.md`); this script
is the fallback that still yields useful notes.

Usage:
    build-release-notes.py --version 1.5.0 --out /tmp/notes.md [--repo openbiox/Bizard]
"""
import argparse
import re
import subprocess
import sys

VERSION_TAG_RE = re.compile(r"^v\d+\.\d+\.\d+$")
PR_RE = re.compile(r"\(#(\d+)\)\s*$")

# Commit-subject prefixes mapped to note sections, first match wins.
GROUPS = [
    ("Content", ("content:", "fix(tutorials)", "feat(tutorials)", "fix(Omics", "docs(")),
    ("CI, render and release", ("fix(ci)", "ci:", "refactor(ci)", "perf(ci)")),
    ("MCP server", ("fix(mcp", "feat(mcp", "chore(mcp")),
]

# Automated bot PRs that are noise in a changelog.
SKIP_TITLE_PREFIXES = (
    "chore: refresh renv.lock",
    "chore: refresh requirements.lock",
    "chore(mcp): regenerate content bundle",
    "chore: regenerate AI skill document",
    "chore: compress images",
    "chore: auto-translate",
    "chore: update dependencies",
)


def run(*args):
    return subprocess.run(args, capture_output=True, text=True, check=True).stdout


def previous_tag(current):
    """Most recent version tag before `current`, by version sort."""
    tags = [t for t in run("git", "tag", "--sort=-v:refname").split() if VERSION_TAG_RE.match(t)]
    for tag in tags:
        if tag != f"v{current}":
            return tag
    return None


def collect_prs(prev_tag):
    rng = f"{prev_tag}..HEAD" if prev_tag else "HEAD"
    subjects = run("git", "log", rng, "--no-merges", "--format=%s").splitlines()
    seen, prs = set(), []
    for subject in subjects:
        m = PR_RE.search(subject)
        if not m:
            continue
        num = int(m.group(1))
        if num in seen:
            continue
        if subject.startswith(SKIP_TITLE_PREFIXES):
            continue
        seen.add(num)
        title = PR_RE.sub("", subject).strip()
        prs.append((num, title))
    return sorted(prs, key=lambda p: p[0])


def group_of(title):
    for name, prefixes in GROUPS:
        if title.startswith(prefixes):
            return name
    return "Other changes"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--version", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--repo", default="openbiox/Bizard")
    args = ap.parse_args()

    prev_tag = previous_tag(args.version)
    prs = collect_prs(prev_tag)

    lines = [f"Bizard platform release {args.version}.", ""]
    if prev_tag:
        lines.append(
            f"Changes merged since [{prev_tag}](https://github.com/{args.repo}/releases/tag/{prev_tag})."
        )
    else:
        lines.append(f"Changes merged up to this release.")
    lines.append("")

    if prs:
        buckets = {}
        for num, title in prs:
            buckets.setdefault(group_of(title), []).append((num, title))
        for name in [g[0] for g in GROUPS] + ["Other changes"]:
            items = buckets.get(name)
            if not items:
                continue
            lines.append(f"## {name}")
            lines.append("")
            for num, title in items:
                lines.append(f"- {title} ([#{num}](https://github.com/{args.repo}/pull/{num}))")
            lines.append("")
    else:
        lines.append("_No pull requests recorded in this range._")
        lines.append("")

    lines += [
        "## Release Validation",
        "",
        "- Site Release workflow: see this release's workflow run.",
        f"- `@openbiox/bizard-mcp@{args.version}` published to npm "
        f"(https://www.npmjs.com/package/@openbiox/bizard-mcp/v/{args.version}).",
        "",
        "## Links",
        "",
        f"- Site: https://openbiox.github.io/Bizard/",
        f"- MCP package: https://www.npmjs.com/package/@openbiox/bizard-mcp",
    ]
    if prev_tag:
        lines.append(f"- Full diff: https://github.com/{args.repo}/compare/{prev_tag}...v{args.version}")
    lines.append("")

    with open(args.out, "w", encoding="utf-8") as fh:
        fh.write("\n".join(lines))
    print(f"wrote {args.out} ({len(prs)} PR(s), range {prev_tag or 'initial'}..v{args.version})")


if __name__ == "__main__":
    sys.exit(main())
