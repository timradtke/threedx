"""
Helpers for the release workflow (`.github/workflows/release.yml`).

    python .github/scripts/release.py check v0.2.0 --news NEWS.md
    python .github/scripts/release.py notes 0.2.0 --news NEWS.md

`check` verifies that a tag is a valid release tag, that it matches the
version in `pyproject.toml`, that `NEWS.md` has a section for it, and
(optionally) that the tagged commit is on the main branch. It prints the
version and whether it is a pre-release as `key=value` lines, suitable for
`$GITHUB_OUTPUT`.

`notes` prints the `NEWS.md` section of a version, to be used as release notes.

Requires Python 3.11 or newer (for `tomllib`); uses only the standard library.
"""

import argparse
import re
import subprocess
import sys
import tomllib
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]

# vX.Y.Z, optionally followed by a pre-release suffix such as a1, b2, rc1
TAG_PATTERN = re.compile(r"^v(\d+\.\d+\.\d+)((?:a|b|rc)\d+)?$")
NEWS_HEADING = re.compile(r"^## threedx (\S+)")


def fail(message: str) -> None:
    print(f"error: {message}", file=sys.stderr)
    sys.exit(1)


def news_section(news: Path, version: str) -> str | None:
    """Return the body of the `## threedx <version>` section, or None."""
    lines = news.read_text(encoding="utf-8").splitlines()
    body: list[str] | None = None
    for line in lines:
        heading = NEWS_HEADING.match(line)
        if heading:
            if body is not None:
                break
            if heading.group(1) == version:
                body = []
            continue
        if body is not None:
            body.append(line)
    if body is None:
        return None
    return "\n".join(body).strip() + "\n"


def pyproject_version(pyproject: Path) -> str:
    with pyproject.open("rb") as f:
        return tomllib.load(f)["project"]["version"]


def check(args: argparse.Namespace) -> None:
    match = TAG_PATTERN.match(args.tag)
    if not match:
        fail(
            f"tag {args.tag!r} is not a release tag; expected vX.Y.Z or "
            f"vX.Y.Z followed by a pre-release suffix (a1, b1, rc1, ...)."
        )
    version = args.tag[1:]

    project_version = pyproject_version(args.pyproject)
    if project_version != version:
        fail(
            f"tag {args.tag} does not match the version {project_version!r} "
            f"in {args.pyproject}."
        )

    if news_section(args.news, version) is None:
        fail(f"{args.news} has no '## threedx {version}' section.")

    if args.main_ref:
        is_ancestor = subprocess.run(
            ["git", "merge-base", "--is-ancestor", args.tag, args.main_ref],
            cwd=REPO_ROOT,
        )
        if is_ancestor.returncode != 0:
            fail(f"the commit of tag {args.tag} is not on {args.main_ref}.")

    print(f"version={version}")
    print(f"prerelease={'true' if match.group(2) else 'false'}")


def notes(args: argparse.Namespace) -> None:
    section = news_section(args.news, args.version)
    if section is None:
        fail(f"{args.news} has no '## threedx {args.version}' section.")
    sys.stdout.write(section)


def main() -> None:
    parser = argparse.ArgumentParser(description="Release helpers.")
    sub = parser.add_subparsers(required=True)

    p_check = sub.add_parser("check", help="Validate a release tag.")
    p_check.add_argument("tag")
    p_check.add_argument("--news", type=Path, default=REPO_ROOT / "NEWS.md")
    p_check.add_argument(
        "--pyproject", type=Path, default=REPO_ROOT / "pyproject.toml"
    )
    p_check.add_argument(
        "--main-ref",
        help="Require the tagged commit to be an ancestor of this ref "
             "(e.g. origin/main).",
    )
    p_check.set_defaults(func=check)

    p_notes = sub.add_parser("notes", help="Print a version's NEWS section.")
    p_notes.add_argument("version")
    p_notes.add_argument("--news", type=Path, default=REPO_ROOT / "NEWS.md")
    p_notes.set_defaults(func=notes)

    args = parser.parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
