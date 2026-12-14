"""Validate PR release notes and assemble a release in a disposable checkout."""

import datetime
import os
import re
import subprocess
import sys
from pathlib import Path

CHANGELOG = Path("CHANGELOG.md")
TYPES = ("major", "minor", "patch")
VERSION = r"(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)"
HEADING = re.compile(rf"^## ({VERSION}) - \d{{4}}-\d{{2}}-\d{{2}}$", re.M)


def git(*args):
    return subprocess.check_output(["git", *args], text=True).strip()


def parse_note(path):
    if path.is_symlink() or not path.is_file():
        raise ValueError(f"{path} must be a regular release file")
    first, _, body = path.read_text().partition("\n")
    marker, _, kind = first.partition(": ")
    if marker != "RELEASE_TYPE" or kind not in TYPES or not body.strip() or HEADING.search(body):
        raise ValueError(f"{path}: expected RELEASE_TYPE: patch, minor or major and a description")
    return kind, body.strip()


def check(base, skip):
    # Compare the PR head to its merge base. Notes already on main belong to other PRs.
    changes = git("diff", "--name-only", "--no-renames", "-z", f"{base}...HEAD").split("\0")
    code = any(
        p.startswith(("src/", "format/", "ppx/")) or p == "dune-project" or p.endswith(".opam")
        for p in changes
    )
    files = [Path(p) for p in changes if p.startswith("RELEASE/") and p.endswith(".md")]
    if skip and files:
        raise ValueError("Remove the release file or the 'skip release' label")
    if code and not files and not skip:
        raise ValueError("Add RELEASE/<slug>.md or apply the 'skip release' label")
    for path in files:
        if path.parent != Path("RELEASE") or path.name.startswith("."):
            raise ValueError(f"Use RELEASE/<slug>.md instead of {path}")
        if git("ls-tree", "--name-only", base, "--", str(path)):
            raise ValueError(f"{path} already belongs to a pending release. Use a new filename")
        parse_note(path)


def prepare(tag, out):
    if tag:
        if not re.fullmatch(rf"v?{VERSION}", tag):
            raise ValueError("Expected a release tag like v1.2.3")
        git("checkout", "--detach", f"refs/tags/{tag}")
        version = tag.removeprefix("v")
        entries = HEADING.split(CHANGELOG.read_text())
        notes = dict(zip(entries[1::2], entries[2::2])).get(version, "").strip()
        if not notes:
            raise ValueError(f"No changelog entry for {tag}")
    else:
        files = sorted(Path("RELEASE").glob("*.md"))
        if not files:
            print("No pending release notes")
            return
        changes = [parse_note(path) for path in files]
        old = CHANGELOG.read_text()
        header, _, rest = old.partition("\n")
        match = HEADING.match(rest.lstrip())
        if header != "# Changelog" or (rest.strip() and not match):
            raise ValueError("Expected # Changelog followed by the latest version entry")
        parts = list(map(int, match[1].split("."))) if match else [0, 0, 0]
        # The most significant requested bump wins. Reset all less significant parts.
        index = min(TYPES.index(kind) for kind, _ in changes)
        parts[index] += 1
        parts[index + 1:] = [0] * (2 - index)
        version = ".".join(map(str, parts))
        tag = f"v{version}"
        if git("tag", "--list", tag, version):
            raise ValueError(f"{version} already tagged. Retry with the existing tag")
        date = datetime.datetime.now(datetime.timezone.utc).date()
        notes = "\n\n".join(body for _, body in changes)
        entry = f"{header}\n\n## {version} - {date}\n\n{notes}\n"
        CHANGELOG.write_text(entry + ("\n" + rest.lstrip() if rest.strip() else ""))
        git("add", "CHANGELOG.md")
        git("rm", "--", *map(str, files))
        git("-c", "user.name=github-actions[bot]", "-c",
            "user.email=41898282+github-actions[bot]@users.noreply.github.com",
            "commit", "-m", f"Release {tag}")
        git("tag", tag)
        # Transfer only the tested release commit to the job with push permission.
        git("bundle", "create", str(out / "release.bundle"), f"refs/tags/{tag}", "^HEAD^")
    (out / "notes.md").write_text(notes + "\n")
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        print(f"tag={tag}\nversion={version}", file=output)
    print(f"Release {tag}\n\n{notes}")


if __name__ == "__main__":
    try:
        if sys.argv[1] == "check":
            check(sys.argv[2], os.environ.get("SKIP_RELEASE") == "true")
        elif sys.argv[1] == "prepare":
            prepare(os.environ.get("TAG", ""), Path(os.environ["RUNNER_TEMP"]))
        else:
            raise ValueError("Use check or prepare")
    except ValueError as error:
        sys.exit(str(error))
