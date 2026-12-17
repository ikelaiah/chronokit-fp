"""Prepare a release in a clean checkout. Never commit, tag or push from here."""

from __future__ import annotations

import argparse
import json
import re
import subprocess
from datetime import datetime, timezone
from pathlib import Path

from check_release import SEMVER_PATTERN, check_release, git_ref_resolves, tag_name_for


ROOT = Path(__file__).resolve().parents[1]


def next_version(requested: str, current: str) -> str:
    version = requested.removeprefix("v")
    if not version.isascii() or not SEMVER_PATTERN.fullmatch(version):
        raise ValueError("Enter a stable version such as 1.8.0 or v1.8.0")
    if tuple(map(int, version.split("."))) <= tuple(map(int, current.split("."))):
        raise ValueError(f"Version must be newer than {current}")
    return version


def replace_once(text: str, old: str, new: str) -> str:
    if text.count(old) != 1:
        raise ValueError(f"Expected exactly one occurrence of {old!r}")
    return text.replace(old, new)


def release_changes(changelog: str, previous: str, comparison: str) -> str:
    pending = changelog.partition("## [Unreleased]")[2].partition(f"## [{previous}]")[0]
    return pending.strip() or f"See the [changes since {previous}]({comparison})."


def prepare_files(root: Path, version: str, date: str) -> dict[Path, str]:
    """Plan all edits before writing so an unexpected file format fails cleanly."""
    docs = root / "docs"
    catalogue = docs / "versions.json"
    data = json.loads(catalogue.read_text(encoding="utf-8"))
    old = data["current"]
    version = next_version(version, old)
    tag = tag_name_for(version)
    major, minor, patch = version.split(".")
    edits: dict[Path, str] = {}

    def update(path: Path, before: str, after: str) -> None:
        edits[path] = replace_once(path.read_text(encoding="utf-8"), before, after)

    update(root / "README.md", f"badge/version-{old}-", f"badge/version-{version}-")
    update(root / "src/ChronoKit.pas", f"@version {old}", f"@version {version}")
    update(docs / "ChronoKit-FP.md", f"ChronoKit-FP v{old} task guide", f"ChronoKit-FP {tag} task guide")
    update(docs / "Cheat-Sheet.md", f"preferred v{old.rsplit('.', 1)[0]}", f"preferred v{major}.{minor}")

    package = root / "packages/lazarus/chronokit_fp.lpk"
    xml = package.read_text(encoding="utf-8")
    pattern = r'<Version Major="\d+" Minor="\d+"(?: Release="\d+")?/>'
    replacement = f'<Version Major="{major}" Minor="{minor}" Release="{patch}"/>'
    edits[package], count = re.subn(pattern, replacement, xml)
    if count != 1:
        raise ValueError(f"Expected one Lazarus package version in {package}")

    data["current"] = version
    data["versions"].insert(0, {"release": version, "source_ref": tag})
    edits[catalogue] = json.dumps(data, indent=2, ensure_ascii=False) + "\n"

    layout_path = docs / "layout.json"
    layout = layout_path.read_text(encoding="utf-8")
    layout = replace_once(layout, f'"release": "{old}"', f'"release": "{version}"')
    for prefix in ("PR", "RELEASE-NOTES"):
        # Keep the compact navigation formatting and insert into both page lists.
        anchor = f'    "{prefix}-v{old}.md",'
        if layout.count(anchor) != 2:
            raise ValueError(f"Expected {prefix} in required_pages and hidden_pages")
        layout = layout.replace(anchor, f'{anchor}\n    "{prefix}-{tag}.md",')
    edits[layout_path] = layout

    comparison = f"{data['repository_url']}/compare/v{old}...{tag}"
    manual = f"{data['site_url']}/{version}/"
    changelog = root / "CHANGELOG.md"
    content = changelog.read_text(encoding="utf-8")
    changes = release_changes(content, old, comparison)
    start = "## [Unreleased]"
    end = f"## [{old}]"
    if content.count(start) != 1 or content.count(end) != 1 or content.index(start) > content.index(end):
        raise ValueError("Expected Unreleased followed by the current changelog entry")
    edits[changelog] = (
        content.partition(start)[0] + f"{start}\n\n## [{version}] - {date}\n\n"
        + changes + "\n\n" + end + content.partition(end)[2]
    )
    edits[docs / f"RELEASE-NOTES-{tag}.md"] = f"""# ChronoKit-FP {version}

Released {date}

## What's changed

{changes}

## Get started

[Installation guide]({manual}Getting-Started.html) · [Versioned manual]({manual}) · [Full comparison]({comparison})

For offline use, verify chronokit-fp-docs-{version}.zip against the attached
SHA-256 checksum. Extract the archive and open index.html to browse all
{len(data['versions'])} editions.
"""
    edits[docs / f"PR-{tag}.md"] = f"""# ChronoKit-FP {version} release summary

[Release notes](RELEASE-NOTES-{tag}.md) · [Changes since {old}]({comparison})

The release workflow tests the prepared commit on Windows and Linux.
It validates the package, API manifests and documentation before publishing.
"""
    return edits


def prepare(root: Path, requested: str) -> str:
    current = json.loads((root / "docs/versions.json").read_text(encoding="utf-8"))["current"]
    version = next_version(requested, current)
    if git_ref_resolves(root, tag_name_for(version)):
        raise ValueError(f"Ref v{version} already exists")
    if subprocess.check_output(["git", "status", "--porcelain"], cwd=root):
        raise ValueError("Use a clean checkout for release preparation")
    errors = check_release(root, "released")
    if errors:
        raise ValueError("\n".join(errors))
    files = prepare_files(root, version, datetime.now(timezone.utc).date().isoformat())
    for path, text in files.items():
        path.write_text(text, encoding="utf-8", newline="\n")
    for platform in ("windows", "linux"):
        subprocess.run(["pwsh", "-NoProfile", "-File", "tools/GenerateApiManifest.ps1",
                        "-Platform", platform], cwd=root, check=True)
    subprocess.run(["pwsh", "-NoProfile", "-File", "tools/GenerateApiReference.ps1"], cwd=root, check=True)
    errors = check_release(root, "pre-tag", version)
    if errors:
        raise ValueError("\n".join(errors))
    return version


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("version")
    try:
        print(f"Prepared v{prepare(ROOT, parser.parse_args().version)}")
    except ValueError as error:
        parser.error(str(error))
