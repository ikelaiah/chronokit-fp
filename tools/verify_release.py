"""Verify the latest stable GitHub release and every published manual."""

from __future__ import annotations

import argparse
import hashlib
import io
import json
import os
import subprocess
import tempfile
import time
import zipfile
from concurrent.futures import ThreadPoolExecutor
from http.client import IncompleteRead
from pathlib import Path
from urllib.error import HTTPError, URLError
from urllib.parse import quote
from urllib.request import Request, urlopen

from check_built_docs import check_site
from check_release import check_release

ROOT = Path(__file__).resolve().parents[1]
MAX_DOWNLOAD = 128 * 1024 * 1024
RETRY_DELAYS = (2, 4, 8, 16, 32)


def download(url: str, expected: bytes | None = None) -> bytes:
    """Retry temporary failures and stale Pages responses, one URL at a time."""
    request = Request(url, headers={"User-Agent": "ChronoKit-FP-release-check", "Cache-Control": "no-cache"})
    token = os.getenv("GITHUB_TOKEN")
    if token and url.startswith("https://api.github.com/"):
        request.add_unredirected_header("Authorization", f"Bearer {token}")

    for attempt in range(len(RETRY_DELAYS) + 1):
        retry_after = ""
        try:
            with urlopen(request, timeout=30) as response:
                data = response.read(MAX_DOWNLOAD + 1)
                if len(data) > MAX_DOWNLOAD:
                    raise ValueError(f"{url} exceeds the download limit")
                if response.headers.get("Content-Length") and len(data) < int(response.headers["Content-Length"]):
                    raise IncompleteRead(data)
                if expected is None or data == expected:
                    return data
                reason = "served content differs from the release archive"
        except HTTPError as error:
            error.close()
            reason = f"HTTP {error.code}"
            retry_after = error.headers.get("Retry-After", "")
            if error.code not in (404, 408, 425, 429, 500, 502, 503, 504) and not (
                error.code == 403 and retry_after
            ):
                raise ValueError(f"{url}: {reason}") from error
        except (URLError, TimeoutError, ConnectionError, IncompleteRead) as error:
            reason = str(error)

        if attempt == len(RETRY_DELAYS):
            raise ValueError(f"{url}: {reason} after {attempt + 1} attempts")
        delay = RETRY_DELAYS[attempt]
        if retry_after.isdecimal():
            delay = max(delay, min(60, int(retry_after)))
        print(f"{url}: {reason}. Retrying in {delay}s.", flush=True)
        time.sleep(delay)


def release_archive(repository: str, version: str, expected_sha256: str = "") -> bytes:
    tag = f"v{version}"
    repo = repository.removeprefix("https://github.com/")
    # The 1.8.2 package predates the independently published DocSprout edition.
    endpoint = "latest"
    if version == "1.8.2" and not expected_sha256:
        tag = "docs-v1.8.2-docsprout-1.22.0"
        endpoint = f"tags/{tag}"
    release = json.loads(download(f"https://api.github.com/repos/{repo}/releases/{endpoint}"))
    if (release.get("tag_name") != tag or not release.get("published_at")
            or release.get("draft") is not False or release.get("prerelease") is not False
            or release.get("html_url") != f"{repository}/releases/tag/{tag}"):
        raise ValueError(f"Expected {tag} as the latest stable release, got {release.get('tag_name')!r}")

    def asset(name: str) -> bytes:
        matches = [item for item in release["assets"] if item["name"] == name]
        if len(matches) != 1 or matches[0]["state"] != "uploaded":
            raise ValueError(f"Expected one uploaded asset named {name}")
        metadata = matches[0]
        url = f"{repository}/releases/download/{tag}/{name}"
        if metadata["browser_download_url"] != url:
            raise ValueError(f"Unexpected download URL for {name}")
        data = download(url)
        digest = hashlib.sha256(data).hexdigest()
        if len(data) != metadata["size"] or metadata.get("digest") != f"sha256:{digest}":
            raise ValueError(f"{name} does not match GitHub's size or SHA-256 digest")
        return data

    name = f"chronokit-fp-docs-{version}.zip"
    checksum = asset(name + ".sha256")
    archive = asset(name)
    digest = hashlib.sha256(archive).hexdigest()
    if checksum.split() != [digest.encode(), name.encode()]:
        raise ValueError(f"Published checksum must contain {digest} and {name}")
    if expected_sha256 and digest != expected_sha256:
        raise ValueError(f"{name} differs from the package tested before publication")
    print(f"Verified {tag} and both published downloads. SHA-256 {digest}")
    return archive


def unpack(archive: bytes, site: Path, version: str) -> None:
    """Only materialize regular file content under the expected archive root."""
    prefix = f"chronokit-fp-docs-{version}/"
    with zipfile.ZipFile(io.BytesIO(archive)) as bundle:
        if sum(item.file_size for item in bundle.infolist()) > 4 * MAX_DOWNLOAD:
            raise ValueError("Documentation archive exceeds the unpacked size limit")
        for item in bundle.infolist():
            relative = item.filename.removeprefix(prefix)
            if (not item.filename.startswith(prefix) or "\\" in relative or ":" in relative
                    or any(part in ("", ".", "..") for part in relative.split("/"))):
                raise ValueError(f"Unexpected archive path {item.filename!r}")
            target = site / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            # Exclusive creation rejects duplicates. Reading the entry checks its CRC.
            with target.open("xb") as output:
                output.write(bundle.read(item))


def verify_site(site: Path, config: dict) -> str:
    catalogue = json.loads((site / "versions.json").read_bytes())
    if any(catalogue[key] != config[key] for key in ("current", "versions")):
        raise ValueError("Archived versions.json differs from the repository catalogue")
    current = config["current"]
    if f'content="0; url={current}/index.html"' not in (site / "index.html").read_text(encoding="utf-8"):
        raise ValueError(f"Landing page does not redirect to {current}")

    errors = check_site(site)
    if errors:
        raise ValueError("\n".join(errors[:10]))
    pages = sum(json.loads((site / entry["release"] / "release.json").read_bytes())["page_count"]
                for entry in config["versions"])

    base = config["site_url"].rstrip("/") + "/"
    files = sorted(path for path in site.rglob("*") if path.is_file() and path.name != ".nojekyll")

    def compare(path: Path) -> None:
        relative = path.relative_to(site).as_posix()
        download(base + quote(relative), expected=path.read_bytes())

    # Check directory URLs too. A correct index.html alone cannot prove these work.
    download(base, expected=(site / "index.html").read_bytes())
    for entry in config["versions"]:
        version = entry["release"]
        download(f"{base}{version}/", expected=(site / version / "index.html").read_bytes())
    with ThreadPoolExecutor(max_workers=4) as pool:
        for _ in pool.map(compare, files):
            pass
    return f"Verified {len(config['versions'])} versions, {pages} pages and {len(files)} public files."


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--commit", help="Expected commit tested by release CI")
    parser.add_argument("--sha256", help="Expected ZIP digest from the packaging job")
    args = parser.parse_args()
    config = json.loads((ROOT / "docs/versions.json").read_bytes())
    version = config["current"]
    errors = check_release(ROOT, "released")
    if errors:
        raise ValueError("\n".join(errors))
    tag = f"refs/tags/v{version}"
    kind = subprocess.check_output(["git", "cat-file", "-t", tag], cwd=ROOT, text=True).strip()
    if kind != "tag":
        raise ValueError(f"Expected an annotated release tag at {tag}")
    commit = subprocess.check_output(["git", "rev-parse", f"{tag}^{{commit}}"], cwd=ROOT, text=True).strip()
    if args.commit and commit != args.commit:
        raise ValueError(f"{tag} points to {commit}, expected {args.commit}")
    subprocess.run(["git", "merge-base", "--is-ancestor", commit, "HEAD"], cwd=ROOT, check=True)
    archive = release_archive(config["repository_url"], version, args.sha256)
    with tempfile.TemporaryDirectory() as directory:
        site = Path(directory)
        unpack(archive, site, version)
        summary = verify_site(site, config)
    print(summary)
    if os.getenv("GITHUB_STEP_SUMMARY"):
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a", encoding="utf-8") as output:
            output.write(f"### Verified v{version}\n\n{summary}\n\nCommit {commit}\n\n"
                         f"Offline ZIP SHA-256 `{hashlib.sha256(archive).hexdigest()}`\n")


if __name__ == "__main__":
    try:
        main()
    except (KeyError, OSError, ValueError, zipfile.BadZipFile, subprocess.CalledProcessError) as error:
        raise SystemExit(f"Release verification failed: {error}") from error
