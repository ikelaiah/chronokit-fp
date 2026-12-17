"""Offline tests of the public release verifier, including HTTP recovery."""

import hashlib
import io
import json
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest.mock import call, patch
from urllib.error import HTTPError, URLError

from build_docs import build_site, write_offline_archive
from verify_release import download, release_archive, unpack, verify_site


REPO = "https://github.com/example/chronokit-fp"
SITE = "https://example.invalid/chronokit-fp"
ZIP = "chronokit-fp-docs-1.9.1.zip"


def failure(status, headers=None):
    return HTTPError(SITE, status, "HTTP error", headers or {}, None)


def response(data, size=None):
    stream = io.BytesIO(data)
    stream.headers = {"Content-Length": str(size if size is not None else len(data))}
    return stream


@patch("verify_release.time.sleep")
@patch("verify_release.urlopen")
class DownloadTests(unittest.TestCase):
    def test_transient_errors_and_stale_pages_recover(self, get, sleep):
        get.side_effect = [failure(503), URLError("timeout"), failure(404),
                           response(b"previous edition"), response(b"published")]
        self.assertEqual(download(SITE, expected=b"published"), b"published")
        self.assertEqual(sleep.call_args_list, [call(2), call(4), call(8), call(16)])

    def test_rate_limit_backoff(self, get, sleep):
        get.side_effect = [failure(429, {"Retry-After": "12"}), response(b"ok")]
        self.assertEqual(download(SITE), b"ok")
        sleep.assert_called_once_with(12)

    def test_truncated_download_retries(self, get, sleep):
        get.side_effect = [response(b"part", size=8), response(b"complete")]
        self.assertEqual(download(SITE), b"complete")
        sleep.assert_called_once_with(2)

    def test_non_retryable_http_error(self, get, sleep):
        get.side_effect = failure(401)
        with self.assertRaisesRegex(ValueError, "HTTP 401"):
            download(SITE)
        sleep.assert_not_called()

    def test_attempts_are_bounded(self, get, sleep):
        get.side_effect = TimeoutError("connection timed out")
        with self.assertRaisesRegex(ValueError, "after 6 attempts"):
            download(SITE)
        self.assertEqual(get.call_count, 6)
        self.assertEqual(sleep.call_count, 5)

    def test_token_only_goes_to_the_api(self, get, sleep):
        with patch.dict("os.environ", GITHUB_TOKEN="private"):
            get.side_effect = [response(b"api"), response(b"asset")]
            download("https://api.github.com/repos/example/project/releases/latest")
            download(REPO + "/releases/download/v1.9.1/" + ZIP)
        api, asset = (c.args[0] for c in get.call_args_list)
        self.assertEqual(api.unredirected_hdrs["Authorization"], "Bearer private")
        self.assertIsNone(asset.get_header("Authorization"))


class ReleaseTests(unittest.TestCase):
    def setUp(self):
        self.data = b"archive bytes"
        self.digest = hashlib.sha256(self.data).hexdigest()
        self.checksum = f"{self.digest}  {ZIP}\n".encode()
        self.release = dict(tag_name="v1.9.1", draft=False, prerelease=False,
                            published_at="2026-12-18", html_url=REPO + "/releases/tag/v1.9.1",
                            assets=[self.asset(ZIP, self.data), self.asset(ZIP + ".sha256", self.checksum)])

    @staticmethod
    def asset(name, data):
        return dict(name=name, state="uploaded", digest="sha256:" + hashlib.sha256(data).hexdigest(),
                    size=len(data), browser_download_url=f"{REPO}/releases/download/v1.9.1/{name}")

    def verify(self, expected=""):
        responses = [json.dumps(self.release).encode(), self.checksum, self.data]
        with patch("verify_release.download", side_effect=responses):
            return release_archive(REPO, "1.9.1", expected)

    def test_matches_both_published_digests_and_ci(self):
        self.assertEqual(self.verify(self.digest), self.data)
        with self.assertRaisesRegex(ValueError, "before publication"):
            self.verify("0" * 64)

    def test_wrong_tag_or_unpublished_release(self):
        for field, value in (("tag_name", "v1.9.0"), ("draft", True), ("prerelease", True)):
            with self.subTest(field=field), patch.dict(self.release, {field: value}):
                with self.assertRaisesRegex(ValueError, "latest stable"):
                    self.verify()

    def test_missing_asset(self):
        self.release["assets"].pop()
        with self.assertRaisesRegex(ValueError, "uploaded asset"):
            self.verify()

    def test_corrupt_download(self):
        self.data = b"changed bytes"
        with self.assertRaisesRegex(ValueError, "GitHub's size or SHA-256"):
            self.verify()

    def test_checksum_identifies_the_correct_zip(self):
        self.checksum = f"{self.digest}  different.zip\n".encode()
        self.release["assets"][1] = self.asset(ZIP + ".sha256", self.checksum)
        with self.assertRaisesRegex(ValueError, "Published checksum"):
            self.verify()


class ManualTests(unittest.TestCase):
    def test_rejects_archive_path_traversal(self):
        data = io.BytesIO()
        with zipfile.ZipFile(data, "w") as bundle:
            bundle.writestr("chronokit-fp-docs-1.9.1/../outside", b"x")
        with tempfile.TemporaryDirectory() as directory, self.assertRaisesRegex(ValueError, "archive path"):
            unpack(data.getvalue(), Path(directory), "1.9.1")

    def test_every_public_file_and_directory_url_is_compared(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            docs = root / "docs"
            docs.mkdir()
            versions = [{"release": v, "source_ref": "v" + v} for v in ["1.9.1", "1.9.0"]]
            config = dict(schema_version=1, current="1.9.1", versions=versions,
                          repository_url=REPO, site_url=SITE)
            catalogue = docs / "versions.json"
            catalogue.write_text(json.dumps(config), encoding="utf-8")
            (docs / "index.md").write_text("# Manual\n", encoding="utf-8")
            site = root / "site"
            for entry in versions:
                version = entry["release"]
                layout = dict(schema_version=1, release=version)
                (docs / "layout.json").write_text(json.dumps(layout), encoding="utf-8")
                build_site(docs, site / version, site, catalogue, release=version)
            write_offline_archive(site, root / ZIP, "1.9.1")
            extracted = root / "extracted"
            unpack((root / ZIP).read_bytes(), extracted, "1.9.1")
            with patch("verify_release.download") as fetch:
                self.assertIn("2 versions, 2 pages", verify_site(extracted, config))
            urls = {c.args[0]: c.kwargs["expected"] for c in fetch.call_args_list}
            for path in extracted.rglob("*"):
                if path.is_file() and path.name != ".nojekyll":
                    self.assertEqual(urls[SITE + "/" + path.relative_to(extracted).as_posix()], path.read_bytes())
            for directory_url in ("/", "/1.9.1/", "/1.9.0/"):
                self.assertEqual(urls[SITE + directory_url], urls[SITE + directory_url + "index.html"])
            config["versions"].pop()
            with self.assertRaisesRegex(ValueError, "catalogue"):
                verify_site(extracted, config)


if __name__ == "__main__":
    unittest.main()
