"""Exercise the release edits against the real templates without writing to them."""

import json
import unittest
from pathlib import Path

from prepare_release import next_version, prepare_files, release_changes, replace_once

ROOT = Path(__file__).resolve().parents[1]


class PrepareReleaseTests(unittest.TestCase):
    def test_stable_versions_compare_numerically(self):
        self.assertEqual(next_version("v1.10.0", "1.9.8"), "1.10.0")
        self.assertEqual(next_version("2.0.0", "1.10.0"), "2.0.0")
        for invalid in ("", "1.9.8", "v1.9.7", "1.09.9", "1.10", "2.0.0-rc1",
                        "2.0.0\n", "2.0.0;echo", "../2.0.0", "2.0.０"):
            with self.subTest(value=invalid), self.assertRaises(ValueError):
                next_version(invalid, "1.9.8")

    def test_notes_use_only_pending_changes(self):
        changes = "### Fixed\n\n- Correct a date."
        text = f"## [Unreleased]\n\n{changes}\n\n## [1.0.0] - 2025-01-01\n\nOlder changes"
        self.assertEqual(release_changes(text, "1.0.0", "url"), changes)
        self.assertIn("](url)", release_changes(text.replace(changes, ""), "1.0.0", "url"))

    def test_ambiguous_edits_fail_closed(self):
        for text in ("no match", "version version"):
            with self.assertRaises(ValueError):
                replace_once(text, "version", "new")

    def test_next_patch_and_minor_preserve_all_editions(self):
        docs = ROOT / "docs"
        catalogue = docs / "versions.json"
        old = json.loads(catalogue.read_text(encoding="utf-8"))
        major, minor, patch = map(int, old["current"].split("."))
        for m, p in ((minor, patch + 1), (minor + 1, 0)):
            version = f"{major}.{m}.{p}"
            with self.subTest(version=version):
                edits = prepare_files(ROOT, version, "2030-01-02")
                data = json.loads(edits[catalogue])
                self.assertEqual(data["versions"][1:], old["versions"])
                self.assertEqual(data["current"], version)
                self.assertEqual(data["versions"][0], {"release": version, "source_ref": f"v{version}"})
                layout = json.loads(edits[docs / "layout.json"])
                self.assertEqual(layout["release"], version)
                for prefix in ("PR", "RELEASE-NOTES"):
                    page = f"{prefix}-v{version}.md"
                    self.assertIn(version, edits[docs / page])
                    for group in ("required_pages", "hidden_pages"):
                        self.assertEqual(layout[group].count(page), 1)
                self.assertIn(f'Version Major="{major}" Minor="{m}" Release="{p}"',
                              edits[ROOT / "packages/lazarus/chronokit_fp.lpk"])
                self.assertIn(f"preferred v{major}.{m}", edits[docs / "Cheat-Sheet.md"])
                self.assertIn(f"@version {version}", edits[ROOT / "src/ChronoKit.pas"])
                self.assertIn(f"version-{version}-", edits[ROOT / "README.md"])
                self.assertIn(f"## [Unreleased]\n\n## [{version}] - 2030-01-02",
                              edits[ROOT / "CHANGELOG.md"])


if __name__ == "__main__":
    unittest.main()
