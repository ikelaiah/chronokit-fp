#!/usr/bin/env python3
"""Validate local links, release metadata, and navigation in a built docs site.

Navigation contract enforced on every generated page:

* no internal/history document (PR summaries, release notes, API audits,
  transition specs, decision records) may appear as primary sidebar navigation;
* every sidebar link must stay inside its own version directory;
* any page carrying the version selector must also provide the search box,
  the theme toggle, and the main content anchor.
"""

from __future__ import annotations

import argparse
import json
import re
from functools import lru_cache
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit


class PageParser(HTMLParser):
    def __init__(self) -> None:
        super().__init__()
        self.links: list[str] = []
        self.nav_links: list[str] = []
        self.identifiers: set[str] = set()
        self.duplicate_identifiers: set[str] = set()
        self.release_values: list[str] = []
        self.title_count = 0
        self.in_versions = True
        self.in_sidebar = False
        self.has_selector = False
        self.version_options: list[tuple[str, str, bool]] = []
        self._option_value: str | None = None
        self._option_selected = False
        self._option_label: list[str] = []

    def handle_starttag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        values = dict(attrs)
        if values.get("id"):
            identifier = str(values["id"])
            if identifier in self.identifiers:
                self.duplicate_identifiers.add(identifier)
            self.identifiers.add(identifier)
        if tag == "nav":
            self.in_sidebar = "sidebar" in (values.get("class") or "").split()
        if tag == "select":
            self.in_versions = values.get("id") == "version-select"
        if tag == "select" and values.get("id") == "version-select":
            self.has_selector = True
        if tag == "option" and self.in_versions:
            self._option_value = str(values.get("value", ""))
            self._option_selected = "selected" in values
            self._option_label = []
        if tag == "link" and values.get("rel") == "icon" and str(values.get("href")).startswith("data:image/svg+xml,"):
            return  # DocSprout's embedded favicon is not a file route.
        if tag in {"a", "link"} and values.get("href"):
            self.links.append(str(values["href"]))
            css_classes = (values.get("class") or "").split()
            if tag == "a" and (self.in_sidebar or "nav-link" in css_classes) and "external-link" not in css_classes:
                self.nav_links.append(str(values["href"]))
        if tag in {"img", "script"} and values.get("src"):
            self.links.append(str(values["src"]))
        if tag == "meta" and values.get("name") == "chronokit-release" and values.get("content"):
            self.release_values.append(str(values["content"]))
        if tag == "title":
            self.title_count += 1

    def handle_data(self, data: str) -> None:
        if self._option_value is not None:
            self._option_label.append(data)

    def handle_endtag(self, tag: str) -> None:
        if tag == "nav":
            self.in_sidebar = False
        if tag == "option" and self._option_value is not None:
            label = "".join(self._option_label).strip()
            self.version_options.append((self._option_value, label, self._option_selected))
            self._option_value = None


@lru_cache(maxsize=None)
def parse_page(path: Path, content: str) -> PageParser:
    parser = PageParser()
    parser.feed(content)
    return parser


def page_data(path: Path) -> PageParser:
    return parse_page(path, path.read_text(encoding="utf-8"))


def local_target(page: Path, raw_link: str, site: Path) -> tuple[Path | None, str]:
    split = urlsplit(raw_link)
    if split.scheme or split.netloc or raw_link.startswith(("mailto:", "javascript:")):
        return None, ""
    target = page if not split.path else (page.parent / unquote(split.path)).resolve()
    try:
        target.relative_to(site.resolve())
    except ValueError:
        return None, "escapes built site"
    if target.is_dir():
        target = target / "index.html"
    return target, unquote(split.fragment)


NAV_INTERNAL_PATTERNS = (
    re.compile(r"^(?:PR-|RELEASE-NOTES-|API-Audit-|API-Additions-|API-Deprecations-)"),
    re.compile(r"^V2-DECISION"),
    re.compile(r"^(?:decisions|history|internal|development)/"),
)
REQUIRED_UI_IDS = ("search", "theme-toggle", "content")


def check_page(page: Path, site: Path, release: str, current: str, releases: set[str], version_dir: Path, enforce_internal_nav: bool) -> list[str]:
    errors: list[str] = []
    parsed = page_data(page)
    source = page.read_text(encoding="utf-8")
    if parsed.release_values != [release]:
        errors.append(f"{page}: release metadata {parsed.release_values!r}, expected [{release!r}]")
    if parsed.title_count != 1:
        errors.append(f"{page}: expected exactly one page title")
    for identifier in sorted(parsed.duplicate_identifiers):
        errors.append(f"{page}: duplicate id: {identifier}")
    if re.search(r"(?:^|[\"'\s])(?:file://|[A-Za-z]:[\\/])", source, re.IGNORECASE):
        errors.append(f"{page}: contains an absolute local filesystem path")
    for link in parsed.links:
        split = urlsplit(link)
        if split.scheme.lower() not in {"", "http", "https", "mailto"}:
            errors.append(f"{page}: unsafe link: {link}")
            continue
        target, fragment = local_target(page, link, site)
        if target is None:
            if fragment == "escapes built site":
                errors.append(f"{page}: local link escapes built site: {link}")
            continue
        if not target.is_file():
            errors.append(f"{page}: missing link target: {link}")
            continue
        if fragment and target.suffix.lower() == ".html" and fragment not in page_data(target).identifiers:
            errors.append(f"{page}: missing link anchor: {link}")
    for nav_link in parsed.nav_links:
        target, fragment = local_target(page, nav_link, site)
        if target is None:
            if fragment == "escapes built site":
                errors.append(f"{page}: sidebar link escapes the built site: {nav_link}")
            continue
        if target.suffix.lower() != ".html":
            errors.append(f"{page}: sidebar link is not an HTML page: {nav_link}")
            continue
        try:
            relative = target.relative_to(version_dir)
        except ValueError:
            errors.append(f"{page}: sidebar link escapes its own version directory: {nav_link}")
            continue
        if enforce_internal_nav and any(pattern.match(relative.as_posix()) for pattern in NAV_INTERNAL_PATTERNS):
            errors.append(f"{page}: internal/history page appears in the sidebar: {nav_link}")
    if parsed.has_selector:
        required = ("search", "theme-select", "visual-theme", "content") if "visual-theme" in parsed.identifiers else REQUIRED_UI_IDS
        missing_ui = sorted(set(required) - parsed.identifiers)
        if missing_ui:
            errors.append(f"{page}: page with a version selector is missing UI elements: {', '.join(missing_ui)}")
        option_releases: set[str] = set()
        for value, label, selected in parsed.version_options:
            match = re.search(r"\bv(\d+\.\d+\.\d+)\b", label)
            if not match:
                errors.append(f"{page}: version option without a release label: {label!r}")
                continue
            option = match.group(1)
            if option in option_releases:
                errors.append(f"{page}: duplicate version option: {option}")
            option_releases.add(option)
            target, _fragment = local_target(page, value, site)
            if target is None or not target.is_file():
                errors.append(f"{page}: missing version target: {value}")
            elif target != site / option / "index.html":
                errors.append(f"{page}: version option {option} points to {value!r}")
            if selected and option != release:
                errors.append(f"{page}: selected version {option} differs from {release}")
            if option == release and not selected:
                errors.append(f"{page}: viewed release {release} is not selected in the version selector")
            if label.endswith("(current)") and option != current:
                errors.append(f"{page}: non-current release {option} is labelled (current)")
            if option == current and not label.endswith("(current)"):
                errors.append(f"{page}: current release {current} is not labelled (current)")
        if option_releases != releases:
            missing = sorted(releases - option_releases)
            extra = sorted(option_releases - releases)
            detail = []
            if missing:
                detail.append(f"missing: {', '.join(missing)}")
            if extra:
                detail.append(f"extra: {', '.join(extra)}")
            errors.append(f"{page}: version selector does not match the catalogue ({'; '.join(detail)})")
        current_labels = [label for _target, label, _selected in parsed.version_options if "(current)" in label]
        if len(current_labels) != 1:
            errors.append(f"{page}: expected exactly one (current) version, found {len(current_labels)}")
    return errors


def check_site(site: Path) -> list[str]:
    site = site.resolve()
    errors: list[str] = []
    try:
        manifest = json.loads((site / "versions.json").read_text(encoding="utf-8"))
        current = str(manifest["current"])
        entries = manifest["versions"]
        if not isinstance(entries, list) or not entries:
            raise ValueError("versions must be a non-empty list")
    except (OSError, KeyError, TypeError, ValueError, json.JSONDecodeError) as exc:
        return [f"{site / 'versions.json'}: invalid version metadata: {exc}"]
    try:
        release_names = {str(entry["release"]) for entry in entries}
    except (KeyError, TypeError) as exc:
        return [f"{site / 'versions.json'}: invalid release record: {exc}"]
    landing = site / "index.html"
    if not landing.is_file():
        errors.append(f"{landing}: missing landing page")
    elif f"{current}/index.html" not in landing.read_text(encoding="utf-8"):
        errors.append(f"{landing}: does not point to current release {current}")

    for entry in entries:
        try:
            release = str(entry["release"])
            directory = site / release
            identity = json.loads((directory / "release.json").read_text(encoding="utf-8"))
            if (identity.get("release") != release or not identity.get("source_ref")
                    or identity["source_ref"] != entry["source_ref"]):
                raise ValueError("release/source_ref identity mismatch")
            indexed = json.loads((directory / "search-index.json").read_text(encoding="utf-8"))
            native = isinstance(indexed, dict)
            if native:
                indexed = indexed["entries"]
            if not isinstance(indexed, list) or not indexed:
                raise ValueError("search index must be a non-empty list")
            if identity.get("page_count") != len(indexed):
                errors.append(f"{directory}: release page count differs from search index")
            for item in indexed:
                indexed_page, _ = local_target(directory / "index.html", item["url"], site)
                if (indexed_page is None or not indexed_page.is_relative_to(directory)
                        or not indexed_page.is_file()):
                    errors.append(f"{directory / 'search-index.json'}: missing indexed page {item['url']}")
                elif not page_data(indexed_page).has_selector:
                    errors.append(f"{indexed_page}: missing version selector")
        except (OSError, KeyError, TypeError, ValueError, json.JSONDecodeError) as exc:
            errors.append(f"{directory}: invalid release output: {exc}")
            continue
        search_assets = ("assets/search-data.js", "assets/routes.js") if native else ("search-index.js",)
        for asset in ("assets/site.css", "assets/site.js", *search_assets):
            if not (directory / asset).is_file():
                errors.append(f"{directory}: missing required asset: {asset}")
        navigation_mode = None
        try:
            navigation_mode = json.loads((directory / "release.json").read_text(encoding="utf-8")).get("navigation")
        except (OSError, json.JSONDecodeError):
            pass
        enforce_internal_nav = navigation_mode != "explicit"
        pages = sorted(directory.rglob("*.html"))
        if not pages:
            errors.append(f"{directory}: no HTML pages")
        for page in pages:
            errors.extend(check_page(page, site, release, current, release_names, directory, enforce_internal_nav))
    return errors


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--site", type=Path, required=True)
    args = parser.parse_args()
    errors = check_site(args.site)
    if errors:
        print("\n".join(errors))
        return 1
    print(f"Built documentation checks passed: {args.site}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
