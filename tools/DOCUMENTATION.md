# Maintaining the ChronoKit-FP documentation site

## Publishing with DocSprout 1.22.0

Use Python 3.13 and a full clone with all tags. In a virtual environment
at the repository root, run the following commands with a fresh output directory.

~~~sh
python -m pip install -r tools/docs-requirements.txt
python tools/publish_docs.py --site-root site --offline-dir artifacts
python tools/check_built_docs.py --site site
python -m http.server --directory site --bind 127.0.0.1 8000
~~~

Open [the local site](http://127.0.0.1:8000/). Choose **Style** to switch
between Classic, Paper, E-ink and Glassmorphic. On phones, open **Display**
first. **Mode** controls light, dark and system colours independently.

The publisher stages the catalogue in temporary native DocSprout layouts.
It reads Markdown from the refs in `docs/versions.json` and applies the
branding in `docs/docsprout.json` across all editions. Add `--preview` to use
the checkout for the edition under development. The ZIP and its SHA-256 file
in `artifacts/` cover the whole catalogue. Extract the ZIP before opening
`index.html` offline.

The older builder remains available for historical layout parsing, regression
tests and compatibility checks. Use `tools/publish_docs.py` for the Pages site.

## Add or reorganise a page

1. Add the Markdown page under `docs/`.
2. Add its path to `required_pages` in `docs/layout.json`.
3. Add it to a `navigation` section for a primary page, or to `hidden_pages`
   when keeping an existing URL without placing it in the main sidebar.
4. Run `python tools/check_docs.py` and the builder checks below.

`hidden_pages` are still generated and indexed so existing bookmarks remain
useful; they are simply not first-class navigation.

`python tools/check_built_docs.py` enforces the navigation contract on every
generated page: release notes, PR summaries, API audits/transitions and decision
records may never appear in the sidebar, sidebar links must stay inside their
own version directory, and any page with a version selector must keep the
search box, theme selectors, and main content anchor.

## Add a version

Add a `release` and `source_ref` entry to `docs/versions.json`. Always keep
every previously published entry. Set the new release at the TOP and update
`current`. Published releases must reference their immutable tag (`vX.Y.Z`);
never use `main` for a published `source_ref`. A versioned build is produced in
two modes:

- `publish_docs.py --preview` builds the declared
  current release from the current checkout and historical releases from their
  tags. Use it to preview unreleased work.
- `publish_docs.py` builds every release, including the current
  one, from its immutable tag. Use it for anything published.

Older release tags predate `layout.json` and `index.md`. The builder falls
back to the curated navigation policy from
`docs/version-navigation-policy.json` (owned by `main`) so historical releases
get a usable, user-facing sidebar instead of a dump of every Markdown file.
Only pages that actually exist in the release source appear; internal documents
such as `PR-*`, `RELEASE-NOTES-*`, API audits/transitions and decision records
stay buildable, searchable and linkable but are not primary navigation. When a
release source has no `index.md`, a version landing page is generated from the
tag's actual content. Historical pages are never rewritten to match the current
template.

A future release whose tag already contains a schema-2 `docs/layout.json` uses
its own explicit navigation; the policy fallback only applies when the release
source lacks `layout.json`.

Run `python tools/check_release.py --pre-tag` before tagging a release and
`--released` after the tag exists. See [../RELEASING.md](../RELEASING.md) for
the full release checklist.

## Local verification

```text
python tools/test_build_docs.py
python tools/test_build_all_docs.py
python tools/test_check_built_docs.py
python tools/test_check_docs.py
python tools/test_check_release.py
python tools/check_docs.py
python tools/check_release.py --pre-tag
python tools/publish_docs.py --preview --site-root site --offline-dir artifacts
python tools/check_built_docs.py --site site
```

The resulting archive is `artifacts/chronokit-fp-docs-<version>.zip`, with a
matching `.sha256` checksum. Open `site/index.html` through a local web server
when visually checking the site.

## Browser checks

The browser tests use Node.js 24 in CI. The library and static site builder
work without Node.js. Run these commands from the repository root to install
the locked test dependencies and check the published manual in Chromium.

```sh
cd tools/browser
npm ci --ignore-scripts
npx playwright install --only-shell chromium
npm test
```

On a Linux host missing browser libraries, add `--with-deps` to the install
command. To test changes before deploying, build a preview from the
repository root with all historical tags available.

```sh
python tools/publish_docs.py --site-root build/docs-site --preview
DOCS_PREVIEW=1 npm --prefix tools/browser test
```

In PowerShell, set `$env:DOCS_PREVIEW = '1'` before running
`npm --prefix tools/browser test`. Set it back to `'0'` for live checks.
Playwright starts a temporary server on `127.0.0.1:4173` for the preview
and closes it when the suite finishes.

To inspect a failure, run `npx playwright show-trace path/to/trace.zip`
from `tools/browser`. Local screenshots and traces are under `test-results/`.
The [release guide](../RELEASING.md#browser-verification) describes the
checks, retries and GitHub Actions artifacts.
