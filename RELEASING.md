# Release ChronoKit-FP

Open [Actions → Release](https://github.com/ikelaiah/chronokit-fp/actions/workflows/release.yml),
select **Run workflow** on **main**, enter a stable version such as `1.8.0`
and select **Run workflow**. The version is the only required input. A leading
`v` is optional. Use a version newer than the current release.

For a rehearsal, check **Test and package only**. The preview runs the same
preparation, Windows and Linux tests and archive checks. Download the
`offline-…` artifact from the run and read the proposed release notes in its
summary. A preview leaves the repository, GitHub Releases and Pages unchanged.

From a checkout with GitHub CLI access, the equivalent commands are

```sh
# Preview
gh workflow run release.yml --ref main -f version=1.8.0 -f dry_run=true

# Publish
gh workflow run release.yml --ref main -f version=1.8.0
```

## What gets published

Use the **Unreleased** section in [CHANGELOG.md](CHANGELOG.md) for highlights
and upgrade advice. If it is empty, the notes link to the comparison with
the previous version. The release date uses UTC.

1. **Prepare** updates the Lazarus package, Pascal source, badge, guides,
   API reference and both platform manifests. It moves the pending changes
   into a dated entry, adds release notes and a summary, and prepends the
   new edition to `docs/versions.json`. Earlier editions keep their tags.
2. **CI** tests one candidate commit on Windows and Linux using the same
   [workflow](.github/workflows/test.yml) as pull requests. Git transfers
   that commit between jobs in a bundle. Each runner checks its SHA and parent.
3. **Package** builds every manual from its tag, using a local tag for the
   candidate. It checks the generated site, ZIP integrity and SHA-256 digest.
   A dry run ends here.
4. **Publish** pushes the tested commit directly to `main` and creates the
   annotated tag in one atomic push. It requires fast-forward access to
   `main`. It then publishes a stable GitHub release with the offline ZIP
   and checksum. This path uses the repository token and needs no personal
   token or release PR.
5. **Documentation** calls the [Pages publisher](.github/workflows/publish-documentation.yml)
   directly because GitHub suppresses release events created by
   [the workflow token](https://docs.github.com/en/actions/how-tos/write-workflows/choose-when-workflows-run/trigger-a-workflow).
   The publisher checks the current version on `main`, rebuilds from tags
   and deploys through the protected `github-pages` environment.

6. **Verify** checks the public release and live site after Pages deploys.
   Once the files match, a separate Chromium job tests the live manual.
   It runs for automated releases and manual Pages deployments. A failed
   check fails the run and leaves the published release in place.

## Verify an existing release

Open [Verify release](https://github.com/ikelaiah/chronokit-fp/actions/workflows/verify-release.yml)
and choose **Run workflow** on **main**, or run `gh workflow run verify-release.yml --ref main`.
This read-only check downloads the current release without publishing or
deploying anything. The run summary records the tag commit, archive digest
and totals for versions, pages and public files.

The verifier checks that the latest stable GitHub release matches the
catalogue. It downloads the public ZIP and checksum, compares both sizes and
SHA-256 digests with GitHub, checks the checksum filename and verifies each
ZIP entry. The automated release also compares the tag commit and ZIP digest
with the values captured before publication.

It checks links, anchors, version selectors and release metadata in the
downloaded manuals. It then compares the live root, each version directory
and every public file with the corresponding archived bytes.

Each URL gets up to six attempts for timeouts, temporary HTTP failures
(including 429 and 503), newly deployed files returning 404, or stale Pages
content. Delays start at two seconds and double up to 32 seconds. A numeric
`Retry-After` can extend a wait to 60 seconds. Invalid checksums and
permanent HTTP failures stop verification. The file verification job times
out after 15 minutes.

### Browser verification

The [Playwright suite](tools/browser/manual.spec.js) follows the root redirect
and switches through every edition in `docs/versions.json`, keeping Getting
Started open. It exercises desktop links, mobile menus, section anchors,
pagination and breadcrumbs. It also searches for `TChronoKit.AddBusinessDays`
using the keyboard, decodes both guide diagrams at mobile width and checks
that the selected color theme survives navigation and reload.

CI runs these checks on a local preview before publication. Live checks
run after the public files pass verification, including when you run
**Verify release** independently. A failed live test gets up to two retries
in fresh browser sessions. Preview checks run once. Persistent failures
fail the workflow and leave the published site in place.

To run locally from an up-to-date checkout with full history and release
tags, use `python tools/verify_release.py` for the public files. See
[local browser checks](tools/DOCUMENTATION.md#browser-checks) to test the
interactive manual.

## Recover from a failed run

- **Before the push** — fix the failing check on `main` and start a new
  run. If `main` advanced during testing, the workflow stops so the next
  candidate includes those changes.
- **After the push** — keep the tag in place. If uploading failed, check
  GitHub Releases for a partial draft. Finish that draft with the tested
  ZIP and checksum, or use **Re-run failed jobs** if no draft exists and
  `main` still points at the tagged candidate. Never move a published tag.
- **Verification failed** — inspect the failing URL or checksum in the logs.
  If the service recovered, retry **Verify release**. Investigate any digest
  mismatch before distributing the download.
- **Browser check failed** — download the `browser-failure-…` artifact
  from the run within seven days. It contains the failed test's screenshot
  and Playwright trace. After fixing the cause, rerun **Verify release**
  to check the deployed site again.
- **Deployment failed** — retry just the documentation with
  `gh workflow run documentation.yml --ref main`. The check matches the
  latest stable release to the catalogue and starts the same publisher.

## Manual release fallback

Use the checklist below if a release needs a separately reviewed metadata
PR. Publishing through the GitHub UI or your own GitHub CLI session starts
[Check documentation release](.github/workflows/documentation.yml). Its
successful completion starts the publisher on `main` via `workflow_run`.
Keep the deployment environment restricted to `main`.

## Version selection

- Choose a new Semantic Version (`X.Y.Z`) consistent with
  [ROADMAP.md](ROADMAP.md) and the [Changelog](CHANGELOG.md).
- Do not reuse a released version, and never create `vX.Y.Z` tags ahead of the
  release PR they belong to.

## Before the release PR

- [ ] Choose the new Semantic Version.
- [ ] Update the package/library version metadata
      (`packages/lazarus/chronokit_fp.lpk` and the `@version` comment in
      `src/ChronoKit.pas`).
- [ ] Add the CHANGELOG entry under the current heading.
- [ ] Create/update the release notes (`docs/RELEASE-NOTES-vX.Y.Z.md`).
- [ ] Create/update the PR/release summary (`docs/PR-vX.Y.Z.md`).
- [ ] Update the README current-version badge.
- [ ] Update the generated API reference and API cheat sheet as applicable
      (`tools/GenerateApiReference.ps1`, `tools/GenerateApiManifest.ps1`).
- [ ] Update `docs/layout.json` release metadata.
- [ ] Set `docs/versions.json` `current` to the new version.
- [ ] Add the new version at the TOP of `versions`.
- [ ] Set its `source_ref` to `vX.Y.Z`.
- [ ] Retain EVERY previous published version entry.
- [ ] Do not use `main` as a published `source_ref`.
- [ ] Run pre-tag release metadata validation:
      `python tools/check_release.py --pre-tag --expected-version X.Y.Z`.
- [ ] Run unit/tests/examples/docs/package checks (CI on the PR).
- [ ] Create the release PR.
- [ ] Wait for CI.
- [ ] Merge manually.

## After merge

- [ ] Update local `main`.
- [ ] Verify the merged tree is clean.
- [ ] Create an annotated, immutable `vX.Y.Z` tag on merged `main`.
- [ ] Push the tag without force.
- [ ] Publish the GitHub Release for the current tag through GitHub or
      `gh release create`. This starts the documentation checks automatically.
- [ ] Run released metadata validation:
      `python tools/check_release.py --released --expected-version X.Y.Z`.
- [ ] Confirm **Check documentation release** and **Publish documentation**
      both succeed in [Actions](https://github.com/ikelaiah/chronokit-fp/actions).
- [ ] Verify every allowed version appears in the selector.
- [ ] Verify the new version is marked `(current)`.
- [ ] Verify historical versions remain selectable.
- [ ] Verify the root docs URL points to the current release.
- [ ] Verify the Pages deployment.
- [ ] Never move a published tag.

## Validation commands

Run all of these locally before opening a release PR:

```text
python tools/test_build_docs.py
python tools/test_build_all_docs.py
python tools/test_check_built_docs.py
python tools/test_check_docs.py
python tools/test_check_release.py
python tools/test_prepare_release.py
python tools/test_verify_release.py
python tools/check_docs.py
python tools/check_release.py --pre-tag --expected-version X.Y.Z
python tools/build_all_docs.py --site-root build/docs-site --development-current
python tools/check_built_docs.py --site build/docs-site
```

Resolve any failures before merging. The preview uses the checkout for the
pending release and tags for historical versions. After pushing the annotated
tag, run the released checks above before publishing the site.

## Building documentation

`tools/build_all_docs.py` has two modes:

- `--development-current` (default): the declared current release is built
  from the current checkout for previewing unreleased work; historical
  releases are built from their immutable tags.
- `--released`: every release, including the current one, is built from its
  immutable tag. This is the only mode used for publishing.

Releases whose tag predates `docs/layout.json` receive the curated navigation
policy from `docs/version-navigation-policy.json` on `main`; their content stays
immutable while the sidebar stays usable. A release whose tag already contains
a schema-2 `docs/layout.json` uses its own explicit navigation instead.

## Why immutable tags

Published documentation must never change under a version URL. `main` moves
with every commit, so a published version built from `main` would silently
rewrite released documentation. Tagged content is frozen at release time, so
`/1.7.0/` always means the documentation that shipped with v1.7.0.
