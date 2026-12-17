# ChronoKit-FP 1.7.1 release summary

This patch ships the calendar corrections, updated examples and illustrated
manual from [PR #13](https://github.com/ikelaiah/chronokit-fp/pull/13)
together with the versioned documentation publisher and its navigation checks.

## Compatibility

The new API snapshots differ from 1.7.0 only in their version headers.
Applications that persist ISO week keys should check their year boundaries.
The [release notes](RELEASE-NOTES-v1.7.1.md) describe the corrected results.

## Release checks

- Compile the FPCUnit suite and examples on Windows and Linux, compare the five lessons with their expected output and verify both installation paths.
- Verify the package patch number, README badge, changelog and platform manifests.
- Preview 1.7.1 alongside the seven earlier tags. Check the version selector and the navigation for each manual.
- After merging, build every edition from its tag and verify the deployed [manual](https://ikelaiah.github.io/chronokit-fp/1.7.1/) and the offline archive.
