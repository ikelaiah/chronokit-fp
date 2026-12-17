# ChronoKit-FP 1.7.1

Released 18 December 2026

This patch corrects date calculations and makes the manual easier to use.
The public Windows and Linux declarations are unchanged from 1.7.0.

## Check your weekly reports

Monday 30 December 2024 belongs to **2025-W01**. If you store or group
records by ISO week, regenerate affected keys with `GetISOYear` and
`GetISOWeek` together. The ordinary `StartOfWeek` boundary remains Sunday.

## Other fixes

- Durations and range lengths now preserve direction before and across 30 December 1899, the zero date of `TDateTime`.
- Historical date setters, rounding and decimal years preserve the intended time of day. Rounding to the nearest minute sends 10:30:30.000 to 10:30 and 10:30:30.001 to 10:31.
- `EndOfMonth` and `EndOfYear` work in December 9999 without constructing year 10000.

## Learn and explore

- Search the [API reference](https://ikelaiah.github.io/chronokit-fp/1.7.1/API-Reference.html) by method name. Press `/`, type `AddBusinessDays` and press Enter.
- Follow [five runnable lessons](https://ikelaiah.github.io/chronokit-fp/1.7.1/Learning-Path.html) with expected output checked on Windows and Linux.
- See how [working days](https://ikelaiah.github.io/chronokit-fp/1.7.1/Business-Calendars.html) count toward a deadline and how [adjacent bookings](https://ikelaiah.github.io/chronokit-fp/1.7.1/guides/durations-and-ranges.html) share a boundary.
- Run `ChronoKitExample` for a six-part console tour. Pass `--zones` to list installed timezones.

## Install or upgrade

Use Free Pascal 3.2.2 or later. Replace the complete `src` directory or
recompile the Lazarus package, then rebuild your application. Existing calls
need no changes.

[Installation guide](https://ikelaiah.github.io/chronokit-fp/1.7.1/Getting-Started.html) · [Changes since 1.7.0](https://github.com/ikelaiah/chronokit-fp/compare/v1.7.0...v1.7.1)

For offline use, extract `chronokit-fp-docs-1.7.1.zip` from the GitHub release
and open `index.html`. The archive contains all eight manual versions and
comes with a SHA-256 checksum.
