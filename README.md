![ChronoKit-FP banner with a clock, calendar, and global timezone paths](docs/assets/chronokit-fp-banner-alternate.svg)

# ChronoKit-FP

[![License: MIT](https://img.shields.io/badge/License-MIT-1E3A8A.svg)](https://opensource.org/licenses/MIT)
[![Free Pascal](https://img.shields.io/badge/Free%20Pascal-3.2.2+-3B82F6.svg)](https://www.freepascal.org/)
[![Version](https://img.shields.io/badge/version-1.8.1-8B5CF6.svg)](CHANGELOG.md)
[![Tests](https://github.com/ikelaiah/chronokit-fp/actions/workflows/test.yml/badge.svg)](https://github.com/ikelaiah/chronokit-fp/actions/workflows/test.yml)
[![Part of FP Toolkit](https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg)](https://ikelaiah.github.io/fp-toolkit/)

Calculate working-day deadlines, compare bookings and convert clocks between
timezones in Free Pascal. Add one unit, `ChronoKit`, and keep using `TDateTime`.
The library uses the Free Pascal runtime on Windows and Linux.

[Getting started](docs/Getting-Started.md) · [Five runnable lessons](docs/Learning-Path.md) · [API reference](docs/API-Reference.md) · [Online manual](https://ikelaiah.github.io/chronokit-fp/)

## Try it in a minute

Install Free Pascal 3.2.2 or later. From a terminal, clone the project and
compile the [quick start](examples/ChronoKitQuickStart/ChronoKitQuickStart.lpr).

```sh
git clone https://github.com/ikelaiah/chronokit-fp
cd chronokit-fp
mkdir build
fpc -Fusrc -FUbuild -FEbuild examples/ChronoKitQuickStart/ChronoKitQuickStart.lpr
```

Run `.\build\ChronoKitQuickStart.exe` in PowerShell or
`./build/ChronoKitQuickStart` on Linux. You should see

```text
Created: 2026-08-10
One week later: 2026-08-17
```

## When is the work due?

A request arrives on Friday 7 August. The office closes on weekends and
Monday the 10th. When do five working days run out?

```pascal
program Deadline;

{$mode objfpc}{$H+}

uses
  SysUtils, ChronoKit;

var
  Calendar: TBusinessCalendar;
  Submitted, Due: TDateTime;
begin
  Submitted := EncodeDate(2026, 8, 7);
  Calendar := TChronoKit.CreateBusinessCalendar([EncodeDate(2026, 8, 10)]);
  Due := TChronoKit.AddBusinessDays(Submitted, 5, Calendar);
  WriteLn(TChronoKit.FormatDateTime(Due, 'yyyy-mm-dd'));
end.
```

![August 2026. Skip the weekend and Monday holiday. Count Tuesday to Friday as days one to four and Monday the 17th as day five.](docs/assets/business-deadline.svg)

The program prints **2026-08-17**. Counting starts after submission.
For a report that includes both working dates, use
`BusinessDaysBetween(Submitted, Due, Calendar)`. That returns **6**.

## Choose a method

| I want to… | Start with | Watch for |
|---|---|---|
| [Read or print a timestamp](docs/guides/parsing-and-formatting.md) | `ParseDateTime`, `FormatDateTime` | Use `nn` for minutes in `yyyy-mm-dd hh:nn`. |
| [Move a calendar date](docs/guides/date-time-arithmetic.md) | `AddDays`, `AddMonths` | A negative amount moves back. January 31 plus one month lands on the last day of February. |
| [Measure elapsed time](docs/guides/durations-and-ranges.md) | `DurationBetween` | Convert both clocks to UTC first when offsets may change. |
| [Check bookings](docs/guides/durations-and-ranges.md#use-half-open-ranges-for-schedules) | `CreateRange`, `RangesOverlap` | The end is excluded. Adjacent bookings can touch. |
| [Set up a working week](docs/Business-Calendars.md) | `CreateBusinessCalendar` | The default week is Monday through Friday with no holidays. |
| [Convert a local clock to UTC](docs/guides/timezones-and-dst.md) | `SystemLocalToTimeZone(Value, 'UTC')` | Only use this for the computer's local time. |
| [Convert between cities](docs/Timezone-Contract.md) | `ConvertBetweenTimeZones` | Keep the zone name alongside the result. |

A `TDateTime` stores no timezone. `UTC` is portable. Other names come from
Windows or the Linux timezone database. Handle `ETimeZoneError` when a source
clock is missing or repeated during a daylight saving transition.

## 💻 Installation (Lazarus IDE)

In Lazarus 4.0 or later, open your project. Select **Package → Open Package File**
and choose [chronokit_fp.lpk](packages/lazarus/chronokit_fp.lpk). Select
**Compile**, then **Use → Add to Project**. Add `ChronoKit` to your `uses` clause.

## 💻 Installation (Source-based projects)

Keep the repository or copy its entire `src` folder. Point `-Fu` at that
folder when compiling your own program. For example, with the repository
next to your project directory, run

```sh
fpc "-Fu../chronokit-fp/src" MyProgram.lpr
```

See [Troubleshooting](docs/Troubleshooting.md) for unit paths and platform setup.

## Learn by running code

- [Five short programs](docs/Learning-Path.md) walk from a date at midnight to a named timezone. Each lesson shows the expected result.
- [Common recipes](docs/guides/recipes.md) gives you complete programs to copy.
- [ChronoKitExample](examples/ChronoKitExample/ChronoKitExample.pas) follows a month-end date through six tasks. Run it with `--zones` to list installed timezone names.
- [Decision guides](docs/Decision-Guides.md), the [cheat sheet](docs/Cheat-Sheet.md) and the [task guide](docs/ChronoKit-FP.md) cover design choices and error handling.
- [Migrating from older names](docs/MIGRATION-v1.6-to-v2.0.md) maps deprecated calls to their replacements.

## Run the tests

From the repository root, with Free Pascal and FPCUnit installed, create
`build` if you skipped the quick start. Compile and run the nine suites.

```sh
fpc -B -Fusrc -FUbuild -FEbuild tests/TestRunner.lpr
```

| PowerShell | Linux |
|---|---|
| `.\build\TestRunner.exe -a --format=plain` | `TZ=America/New_York ./build/TestRunner -a --format=plain` |

The named-zone tests use platform defaults. Two tests need a gap and an
overlap in the **system** zone. New York and Sydney have built-in fixtures.
On other systems those tests report as ignored unless you supply
[local transition times](CONTRIBUTING.md#testing). CI runs both tests.

## Contributing

See the [contributor guide](CONTRIBUTING.md) for the source map, API checks
and test fixtures. The [architecture decision](docs/decisions/0001-domain-internals.md)
explains how the public unit delegates to each domain. See the
[roadmap](ROADMAP.md), [changelog](CHANGELOG.md) and [release guide](RELEASING.md)
for project plans and publishing.

## License

[MIT](LICENSE.md)

## 🙏 Acknowledgments

- [Free Pascal Dev Team](https://www.freepascal.org/) for the Free Pascal compiler
- [Lazarus IDE Team](https://www.lazarus-ide.org/) for such an amazing IDE
- [Inkscape developers and contributors](https://inkscape.org/) for creating and maintaining an excellent open-source graphics editor, which helped me edit and refine the project logos and banner
- The helpful folks in various online communities:
  - [Unofficial Free Pascal Discord server](https://discord.com/channels/570025060312547359/570091337173696513)
  - [Free Pascal & Lazarus forum](https://forum.lazarus.freepascal.org/index.php)
  - [Tweaking4All Delphi, Lazarus, Free Pascal forum](https://www.tweaking4all.com/forum/delphi-lazarus-free-pascal/)
  - [Laz Planet - Blogspot](https://lazplanet.blogspot.com/) / [Laz Planet - GitLab](https://lazplanet.gitlab.io/)
  - [Delphi Basics](https://www.delphibasics.co.uk/index.html)
- Everyone who has helped make this project better
