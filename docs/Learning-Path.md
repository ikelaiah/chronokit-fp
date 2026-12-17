# Five small programs for learning ChronoKit

Each lesson uses fixed inputs so you can compare your result with the one
shown here. [Install Free Pascal](Getting-Started.md), open a terminal in
the repository root and create a `build` directory if you need one.

```sh
fpc -Fusrc -FUbuild -FEbuild examples/LearningPath/01-DatesAndWallClocks.lpr
```

Run `.\build\01-DatesAndWallClocks.exe` on Windows or
`./build/01-DatesAndWallClocks` on Linux. Substitute the next filename
as you go, or [browse the complete programs](guides/recipes.md).

## 1. Dates and wall clocks

[01-DatesAndWallClocks.lpr](../examples/LearningPath/01-DatesAndWallClocks.lpr)
uses the same day twice. `EncodeDate` gives you midnight. `EncodeDateTime`
adds a time of day. Neither value carries a timezone.

```text
Date: 2026-08-17
Wall clock: 2026-08-17 09:30
Quarter starts: 2026-07-01
Quarter ends: 2026-09-30 23:59:59.999
```

**Try it.** Move the clock to October 1. Both [quarter boundaries](guides/date-time-arithmetic.md) move, even if you leave the date-only value alone.

## 2. Calendar periods and exact durations

[02-PeriodsAndDurations.lpr](../examples/LearningPath/02-PeriodsAndDurations.lpr)
starts at the end of January in a leap year. February has no 31st, so
`AddPeriod` selects its last day. `AddDuration` advances exactly 24 hours.

```text
Start: 2024-01-31 10:00
One calendar month: 2024-02-29 10:00
Exactly 24 hours: 2024-02-01 10:00
```

**Try it.** Change the year to 2025. Which result moves to February 28?

## 3. Half-open ranges

[03-HalfOpenRanges.lpr](../examples/LearningPath/03-HalfOpenRanges.lpr)
tests both ends of a workday. A range includes the start and excludes
the end. In interval notation, that is `[09:00, 17:00)`.

```text
09:00 included: TRUE
17:00 included: FALSE
```

**Try it.** Test 16:59 instead. Then see how [two bookings share a boundary](guides/durations-and-ranges.md#use-half-open-ranges-for-schedules).

## 4. Business calendars

[04-BusinessCalendars.lpr](../examples/LearningPath/04-BusinessCalendars.lpr)
starts on Friday 7 August. Monday the 10th is a holiday.
`BusinessDaysBetween` counts Friday the 7th and Tuesday through Friday
the following week. `AddBusinessDays` starts counting **after** the 7th.

```text
Business dates, inclusive: 5
Five-business-day deadline: 2026-08-17
```

**Try it.** Pass `[]` as the holiday list. The count becomes six and
the deadline moves to Friday the 14th. [Trace the working days](Business-Calendars.md#deadline-recipe).

## 5. Named timezones and DST

[05-NamedTimeZones.lpr](../examples/LearningPath/05-NamedTimeZones.lpr)
uses `ConvertBetweenTimeZones` to show a New York meeting in UTC.

```text
New York clock: 2024-01-15 09:30
Same instant in UTC: 2024-01-15 14:30
```

**Try it.** Change January to July. Daylight saving moves the UTC clock to
13:30. If the source time falls in a skipped or repeated hour,
ChronoKit raises `ETimeZoneError`. See the
[timezone contract](Timezone-Contract.md) for the platform names and error rules.

## Where to go next

Use the [decision guides](Decision-Guides.md) to choose a type or operation,
the [cheat sheet](Cheat-Sheet.md) to find a method by task, or the
[API reference](API-Reference.md) to check its parameters.
