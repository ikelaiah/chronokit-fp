# Durations, differences, and ranges

ChronoKit separates calendar-relative values from exact elapsed time. This
prevents a month from being silently treated as a fixed number of seconds.

## Choose a calendar period or an exact duration

Use `TCalendarPeriod` for a calendar concept such as “one month”. Use
`TDuration` for an exact elapsed amount such as 90 minutes or 24 hours:

```pascal
OneMonth := TChronoKit.CreateCalendarPeriod(0, 1);
NinetyMinutes := TChronoKit.DurationFromParts(0, 0, 90);

BillingDate := TChronoKit.AddPeriod(StartDate, OneMonth);
Expiry := TChronoKit.AddDuration(StartDate, NinetyMinutes);
Elapsed := TChronoKit.DurationBetween(StartDate, EndDate);
```

`DurationFromParts` and `DurationFromSeconds` use checked `Int64` arithmetic
and raise `ERangeError` on overflow. Durations never approximate months or
years. `NormalizeCalendarPeriod` is available when a calendar period needs
normalized components.

> [!IMPORTANT]
> For actual elapsed time across a daylight saving change, convert each
> endpoint to UTC before calling `DurationBetween`. The subtraction only
> sees the two clock values. It cannot infer a timezone.

The runnable [periods and durations example](../../examples/LearningPath/02-PeriodsAndDurations.lpr)
shows why a calendar month and exactly 24 hours are different operations.

## Use half-open ranges for schedules

`TDateTimeRange` is a validated half-open range: it includes its start and
excludes its end. Equal endpoints represent an empty range.

```pascal
Workday := TChronoKit.CreateRange(
  EncodeDateTime(2026, 8, 17, 9, 0, 0, 0),
  EncodeDateTime(2026, 8, 17, 17, 0, 0, 0));

Contains := TChronoKit.RangeContains(Workday, Value);
ShiftDuration := TChronoKit.RangeDuration(Workday);
```

![Bookings from 09:00 to 13:00 and 13:00 to 17:00 touch. Only the afternoon includes 13:00.](../assets/half-open-ranges.svg)

Split the shift at 13:00. A solid dot includes that time and an open circle
excludes it. You can hand the room over at exactly 13:00 without double booking.

```pascal
Handover := TChronoKit.AddHours(Workday.StartValue, 4);
Morning := TChronoKit.CreateRange(Workday.StartValue, Handover);
Afternoon := TChronoKit.CreateRange(Handover, Workday.EndValue);
WriteLn(TChronoKit.RangesTouch(Morning, Afternoon));
WriteLn(TChronoKit.RangesOverlap(Morning, Afternoon));
```

```text
TRUE
FALSE
```

For these bookings, `RangeGap` is zero and `TryMergeRanges` returns the whole
workday. `TryIntersectRanges` returns `False` because no time is shared.
Use `SubtractRange` to remove a break and keep the remaining shifts.
The [half-open range example](../../examples/LearningPath/03-HalfOpenRanges.lpr)
prints the start/end boundary behaviour.
