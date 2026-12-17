# ChronoKit-FP documentation

## When is the deadline?

A request arrives on Friday 7 August. You have five working days to
respond. The office closes on weekends and Monday the 10th.

```pascal
Submitted := EncodeDate(2026, 8, 7);
Calendar := TChronoKit.CreateBusinessCalendar([EncodeDate(2026, 8, 10)]);
Due := TChronoKit.AddBusinessDays(Submitted, 5, Calendar);
```

![The first working day is Tuesday 11 August. The fifth is Monday 17 August.](assets/business-deadline.svg)

**Monday 17 August** is the deadline. The first day you count is Tuesday
the 11th. See the [complete program](Business-Calendars.md#deadline-recipe)
or follow the [five runnable lessons](Learning-Path.md).

## What are you working on?

- **Importing dates** — [Parse text and handle invalid input](guides/parsing-and-formatting.md).
- **Monthly reports** — [Find quarter boundaries and ISO weeks](guides/date-time-arithmetic.md).
- **Room bookings** — [See why adjacent bookings can share an endpoint](guides/durations-and-ranges.md#use-half-open-ranges-for-schedules).
- **Meetings across timezones** — [Convert clocks and handle daylight saving](guides/timezones-and-dst.md).
- **Choosing a method** — Open the [cheat sheet](Cheat-Sheet.md) or [decision guides](Decision-Guides.md).

## Platform support

Use Free Pascal 3.2.2 or later on Windows or Linux. A `TDateTime` carries
no timezone name. Keep the intended zone alongside it. `UTC` works on
both platforms. See the [timezone contract](Timezone-Contract.md) for
other identifiers and operating system requirements.
