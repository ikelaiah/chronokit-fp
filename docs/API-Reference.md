# ChronoKit-FP API reference

Add `ChronoKit` to your uses clause and call each method on `TChronoKit`. For example, `TChronoKit.AddDays(Value, 1)` returns tomorrow at the same time.

Find a method by name or follow the [learning path](Learning-Path.md) for runnable examples.

> Generated from public declaration comments by `tools/GenerateApiReference.ps1`.

## Clocks and text

### GetNow

Returns the current system date and time as a TDateTime value. This includes both the date and time portions.

`class function GetNow: TDateTime; static;`

### GetToday

Returns just the current date, with the time set to midnight (00:00:00.000).

`class function GetToday: TDateTime; static;`

### FormatDateTime

Formats a date and time. An empty format uses the system settings.

`class function FormatDateTime(const AValue: TDateTime; const AFormat: string = ''): string; static;`

### ParseDateTime

Parses date and time text. Raises EConvertError if parsing fails.

`class function ParseDateTime(const AValue: string; const AFormat: string = ''): TDateTime; static;`

## Read and change components

### GetYear

Extracts the year component from a TDateTime value.

`class function GetYear(const AValue: TDateTime): Integer; static;`

### GetMonth

Extracts the month component (1-12) from a TDateTime value.

`class function GetMonth(const AValue: TDateTime): Integer; static;`

### GetDay

Extracts the day of the month (1-31) from a TDateTime value.

`class function GetDay(const AValue: TDateTime): Integer; static;`

### GetDayOfWeek

Returns the weekday from Sunday (1) through Saturday (7).

`class function GetDayOfWeek(const AValue: TDateTime): Integer; static;`

### GetDayOfYear

Calculates the day number within the year (1-366).

`class function GetDayOfYear(const AValue: TDateTime): Integer; static;`

### GetHour

Extracts the hour component (0-23) from a TDateTime value.

`class function GetHour(const AValue: TDateTime): Integer; static;`

### GetMinute

Extracts the minute component (0-59) from a TDateTime value.

`class function GetMinute(const AValue: TDateTime): Integer; static;`

### GetSecond

Extracts the second component (0-59) from a TDateTime value.

`class function GetSecond(const AValue: TDateTime): Integer; static;`

### GetMillisecond

Extracts the millisecond component (0-999) from a TDateTime value.

`class function GetMillisecond(const AValue: TDateTime): Integer; static;`

### SetYear

Changes the year, moving February 29 to February 28 in a common year.

`class function SetYear(const AValue: TDateTime; const AYear: Integer): TDateTime; static;`

### SetMonth

Changes the month, clipping the day to the last day of a shorter month.

`class function SetMonth(const AValue: TDateTime; const AMonth: Integer): TDateTime; static;`

### SetDay

Creates a new TDateTime value with the day of the month replaced. Other components (year, month, time) remain the same.

`class function SetDay(const AValue: TDateTime; const ADay: Integer): TDateTime; static;`

### SetHour

Creates a new TDateTime value with the hour component replaced. Other components (date, minute, second, millisecond) remain the same.

`class function SetHour(const AValue: TDateTime; const AHour: Integer): TDateTime; static;`

### SetMinute

Creates a new TDateTime value with the minute component replaced. Other components (date, hour, second, millisecond) remain the same.

`class function SetMinute(const AValue: TDateTime; const AMinute: Integer): TDateTime; static;`

### SetSecond

Creates a new TDateTime value with the second component replaced. Other components (date, hour, minute, millisecond) remain the same.

`class function SetSecond(const AValue: TDateTime; const ASecond: Integer): TDateTime; static;`

### SetMilliSecond

Creates a new TDateTime value with the millisecond component replaced. Other components (date, hour, minute, second) remain the same.

`class function SetMilliSecond(const AValue: TDateTime; const AMilliSecond: Integer): TDateTime; static;`

## Calendar arithmetic

### AddYears

Adds signed years. February 29 moves to February 28 in a common year.

`class function AddYears(const AValue: TDateTime; const AYears: Integer): TDateTime; static;`

### AddMonths

Adds (or subtracts if negative) a specified number of months to a TDateTime value. Attempts to preserve the day, adjusting if necessary (e.g., Jan 31 + 1 month -> Feb 28/29).

`class function AddMonths(const AValue: TDateTime; const AMonths: Integer): TDateTime; static;`

### AddDays

Adds (or subtracts if negative) a specified number of days to a TDateTime value.

`class function AddDays(const AValue: TDateTime; const ADays: Integer): TDateTime; static;`

### AddHours

Adds (or subtracts if negative) a specified number of hours to a TDateTime value.

`class function AddHours(const AValue: TDateTime; const AHours: Integer): TDateTime; static;`

### AddMinutes

Adds (or subtracts if negative) a specified number of minutes to a TDateTime value.

`class function AddMinutes(const AValue: TDateTime; const AMinutes: Integer): TDateTime; static;`

### AddSeconds

Adds (or subtracts if negative) a specified number of seconds to a TDateTime value.

`class function AddSeconds(const AValue: TDateTime; const ASeconds: Integer): TDateTime; static;`

## Start and end boundaries

### StartOfYear

Returns the first moment of the year (January 1st, 00:00:00.000) for the year of the given date.

`class function StartOfYear(const AValue: TDateTime): TDateTime; static;`

### StartOfMonth

Returns the first moment of the month (1st day, 00:00:00.000) for the month of the given date.

`class function StartOfMonth(const AValue: TDateTime): TDateTime; static;`

### StartOfWeek

Returns the first moment of the week (Sunday, 00:00:00.000) for the week containing the given date.

`class function StartOfWeek(const AValue: TDateTime): TDateTime; static;`

### StartOfDay

Returns the first moment of the day (00:00:00.000) for the given date. Effectively removes the time portion.

`class function StartOfDay(const AValue: TDateTime): TDateTime; static;`

### StartOfHour

Returns the first moment of the hour (minute=0, second=0, millisecond=0) for the given date/time.

`class function StartOfHour(const AValue: TDateTime): TDateTime; static;`

### EndOfYear

Returns the last moment of the year (December 31st, 23:59:59.999) for the year of the given date.

`class function EndOfYear(const AValue: TDateTime): TDateTime; static;`

### EndOfMonth

Returns the last moment of the month (last day, 23:59:59.999) for the month of the given date.

`class function EndOfMonth(const AValue: TDateTime): TDateTime; static;`

### EndOfWeek

Returns the last moment of the week (Saturday, 23:59:59.999) for the week containing the given date.

`class function EndOfWeek(const AValue: TDateTime): TDateTime; static;`

### EndOfDay

Returns the last moment of the day (23:59:59.999) for the given date.

`class function EndOfDay(const AValue: TDateTime): TDateTime; static;`

### EndOfHour

Returns the last moment of the hour (minute=59, second=59, millisecond=999) for the given date/time.

`class function EndOfHour(const AValue: TDateTime): TDateTime; static;`

## Compare dates

### IsBefore

Checks if the first TDateTime value occurs chronologically before the second.

`class function IsBefore(const AValue, ADateTime: TDateTime): Boolean; static;`

### IsAfter

Checks if the first TDateTime value occurs chronologically after the second.

`class function IsAfter(const AValue, ADateTime: TDateTime): Boolean; static;`

### IsSameDay

Checks if two TDateTime values fall on the same calendar day, ignoring the time portion.

`class function IsSameDay(const AValue, ADateTime: TDateTime): Boolean; static;`

### IsSameMonth

Checks if two TDateTime values fall within the same calendar month and year.

`class function IsSameMonth(const AValue, ADateTime: TDateTime): Boolean; static;`

### IsSameYear

Checks if two TDateTime values fall within the same calendar year.

`class function IsSameYear(const AValue, ADateTime: TDateTime): Boolean; static;`

## Business calendars

### CreateBusinessCalendar

Creates business-calendar rules from holidays and an optional explicit working week. The one-parameter overload uses Monday through Friday.

`class function CreateBusinessCalendar(const AHolidays: array of TDateTime): TBusinessCalendar; overload; static;`

`class function CreateBusinessCalendar(const AWorkingDays: TBusinessWeek; const AHolidays: array of TDateTime): TBusinessCalendar; overload; static;`

### IsBusinessDay

Checks whether a date is a business day. Without a calendar, Monday through Friday are business days. The calendar overload also applies its working week and holidays.

`class function IsBusinessDay(const AValue: TDateTime): Boolean; overload; static;`

`class function IsBusinessDay(const AValue: TDateTime; const ACalendar: TBusinessCalendar): Boolean; overload; static;`

### NextBusinessDay

Finds the next business day strictly after the given date. The calendar overload applies configured weekdays and holidays.

`class function NextBusinessDay(const AValue: TDateTime): TDateTime; overload; static;`

`class function NextBusinessDay(const AValue: TDateTime; const ACalendar: TBusinessCalendar): TDateTime; overload; static;`

### PreviousBusinessDay

Finds the previous business day strictly before the given date. The calendar overload applies configured weekdays and holidays.

`class function PreviousBusinessDay(const AValue: TDateTime): TDateTime; overload; static;`

`class function PreviousBusinessDay(const AValue: TDateTime; const ACalendar: TBusinessCalendar): TDateTime; overload; static;`

### AddBusinessDays

Moves by working days, excluding the start. Zero preserves the input.

`class function AddBusinessDays(const AValue: TDateTime; const ADays: Integer): TDateTime; overload; static;`

`class function AddBusinessDays(const AValue: TDateTime; const ADays: Integer; const ACalendar: TBusinessCalendar): TDateTime; overload; static;`

### BusinessDaysBetween

Counts business calendar dates in the inclusive interval. Time portions are ignored. Reversed calendar-date endpoints return the negative of the forward count.

`class function BusinessDaysBetween(const AStartDate, AEndDate: TDateTime): Integer; overload; static;`

`class function BusinessDaysBetween(const AStartDate, AEndDate: TDateTime; const ACalendar: TBusinessCalendar): Integer; overload; static;`

## Quarters and time of day

### GetQuarter

Returns the calendar quarter (1-4) for the given date.

`class function GetQuarter(const AValue: TDateTime): Integer; static;`

### StartOfQuarter

Returns the start of quarter 1-4 in year 1-9999.

`class function StartOfQuarter(const AYear, AQuarter: Integer): TDateTime; overload; static;`

Returns midnight on the first date of AValue's quarter. The input time portion is ignored.

`class function StartOfQuarter(const AValue: TDateTime): TDateTime; overload; static;`

### EndOfQuarter

Returns the final millisecond of AValue's calendar quarter. The input time portion is ignored.

`class function EndOfQuarter(const AValue: TDateTime): TDateTime; static;`

### IsAM

Checks if the time portion of a TDateTime value is in the AM (before 12:00:00 noon).

`class function IsAM(const AValue: TDateTime): Boolean; static;`

### IsPM

Checks if the time portion of a TDateTime value is in the PM (12:00:00 noon or later).

`class function IsPM(const AValue: TDateTime): Boolean; static;`

## Floor and ceiling

### FloorDate

Rounds a TDateTime value down to the nearest specified time unit. Essentially sets lower-order time components to their minimum value.

`class function FloorDate(const AValue: TDateTime; const AUnit: TDateUnit): TDateTime; static;`

### CeilingDate

Advances to the next boundary. Exact week and year boundaries stay unchanged.

`class function CeilingDate(const AValue: TDateTime; const AUnit: TDateUnit): TDateTime; static;`

## Periods and durations

### CreateCalendarPeriod

Builds a calendar period. Omitted components default to zero.

`class function CreateCalendarPeriod(const AYears: Integer = 0; const AMonths: Integer = 0; const ADays: Integer = 0; const AHours: Integer = 0; const AMinutes: Integer = 0; const ASeconds: Integer = 0; const AMilliseconds: Integer = 0): TCalendarPeriod; static;`

### NormalizeCalendarPeriod

Carries months into years and time into days. Days stay separate from months.

`class function NormalizeCalendarPeriod(const AValue: TCalendarPeriod): TCalendarPeriod; static;`

### DurationFromParts

Combines days through milliseconds. Raises ERangeError on Int64 overflow.

`class function DurationFromParts(const ADays: Int64 = 0; const AHours: Int64 = 0; const AMinutes: Int64 = 0; const ASeconds: Int64 = 0; const AMilliseconds: Int64 = 0): TDuration; static;`

### DurationFromSeconds

Converts signed seconds to milliseconds. Raises ERangeError on Int64 overflow.

`class function DurationFromSeconds(const ASeconds: Int64): TDuration; static;`

### AddPeriod

Applies components from years to milliseconds, in that order.

`class function AddPeriod(const AValue: TDateTime; const APeriod: TCalendarPeriod): TDateTime; static;`

### SubtractPeriod

Subtracts components from years to milliseconds. Month-end clipping can lose a day.

`class function SubtractPeriod(const AValue: TDateTime; const APeriod: TCalendarPeriod): TDateTime; static;`

### AddDuration

Moves forward by a signed millisecond count. Use UTC for elapsed time across DST.

`class function AddDuration(const AValue: TDateTime; const ADuration: TDuration): TDateTime; static;`

### SubtractDuration

Subtracts a signed millisecond count from the supplied clock.

`class function SubtractDuration(const AValue: TDateTime; const ADuration: TDuration): TDateTime; static;`

### DurationBetween

Returns the signed difference (end minus start), rounded once to milliseconds.

`class function DurationBetween(const AStart, AEnd: TDateTime): TDuration; static;`

## Half-open ranges

### CreateRange

Includes the start and excludes the end. Reversed endpoints raise EArgumentException.

`class function CreateRange(const AStart, AEnd: TDateTime): TDateTimeRange; static;`

### RangeContains

Tests whether a value lies at or after the start and strictly before the end.

`class function RangeContains(const ARange: TDateTimeRange; const AValue: TDateTime): Boolean; static;`

### RangesOverlap

Returns True when the two ranges share time. Touching endpoints do not overlap.

`class function RangesOverlap(const AFirst, ASecond: TDateTimeRange): Boolean; static;`

### RangeDuration

Returns the elapsed duration of the range. Equal endpoints give zero.

`class function RangeDuration(const ARange: TDateTimeRange): TDuration; static;`

### RangesTouch

Tests whether one nonempty range ends exactly where the other begins.

`class function RangesTouch(const AFirst, ASecond: TDateTimeRange): Boolean; static;`

### RangeGap

Returns the time between the nearest endpoints, or zero for overlap or contact.

`class function RangeGap(const AFirst, ASecond: TDateTimeRange): TDuration; static;`

### SubtractRange

Removes shared time and returns zero, one or two ranges in chronological order.

`class function SubtractRange(const AValue, ARemove: TDateTimeRange): TDateTimeRangeArray; static;`

### TryMergeRanges

Merges touching or overlapping ranges. An empty range leaves the other unchanged.

`class function TryMergeRanges(const AFirst, ASecond: TDateTimeRange; out AMerged: TDateTimeRange): Boolean; static;`

### TryIntersectRanges

Writes the shared range on success. Returns False if no time is shared.

`class function TryIntersectRanges(const AFirst, ASecond: TDateTimeRange; out AIntersection: TDateTimeRange): Boolean; static;`

## Decimal years and ISO weeks

### DecimalYearToDateTime

Converts a decimal year to a date/time. The fractional part is measured across the actual number of days in that year.

`class function DecimalYearToDateTime(const AValue: Double): TDateTime; static;`

### DateTimeToDecimalYear

Converts a date/time to a decimal year, including its time-of-day fraction.

`class function DateTimeToDecimalYear(const AValue: TDateTime): Double; static;`

### GetISOYear

Returns the year of the Thursday in this Monday-to-Sunday ISO week.

`class function GetISOYear(const AValue: TDateTime): Integer; static;`

### GetISOWeek

Returns the ISO week (1-53). Week 1 contains January 4. Pair with GetISOYear.

`class function GetISOWeek(const AValue: TDateTime): Integer; static;`

### GetSemester

Returns the semester (1 or 2) for a given TDateTime value.

`class function GetSemester(const AValue: TDateTime): Integer; static;`

## Rounding

### RoundDate

Rounds to the nearer boundary, with ties going down. Month and half-year rounding use fixed cutoffs on the 15th.

`class function RoundDate(const AValue: TDateTime; const AUnit: TDateUnit): TDateTime; static;`

## Timezones

### GetSystemTimeZoneInfo

Returns the system zone name, UTC offset in minutes and DST status for this clock.

`class function GetSystemTimeZoneInfo(const AValue: TDateTime): TTimeZoneInfo; static;`

### GetSystemTimeZone

Retrieves the system's current time zone as a string.

`class function GetSystemTimeZone: string; static;`

### GetTimeZoneNames

Retrieves an array of all available time zone names.

`class function GetTimeZoneNames: TStringArray; static;`

### IsValidTimeZoneName

Checks if a given string is a valid timezone name known to the system.

`class function IsValidTimeZoneName(const ATimeZone: string): Boolean; static;`

### IsValidUTCOffset

Checks if a given integer represents a valid UTC offset in minutes.

`class function IsValidUTCOffset(const AOffset: Integer): Boolean; static;`

### ValidateTimeZone

Validates a timezone name, raising an exception if invalid.

`class function ValidateTimeZone(const ATimeZone: string): string; static;`

### ValidateTimeZoneOffset

Validates a UTC offset in minutes, raising an exception if invalid.

`class function ValidateTimeZoneOffset(const AOffset: Integer): Integer; static;`

### SystemLocalToTimeZone

Shows a system-local clock in the named target zone, preserving the instant.

`class function SystemLocalToTimeZone(const AValue: TDateTime; const ATimeZone: string): TDateTime; static;`

### TimeZoneToSystemLocal

Reads a clock in the named source zone and shows it in the system zone.

`class function TimeZoneToSystemLocal(const AValue: TDateTime; const ATimeZone: string): TDateTime; static;`

### ConvertBetweenTimeZones

Interprets AValue as a wall clock in ASourceTimeZone and returns the target-zone wall clock for the same instant. The returned TDateTime has no stored timezone identity.

`class function ConvertBetweenTimeZones(const AValue: TDateTime; const ASourceTimeZone, ATargetTimeZone: string): TDateTime; static;`
