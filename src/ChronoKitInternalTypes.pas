unit ChronoKitInternalTypes;

{$mode objfpc}{$H+}{$J-}

interface

type
  TCKBusinessWeekday = (
    ckbwdSunday,
    ckbwdMonday,
    ckbwdTuesday,
    ckbwdWednesday,
    ckbwdThursday,
    ckbwdFriday,
    ckbwdSaturday
  );
  TCKBusinessWeek = set of TCKBusinessWeekday;
  TCKBusinessHolidayArray = array of TDateTime;

  TCKBusinessCalendar = record
    WorkingDays: TCKBusinessWeek;
    Holidays: TCKBusinessHolidayArray;
  end;

  TCKCalendarPeriod = record
    Years: Integer;
    Months: Integer;
    Days: Integer;
    Hours: Integer;
    Minutes: Integer;
    Seconds: Integer;
    Milliseconds: Integer;
  end;

  TCKDuration = record
    Milliseconds: Int64;
  end;

  TCKDateTimeRange = record
    StartValue: TDateTime;
    EndValue: TDateTime;
  end;
  TCKDateTimeRangeArray = array of TCKDateTimeRange;

  TCKDateUnit = (
    ckduSecond,
    ckduMinute,
    ckduHour,
    ckduDay,
    ckduWeek,
    ckduMonth,
    ckduBiMonth,
    ckduQuarter,
    ckduSeason,
    ckduHalfYear,
    ckduYear
  );

  TCKLegacySpanKind = (cklskPeriod, cklskDuration);
  TCKLegacySpan = record
    Kind: TCKLegacySpanKind;
    Years: Integer;
    Months: Integer;
    Days: Integer;
    Hours: Integer;
    Minutes: Integer;
    Seconds: Integer;
    Milliseconds: Integer;
  end;

  TCKLegacyInterval = record
    StartDate: TDateTime;
    EndDate: TDateTime;
  end;

function CKLinearDays(const AValue: TDateTime): Double; inline;

implementation

// In TDateTime, -1.25 means 06:00 on day -1. Elapsed arithmetic needs -0.75.
function CKLinearDays(const AValue: TDateTime): Double;
begin
  if AValue < 0 then
    Result := Trunc(AValue) + Abs(Frac(AValue))
  else
    Result := AValue;
end;

end.
