program ChronoKitExample;

{$mode objfpc}{$H+}{$J-}

uses
  SysUtils, ChronoKit;

const
  DateFormat = 'yyyy-mm-dd';
  ClockFormat = 'yyyy-mm-dd hh:nn:ss.zzz';

procedure Section(const ATitle: string);
begin
  WriteLn;
  WriteLn(ATitle);
  WriteLn(StringOfChar('-', Length(ATitle)));
end;

procedure Show(const ALabel, AValue: string);
begin
  WriteLn('  ', ALabel, StringOfChar(' ', 25 - Length(ALabel)), AValue);
end;

procedure ShowClock(const ALabel: string; AValue: TDateTime);
begin
  Show(ALabel, TChronoKit.FormatDateTime(AValue, ClockFormat));
end;

procedure ShowCalendar(AStart: TDateTime);
var
  Changed: TDateTime;
begin
  Section('01  Read and change a date');
  ShowClock('Parsed input', AStart);
  Show('Calendar date', Format('%.4d-%.2d-%.2d', [TChronoKit.GetYear(AStart),
    TChronoKit.GetMonth(AStart), TChronoKit.GetDay(AStart)]));
  Show('ISO week', Format('%.4d-W%.2d', [TChronoKit.GetISOYear(AStart),
    TChronoKit.GetISOWeek(AStart)]));
  Show('Quarter', IntToStr(TChronoKit.GetQuarter(AStart)));
  Show('Day of year', IntToStr(TChronoKit.GetDayOfYear(AStart)));

  Changed := TChronoKit.SetMonth(AStart, 2);
  ShowClock('Set month to February', Changed);
  ShowClock('Set hour to 09', TChronoKit.SetHour(Changed, 9));
  ShowClock('Original input', AStart);
end;

procedure ShowDeadline(AStart: TDateTime);
var
  Calendar: TBusinessCalendar;
  Holiday, Due: TDateTime;
begin
  Section('02  Schedule a deadline');
  Holiday := EncodeDate(2024, 2, 1);
  Calendar := TChronoKit.CreateBusinessCalendar([Holiday]);
  Due := TChronoKit.AddBusinessDays(AStart, 5, Calendar);
  Show('Holiday', TChronoKit.FormatDateTime(Holiday, DateFormat));
  ShowClock('Next working day', TChronoKit.NextBusinessDay(AStart, Calendar));
  ShowClock('Five calendar days', TChronoKit.AddDays(AStart, 5));
  ShowClock('Five working days', Due);
  Show('Including both dates', IntToStr(
    TChronoKit.BusinessDaysBetween(AStart, Due, Calendar)) + ' working days');
end;

procedure ShowElapsedTime(AStart: TDateTime);
var
  Renewal, Reminder: TDateTime;
  OneMonth: TCalendarPeriod;
  Notice: TDuration;
begin
  Section('03  Compare a calendar month with elapsed time');
  OneMonth := TChronoKit.CreateCalendarPeriod(0, 1);
  Notice := TChronoKit.DurationFromParts(0, 0, 90);
  Renewal := TChronoKit.AddPeriod(AStart, OneMonth);
  Reminder := TChronoKit.SubtractDuration(Renewal, Notice);
  ShowClock('Renewal in one month', Renewal);
  ShowClock('90 minutes earlier', Reminder);
  Show('Elapsed since start', IntToStr(
    TChronoKit.DurationBetween(AStart, Renewal).Milliseconds div MSecsPerDay)
    + ' days');
end;

procedure ShowBookings(AStart: TDateTime);
var
  First, Second: TDateTimeRange;
  Handover: TDateTime;
begin
  Section('04  Hand over a meeting room');
  Handover := TChronoKit.AddHours(AStart, 1);
  First := TChronoKit.CreateRange(AStart, Handover);
  Second := TChronoKit.CreateRange(Handover, TChronoKit.AddMinutes(Handover, 30));
  ShowClock('First booking starts', AStart);
  ShowClock('Second booking starts', Handover);
  Show('First includes handover', BoolToStr(
    TChronoKit.RangeContains(First, Handover), 'yes', 'no'));
  Show('Bookings touch', BoolToStr(TChronoKit.RangesTouch(First, Second), 'yes', 'no'));
  Show('Bookings overlap', BoolToStr(TChronoKit.RangesOverlap(First, Second), 'yes', 'no'));
end;

procedure ShowBoundaries(AStart: TDateTime);
var
  DecimalYear: Double;
  Restored: TDateTime;
begin
  Section('05  Find reporting boundaries');
  ShowClock('Start of week', TChronoKit.StartOfWeek(AStart));
  ShowClock('End of month', TChronoKit.EndOfMonth(AStart));
  ShowClock('End of quarter', TChronoKit.EndOfQuarter(AStart));
  ShowClock('Hour floor', TChronoKit.FloorDate(AStart, duHour));
  ShowClock('Nearest hour', TChronoKit.RoundDate(AStart, duHour));
  ShowClock('Hour ceiling', TChronoKit.CeilingDate(AStart, duHour));

  DecimalYear := TChronoKit.DateTimeToDecimalYear(AStart);
  Restored := TChronoKit.DecimalYearToDateTime(DecimalYear);
  Show('Decimal year', FloatToStrF(DecimalYear, ffFixed, 16, 10));
  Show('Round-trip difference', IntToStr(
    TChronoKit.DurationBetween(AStart, Restored).Milliseconds) + ' ms');
end;

procedure ShowTimeZones;
var
  LocalClock, UTCClock: TDateTime;
  Info: TTimeZoneInfo;
  Names: TStringArray;
  Name, Sign: string;
begin
  Section('06  Read the system clock');
  LocalClock := TChronoKit.GetNow;
  ShowClock('Local time', LocalClock);
  Info := TChronoKit.GetSystemTimeZoneInfo(LocalClock);
  if Info.Offset < 0 then
    Sign := '-'
  else
    Sign := '+';
  Show('System zone', Info.Name);
  Show('UTC offset', Format('%s%.2d:%.2d',
    [Sign, Abs(Info.Offset) div 60, Abs(Info.Offset) mod 60]));
  Show('Daylight saving', BoolToStr(Info.IsDST, 'yes', 'no'));
  UTCClock := TChronoKit.SystemLocalToTimeZone(LocalClock, 'UTC');
  ShowClock('UTC', UTCClock);
  ShowClock('Back to local', TChronoKit.TimeZoneToSystemLocal(UTCClock, 'UTC'));

  if ParamStr(1) = '--zones' then
  begin
    Names := TChronoKit.GetTimeZoneNames;
    Section('Available timezones (' + IntToStr(Length(Names)) + ')');
    for Name in Names do
      WriteLn('  ', Name);
  end
  else
    WriteLn('  Run with --zones to list all timezone names.');
end;

var
  Start: TDateTime;
begin
  try
    WriteLn('ChronoKit-FP  /  Dates and times in Free Pascal');
    Start := TChronoKit.ParseDateTime('2024-01-31 14:35:00.125', ClockFormat);
    ShowCalendar(Start);
    ShowDeadline(Start);
    ShowElapsedTime(Start);
    ShowBookings(Start);
    ShowBoundaries(Start);
    ShowTimeZones;
  except
    on E: Exception do
    begin
      WriteLn(StdErr, E.ClassName, '  ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
