[CmdletBinding()]
param(
  [switch]$Check,
  [string]$SourceFile
)

$ErrorActionPreference = 'Stop'

$repositoryRoot = Split-Path -Parent $PSScriptRoot
$sourcePath = if ([string]::IsNullOrWhiteSpace($SourceFile)) {
  Join-Path $repositoryRoot 'src\ChronoKit.pas'
} else {
  $SourceFile
}
$referencePath = Join-Path $repositoryRoot 'docs\API-Reference.md'
$source = Get-Content -LiteralPath $sourcePath -Raw
# Keep multiline regex anchors independent of the checkout's line endings.
$source = $source -replace '\r\n?', "`n"
$interfaceEnd = $source.IndexOf("`nimplementation")
if ($interfaceEnd -lt 0) {
  throw 'Could not locate ChronoKit interface declarations.'
}

$interfaceSource = $source.Substring(0, $interfaceEnd)
$classMatch = [regex]::Match($interfaceSource,
  '(?ms)^  TChronoKit = class.*?^  end;$')
if (-not $classMatch.Success) {
  throw 'Could not locate the TChronoKit declaration.'
}

$publicStart = $classMatch.Value.IndexOf("  public")
if ($publicStart -lt 0) {
  throw 'Could not locate TChronoKit public declarations.'
}

$publicDeclarations = $classMatch.Value.Substring($publicStart)
$declarationPattern = [regex]::new(
  '(?ms)^\s{4}class\s+(?<kind>function|procedure)\s+(?<name>[A-Za-z]\w*)\b.*?\bstatic;')
$matches = $declarationPattern.Matches($publicDeclarations)
if ($matches.Count -eq 0) {
  throw 'No public TChronoKit declarations were found.'
}

$methods = @()
$missingDocumentation = @()
$cursor = 0
$lastComment = ''
$previousName = ''
foreach ($match in $matches) {
  $leading = $publicDeclarations.Substring($cursor, $match.Index - $cursor)
  # Only adjacent overloads may share documentation.
  $name = $match.Groups['name'].Value
  if ($name -ne $previousName) { $lastComment = '' }
  $previousName = $name
  $commentStart = $leading.LastIndexOf('{')
  if ($commentStart -ge 0) {
    $lastComment = $leading.Substring($commentStart)
  }

  $suffixLength = [Math]::Min(160,
    $publicDeclarations.Length - ($match.Index + $match.Length))
  $suffix = $publicDeclarations.Substring($match.Index + $match.Length,
    $suffixLength)
  $isDeprecated = $suffix -match '^\s*deprecated\b'
  $declaration = [regex]::Replace($match.Value.Trim(), '\s+', ' ').Replace('( ', '(')
  if (-not $isDeprecated) {
    $descriptionMatch = [regex]::Match($lastComment,
      '(?is)@description\s+(?<summary>.*?)(?=\s+@\w+|\})')
    $summary = $descriptionMatch.Groups['summary'].Value
    if ([string]::IsNullOrWhiteSpace($summary)) {
      $missingDocumentation += $declaration
    }
    $summary = [regex]::Replace($summary, '\s+', ' ').Trim()
    $methods += [pscustomobject]@{
      Name = $name
      Declaration = $declaration
      Summary = $summary
    }
  }
  $cursor = $match.Index + $match.Length
}

if ($missingDocumentation.Count -gt 0) {
  $missingList = $missingDocumentation -join [Environment]::NewLine
  throw "Preferred declarations need an @description:`n$missingList"
}

# Keep the same order as the public class. Each key starts a new section.
$sections = @{
  GetNow = 'Clocks and text'
  GetYear = 'Read and change components'
  AddYears = 'Calendar arithmetic'
  StartOfYear = 'Start and end boundaries'
  IsBefore = 'Compare dates'
  CreateBusinessCalendar = 'Business calendars'
  GetQuarter = 'Quarters and time of day'
  FloorDate = 'Floor and ceiling'
  CreateCalendarPeriod = 'Periods and durations'
  CreateRange = 'Half-open ranges'
  DecimalYearToDateTime = 'Decimal years and ISO weeks'
  RoundDate = 'Rounding'
  GetSystemTimeZoneInfo = 'Timezones'
}
$lines = @(
  '# ChronoKit-FP API reference',
  '',
  'Add `ChronoKit` to your uses clause and call each method on `TChronoKit`. For example, `TChronoKit.AddDays(Value, 1)` returns tomorrow at the same time.',
  '',
  'Find a method by name or follow the [learning path](Learning-Path.md) for runnable examples.',
  '',
  '> Generated from public declaration comments by `tools/GenerateApiReference.ps1`.'
)
$previousName = ''
foreach ($method in $methods) {
  if ($method.Name -ne $previousName) {
    if ($sections.ContainsKey($method.Name)) {
      $lines += @('', "## $($sections[$method.Name])")
    }
    $lines += @('', "### $($method.Name)")
    $previousSummary = ''
    $previousName = $method.Name
  }
  if ($method.Summary -ne $previousSummary) {
    $lines += @('', $method.Summary)
    $previousSummary = $method.Summary
  }
  $lines += @('', "``$($method.Declaration)``")
}
$content = ($lines -join [Environment]::NewLine) + [Environment]::NewLine

if ($Check) {
  if (-not (Test-Path -LiteralPath $referencePath)) {
    throw 'docs/API-Reference.md is missing. Run tools/GenerateApiReference.ps1.'
  }
  $existing = Get-Content -LiteralPath $referencePath -Raw
  if (($existing -replace '\r\n?', "`n") -cne ($content -replace '\r\n?', "`n")) {
    throw 'docs/API-Reference.md is stale. Run tools/GenerateApiReference.ps1 and commit the result.'
  }
  Write-Host "API reference is current for $($methods.Count) preferred declarations."
  exit 0
}

Set-Content -LiteralPath $referencePath -Value $content -NoNewline
Write-Host "Generated API reference for $($methods.Count) preferred declarations."
