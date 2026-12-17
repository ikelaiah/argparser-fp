#Requires -Version 7.3
# Run in a checkout with full history and tags. Only the two release files change.
param([Parameter(Mandatory)] [string]$Version)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
$Version = $Version.Trim()
if ($Version -cnotmatch '^v?(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$') {
  throw 'Enter a stable version such as 1.2.3 or v1.2.3.'
}
$next = [version]$Version.TrimStart('v')
$tag = "v$next"

$package = 'packages/lazarus/argparser_fp.lpk'
$xml = Get-Content -LiteralPath $package -Raw
$node = ([xml]$xml).SelectSingleNode('/CONFIG/Package/Version')
$current = [version]::new([int]$node.Major, [int]$node.Minor, [int]$node.Release)
if ($next -le $current) { throw "Version $next must be newer than $current." }
if (git tag --list $tag) { throw "Tag $tag already exists." }

# Replace just the package version, preserving Lazarus formatting and compiler metadata.
$newNode = '<Version Major="{0}" Minor="{1}" Release="{2}"/>' -f $next.Major, $next.Minor, $next.Build
$pattern = [regex]'(?m)^    <Version [^>]+/>'
if ($pattern.Matches($xml).Count -ne 1) { throw 'Expected one Lazarus package version.' }
$xml = $pattern.Replace($xml, "    $newNode")

$text = Get-Content -LiteralPath CHANGELOG.md -Raw
$newline = if ($text.Contains("`r`n")) { "`r`n" } else { "`n" }
$first = [regex]::Match($text, '(?m)^##[ \t]+')
if (!$first.Success) { throw 'Missing changelog entries.' }
if ($text -match ('(?m)^##[ \t]+\[' + [regex]::Escape($next.ToString()) + '\]')) {
  throw "CHANGELOG.md already contains [$next]."
}
$unreleased = [regex]::Matches($text, '(?ms)^##[ \t]+\[Unreleased\][ \t]*\r?$(.*?)(?=^##[ \t]+|\z)')
if ($unreleased.Count -gt 1 -or ($unreleased.Count -and $unreleased[0].Index -ne $first.Index)) {
  throw 'Expected at most one Unreleased section at the start of the changelog.'
}
$history = $first.Index
$notes = ''
if ($unreleased.Count) {
  $notes = $unreleased[0].Groups[1].Value.Trim()
  $history += $unreleased[0].Length
}
if (!$notes) {
  $subjects = git log --reverse --no-merges --format='%s' "refs/tags/v$current..HEAD"
  $notes = ($subjects | ForEach-Object { "- $_" }) -join $newline
  if (!$notes) { $notes = "Updated the Lazarus package version from $current to $next." }
}

$date = [TimeZoneInfo]::ConvertTimeBySystemTimeZoneId([DateTime]::UtcNow, 'Australia/Sydney').ToString('yyyy-MM-dd')
$entry = "## [$next] - $date$newline$newline$notes$newline$newline"
$text = $text.Substring(0, $first.Index) + $entry + $text.Substring($history)

# Validate with the same extractor that will publish this entry.
$null = & "$PSScriptRoot/Get-ReleaseNotes.ps1" -Tag $tag -Changelog $text
Set-Content -LiteralPath $package -Value $xml -NoNewline
Set-Content -LiteralPath CHANGELOG.md -Value $text -NoNewline
$tag
