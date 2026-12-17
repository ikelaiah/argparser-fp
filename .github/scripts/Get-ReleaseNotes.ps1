param(
  [Parameter(Mandatory)] [string]$Tag,
  [string]$Changelog = (Get-Content -Raw -LiteralPath "$PSScriptRoot/../../CHANGELOG.md")
)

$ErrorActionPreference = 'Stop'
if ($Tag -cnotmatch '^v[0-9]+\.[0-9]+\.[0-9]+$') {
  throw "Expected a version tag such as v1.2.3, got '$Tag'."
}

# Match the bracketed version exactly. Keep headings inside the entry (###).
$version = $Tag.Substring(1)
$heading = '^##[ \t]+\[' + [regex]::Escape($version) + '\][ \t]*(?:-[^\r\n]*)?\r?$'
$entries = [regex]::Matches($Changelog, "(?ms)$heading(.*?)(?=^##[ \t]+|\z)")
if ($entries.Count -ne 1) {
  throw "Expected exactly one CHANGELOG.md entry for [$version], found $($entries.Count)."
}

$body = $entries[0].Groups[1].Value.Trim()
if (!$body) { throw "The CHANGELOG.md entry for [$version] is empty." }
$body
