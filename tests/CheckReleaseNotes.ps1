# Validate the release body without credentials or a GitHub connection.
$ErrorActionPreference = 'Stop'
$extract = Join-Path $PSScriptRoot '../.github/scripts/Get-ReleaseNotes.ps1'

$sample = @'
# Changelog

## [Unreleased]

Future work

## [1.2.30] - 2026-06-01

Similar version

## [1.2.3] - 2026-05-01

First paragraph.

### Fixed

- Preserve **Markdown** and `code`.

## [1.2.2]

Last entry
'@

foreach ($newline in "`n", "`r`n") {
  $text = $sample.Replace("`r`n", "`n").Replace("`n", $newline)
  $expected = 'First paragraph.', '', '### Fixed', '', '- Preserve **Markdown** and `code`.' -join $newline
  $actual = & $extract -Tag v1.2.3 -Changelog $text
  if ($actual -cne $expected) { throw "Unexpected release body: $actual" }
  if ((& $extract -Tag v1.2.2 -Changelog $text) -cne 'Last entry') {
    throw 'The last entry must extend to the end of the file.'
  }
}

function Assert-Rejected([string]$Tag, [string]$Text, [string]$Reason) {
  try {
    & $extract -Tag $Tag -Changelog $Text
  } catch {
    if ($_.Exception.Message -notlike "*$Reason*") { throw }
    return
  }
  throw "Expected rejection for $Tag ($Reason)"
}

Assert-Rejected 'v1.2' $sample 'version tag'
Assert-Rejected 'v1.2.4' $sample 'exactly one'
Assert-Rejected 'v1.2.3' "$sample`n## [1.2.3]`nDuplicate" 'exactly one'
Assert-Rejected 'v1.2.3' "## [1.2.3]`n`n## [1.2.2]`nOlder" 'empty'
Write-Output 'Release note checks passed.'
