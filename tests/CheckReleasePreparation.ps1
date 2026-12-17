# Exercise the release script in a disposable repository with no remote.
#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
$prepare = Join-Path $PSScriptRoot '../.github/scripts/Prepare-Release.ps1'
$extract = Join-Path $PSScriptRoot '../.github/scripts/Get-ReleaseNotes.ps1'
$package = 'packages/lazarus/argparser_fp.lpk'
$fixture = Join-Path ([IO.Path]::GetTempPath()) ("argparser-release-" + [guid]::NewGuid())

function Assert-Rejected([string]$Version, [string]$Reason) {
  $before = Get-Content CHANGELOG.md -Raw
  $xml = Get-Content $package -Raw
  try {
    & $prepare -Version $Version
  } catch {
    if ($_.Exception.Message -notlike "*$Reason*") { throw }
    if ((Get-Content CHANGELOG.md -Raw) -cne $before -or (Get-Content $package -Raw) -cne $xml) {
      throw 'Rejected input modified the release files.'
    }
    return
  }
  throw "Expected rejection of $Version ($Reason)"
}

New-Item -ItemType Directory -Path $fixture | Out-Null
Push-Location $fixture
try {
  git init --quiet --initial-branch=main
  git config core.autocrlf false
  git config user.name 'Release test'
  git config user.email 'test@example.invalid'
  New-Item -ItemType Directory -Path packages/lazarus | Out-Null
  @'
<CONFIG>
  <Package Version="5">
    <CompilerOptions>
      <Version Value="11"/>
    </CompilerOptions>
    <Version Minor="9" Release="3"/>
  </Package>
</CONFIG>
'@ | Set-Content $package
  $old = "## [0.9.3] - 2026-01-01`n`nOld notes"
  $notes = "### Added`n`n- Keep **curated** notes."
  "# Changelog`n`n## [Unreleased]`n`n$notes`n`n$old" | Set-Content CHANGELOG.md
  git add -- CHANGELOG.md $package
  git commit --quiet -m 'Previous release'
  git tag v0.9.3
  git commit --quiet --allow-empty -m 'Improve help output'
  git tag v2.0.0

  foreach ($bad in '1.2', 'v01.2.3', '1.0.0-rc.1', '1.0.0; echo bad') {
    Assert-Rejected $bad 'version'
  }
  Assert-Rejected '0.9.3' 'newer'
  Assert-Rejected '0.9.2' 'newer'
  Assert-Rejected '2.0.0' 'tag'
  $tag = & $prepare -Version '0.10.0'
  $text = Get-Content CHANGELOG.md -Raw
  if ($tag -cne 'v0.10.0' -or (& $extract -Tag $tag -Changelog $text) -cne $notes) {
    throw 'Did not promote the exact Unreleased entry.'
  }
  if (!$text.Contains($old) -or $text -notmatch '## \[0\.10\.0\] - \d{4}-\d{2}-\d{2}') {
    throw 'Missing release date or previous notes.'
  }
  $xml = [xml](Get-Content $package -Raw)
  $node = $xml.SelectSingleNode('/CONFIG/Package/Version')
  if ($node.Minor -ne '10' -or [int]$node.Release -ne 0 -or
      $xml.CONFIG.Package.CompilerOptions.Version.Value -ne '11') { throw 'Incorrect minor bump.' }

  git restore -- $package
  Assert-Rejected '0.10.0' 'already contains'
  "# Changelog`r`n`r`n## [Unreleased]`r`n`r`n$old" | Set-Content CHANGELOG.md
  $tag = & $prepare -Version '0.9.4'
  $text = Get-Content CHANGELOG.md -Raw
  $node = ([xml](Get-Content $package -Raw)).SelectSingleNode('/CONFIG/Package/Version')
  if ($node.Release -ne '4' -or $text.Contains('[Unreleased]') -or
      (& $extract -Tag $tag -Changelog $text) -cne '- Improve help output') {
    throw 'Expected a patch bump and generated notes for an empty Unreleased section.'
  }

  git restore -- $package
  "# Changelog`n`n$old" | Set-Content CHANGELOG.md
  $tag = & $prepare -Version 'v1.0.0'
  $text = Get-Content CHANGELOG.md -Raw
  $xml = [xml](Get-Content $package -Raw)
  $node = $xml.SelectSingleNode('/CONFIG/Package/Version')
  if ($tag -cne 'v1.0.0' -or $node.Major -ne '1' -or
      [int]$node.Minor -ne 0) { throw 'Incorrect major bump.' }
  if ((& $extract -Tag $tag -Changelog $text) -cne '- Improve help output') {
    throw 'Expected a list of commit subjects since the previous tag.'
  }
  Write-Output 'Release preparation checks passed.'
} finally {
  Pop-Location
  if ((Resolve-Path -LiteralPath $fixture).Path -eq [IO.Path]::GetFullPath($fixture)) {
    Remove-Item -LiteralPath $fixture -Recurse -Force
  }
}
