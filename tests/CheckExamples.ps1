#requires -Version 7.3
# Run from any directory. Build products stay in the ignored lib directory.
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $false
$build = 'lib/example-checks'
$extension = if ($IsWindows) { '.exe' } else { '' }

function Build-Example([string]$Source) {
  $log = & fpc -B -Cr -Co -Fusrc "-FU$build" "-FE$build" $Source
  if ($LASTEXITCODE -ne 0) { throw ($log -join "`n") }
}

function Test-Invocation {
  param(
    [string]$Name,
    [string[]]$Arguments,
    [int]$Status,
    [string]$Expected,
    [string]$Document
  )
  $stdout = & "./$build/$Name$extension" @Arguments 2> "$build/stderr.txt"
  $exit = $LASTEXITCODE
  $stderr = Get-Content "$build/stderr.txt"
  $lines = if ($Status -eq 0) { $stdout } else { $stderr }
  $actual = $lines -join "`n"
  $wrongStream = if ($Status -eq 0) { $stderr } else { $stdout }

  if ($exit -ne $Status -or $wrongStream -or $actual -cnotmatch $Expected) {
    throw "$Name $Arguments returned $exit. stdout=[$stdout] stderr=[$stderr]"
  }
  if ($Document) {
    $text = (Get-Content -Raw $Document).Replace("`r", '')
    if (-not $text.Contains($actual)) { throw "$Document differs from $Name output`n$actual" }
  }
}

Push-Location (Join-Path $PSScriptRoot '..')
try {
  New-Item -ItemType Directory -Path $build -Force | Out-Null
  $guide = 'docs/ArgParser.md'
  foreach ($name in 'SimpleTool', 'MyApp', 'PositionalExample', 'ComplexExample') {
    Build-Example "examples/$name/$name.pas"
    Test-Invocation $name @('--help') 0 '^Usage: .*\[options\]'
    Test-Invocation $name @() 2 'Missing required'
    Test-Invocation $name @('--bogus') 2 'Unknown option'
  }

  Test-Invocation SimpleTool @('--input', 'field notes.txt', '-v') 0 'Input: field notes.txt'
  Test-Invocation MyApp @('--help') 0 'Number of copies' README.md
  Test-Invocation MyApp @('-f', 'draft.md', '--tags=notes,review', '-v') 0 'Count: 5' README.md
  Test-Invocation MyApp @('-f', 'draft.md', '--count=oops') 2 'Expected an integer' $guide
  Test-Invocation MyApp @('-f', 'draft.md', '--count') 2 'Missing value'
  Test-Invocation MyApp @('-f', 'draft.md', '-c42') 0 'Count: 42'
  Test-Invocation PositionalExample @('a.pas', 'b.pas', '--', '-abc', '--help') 0 'Forwarded' $guide
  Test-Invocation ComplexExample @('-I', 'one', '-I', 'two', 'a.txt') 0 "  one`n  two"

  # Compile complete Pascal programs directly from the two manuals.
  $compiled = @()
  foreach ($file in 'README.md', $guide) {
    $text = Get-Content -Raw $file
    $blocks = [regex]::Matches($text, '(?s)```pascal\r?\n(program (\w+);.*?)\r?\n```')
    foreach ($block in $blocks) {
      $source = "$build/$($block.Groups[2].Value).pas"
      Set-Content -LiteralPath $source -Value $block.Groups[1].Value
      Build-Example $source
      $compiled += $block.Groups[2].Value
    }
  }
  foreach ($name in 'SimpleTool', 'Greet', 'Wrapper', 'WatchCount') {
    if ($name -cnotin $compiled) { throw "Missing Pascal program in the manuals: $name" }
  }
  Test-Invocation SimpleTool @('--input', 'draft.md') 0 '^Input: draft\.md$'
  Test-Invocation Greet @('-c', '2', 'Ada Lovelace') 0 'Hello' $guide
  Test-Invocation Wrapper @() 0 '--color' $guide
  Test-Invocation WatchCount @() 0 "^Saw 2`nSaw 4$"
  Write-Output 'Examples and documentation passed.'
} finally {
  Pop-Location
}
