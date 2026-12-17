# ArgParser-FP

[![Build and test](https://github.com/ikelaiah/argparser-fp/actions/workflows/build.yml/badge.svg?branch=main)](https://github.com/ikelaiah/argparser-fp/actions/workflows/build.yml)
[![Windows](https://img.shields.io/badge/Windows-0067B8.svg)](.github/workflows/build.yml)
[![Linux](https://img.shields.io/badge/Linux-FCC624.svg)](.github/workflows/build.yml)
[![macOS](https://img.shields.io/badge/macOS-333333.svg)](.github/workflows/build.yml)
[![Latest release](https://img.shields.io/github/v/release/ikelaiah/argparser-fp?label=Version&color=blueviolet)](https://github.com/ikelaiah/argparser-fp/releases/latest)
[![Part of FP Toolkit](https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg)](https://ikelaiah.github.io/fp-toolkit/)

Define a command line in Free Pascal. Read typed values, generate aligned help, and pass arguments through to another program. The library consists of two Pascal units and uses the standard runtime.

**Built and tested on Windows, Linux and macOS.** On each platform, [GitHub Actions](https://github.com/ikelaiah/argparser-fp/actions/workflows/build.yml) builds the library, runs the unit tests and checks the output of the examples and sample programs in the documentation.

[User guide](docs/ArgParser.md) · [Cheat sheet](docs/cheat-sheet.md) · [Examples](examples/) · [Changes](CHANGELOG.md) · [MIT license](LICENSE.md)

## Try it with a file name

From the repository root, compile [MyApp](examples/MyApp/MyApp.pas) with Free Pascal 3.2.2 or later. The example prints the parsed values, so you can use any file name.

**Windows (PowerShell)**

```powershell
fpc -Fusrc -FE. examples/MyApp/MyApp.pas
.\MyApp.exe -f draft.md --tags=notes,review -v
```

**Linux and macOS**

```sh
fpc -Fusrc -FE. examples/MyApp/MyApp.pas
./MyApp -f draft.md --tags=notes,review -v
```

```text
File: draft.md
Count: 5
Tags: notes, review
Verbose mode enabled.
```

Where did the 5 come from? `AddInteger('c', 'count', 'Number of copies', 5)` sets the default. Run the same command with `-c 2` to override it, or use `--help` to see the choices.

```text
Usage: MyApp --file <text> [options]

Options:
  -h, --help             Show this help message
  -f, --file <text>      Input file (required)
  -c, --count <int>      Number of copies (default: 5)
  -t, --tags <item,...>  Comma-separated labels
  -v, --verbose          Show extra details
```

## Add it to your program

Point FPC at `src` with `-Fusrc`, or copy [ArgParser.pas](src/ArgParser.pas) and [ArgTokenizer.pas](src/ArgTokenizer.pas) next to your program. In Lazarus you can also open the [package](packages/lazarus/argparser_fp.lpk) and add it to your project dependencies.

This is the complete [SimpleTool](examples/SimpleTool/SimpleTool.pas) example. `Init` supplies `-h` and `--help`. Your program chooses when to print help or return an error.

```pascal
program SimpleTool;

{$mode objfpc}{$H+}{$J-}

uses
  ArgParser;

var
  Parser: TArgParser;
begin
  Parser.Init;
  Parser.SetUsage('SimpleTool --input <text> [options]');
  Parser.AddString('i', 'input', 'Path to the input file', '', True);
  Parser.AddBoolean('v', 'verbose', 'Show extra details');

  Parser.ParseCommandLine;
  if Parser.HasError then
  begin
    WriteLn(StdErr, 'Error: ', Parser.Error);
    WriteLn(StdErr, Parser.FormatUsage);
    WriteLn(StdErr, 'Try --help for details.');
    ExitCode := 2;
    Exit;
  end;
  if Parser.GetBoolean('help') then
  begin
    Parser.ShowHelp;
    Exit;
  end;

  WriteLn('Input: ', Parser.GetString('input'));
  if Parser.GetBoolean('verbose') then WriteLn('Verbose mode enabled.');
end.
```

Save it as `SimpleTool.pas` in the repository root and run `fpc -Fusrc SimpleTool.pas`. Try `--input "field notes.txt" -v`, then `--help`, then omit the input to see the diagnostic. The examples return 0 for success or help and 2 for invalid arguments.

## Follow an argument through the parser

```text
ComplexExample  -I src -I vendor  -n 3  main.pas util.pas  --  -O2
                └───────┬──────┘  └─┬┘  └───────┬───────┘      └┬┘
                        │           │           │               │
                  repeated text  integer positional list    forwarded
```

| Read it with | Result |
| --- | --- |
| `GetAllString('include')` | `['src', 'vendor']` |
| `GetInteger('count')` | `3` |
| `GetArray('files')` | `['main.pas', 'util.pas']` |
| `Leftovers` | `['-O2']` |

The first `--` ends parsing. Everything after it keeps its original spelling and order.

## Pick an example

| If you want to… | Start with |
| --- | --- |
| Require an input and handle errors | [SimpleTool](examples/SimpleTool/SimpleTool.pas) |
| Accept a list, a flag and an integer with a default | [MyApp](examples/MyApp/MyApp.pas) |
| Read several file names and forward arguments | [PositionalExample](examples/PositionalExample/PositionalExample.pas) |
| Combine repeated paths, a floating-point threshold and files | [ComplexExample](examples/ComplexExample/ComplexExample.pas) |
| Parse an array in a test or a wrapper | [Choose a parsing method](docs/ArgParser.md#choose-a-parsing-method) |

## Develop and test

[ArgTokenizer](src/ArgTokenizer.pas) recognizes the shape of each argument. [ArgParser](src/ArgParser.pas) matches definitions, converts values, checks required arguments and formats output. See the [maintainer notes](CONTRIBUTING.md) for the test layout and build checks.

With FPCUnit installed, run these commands from the repository root. In PowerShell use `.\TestRunner.exe` for the second command.

```sh
fpc -B -Fusrc -FE. tests/TestRunner.lpr
./TestRunner -a --format=plain
```

## Publish a release

Maintainers only need to enter a version number. To supply release notes, first add them under `## [Unreleased]` in the [changelog](CHANGELOG.md). If that section is empty or missing, the workflow lists non-merge commit subjects since the previous release.

1. Open [Publish a release](https://github.com/ikelaiah/argparser-fp/actions/workflows/release.yml) and select **Run workflow**.
2. Keep `main` selected and enter a new stable version, such as `1.2.3` or `v1.2.3`.
3. Select **Run workflow** to start the release.

The workflow updates the Lazarus package version and changelog, then pushes the commit and annotated tag together. GitHub publishes the release only after Windows, Linux and macOS pass CI on that commit. The version badge above updates automatically.

See the [maintainer notes](CONTRIBUTING.md#publish-a-release) for version requirements and retry instructions.

## Acknowledgments

Thanks to the [Free Pascal](https://www.freepascal.org/) and [Lazarus](https://www.lazarus-ide.org/) teams and the people who share their work on the [Free Pascal forum](https://forum.lazarus.freepascal.org/), [Discord](https://discord.com/channels/570025060312547359/570091337173696513), [Tweaking4All](https://www.tweaking4all.com/forum/delphi-lazarus-free-pascal/), [Laz Planet](https://lazplanet.gitlab.io/) and [Delphi Basics](https://delphibasics.co.uk/).
