# Contributing to ArgParser-FP

Start with the [quick start](README.md) and the [code of conduct](CODE_OF_CONDUCT.md). For a bug report, include the smallest option definitions and argument list that reproduce it, the expected and actual results, your OS and the output of `fpc -iV`. Discuss major API changes in an issue before opening a pull request.

## Run the tests

The [build and test workflow](.github/workflows/build.yml) runs on Windows, Linux and macOS for pushes, pull requests and manual runs. Each job builds the library, runs FPCUnit with runtime checks, and verifies the examples and documentation.

Use Free Pascal 3.2.2 or later with FPCUnit. From the repository root, create a `lib` directory once. Git ignores files there. The following commands use PowerShell.

```powershell
New-Item -ItemType Directory -Force lib
fpc -B -gl -gh -Cr -Co -Fusrc -FUlib -FElib tests/TestRunner.lpr
.\lib\TestRunner.exe -a --format=plain
```

On Linux and macOS, use `mkdir -p lib` and `./lib/TestRunner -a --format=plain` with the same compiler command. The macOS job uses the [Free Pascal 3.2.2 installer](https://sourceforge.net/projects/freepascal/files/Mac%20OS%20X/3.2.2/) on an Intel runner. The compiler flags force a rebuild and enable line numbers, heap tracing, range checks and overflow checks. Check the failure count and the number of unfreed blocks.

For a focused run, replace `-a` with `--suite=TTestTokenizer`, `--suite=TTestParseArgs` or `--suite=TTestParserUsage`.

### Check the examples and manuals

With PowerShell 7.3 or later and FPC on your path, run the same integration checks as CI.

```powershell
pwsh -File tests/CheckExamples.ps1
```

The script compiles all four examples and the complete Pascal programs in the README and guide. It checks exit codes, standard output, standard error and selected transcripts. Build products go under `lib/example-checks`.

### Build in Lazarus

Open [TestRunner.lpi](tests/TestRunner.lpi) and pass `-a --format=plain` as run parameters. To check the package and release build from PowerShell, run the following commands.

```powershell
lazbuild --build-all packages/lazarus/argparser_fp.lpk
lazbuild --build-mode=Release tests/TestRunner.lpi
.\tests\TestRunner.exe -a --format=plain
```

## Publish a release

1. Open [Publish a release](https://github.com/ikelaiah/argparser-fp/actions/workflows/release.yml) in GitHub Actions.
2. Select **Run workflow** and keep **main** selected.
3. Enter a new stable version such as `1.2.3` or `v1.2.3` and select **Run workflow**. The version must be newer than the package version and have no existing tag or changelog entry.

The workflow updates the Lazarus package and [changelog](CHANGELOG.md), then pushes the commit to `main` and the annotated tag together. The repository must allow GitHub Actions to push both. Windows, Linux and macOS test that exact commit. Once all three pass, the workflow publishes the GitHub release and the README badge tracks the new version automatically.

**Release notes.** To write your own, add a `## [Unreleased]` section above the latest version before running the workflow. Use `###` for subsections. The workflow replaces the heading with the version and Sydney date. If the section is empty or absent, it lists non-merge commit subjects since the current version tag. The release body omits the version heading.

**Retries.** If CI or publication fails after the push, the commit and tag remain. For a transient error, select **Re-run failed jobs** on the original run. Existing releases are left unchanged.

Pushing a stable `vMAJOR.MINOR.PATCH` tag yourself still runs CI and publishes from the matching dated changelog entry. Preview that body with `pwsh -File .github/scripts/Get-ReleaseNotes.ps1 -Tag v1.2.3`. To test release preparation locally in a disposable repository, run `pwsh -File tests/CheckReleasePreparation.ps1`.

## Where to make a change

| Concern | Implementation | Tests |
| --- | --- | --- |
| Token shape, short groups and attached values | [ArgTokenizer.pas](src/ArgTokenizer.pas) | [ArgTokenizer.Test.pas](tests/ArgTokenizer.Test.pas) |
| Registration, type conversion, default values and callbacks | [ArgParser.pas](src/ArgParser.pas) | [ArgParser.Test.pas](tests/ArgParser.Test.pas) |
| Reusing a parser, diagnostics and formatting | [ArgParser.pas](src/ArgParser.pas) | [ArgParser.Usage.Test.pas](tests/ArgParser.Usage.Test.pas) |

The parser separates the tail after `--` **before** tokenizing. This keeps forwarded arguments such as `-abc` intact. The tokenizer classifies words without knowing the registered options. The parser decides whether a word supplies a value or fills a positional.

Each definition has a list of explicit values. Keeping defaults separate means `GetAll*`, callbacks and required checks all agree on which arguments the caller supplied. The definitions live in a managed array. When changing an existing entry, detach shared storage first so other copies of the record keep their settings.

## Prepare a change

1. Fork the repository and create a branch. For a fix, start with a failing test that calls a public parser method.
2. Keep the library usable with the two source units and the standard runtime. Follow [EditorConfig](.editorconfig), use two spaces, PascalCase and the existing `T` and `F` prefixes. Explain decisions that a reader cannot infer from the code.
3. Use `HasError` and `Error` for invalid input. Reserve exceptions for invalid definitions. Parsing must leave output and exit status to the calling program.
4. Update the [guide](docs/ArgParser.md), [cheat sheet](docs/cheat-sheet.md) and [changelog](CHANGELOG.md) when behavior changes. Include migration instructions for existing callers.
5. Run the relevant tests and `git diff --check`. Include the commands, platforms and results in your pull request. For changes to help or diagnostics, show the output a user will see.

Contributions are covered by the [MIT license](LICENSE.md).
