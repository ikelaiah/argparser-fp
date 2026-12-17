# ArgParser-FP user guide

[Quick start](../README.md) · [Cheat sheet](cheat-sheet.md) · [Example programs](../examples/) · [Public interface](../src/ArgParser.pas)

A **switch** names an option, as in `--file`. A **value** supplies its content, as in `draft.md`. A **flag** is a boolean switch like `-v`. A **positional argument** gets its meaning from its place in the command.

- [Build your first command](#build-your-first-command)
- [Choose a parsing method](#choose-a-parsing-method)
- [Define values and defaults](#define-values-and-defaults)
- [Read lists and repeated options](#read-lists-and-repeated-options)
- [Accept file names and forward arguments](#accept-file-names-and-forward-arguments)
- [Design help and errors](#design-help-and-errors)
- [Use callbacks](#use-callbacks)
- [Understand short switches](#understand-short-switches)

## Build your first command

Use FPC 3.2.2 or later. Add the repository's `src` directory to the unit search path, or copy **both** `ArgParser.pas` and `ArgTokenizer.pas` beside your program. Add `ArgParser` to `uses`. Include `Types` if you declare a `TStringDynArray` variable.

Save this as `Greet.pas` in the repository root.

```pascal
program Greet;

{$mode objfpc}{$H+}{$J-}

uses
  ArgParser;

var
  Parser: TArgParser;
  I: Integer;
begin
  Parser.Init;
  Parser.SetUsage('Greet [options] <name>');
  Parser.AddInteger('c', 'count', 'Number of greetings', 1);
  Parser.AddPositional('name', atString, 'Person to greet', '', True);
  Parser.ParseCommandLine;

  if Parser.HasError then
  begin
    WriteLn(StdErr, 'Error: ', Parser.Error);
    WriteLn(StdErr, Parser.FormatUsage);
    ExitCode := 2;
    Exit;
  end;
  if Parser.GetBoolean('help') then
  begin
    Parser.ShowHelp;
    Exit;
  end;

  for I := 1 to Parser.GetInteger('count') do
    WriteLn('Hello, ', Parser.GetString('name'), '!');
end.
```

Compile with `fpc -Fusrc Greet.pas`. Run `.\Greet.exe -c 2 "Ada Lovelace"` in PowerShell or `./Greet -c 2 "Ada Lovelace"` in a Linux shell.

```text
Hello, Ada Lovelace!
Hello, Ada Lovelace!
```

Try removing `-c 2`. You get one greeting. Remove the name too and the program reports a missing positional argument. Run `--help` on its own to see the generated instructions.

## Choose a parsing method

Each method replaces the last results, error and leftovers. The registered options stay in place. Call `Init` again only when you want a fresh set of definitions. The record releases its storage when it leaves scope. `Done` can release the definitions and values earlier.

| Input | Reject unknown arguments | Collect unknown arguments |
| --- | --- | --- |
| Actual command line | `Parser.ParseCommandLine` | `Parser.ParseCommandLineKnown(Rest)` |
| `TStringDynArray` | `Parser.ParseArgs(Args)` | `Parser.ParseKnownArgs(Args, Rest)` |

For an array, omit the program name and pass one string per argument. Leave shell quotes out. A value containing spaces belongs in a single element.

```pascal
Parser.ParseArgs(['--count=2', 'Ada Lovelace']);
```

All four methods stop at the first standalone `--`. The separator itself disappears. The **known** methods also collect unrecognized tokens before it. A recognized option with a missing or invalid value still fails.

```mermaid
flowchart TD
    A["Command line or string array"] --> B{"First standalone --"}
    B -->|Before, or no separator| C["Tokenize switches and words"]
    B -->|After| D["Keep original arguments"]
    C --> E{"Matches a definition?"}
    E -->|Yes| F["Convert the value"]
    F -->|Valid| G["Run callbacks and store the value"]
    F -->|Invalid| H["Set Error and stop"]
    E -->|No, strict parsing| H
    E -->|No, known parsing| I["Collect unmatched tokens"]
    I --> J["Leftovers"]
    D --> J
```

After the last token, the parser checks required arguments unless the help flag is true. An earlier syntax or conversion error still takes precedence. Read `HasError` before using results because they can be incomplete after a failure.

### Test a wrapper without launching a process

```pascal
program Wrapper;

{$mode objfpc}{$H+}{$J-}

uses
  Types, ArgParser;

var
  Parser: TArgParser;
  Rest: TStringDynArray;
  Word: string;
begin
  Parser.Init;
  Parser.AddBoolean('v', 'verbose', 'Show details');
  Parser.ParseKnownArgs(['--color', '-v', '--', '-abc', '--help'], Rest);
  if Parser.HasError then
  begin
    WriteLn(StdErr, Parser.Error);
    ExitCode := 2;
    Exit;
  end;
  for Word in Rest do WriteLn(Word);
end.
```

```text
--color
-abc
--help
```

`Rest` and `Parser.Leftovers` contain the same values. Before the separator, the tokenizer can expand short groups and a registered positional can consume the word after an unknown switch. Put arguments that must reach another program unchanged **after** `--`.

## Define values and defaults

The typed helpers take a short character, a bare long name and help text. Use `#0` for a long-only option. The examples below are fragments to put between `Init` and the parse call.

```pascal
Parser.AddString('f', 'file', 'Input file', '', True);
Parser.AddInteger('c', 'count', 'Number of copies', 5);
Parser.AddFloat(#0, 'scale', 'Scale factor', 0.75);
Parser.AddBoolean('v', 'verbose', 'Show extra details');
Parser.AddArray('t', 'tags', 'Labels', ['draft']);
```

| Declaration | Getter | Value when omitted |
| --- | --- | --- |
| `AddString` | `GetString('file')` | Error because the option is required |
| `AddInteger` | `GetInteger('count')` | `5` |
| `AddFloat` | `GetFloat('scale')` | `0.75` |
| `AddBoolean` | `GetBoolean('verbose')` | `False` |
| `AddArray` | `GetArray('tags')` | `['draft']` |

- Names match without regard to case. Choose unique long names across options and positionals and unique short characters. `Init` reserves `h` and `help`. `OptionCount` includes help and positionals.
- A default applies when an option is absent. `--count 0` overrides 5. A bare `--count` is an error. A required option must occur even when it has a default. Required strings reject `--file=`.
- Retrieve values by bare long name and matching type. A missing definition or mismatched getter returns the type's empty value. If a result surprises you, check the spelling and getter first.
- Integer and floating-point conversion use the Free Pascal runtime. Float input follows the active decimal separator. Your application chooses limits such as a positive count.
- Duplicate names and invalid typed positional defaults raise `EArgumentException` during setup. Invalid command lines use `HasError` and `Error`.

### Flags and explicit values

| Input | Effect |
| --- | --- |
| `-v` or `--verbose` | Set the flag to true |
| `--no-verbose` | Set it to false, including when it defaults to true |
| `--verbose=false` or `-v=false` | Set it to false explicitly |
| `--verbose false` | Set it to true and leave `false` as a separate word |

An explicitly registered `--no-verbose` switch wins over implicit negation. To supply a boolean value inline, use the positive name.

## Read lists and repeated options

Use an **array** when one argument contains several items. Commas split the value, surrounding spaces are trimmed, and blank entries disappear. The shell removes quotes before the parser sees the text.

```pascal
Parser.AddArray('t', 'tags', 'Labels');
Parser.ParseArgs(['--tags=pascal, tools,, docs']);
// GetArray('tags') returns ['pascal', 'tools', 'docs'].
```

Use a **repeated string** when each occurrence should stay intact, especially for paths containing commas.

```pascal
Parser.AddString('I', 'include', 'Include directory');
Parser.SetAllowMultiple('include', True);
Parser.ParseArgs(['-I', 'src', '-I', 'vendor, old']);
// GetString('include') returns 'vendor, old'.
// GetAllString('include') returns ['src', 'vendor, old'].
```

By default, a later occurrence replaces the previous one. Enable `SetAllowMultiple` after registering the option to retain every occurrence. `GetAll*` excludes defaults. For repeated arrays, `GetAllArray` keeps one inner array per occurrence.

```text
--tags=a,b --tags=c,d     with SetAllowMultiple('tags', True)
       │          │
       │          └──── GetArray('tags')     → ['c', 'd']
       └─────────────── GetAllArray('tags')  → [['a', 'b'], ['c', 'd']]
```

## Accept file names and forward arguments

`AddPositional(Name, ArgType, HelpText, Default, Required, NArgs)` assigns words in declaration order. A positional named `files` does not create a `--files` switch.

```pascal
Parser.AddPositional('files', atArray, 'Input files', '', True, -1);
Parser.ParseArgs(['a.pas', 'b.pas', '--', '-abc', '--help']);
```

[PositionalExample](../examples/PositionalExample/PositionalExample.pas) prints the two groups separately.

```text
Files (2):
  a.pas
  b.pas
Forwarded (2):
  -abc
  --help
```

The default `NArgs = 0` consumes one word. Positive counts also consume one word. For `atString` or `atArray`, `-1` collects consecutive words until the next switch, separator or end. Put this greedy positional last and keep its files together. It joins words with commas, so literal commas will split array entries. Use repeated string options for those paths.

A lone `-` and words starting with a dash and digit, such as `-12`, count as values. For a path that looks like a switch, prefer `--file=-draft.md` or a relative path such as `./-draft.md`.

## Design help and errors

`SetUsage` accepts a synopsis without a `Usage:` prefix. If you omit it, the parser uses the executable name, `[options]` and the positional names. These methods preserve the definitions, results and error.

| Purpose | Return a string | Write to standard output |
| --- | --- | --- |
| Synopsis | `FormatUsage` | `ShowUsage` |
| Synopsis and descriptions | `FormatHelp` | `ShowHelp` |

The formatters omit the final newline. Help shows numeric defaults and indicates how to disable flags that start enabled. For text or lists, mention a safe default in your description when useful. The formatter keeps these values private by default.

For example, [MyApp](../examples/MyApp/MyApp.pas) sends this to standard error for `--file draft.md --count=oops` and returns 2.

```text
Error: Invalid value for --count. Expected an integer.
Usage: MyApp --file <text> [options]
Try --help for details.
```

## Use callbacks

Use `Add` when you need a notification for each valid occurrence. Supply a standalone procedure in the first callback slot or an object method in the second. If both are present, the procedure runs first.

```pascal
program WatchCount;

{$mode objfpc}{$H+}{$J-}

uses
  ArgParser;

procedure OnCount(const Value: TArgValue);
begin
  WriteLn('Saw ', Value.Int);
end;

var
  Parser: TArgParser;
  Initial: TArgValue;
begin
  Parser.Init;
  Initial := Default(TArgValue);
  Initial.ArgType := atInteger;
  Initial.Int := 1;
  Parser.Add('c', 'count', atInteger, 'Copies', @OnCount, nil, False, Initial);
  Parser.ParseArgs(['-c', '2', '--count=4']);
end.
```

This prints `Saw 2` and then `Saw 4`. Callbacks run before storage and before required arguments have been checked. Keep the parser configuration unchanged during a callback. Wait until parsing succeeds before writing files or starting work.

## Understand short switches

The tokenizer sees the spelling of the input before the parser knows the option types. For an unambiguous value, use `-f value` or `-f=value`.

| Spelling | Interpretation |
| --- | --- |
| `--key=a=b` | One option with value `a=b` |
| `-c42` | Short option `-c` with integer text `42` |
| `-abc` | Three switches when splitting is enabled |
| `-fab` | Also three switches by default. Use `-f=ab` for a short file name |
| `-finput.txt` | `-f` followed by the word `input.txt` |
| `-a1b` | One unrecognized switch, preserved as a token |

Only groups of two or three ASCII letters split into flags. Set `Parser.SplitCombinedShorts := False` after `Init` to read `-fab` as `-f` followed by `ab`. New parsers take their initial setting from `ArgTokenizer.SplitCombinedShorts`.

For compatibility with split PowerShell arguments, a dot-prefixed word following an attached text value joins that value. For example, `-finput` followed by `.txt` yields `input.txt`. Use `-f input .txt` when the two words must stay separate.
