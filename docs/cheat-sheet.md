# ArgParser-FP cheat sheet

[Quick start](../README.md) · [User guide](ArgParser.md) · [Full interface](../src/ArgParser.pas)

## One parse, three outcomes

```pascal
Parser.Init;  // Includes -h and --help
Parser.AddString('f', 'file', 'Input file', '', True);
Parser.ParseCommandLine;

if Parser.HasError then
begin
  WriteLn(StdErr, Parser.Error);
  WriteLn(StdErr, Parser.FormatUsage);
  ExitCode := 2;
end
else if Parser.GetBoolean('help') then
  Parser.ShowHelp
else
  WriteLn(Parser.GetString('file'));
```

Declare `Parser: TArgParser` and add `ArgParser` to `uses`. Add `Types` for `TStringDynArray`. Call `Init` once per set of definitions. Parse again to replace the previous results.

## Declare and read

| Register after `Init` | Example input | Read after parsing |
| --- | --- | --- |
| `AddString('f', 'file', 'Input', '', True)` | `-f draft.md` | `GetString('file')` |
| `AddInteger('c', 'count', 'Copies', 5)` | `--count=2` | `GetInteger('count')` |
| `AddFloat(#0, 'scale', 'Scale', 1.0)` | `--scale 0.75` | `GetFloat('scale')` |
| `AddBoolean('v', 'verbose', 'Log')` | `-v` | `GetBoolean('verbose')` |
| `AddArray('t', 'tags', 'Labels')` | `--tags=a,b` | `GetArray('tags')` |
| `AddPositional('name', atString, 'Name')` | `Ada` | `GetString('name')` |
| `AddPositional('files', atArray, 'Files', '', True, -1)` | `a.pas b.pas` | `GetArray('files')` |

`#0` omits the short switch. The last boolean argument to a typed option marks it required. For `AddBoolean`, the fourth argument sets the default and the fifth marks it required. For `AddArray`, the fourth argument can be a required flag or a default array such as `['draft']` followed by an optional required flag.

## Pick the input and error policy

| Call | Unknown tokens before `--` |
| --- | --- |
| `Parser.ParseCommandLine` | Error |
| `Parser.ParseArgs(['-v', '--count=2'])` | Error |
| `Parser.ParseCommandLineKnown(Rest)` | Saved in `Rest` |
| `Parser.ParseKnownArgs(['-v', '--other'], Rest)` | Saved in `Rest` |

After `--`, every method preserves the remaining arguments in `Parser.Leftovers`. Known methods also append them to `Rest: TStringDynArray`. Invalid values for registered options always produce an error.

## Keep repeated values

```pascal
Parser.AddString('I', 'include', 'Include directory');
Parser.SetAllowMultiple('include', True);
Parser.ParseArgs(['-I', 'src', '-I', 'vendor']);
```

| Call | Result |
| --- | --- |
| `GetString('include')` | `'vendor'` |
| `GetAllString('include')` | `['src', 'vendor']` |

Use `GetAllInteger`, `GetAllFloat`, `GetAllBoolean` or `GetAllArray` for the other types. Defaults never appear in `GetAll*`. Without `SetAllowMultiple` only the latest occurrence is retained.

## Avoid ambiguous input

| To express… | Use |
| --- | --- |
| An explicit false flag | `--no-verbose` or `--verbose=false` |
| A short text value | `-f=ab` or `-f ab`. By default `-fab` splits into three switches |
| A value beginning with a dash | `--file=-draft.md` |
| Standard input or a negative number | `-f -` or `-c -2` |
| Several files | A final greedy `atArray` positional. Commas also split entries |
| A path containing a comma | A string option, repeated as needed |
| A literal `--help` for another program | `-- --help` |

## Control the output

| Purpose | Call |
| --- | --- |
| Set the synopsis | `Parser.SetUsage('pack [options] <files>...')` |
| Return text without a final newline | `Parser.FormatUsage` or `Parser.FormatHelp` |
| Print to standard output | `Parser.ShowUsage` or `Parser.ShowHelp` |
| Print a diagnostic to standard error | `WriteLn(StdErr, Parser.Error)` |

[Callback example](ArgParser.md#use-callbacks) · [Parsing diagram](ArgParser.md#choose-a-parsing-method) · [Command-line examples](../README.md#pick-an-example)
