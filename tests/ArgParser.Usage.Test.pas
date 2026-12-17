unit ArgParser.Usage.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, Types, fpcunit, testregistry, ArgParser, ArgTokenizer;

type
  TTestParserUsage = class(TTestCase)
  private
    Parser: TArgParser;
  protected
    procedure SetUp; override;
  published
    procedure TestStrictParsingAndReuse;
    procedure TestHelpLayout;
    procedure TestLongOptionAndWrappedText;
    procedure TestHelpPreservesState;
    procedure TestIndependentShortFlags;
    procedure TestExplicitOptionBeatsNegation;
    procedure TestDiagnosticNamesTheType;
    procedure TestArrayResultsAreSnapshots;
    procedure TestCopiedParserOwnsItsSettings;
    procedure TestInvalidDefinitions;
    procedure TestIntegerRange;
    procedure TestRepeatedTypes;
    procedure TestNegationAndRequiredFlags;
    procedure TestMissingAndEmptyValues;
    procedure TestForwardedArgumentsAreSnapshots;
  end;

implementation

procedure TTestParserUsage.SetUp;
begin
  Parser.Init;
end;

procedure TTestParserUsage.TestStrictParsingAndReuse;
var
  Rest: TStringDynArray;
begin
  Parser.AddInteger('c', 'count', 'Copies', 5);
  Parser.ParseKnownArgs(['--unknown'], Rest);
  CheckEquals(1, Length(Rest));
  Parser.ParseArgs(['--unknown']);
  CheckTrue(Parser.HasError);
  CheckEquals(0, Length(Parser.Leftovers));
  Parser.ParseArgs(['-c42', '--', '--count', '--', '-abc']);
  CheckFalse(Parser.HasError, Parser.Error);
  CheckEquals(42, Parser.GetInteger('count'));
  CheckEquals(3, Length(Parser.Leftovers));
  CheckEquals('-abc', Parser.Leftovers[2]);
  Parser.ParseArgs([]);
  CheckEquals(0, Length(Parser.Leftovers));
  CheckEquals(5, Parser.GetInteger('count'));
  Parser.ParseArgs(['stray']);
  CheckTrue(Parser.HasError);
  Parser.Init;
  CheckFalse(Parser.HasError);
  CheckEquals(1, Parser.OptionCount);
end;

procedure TTestParserUsage.TestHelpLayout;
begin
  Parser.SetUsage('pack [options] <files>...');
  Parser.AddInteger('c', 'count', 'Copies', 5);
  Parser.AddString(#0, 'tag', 'Label');
  Parser.SetAllowMultiple('tag', True);
  Parser.AddPositional('files', atArray, 'Input files', '', True, -1);
  CheckEquals(
    'Usage: pack [options] <files>...' + LineEnding + LineEnding +
    'Options:' + LineEnding +
    '  -h, --help         Show this help message' + LineEnding +
    '  -c, --count <int>  Copies (default: 5)' + LineEnding +
    '      --tag <text>   Label (repeatable)' + LineEnding + LineEnding +
    'Arguments:' + LineEnding +
    '  <files>...  Input files (required)', Parser.FormatHelp);
end;

procedure TTestParserUsage.TestLongOptionAndWrappedText;
var
  Help, Line: string;
  Lines: TStringList;
begin
  Parser.AddInteger('c', 'count', 'Copies');
  Parser.AddString(#0, 'a-very-long-option-for-testing', 'First line' + LineEnding +
    'Second line with many words that will need to wrap on a standard terminal.');
  Help := Parser.FormatHelp;
  CheckTrue(Pos('--a-very-long-option-for-testing <text>' + LineEnding, Help) > 0);
  CheckTrue(Pos('First line' + LineEnding, Help) > 0);
  CheckTrue(Pos('Second line with many words', Help) > 0);
  CheckTrue(Pos('terminal.', Help) > 0);
  Lines := TStringList.Create;
  try
    Lines.Text := Help;
    for Line in Lines do
    begin
      CheckTrue(Length(Line) <= 80, Line);
      CheckEquals(TrimRight(Line), Line);
    end;
  finally
    Lines.Free;
  end;
end;

procedure TTestParserUsage.TestHelpPreservesState;
var
  Usage: string;
begin
  Parser.AddString('f', 'file', 'Source', '', True);
  Parser.ParseArgs([]);
  Usage := Parser.FormatUsage;
  CheckTrue(Pos(ExtractFileName(ParamStr(0)), Usage) > 0);
  CheckTrue(Pos(Usage, Parser.FormatHelp) = 1);
  CheckTrue(Parser.HasError);
  CheckTrue(Pos('--file', Parser.Error) > 0);
  Parser.ParseArgs(['-f', 'source.txt']);
  CheckFalse(Parser.HasError);
  CheckEquals('source.txt', Parser.GetString('file'));
end;

procedure TTestParserUsage.TestIndependentShortFlags;
begin
  Parser.AddString('f', 'file', 'Source');
  Parser.SplitCombinedShorts := False;
  Parser.ParseArgs(['-fab']);
  CheckFalse(Parser.HasError, Parser.Error);
  CheckEquals('ab', Parser.GetString('file'));
  CheckTrue(ArgTokenizer.SplitCombinedShorts);
end;

procedure TTestParserUsage.TestExplicitOptionBeatsNegation;
begin
  Parser.AddBoolean('v', 'verbose', 'Log');
  Parser.AddString(#0, 'no-verbose', 'Explicit option');
  Parser.ParseArgs(['-v', '--no-verbose=log']);
  CheckFalse(Parser.HasError, Parser.Error);
  CheckTrue(Parser.GetBoolean('verbose'));
  CheckEquals('log', Parser.GetString('no-verbose'));
end;

procedure TTestParserUsage.TestDiagnosticNamesTheType;
begin
  Parser.AddInteger('c', 'count', 'Copies');
  Parser.ParseArgs(['--count=oops']);
  CheckTrue(Parser.HasError);
  CheckEquals('Invalid value for --count. Expected an integer.', Parser.Error);
end;

procedure TTestParserUsage.TestArrayResultsAreSnapshots;
var
  Items: TStringDynArray;
  Groups: TStringDynArrayArray;
begin
  Parser.AddArray('t', 'tags', 'Labels', ['default']);
  Parser.ParseArgs([]);
  Items := Parser.GetArray('tags');
  Items[0] := 'changed';
  CheckEquals('default', Parser.GetArray('tags')[0]);
  Parser.ParseArgs(['--tags=a,b']);
  Groups := Parser.GetAllArray('tags');
  Groups[0][0] := 'changed';
  CheckEquals('a', Parser.GetArray('tags')[0]);
end;

procedure TTestParserUsage.TestCopiedParserOwnsItsSettings;
var
  Other: TArgParser;
begin
  Parser.AddString('t', 'tag', 'Label');
  Parser.ParseArgs(['-t', 'original']);
  Other := Parser;
  Other.AddBoolean('h', 'help', 'Custom help');
  Other.SetAllowMultiple('tag', True);
  Other.ParseArgs(['-t', 'a', '-t', 'b']);
  CheckEquals(2, Other.OptionCount);
  CheckEquals(2, Length(Other.GetAllString('tag')));
  CheckEquals('original', Parser.GetString('tag'));
  CheckEquals(0, Pos('Custom help', Parser.FormatHelp));
  CheckEquals(0, Pos('repeatable', Parser.FormatHelp));
end;

procedure TTestParserUsage.TestInvalidDefinitions;
begin
  Parser.AddBoolean('v', 'verbose', 'Log');
  try
    Parser.AddInteger('V', 'version', 'Version');
    Fail('Duplicate short option accepted');
  except
    on E: EArgumentException do CheckTrue(Pos('-V', E.Message) > 0);
  end;
  try
    Parser.AddPositional('Verbose', atString, 'Name');
    Fail('Duplicate long name accepted');
  except
    on E: EArgumentException do CheckTrue(Pos('Verbose', E.Message) > 0);
  end;
  try
    Parser.AddPositional('limit', atInteger, 'Limit', 'oops');
    Fail('Invalid default accepted');
  except
    on E: EArgumentException do CheckTrue(Pos('limit', E.Message) > 0);
  end;
  CheckEquals(2, Parser.OptionCount);
end;

procedure TTestParserUsage.TestIntegerRange;
begin
  Parser.AddInteger('c', 'count', 'Count');
  Parser.ParseArgs(['-c', '-2147483648']);
  CheckFalse(Parser.HasError, Parser.Error);
  CheckEquals(Low(Integer), Parser.GetInteger('count'));
  Parser.ParseArgs(['--count=2147483648']);
  CheckTrue(Parser.HasError, 'Positive overflow');
  Parser.ParseArgs(['--count=-2147483649']);
  CheckTrue(Parser.HasError, 'Negative overflow');
end;

procedure TTestParserUsage.TestRepeatedTypes;
var
  Groups: TStringDynArrayArray;
begin
  Parser.AddArray('t', 'tags', 'Labels');
  Parser.AddBoolean('v', 'verbose', 'Log');
  Parser.AddFloat('r', 'ratio', 'Ratio');
  Parser.AddInteger('c', 'count', 'Count');
  Parser.SetAllowMultiple('tags', True);
  Parser.SetAllowMultiple('verbose', True);
  Parser.SetAllowMultiple('ratio', True);
  Parser.SetAllowMultiple('count', True);
  Parser.ParseArgs(['--tags=a, , b', '-v', '-c1', '-r', '-3', '--no-verbose',
    '--tags=c,d', '-c2', '-r', '4']);
  CheckFalse(Parser.HasError, Parser.Error);
  Groups := Parser.GetAllArray('tags');
  CheckEquals(2, Length(Groups));
  CheckEquals(2, Length(Groups[0]));
  CheckEquals('b', Groups[0][1]);
  CheckEquals('c', Groups[1][0]);
  CheckTrue(Parser.GetAllBoolean('verbose')[0]);
  CheckFalse(Parser.GetAllBoolean('verbose')[1]);
  CheckEquals(-3.0, Parser.GetAllFloat('ratio')[0]);
  CheckEquals(2, Parser.GetAllInteger('count')[1]);
end;

procedure TTestParserUsage.TestNegationAndRequiredFlags;
begin
  Parser.AddBoolean('v', 'verbose', 'Log', True, True);
  Parser.ParseArgs(['--help=false']);
  CheckTrue(Parser.HasError);
  Parser.ParseArgs(['--NO-VERBOSE']);
  CheckFalse(Parser.HasError, Parser.Error);
  CheckFalse(Parser.GetBoolean('verbose'));
  Parser.ParseArgs(['--no-verbose=true']);
  CheckTrue(Parser.HasError);
  Parser.ParseArgs(['--verbose=maybe']);
  CheckTrue(Parser.HasError);
end;

procedure TTestParserUsage.TestMissingAndEmptyValues;
begin
  Parser.AddString('f', 'file', 'Source', '', True);
  Parser.AddString('o', 'output', 'Target', 'out.txt');
  Parser.ParseArgs(['--file=']);
  CheckTrue(Parser.HasError);
  Parser.ParseArgs(['--file', '']);
  CheckTrue(Parser.HasError);
  Parser.ParseArgs(['--file=-notes', '--output=']);
  CheckFalse(Parser.HasError, Parser.Error);
  CheckEquals('-notes', Parser.GetString('file'));
  CheckEquals('', Parser.GetString('output'));
end;

procedure TTestParserUsage.TestForwardedArgumentsAreSnapshots;
var
  Rest: TStringDynArray;
begin
  Parser.ParseKnownArgs(['--', '--help', '', '--'], Rest);
  CheckFalse(Parser.GetBoolean('help'));
  Rest[0] := 'edited';
  CheckEquals('--help', Parser.Leftovers[0]);
  CheckEquals('', Parser.Leftovers[1]);
  CheckEquals('--', Parser.Leftovers[2]);
end;

initialization
  RegisterTest(TTestParserUsage);
end.
