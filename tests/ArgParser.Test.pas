unit ArgParser.Test;

{$mode objfpc}{$H+}{$J-}

interface

uses
  SysUtils, fpcunit, testregistry, ArgParser, Types;

type
  TTestParseArgs = class(TTestCase)
  private
    FParser: TArgParser;
    FCallbackValue: Integer;
    procedure CaptureCount(const Value: TArgValue);
  protected
    procedure SetUp; override;
  published
    procedure Test01_AddOptions;
    procedure Test02_ParseString;
    procedure Test03_ParseInteger;
    procedure Test04_ParseFloat;
    procedure Test05_ParseBoolean;
    procedure Test06_ParseArray;
    procedure Test07_RequiredOptions;
    procedure Test08_ErrorHandling;
    procedure Test09_HelpAndUsage;
    procedure Test10_Callbacks;
    procedure Test11_MixedOptions;
    procedure Test12_PositionalArg;
    procedure Test13_GreedyPositional;
    procedure Test14_DoubleDashSeparator;
    procedure Test15_BooleanNegation;
    procedure Test16_AllowMultipleAndGetAll;
    procedure Test17_ParseKnownLeftovers;
    procedure Test18_TrailingDoubleDash;
    procedure Test19_LeftoversProperty;
    procedure Test20_OptionDefaults;
    procedure Test21_PositionalDefaults;
    procedure Test22_ArrayDefault;
    procedure Test23_MissingValueAtEnd;
    procedure Test24_MissingValueBeforeOption;
    procedure Test25_DisableMultiple;
  end;

implementation

procedure TTestParseArgs.SetUp;
begin
  FParser.Init;
  FParser.SetUsage('testprogram [options]');
end;

procedure TTestParseArgs.CaptureCount(const Value: TArgValue);
begin
  FCallbackValue := Value.Int;
end;

procedure TTestParseArgs.Test01_AddOptions;
begin
  FParser.AddBoolean('v', 'verbose', 'Enable verbose mode');
  FParser.AddInteger('c', 'count', 'Set count value', 0, True);
  FParser.AddString('f', 'file', 'Input file', '');
  CheckEquals(4, FParser.OptionCount, 'Should have 4 options added (includes built-in help option)');
end;

procedure TTestParseArgs.Test02_ParseString;
begin
  FParser.AddString('f', 'file', 'Input file', '');
  FParser.ParseArgs(['--file', 'test.txt']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals('test.txt', FParser.GetString('file'), 'String value should be parsed correctly');
end;

procedure TTestParseArgs.Test03_ParseInteger;
begin
  FParser.AddInteger('c', 'count', 'Set count value', 0);
  FParser.ParseArgs(['--count', '42']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(42, FParser.GetInteger('count'), 'Integer value should be parsed correctly');
end;

procedure TTestParseArgs.Test04_ParseFloat;
begin
  FParser.AddFloat('p', 'precision', 'Set precision', 0.0);
  FParser.ParseArgs(['--precision', FloatToStr(3.14159)]);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(3.14159, FParser.GetFloat('precision'), 'Float value should be parsed correctly');
end;

procedure TTestParseArgs.Test05_ParseBoolean;
begin
  FParser.AddBoolean('v', 'verbose', 'Enable verbose mode');
  FParser.ParseArgs(['--verbose']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(True, FParser.GetBoolean('verbose'), 'Boolean value should be parsed correctly');
end;

procedure TTestParseArgs.Test06_ParseArray;
var Arr: TStringDynArray;
begin
  FParser.AddArray('l', 'list', 'List of items');
  FParser.ParseArgs(['--list', 'item1,item2,item3']);
  CheckFalse(FParser.HasError, FParser.Error);
  Arr := FParser.GetArray('list');
  CheckEquals(3, Length(Arr), 'Array should have 3 items');
  CheckEquals('item1', Arr[0], 'First item should be correct');
  CheckEquals('item2', Arr[1], 'Second item should be correct');
  CheckEquals('item3', Arr[2], 'Third item should be correct');
end;

procedure TTestParseArgs.Test07_RequiredOptions;
begin
  FParser.AddInteger('c', 'count', 'Set count value', 5, True);
  FParser.ParseArgs([]);
  CheckEquals(True, FParser.HasError, 'Missing required option should cause error');
  CheckTrue(Pos('count', FParser.Error) > 0, 'Error message should mention missing option');
end;

procedure TTestParseArgs.Test08_ErrorHandling;
begin
  FParser.AddInteger('c', 'count', 'Set count value', 0);
  FParser.ParseArgs(['--count', 'notanumber']);
  CheckEquals(True, FParser.HasError, 'Invalid value should cause error');
  CheckTrue(Pos('count', FParser.Error) > 0, 'Error message should mention invalid value');
end;

procedure TTestParseArgs.Test09_HelpAndUsage;
begin
  FParser.AddString('f', 'file', 'Input file', '', True);
  FParser.AddPositional('output', atString, 'Output file', '', True);
  FParser.ParseArgs(['--help']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckTrue(FParser.GetBoolean('help'));
  FParser.ParseArgs(['-h']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckTrue(FParser.GetBoolean('help'));
end;

procedure TTestParseArgs.Test10_Callbacks;
var
  Initial: TArgValue;
begin
  Initial := Default(TArgValue);
  Initial.ArgType := atInteger;
  FParser.Add('c', 'count', atInteger, 'Item count', nil, @CaptureCount, False, Initial);
  FParser.ParseArgs(['--count=42']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(42, FCallbackValue);
end;

procedure TTestParseArgs.Test11_MixedOptions;
begin
  FParser.AddBoolean('v', 'verbose', 'Enable verbose mode');
  FParser.AddInteger('c', 'count', 'Set count value', 0);
  FParser.AddString('f', 'file', 'Input file', '');
  FParser.ParseArgs(['-v', '--count', '10', '--file', 'test.txt']);
  CheckFalse(FParser.HasError, 'No error should occur');
  CheckTrue(FParser.GetBoolean('verbose'));
  CheckEquals(10, FParser.GetInteger('count'));
  CheckEquals('test.txt', FParser.GetString('file'));
end;

procedure TTestParseArgs.Test12_PositionalArg;
begin
  // Add a positional argument 'input'
  FParser.AddPositional('input', atString, 'Input file', '', True);
  FParser.ParseArgs(['file1.txt']);
  CheckFalse(FParser.HasError, 'No error should occur for positional');
  CheckEquals('file1.txt', FParser.GetString('input'), 'Positional value should be parsed');
end;

procedure TTestParseArgs.Test13_GreedyPositional;
var
  arr: TStringDynArray;
begin
  // Add a greedy positional that consumes the rest (NArgs = -1)
  FParser.AddPositional('paths', atArray, 'List of paths', '', True, -1);
  FParser.ParseArgs(['a', 'b', 'c']);
  CheckFalse(FParser.HasError, 'No error for greedy positional');
  arr := FParser.GetArray('paths');
  CheckEquals(3, Length(arr), 'Greedy positional should collect three items');
  CheckEquals('a', arr[0]);
  CheckEquals('b', arr[1]);
  CheckEquals('c', arr[2]);
end;

procedure TTestParseArgs.Test14_DoubleDashSeparator;
var
  Leftovers: TStringDynArray;
begin
  FParser.AddString('f', 'file', 'Input file');
  FParser.ParseKnownArgs(['--other', '--file', 'x.txt', '--', '--file=y.txt',
    '-abc', '--', 'two words'], Leftovers);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals('x.txt', FParser.GetString('file'));
  CheckEquals(5, Length(Leftovers));
  CheckEquals('--other', Leftovers[0]);
  CheckEquals('--file=y.txt', Leftovers[1]);
  CheckEquals('-abc', Leftovers[2]);
  CheckEquals('--', Leftovers[3]);
  CheckEquals('two words', Leftovers[4]);
end;

procedure TTestParseArgs.Test15_BooleanNegation;
begin
  FParser.AddBoolean('v', 'verbose', 'Enable verbose mode', True);
  FParser.ParseArgs(['--verbose', '--no-verbose']);
  CheckFalse(FParser.HasError);
  CheckEquals(False, FParser.GetBoolean('verbose'), 'Negated boolean should be False');
end;

procedure TTestParseArgs.Test16_AllowMultipleAndGetAll;
var
  sarr: TStringDynArray;
begin
  FParser.AddString('t', 'tag', 'Tag');
  FParser.SetAllowMultiple('tag', True);
  FParser.ParseArgs(['--tag', 'a', '-t', 'b', '--tag=c']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals('c', FParser.GetString('tag'));
  sarr := FParser.GetAllString('tag');
  CheckEquals(3, Length(sarr));
  CheckEquals('a', sarr[0]);
  CheckEquals('b', sarr[1]);
  CheckEquals('c', sarr[2]);
end;

procedure TTestParseArgs.Test17_ParseKnownLeftovers;
var
  leftovers: TStringDynArray;
begin
  FParser.AddString('x', 'xval', 'X value', '');
  FParser.ParseKnownArgs(['--xval', '1', '--unknown', 'y', 'z'], leftovers);
  CheckFalse(FParser.HasError);
  CheckEquals(3, Length(leftovers));
  CheckEquals('--unknown', leftovers[0]);
  CheckEquals('y', leftovers[1]);
  CheckEquals('z', leftovers[2]);
end;

procedure TTestParseArgs.Test18_TrailingDoubleDash;
begin
  FParser.AddBoolean('v', 'verbose', 'Enable verbose mode');
  FParser.ParseArgs(['--verbose', '--']);
  CheckEquals(0, Length(FParser.Leftovers));
  CheckFalse(FParser.HasError, FParser.Error);
  CheckTrue(FParser.GetBoolean('verbose'));
end;

procedure TTestParseArgs.Test19_LeftoversProperty;
var
  Leftovers: TStringDynArray;
begin
  FParser.ParseKnownArgs(['--unknown', '--', '--help'], Leftovers);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(2, Length(Leftovers));
  CheckEquals(2, Length(FParser.Leftovers));
  CheckEquals('--unknown', FParser.Leftovers[0]);
  CheckEquals('--help', FParser.Leftovers[1]);
  CheckFalse(FParser.GetBoolean('help'));
  FParser.ParseArgs([]);
  CheckEquals(0, Length(FParser.Leftovers));
end;

procedure TTestParseArgs.Test20_OptionDefaults;
begin
  FParser.AddString('o', 'output', 'Output file', 'out.txt');
  FParser.AddInteger('c', 'count', 'Item count', 5);
  FParser.AddFloat('r', 'ratio', 'Ratio', 0.75);
  FParser.AddBoolean('v', 'verbose', 'Verbose logging', True);
  FParser.ParseArgs(['--count=0']);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(0, FParser.GetInteger('count'));
  FParser.ParseArgs([]);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals('out.txt', FParser.GetString('output'));
  CheckEquals(5, FParser.GetInteger('count'));
  CheckEquals(0.75, FParser.GetFloat('ratio'));
  CheckTrue(FParser.GetBoolean('verbose'));
  CheckEquals(0, Length(FParser.GetAllInteger('count')));
end;

procedure TTestParseArgs.Test21_PositionalDefaults;
begin
  FParser.AddPositional('limit', atInteger, 'Item limit', '12');
  FParser.AddPositional('input', atString, 'Source file', 'in.txt');
  FParser.ParseArgs([]);
  CheckFalse(FParser.HasError, FParser.Error);
  CheckEquals(12, FParser.GetInteger('limit'));
  CheckEquals('in.txt', FParser.GetString('input'));
  CheckEquals(0, Length(FParser.GetAllString('input')));
end;

procedure TTestParseArgs.Test22_ArrayDefault;
var
  Items: TStringDynArray;
begin
  FParser.AddArray('t', 'tags', 'Tags', ['a', 'b']);
  FParser.ParseArgs([]);
  CheckFalse(FParser.HasError, FParser.Error);
  Items := FParser.GetArray('tags');
  CheckEquals(2, Length(Items));
  CheckEquals('a', Items[0]);
  CheckEquals('b', Items[1]);
  CheckEquals(0, Length(FParser.GetAllArray('tags')));
end;

procedure TTestParseArgs.Test23_MissingValueAtEnd;
begin
  FParser.AddInteger('c', 'count', 'Item count', 5);
  FParser.ParseArgs(['--count']);
  CheckTrue(FParser.HasError);
  CheckTrue(Pos('--count', FParser.Error) > 0, FParser.Error);
end;

procedure TTestParseArgs.Test24_MissingValueBeforeOption;
begin
  FParser.AddString('o', 'output', 'Output file');
  FParser.AddBoolean('v', 'verbose', 'Verbose logging');
  FParser.ParseArgs(['--output', '--verbose']);
  CheckTrue(FParser.HasError);
  CheckTrue(Pos('--output', FParser.Error) > 0, FParser.Error);
end;

procedure TTestParseArgs.Test25_DisableMultiple;
var
  Tags: TStringDynArray;
begin
  FParser.AddString('t', 'tag', 'Tag');
  FParser.SetAllowMultiple('tag', True);
  FParser.SetAllowMultiple('tag', False);
  FParser.ParseArgs(['--tag', 'first', '--tag', 'last']);
  CheckFalse(FParser.HasError, FParser.Error);
  Tags := FParser.GetAllString('tag');
  CheckEquals(1, Length(Tags));
  CheckEquals('last', Tags[0]);
end;

initialization
  RegisterTest(TTestParseArgs);
end.
