unit ArgParser;

{$mode objfpc}{$H+}{$J-}
{$modeswitch advancedrecords}

interface

uses
  SysUtils, Types, ArgTokenizer;

type
  TArgType = (atString, atInteger, atFloat, atBoolean, atArray);

  { Read the field that corresponds to ArgType. }
  TArgValue = record
    ArgType: TArgType;
    Str: string;
    Int: Integer;
    Flt: Double;
    Bool: Boolean;
    Arr: TStringDynArray;
  end;

  TArgCallback = procedure(const Value: TArgValue);
  TArgCallbackClass = procedure(const Value: TArgValue) of object;

  TArgOption = record
    ShortOpt: Char;   // #0 for a long name only
    LongOpt: string;  // Name without the leading dashes
    ArgType: TArgType;
    HelpText: string;
    DefaultValue: TArgValue;
    Callback: TArgCallback;
    CallbackClass: TArgCallbackClass;
    Required: Boolean;
    IsPositional: Boolean;
    PositionIndex: Integer;
    AllowMultiple: Boolean;
    NArgs: Integer;   // -1 collects consecutive words for strings and arrays
  end;

  TOptionsArray = array of TArgOption;
  TParseResult = record
    Name: string;
    Value: TArgValue;
  end;
  TParseResults = array of TParseResult;
  TBooleanDynArray = array of Boolean;
  TStringDynArrayArray = array of TStringDynArray;
  TArgValues = array of TArgValue;

  TArgParser = record
  private
    FOptions: TOptionsArray;
    FUsage, FError: string;
    FLeftovers: TStringDynArray;
    FSplitCombinedShorts: Boolean;
    // One list per definition. Defaults never count as occurrences.
    FValues: array of TArgValues;

    procedure AddOption(const Option: TArgOption);
    function FindName(const Name: string): Integer;
    function FindSwitch(const Name: string): Integer;
    function ValuesFor(const Name: string; Kind: TArgType): TArgValues;
    function Latest(const Name: string; Kind: TArgType): TArgValue;
    procedure StoreValue(Index: Integer; const Value: TArgValue);
    procedure Parse(const Args: TStringDynArray; AllowUnknown: Boolean);
    procedure ParseTokens(const Tokens: TArgTokenArray; AllowUnknown: Boolean);
    procedure ReadValue(Index: Integer; const Tokens: TArgTokenArray;
      var Cursor: Integer; Negated: Boolean);
    procedure CheckRequired;
  public
    { Init resets the definitions and registers -h and --help.
      Done is optional. The record also releases its state at scope exit. }
    procedure Init;
    procedure Done;
    class operator Finalize(var R: TArgParser);

    { Register options by short character and bare long name. }
    procedure AddString(const ShortOpt: Char; const LongOpt, HelpText: string;
      const Default: string = ''; const Required: Boolean = False);
    procedure AddInteger(const ShortOpt: Char; const LongOpt, HelpText: string;
      const Default: Integer = 0; const Required: Boolean = False);
    procedure AddFloat(const ShortOpt: Char; const LongOpt, HelpText: string;
      const Default: Double = 0.0; const Required: Boolean = False);
    procedure AddBoolean(const ShortOpt: Char; const LongOpt, HelpText: string;
      const Default: Boolean = False; const Required: Boolean = False);
    procedure AddArray(const ShortOpt: Char; const LongOpt, HelpText: string;
      const Required: Boolean = False); overload;
    procedure AddArray(const ShortOpt: Char; const LongOpt, HelpText: string;
      const DefaultArr: array of string; const Required: Boolean = False); overload;
    { Positionals consume one word in declaration order. Use -1 for a greedy
      string or array. A nonempty default is parsed as the declared type. }
    procedure AddPositional(const Name: string; const ArgType: TArgType;
      const HelpText: string; const Default: string = '';
      const Required: Boolean = False; const NArgs: Integer = 0);
    { Callbacks run once per valid occurrence, before final required checks. }
    procedure Add(const ShortOpt: Char; const LongOpt: string; const ArgType: TArgType;
      const HelpText: string; const Callback: TArgCallback;
      const CallbackClass: TArgCallbackClass; const Required: Boolean;
      const DefaultValue: TArgValue);
    procedure SetAllowMultiple(const LongOpt: string; const Value: Boolean);
    function OptionCount: Integer;
    property SplitCombinedShorts: Boolean read FSplitCombinedShorts write FSplitCombinedShorts;

    { Each parse replaces the results. Array inputs omit the program name.
      Known variants collect unknown tokens. All variants preserve the raw
      arguments following the first -- in Leftovers. }
    procedure ParseCommandLine;
    procedure ParseArgs(const Args: TStringDynArray);
    procedure ParseCommandLineKnown(out Leftovers: TStringDynArray);
    procedure ParseKnownArgs(const Args: TStringDynArray; out Leftovers: TStringDynArray);
    function GetLeftovers: TStringDynArray;
    property Leftovers: TStringDynArray read GetLeftovers;
    function HasError: Boolean;
    property Error: string read FError;

    { Single getters return the latest value or the declared default. }
    function GetString(const LongOpt: string): string;
    function GetInteger(const LongOpt: string): Integer;
    function GetFloat(const LongOpt: string): Double;
    function GetBoolean(const LongOpt: string): Boolean;
    function GetArray(const LongOpt: string): TStringDynArray;
    { GetAll returns explicit values only. Enable SetAllowMultiple to keep
      earlier occurrences of the same option in input order. }
    function GetAllString(const LongOpt: string): TStringDynArray;
    function GetAllInteger(const LongOpt: string): TIntegerDynArray;
    function GetAllFloat(const LongOpt: string): TDoubleDynArray;
    function GetAllBoolean(const LongOpt: string): TBooleanDynArray;
    function GetAllArray(const LongOpt: string): TStringDynArrayArray;

    { Supply the synopsis without the Usage prefix. Format methods return
      text without a final newline. Show methods write it to stdout. }
    procedure SetUsage(const AUsage: string);
    function FormatUsage: string;
    function FormatHelp: string;
    procedure ShowUsage;
    procedure ShowHelp;
  end;

implementation

uses
  Classes, StrUtils;

function CreateArgValue(Kind: TArgType): TArgValue;
begin
  Result := Default(TArgValue);
  Result.ArgType := Kind;
end;

function ParseInteger(const Text: string; out Value: Integer): Boolean;
var
  Number: Int64;
begin
  // FPC 3.2.2 can accept an unsigned value in TryStrToInt and wrap its sign.
  Result := TryStrToInt64(Text, Number) and
    (Number >= Low(Integer)) and (Number <= High(Integer));
  if Result then Value := Integer(Number);
end;

function ParseValue(const Text: string; Kind: TArgType; out Value: TArgValue): Boolean;
var
  Part, Item: string;
  Parts: TStringDynArray;
  Count: Integer;
begin
  Value := CreateArgValue(Kind);
  Result := True;
  case Kind of
    atString: Value.Str := Text;
    atInteger: Result := ParseInteger(Text, Value.Int);
    atFloat: Result := TryStrToFloat(Text, Value.Flt);
    atBoolean: Result := TryStrToBool(Text, Value.Bool);
    atArray:
      begin
        Parts := SplitString(Text, ',');
        Count := 0;
        for Part in Parts do
        begin
          Item := Trim(Part);
          if Item <> '' then
          begin
            Parts[Count] := Item;
            Inc(Count);
          end;
        end;
        SetLength(Parts, Count);
        Value.Arr := Parts;
      end;
  end;
end;

{ Definitions }

procedure TArgParser.Init;
begin
  Done;
  FUsage := '';
  FError := '';
  FSplitCombinedShorts := ArgTokenizer.SplitCombinedShorts;
  AddBoolean('h', 'help', 'Show this help message');
end;

procedure TArgParser.Done;
begin
  FOptions := nil;
  FValues := nil;
  FLeftovers := nil;
end;

class operator TArgParser.Finalize(var R: TArgParser);
begin
  R.Done;
end;

function TArgParser.OptionCount: Integer;
begin
  Result := Length(FOptions);
end;

function TArgParser.FindName(const Name: string): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FOptions) do
    if SameText(Name, FOptions[I].LongOpt) then Exit(I);
  Result := -1;
end;

function TArgParser.FindSwitch(const Name: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  if StartsStr('--', Name) then
  begin
    I := FindName(Copy(Name, 3));
    if (I >= 0) and not FOptions[I].IsPositional then Result := I;
  end
  else if Length(Name) = 2 then
    for I := 0 to High(FOptions) do
      if (FOptions[I].ShortOpt <> #0) and
        (UpCase(FOptions[I].ShortOpt) = UpCase(Name[2])) then Exit(I);
end;

procedure TArgParser.AddOption(const Option: TArgOption);
var
  Index: Integer;
begin
  Index := FindName(Option.LongOpt);
  // Older programs often register the built-in help flag a second time.
  if (Index >= 0) and SameText(Option.LongOpt, 'help') and
    (Option.ShortOpt = 'h') and (Option.ArgType = atBoolean) then
  begin
    FOptions := Copy(FOptions);
    FOptions[Index] := Option;
    Exit;
  end;
  if Index >= 0 then
    raise EArgumentException.Create('Duplicate argument name: ' + Option.LongOpt);
  if (Option.ShortOpt <> #0) and (FindSwitch('-' + Option.ShortOpt) >= 0) then
    raise EArgumentException.Create('Duplicate short option: -' + Option.ShortOpt);

  Index := Length(FOptions);
  SetLength(FOptions, Index + 1);
  FOptions[Index] := Option;
end;

procedure TArgParser.Add(const ShortOpt: Char; const LongOpt: string;
  const ArgType: TArgType; const HelpText: string; const Callback: TArgCallback;
  const CallbackClass: TArgCallbackClass; const Required: Boolean;
  const DefaultValue: TArgValue);
var
  Option: TArgOption;
begin
  Option := Default(TArgOption);
  Option.ShortOpt := ShortOpt;
  Option.LongOpt := LongOpt;
  Option.ArgType := ArgType;
  Option.HelpText := HelpText;
  Option.Callback := Callback;
  Option.CallbackClass := CallbackClass;
  Option.Required := Required;
  Option.DefaultValue := DefaultValue;
  Option.DefaultValue.ArgType := ArgType;
  Option.PositionIndex := -1;
  AddOption(Option);
end;

procedure TArgParser.AddString(const ShortOpt: Char; const LongOpt, HelpText: string;
  const Default: string; const Required: Boolean);
var
  Value: TArgValue;
begin
  Value := CreateArgValue(atString);
  Value.Str := Default;
  Add(ShortOpt, LongOpt, atString, HelpText, nil, nil, Required, Value);
end;

procedure TArgParser.AddInteger(const ShortOpt: Char; const LongOpt, HelpText: string;
  const Default: Integer; const Required: Boolean);
var
  Value: TArgValue;
begin
  Value := CreateArgValue(atInteger);
  Value.Int := Default;
  Add(ShortOpt, LongOpt, atInteger, HelpText, nil, nil, Required, Value);
end;

procedure TArgParser.AddFloat(const ShortOpt: Char; const LongOpt, HelpText: string;
  const Default: Double; const Required: Boolean);
var
  Value: TArgValue;
begin
  Value := CreateArgValue(atFloat);
  Value.Flt := Default;
  Add(ShortOpt, LongOpt, atFloat, HelpText, nil, nil, Required, Value);
end;

procedure TArgParser.AddBoolean(const ShortOpt: Char; const LongOpt, HelpText: string;
  const Default: Boolean; const Required: Boolean);
var
  Value: TArgValue;
begin
  Value := CreateArgValue(atBoolean);
  Value.Bool := Default;
  Add(ShortOpt, LongOpt, atBoolean, HelpText, nil, nil, Required, Value);
end;

procedure TArgParser.AddArray(const ShortOpt: Char; const LongOpt, HelpText: string;
  const Required: Boolean);
begin
  AddArray(ShortOpt, LongOpt, HelpText, [], Required);
end;

procedure TArgParser.AddArray(const ShortOpt: Char; const LongOpt, HelpText: string;
  const DefaultArr: array of string; const Required: Boolean);
var
  Value: TArgValue;
  I: Integer;
begin
  Value := CreateArgValue(atArray);
  SetLength(Value.Arr, Length(DefaultArr));
  for I := 0 to High(DefaultArr) do Value.Arr[I] := DefaultArr[I];
  Add(ShortOpt, LongOpt, atArray, HelpText, nil, nil, Required, Value);
end;

procedure TArgParser.AddPositional(const Name: string; const ArgType: TArgType;
  const HelpText: string; const Default: string; const Required: Boolean;
  const NArgs: Integer);
var
  Option: TArgOption;
begin
  Option := System.Default(TArgOption);
  Option.LongOpt := Name;
  Option.ArgType := ArgType;
  Option.HelpText := HelpText;
  Option.Required := Required;
  Option.IsPositional := True;
  Option.PositionIndex := Length(FOptions);
  Option.NArgs := NArgs;
  Option.DefaultValue := CreateArgValue(ArgType);
  if (Default <> '') and not ParseValue(Default, ArgType, Option.DefaultValue) then
    raise EArgumentException.Create('Invalid default for <' + Name + '>');
  AddOption(Option);
end;

procedure TArgParser.SetAllowMultiple(const LongOpt: string; const Value: Boolean);
var
  Index: Integer;
begin
  Index := FindName(LongOpt);
  if Index >= 0 then
  begin
    FOptions := Copy(FOptions); // A record copy may still share the definitions.
    FOptions[Index].AllowMultiple := Value;
  end;
end;

{ Parsing }

function CommandLineArgs: TStringDynArray;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, ParamCount);
  for I := 1 to ParamCount do Result[I - 1] := ParamStr(I);
end;

procedure TArgParser.ParseCommandLine;
begin
  ParseArgs(CommandLineArgs);
end;

procedure TArgParser.ParseCommandLineKnown(out Leftovers: TStringDynArray);
begin
  ParseKnownArgs(CommandLineArgs, Leftovers);
end;

procedure TArgParser.ParseArgs(const Args: TStringDynArray);
begin
  Parse(Args, False);
end;

procedure TArgParser.ParseKnownArgs(const Args: TStringDynArray; out Leftovers: TStringDynArray);
begin
  Parse(Args, True);
  Leftovers := GetLeftovers;
end;

procedure TArgParser.Parse(const Args: TStringDynArray; AllowUnknown: Boolean);
var
  Separator, I, Count: Integer;
  Prefix: TStringDynArray;
begin
  FError := '';
  FLeftovers := nil;
  FValues := nil;
  SetLength(FValues, Length(FOptions));

  // Split before tokenizing so forwarded flags and embedded -- stay intact.
  Separator := 0;
  while (Separator < Length(Args)) and (Args[Separator] <> '--') do Inc(Separator);
  if Separator = Length(Args) then
    Prefix := Args
  else
    Prefix := Copy(Args, 0, Separator);
  ParseTokens(TokenizeArgs(Prefix, FSplitCombinedShorts), AllowUnknown);

  if Separator < High(Args) then
  begin
    Count := Length(FLeftovers);
    SetLength(FLeftovers, Count + High(Args) - Separator);
    for I := Separator + 1 to High(Args) do
      FLeftovers[Count + I - Separator - 1] := Args[I];
  end;
  if not HasError and not GetBoolean('help') then CheckRequired;
end;

procedure TArgParser.ParseTokens(const Tokens: TArgTokenArray; AllowUnknown: Boolean);
var
  Cursor, NextPositional, Index: Integer;
  Token: TArgToken;
  Negated: Boolean;
begin
  Cursor := 0;
  NextPositional := 0;
  while (Cursor < Length(Tokens)) and not HasError do
  begin
    Token := Tokens[Cursor];
    Negated := False;
    if Token.Kind = tkPositional then
    begin
      // Definitions already follow declaration order. Skip named switches.
      while (NextPositional < Length(FOptions)) and
        not FOptions[NextPositional].IsPositional do Inc(NextPositional);
      Index := NextPositional;
      if Index < Length(FOptions) then Inc(NextPositional)
      else Index := -1;
    end
    else
    begin
      Index := FindSwitch(Token.OptName);
      if (Index < 0) and StartsText('--no-', Token.OptName) then
      begin
        Index := FindSwitch('--' + Copy(Token.OptName, 6));
        Negated := (Index >= 0) and (FOptions[Index].ArgType = atBoolean);
        if not Negated then Index := -1;
      end;
    end;

    if Index >= 0 then
      ReadValue(Index, Tokens, Cursor, Negated)
    else if AllowUnknown then
    begin
      SetLength(FLeftovers, Length(FLeftovers) + 1);
      FLeftovers[High(FLeftovers)] := Token.Raw;
    end
    else if Token.Kind = tkOption then
      FError := 'Unknown option: ' + Token.OptName
    else
      FError := 'Unexpected argument: ' + Token.Raw;
    Inc(Cursor);
  end;
end;

function IsGreedy(const Option: TArgOption): Boolean;
begin
  Result := (Option.NArgs = -1) and (Option.ArgType in [atString, atArray]);
end;

procedure TArgParser.ReadValue(Index: Integer; const Tokens: TArgTokenArray;
  var Cursor: Integer; Negated: Boolean);
const
  EXPECTED: array[TArgType] of string = ('text', 'an integer', 'a number',
    'true or false', 'a comma-separated list');
var
  Option: TArgOption;
  Name, Text: string;
  Value: TArgValue;
begin
  Option := FOptions[Index];
  Name := Tokens[Cursor].OptName;
  Text := Tokens[Cursor].ValueStr;
  if Option.IsPositional then
  begin
    Name := '<' + Option.LongOpt + '>';
    if IsGreedy(Option) then
      while (Cursor < High(Tokens)) and (Tokens[Cursor + 1].Kind = tkPositional) do
      begin
        Inc(Cursor);
        Text := Text + ',' + Tokens[Cursor].ValueStr;
      end;
  end
  else if Negated and Tokens[Cursor].HasValue then
  begin
    FError := Name + ' does not take a value. Use --' + Option.LongOpt + '=false.';
    Exit;
  end
  else if not Tokens[Cursor].HasValue then
  begin
    if Option.ArgType = atBoolean then
      Text := BoolToStr(not Negated, True)
    else if (Cursor < High(Tokens)) and (Tokens[Cursor + 1].Kind = tkPositional) then
    begin
      Inc(Cursor);
      Text := Tokens[Cursor].ValueStr;
    end
    else
    begin
      FError := 'Missing value for ' + Name + '. Expected ' + EXPECTED[Option.ArgType] + '.';
      Exit;
    end;
  end;

  if Option.Required and (Option.ArgType = atString) and (Text = '') then
    FError := 'Empty value for required argument ' + Name + '.'
  else if not ParseValue(Text, Option.ArgType, Value) then
    FError := 'Invalid value for ' + Name + '. Expected ' + EXPECTED[Option.ArgType] + '.'
  else
    StoreValue(Index, Value);
end;

procedure TArgParser.StoreValue(Index: Integer; const Value: TArgValue);
var
  Count: Integer;
begin
  if Assigned(FOptions[Index].Callback) then FOptions[Index].Callback(Value);
  if Assigned(FOptions[Index].CallbackClass) then FOptions[Index].CallbackClass(Value);
  Count := Length(FValues[Index]);
  if (Count = 0) or FOptions[Index].AllowMultiple then
    SetLength(FValues[Index], Count + 1);
  FValues[Index][High(FValues[Index])] := Value;
end;

function SwitchName(const Option: TArgOption): string;
begin
  if Option.LongOpt <> '' then Result := '--' + Option.LongOpt
  else Result := '-' + Option.ShortOpt;
end;

procedure TArgParser.CheckRequired;
var
  I: Integer;
begin
  for I := 0 to High(FOptions) do
    if FOptions[I].Required and (Length(FValues[I]) = 0) then
    begin
      if FOptions[I].IsPositional then
        FError := 'Missing required positional argument: ' + FOptions[I].LongOpt
      else
        FError := 'Missing required option: ' + SwitchName(FOptions[I]);
      Exit;
    end;
end;

{ Results }

function TArgParser.HasError: Boolean;
begin
  Result := FError <> '';
end;

function TArgParser.GetLeftovers: TStringDynArray;
begin
  Result := Copy(FLeftovers);
end;

function TArgParser.Latest(const Name: string; Kind: TArgType): TArgValue;
var
  Index: Integer;
begin
  Index := FindName(Name);
  if (Index < 0) or (FOptions[Index].ArgType <> Kind) then
    Exit(CreateArgValue(Kind));
  if (Index < Length(FValues)) and (Length(FValues[Index]) > 0) then
    Exit(FValues[Index][High(FValues[Index])]);
  Result := FOptions[Index].DefaultValue;
end;

function TArgParser.ValuesFor(const Name: string; Kind: TArgType): TArgValues;
var
  Index: Integer;
begin
  Index := FindName(Name);
  if (Index < 0) or (Index >= Length(FValues)) or (FOptions[Index].ArgType <> Kind) then
    Exit(nil);
  Result := FValues[Index];
end;

function TArgParser.GetString(const LongOpt: string): string;
begin
  Result := Latest(LongOpt, atString).Str;
end;

function TArgParser.GetAllString(const LongOpt: string): TStringDynArray;
var
  Values: TArgValues;
  I: Integer;
begin
  Values := ValuesFor(LongOpt, atString);
  Result := nil;
  SetLength(Result, Length(Values));
  for I := 0 to High(Values) do Result[I] := Values[I].Str;
end;

function TArgParser.GetInteger(const LongOpt: string): Integer;
begin
  Result := Latest(LongOpt, atInteger).Int;
end;

function TArgParser.GetAllInteger(const LongOpt: string): TIntegerDynArray;
var
  Values: TArgValues;
  I: Integer;
begin
  Values := ValuesFor(LongOpt, atInteger);
  Result := nil;
  SetLength(Result, Length(Values));
  for I := 0 to High(Values) do Result[I] := Values[I].Int;
end;

function TArgParser.GetFloat(const LongOpt: string): Double;
begin
  Result := Latest(LongOpt, atFloat).Flt;
end;

function TArgParser.GetAllFloat(const LongOpt: string): TDoubleDynArray;
var
  Values: TArgValues;
  I: Integer;
begin
  Values := ValuesFor(LongOpt, atFloat);
  Result := nil;
  SetLength(Result, Length(Values));
  for I := 0 to High(Values) do Result[I] := Values[I].Flt;
end;

function TArgParser.GetBoolean(const LongOpt: string): Boolean;
begin
  Result := Latest(LongOpt, atBoolean).Bool;
end;

function TArgParser.GetAllBoolean(const LongOpt: string): TBooleanDynArray;
var
  Values: TArgValues;
  I: Integer;
begin
  Values := ValuesFor(LongOpt, atBoolean);
  Result := nil;
  SetLength(Result, Length(Values));
  for I := 0 to High(Values) do Result[I] := Values[I].Bool;
end;

function TArgParser.GetArray(const LongOpt: string): TStringDynArray;
begin
  Result := Copy(Latest(LongOpt, atArray).Arr);
end;

function TArgParser.GetAllArray(const LongOpt: string): TStringDynArrayArray;
var
  Values: TArgValues;
  I: Integer;
begin
  Values := ValuesFor(LongOpt, atArray);
  Result := nil;
  SetLength(Result, Length(Values));
  for I := 0 to High(Values) do Result[I] := Copy(Values[I].Arr);
end;

{ Help and usage }

procedure TArgParser.SetUsage(const AUsage: string);
begin
  FUsage := AUsage;
end;

function ArgumentLabel(const Option: TArgOption): string;
const
  PLACEHOLDER: array[TArgType] of string = (' <text>', ' <int>', ' <number>',
    '', ' <item,...>');
begin
  if Option.IsPositional then
  begin
    Result := '<' + Option.LongOpt + '>';
    if IsGreedy(Option) then Result := Result + '...';
    Exit;
  end;
  Result := SwitchName(Option);
  if Option.ShortOpt = #0 then
    Result := '    ' + Result
  else if Option.LongOpt <> '' then
    Result := '-' + Option.ShortOpt + ', ' + Result;
  Result := Result + PLACEHOLDER[Option.ArgType];
end;

function TArgParser.FormatUsage: string;
var
  Option: TArgOption;
  LabelText: string;
begin
  if FUsage <> '' then Exit('Usage: ' + FUsage);
  Result := 'Usage: ' + ExtractFileName(ParamStr(0)) + ' [options]';
  for Option in FOptions do
    if Option.IsPositional then
    begin
      LabelText := ArgumentLabel(Option);
      if not Option.Required then LabelText := '[' + LabelText + ']';
      Result := Result + ' ' + LabelText;
    end;
end;

function Description(const Option: TArgOption): string;
begin
  Result := Option.HelpText;
  if Option.Required then
    Result := Result + ' (required)'
  else
    // Text and list defaults may contain credentials or private paths.
    case Option.ArgType of
      atInteger: Result := Result + ' (default: ' + IntToStr(Option.DefaultValue.Int) + ')';
      atFloat: Result := Result + ' (default: ' + FloatToStr(Option.DefaultValue.Flt) + ')';
      atBoolean:
        if Option.DefaultValue.Bool and not Option.IsPositional and (Option.LongOpt <> '') then
          Result := Result + ' (disable with --no-' + Option.LongOpt + ')';
    end;
  if Option.AllowMultiple then Result := Result + ' (repeatable)';
  Result := Trim(Result);
end;

procedure AppendParagraph(Lines: TStrings; Prefix, Text: string; const Indent: string);
const
  LINE_WIDTH = 80;
var
  Limit, BreakAt: Integer;
begin
  Limit := LINE_WIDTH - Length(Indent);
  Text := Trim(Text);
  while Length(Text) > Limit do
  begin
    BreakAt := Limit + 1;
    while (BreakAt > 0) and not (Text[BreakAt] in [' ', #9]) do Dec(BreakAt);
    // Keep a long word (such as a URL) intact.
    if BreakAt = 0 then
    begin
      BreakAt := Limit + 1;
      while (BreakAt <= Length(Text)) and not (Text[BreakAt] in [' ', #9]) do Inc(BreakAt);
      if BreakAt > Length(Text) then Break;
    end;
    Lines.Add(Prefix + TrimRight(Copy(Text, 1, BreakAt - 1)));
    Text := TrimLeft(Copy(Text, BreakAt + 1));
    Prefix := Indent;
  end;
  Lines.Add(TrimRight(Prefix + Text));
end;

procedure AppendSection(Lines: TStrings; const Options: TOptionsArray;
  Positional: Boolean; Heading: string);
const
  MAX_LABEL = 30;
var
  Option: TArgOption;
  LabelText, Indent, Prefix, Text: string;
  Width, I: Integer;
  Paragraphs: TStringList;
begin
  Width := 0;
  for Option in Options do
    if Option.IsPositional = Positional then
    begin
      I := Length(ArgumentLabel(Option));
      if (I <= MAX_LABEL) and (I > Width) then Width := I;
    end;

  Indent := Space(Width + 4);
  Paragraphs := TStringList.Create;
  try
    for Option in Options do
    begin
      if Option.IsPositional <> Positional then Continue;
      if Heading <> '' then
      begin
        Lines.Add('');
        Lines.Add(Heading);
        Heading := '';
      end;
      LabelText := ArgumentLabel(Option);
      Text := Description(Option);
      if (Length(LabelText) > MAX_LABEL) or (Text = '') then
      begin
        Lines.Add('  ' + LabelText);
        Prefix := Indent;
      end
      else
        Prefix := '  ' + LabelText + Space(Width - Length(LabelText) + 2);
      Paragraphs.Text := Text;
      for I := 0 to Paragraphs.Count - 1 do
      begin
        AppendParagraph(Lines, Prefix, Paragraphs[I], Indent);
        Prefix := Indent;
      end;
    end;
  finally
    Paragraphs.Free;
  end;
end;

function TArgParser.FormatHelp: string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add(FormatUsage);
    AppendSection(Lines, FOptions, False, 'Options:');
    AppendSection(Lines, FOptions, True, 'Arguments:');
    Result := TrimRight(Lines.Text);
  finally
    Lines.Free;
  end;
end;

procedure TArgParser.ShowUsage;
begin
  WriteLn(FormatUsage);
end;

procedure TArgParser.ShowHelp;
begin
  WriteLn(FormatHelp);
end;

end.
