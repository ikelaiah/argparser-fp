unit ArgTokenizer;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Types;

var
  { Default for TokenizeArgs and newly initialized parsers. }
  SplitCombinedShorts: Boolean = True;

type
  TArgTokenKind = (tkOption, tkPositional);
  TArgToken = record
    Kind: TArgTokenKind;
    Raw: string;       // Text after expanding short groups
    OptName: string;   // Includes the switch prefix
    HasValue: Boolean; // Distinguishes --name= from --name
    ValueStr: string;
  end;
  TArgTokenArray = array of TArgToken;

{ The parser removes the separator and its tail before tokenization. }
function TokenizeArgs(const Args: TStringDynArray): TArgTokenArray; overload;
function TokenizeArgs(const Args: TStringDynArray; SplitShorts: Boolean): TArgTokenArray; overload;

implementation

const
  LETTERS = ['A'..'Z', 'a'..'z'];

function IsFlagGroup(const Arg: string): Boolean;
var
  I: Integer;
begin
  if Length(Arg) > 4 then Exit(False);
  for I := 2 to Length(Arg) do
    if not (Arg[I] in LETTERS) then Exit(False);
  Result := True;
end;

function HasIntegerSuffix(const Arg: string): Boolean;
var
  I: Integer;
begin
  if not (Arg[2] in LETTERS) then Exit(False);
  for I := 3 to Length(Arg) do
    if not (Arg[I] in ['0'..'9']) then Exit(False);
  Result := True;
end;

function TokenizeArgs(const Args: TStringDynArray; SplitShorts: Boolean): TArgTokenArray;
var
  Tokens: TArgTokenArray;
  Count, I, J, EqualsAt: Integer;
  Arg, Remainder: string;

  procedure AddToken(Kind: TArgTokenKind; const Raw, Name, Value: string;
    HasValue: Boolean = False);
  begin
    if Count = Length(Tokens) then
      SetLength(Tokens, Count * 2 + 1);
    Tokens[Count].Kind := Kind;
    Tokens[Count].Raw := Raw;
    Tokens[Count].OptName := Name;
    Tokens[Count].ValueStr := Value;
    Tokens[Count].HasValue := HasValue;
    Inc(Count);
  end;

begin
  Count := 0;
  SetLength(Tokens, Length(Args));
  I := 0;
  while I < Length(Args) do
  begin
    Arg := Args[I];
    Inc(I);
    // A single dash (stdin) and negative numbers can be values.
    if (Length(Arg) < 2) or (Arg[1] <> '-') or (Arg[2] in ['0'..'9']) then
    begin
      AddToken(tkPositional, Arg, '', Arg);
      Continue;
    end;

    EqualsAt := Pos('=', Arg);
    if EqualsAt > 0 then
      AddToken(tkOption, Arg, Copy(Arg, 1, EqualsAt - 1), Copy(Arg, EqualsAt + 1), True)
    else if (Length(Arg) = 2) or (Arg[2] = '-') then
      AddToken(tkOption, Arg, Arg, '')
    else if SplitShorts and IsFlagGroup(Arg) then
    begin
      for J := 2 to Length(Arg) do
        AddToken(tkOption, '-' + Arg[J], '-' + Arg[J], '');
    end
    else if HasIntegerSuffix(Arg) then
      AddToken(tkOption, Arg, Copy(Arg, 1, 2), Copy(Arg, 3), True)
    else if Arg[3] in LETTERS then
    begin
      AddToken(tkOption, Copy(Arg, 1, 2), Copy(Arg, 1, 2), '');
      Remainder := Copy(Arg, 3);
      // Some PowerShell calls pass -finput.txt as two arguments, -finput and .txt.
      if (I < Length(Args)) and (Args[I] <> '') and (Args[I][1] = '.') then
      begin
        Remainder := Remainder + Args[I];
        Inc(I);
      end;
      AddToken(tkPositional, Remainder, '', Remainder);
    end
    else
      AddToken(tkOption, Arg, Arg, '');
  end;
  SetLength(Tokens, Count);
  Result := Tokens;
end;

function TokenizeArgs(const Args: TStringDynArray): TArgTokenArray;
begin
  Result := TokenizeArgs(Args, SplitCombinedShorts);
end;

end.
