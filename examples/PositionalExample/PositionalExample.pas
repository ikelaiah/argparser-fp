program PositionalExample;

{$mode objfpc}{$H+}{$J-}

uses
  Types, ArgParser;

procedure PrintList(const Title: string; const Items: TStringDynArray);
var
  Item: string;
begin
  if Length(Items) = 0 then Exit;
  WriteLn(Title, ' (', Length(Items), '):');
  for Item in Items do WriteLn('  ', Item);
end;

var
  Parser: TArgParser;
begin
  Parser.Init;
  Parser.SetUsage('PositionalExample [options] <files>... [-- <args>...]');
  Parser.AddBoolean('v', 'verbose', 'Show extra details');
  // -1 collects consecutive file names into one array.
  Parser.AddPositional('files', atArray, 'Input files', '', True, -1);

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

  if Parser.GetBoolean('verbose') then WriteLn('Verbose mode enabled.');
  PrintList('Files', Parser.GetArray('files'));
  PrintList('Forwarded', Parser.Leftovers);
end.
