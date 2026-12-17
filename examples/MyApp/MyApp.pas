program MyApp;

{$mode objfpc}{$H+}{$J-}

uses
  Types, ArgParser;

var
  Parser: TArgParser;
  Tags: TStringDynArray;
  I: Integer;
begin
  Parser.Init;
  Parser.SetUsage('MyApp --file <text> [options]');
  Parser.AddString('f', 'file', 'Input file', '', True);
  Parser.AddInteger('c', 'count', 'Number of copies', 5);
  Parser.AddArray('t', 'tags', 'Comma-separated labels');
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

  WriteLn('File: ', Parser.GetString('file'));
  WriteLn('Count: ', Parser.GetInteger('count'));
  Tags := Parser.GetArray('tags');
  if Length(Tags) > 0 then
  begin
    Write('Tags: ', Tags[0]);
    for I := 1 to High(Tags) do Write(', ', Tags[I]);
    WriteLn;
  end;
  if Parser.GetBoolean('verbose') then WriteLn('Verbose mode enabled.');
end.
