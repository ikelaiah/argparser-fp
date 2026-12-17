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
