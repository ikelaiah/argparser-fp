program ComplexExample;

{$mode objfpc}{$H+}{$J-}

uses
  SysUtils, Types, ArgParser;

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
  Parser.SetUsage('ComplexExample [options] <files>... [-- <args>...]');
  Parser.AddBoolean('v', 'verbose', 'Show extra details');
  Parser.AddString('o', 'output', 'Output file (default: out.txt)', 'out.txt');
  Parser.AddInteger('n', 'count', 'Number of iterations', 1);
  Parser.AddFloat('t', 'threshold', 'Minimum score', 0.5);
  // Each -I contributes one path, even if the path contains a comma.
  Parser.AddString('I', 'include', 'Include directory');
  Parser.SetAllowMultiple('include', True);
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

  WriteLn('Output: ', Parser.GetString('output'));
  WriteLn('Count: ', Parser.GetInteger('count'));
  WriteLn('Threshold: ', FloatToStr(Parser.GetFloat('threshold')));
  if Parser.GetBoolean('verbose') then WriteLn('Verbose mode enabled.');
  PrintList('Includes', Parser.GetAllString('include'));
  PrintList('Files', Parser.GetArray('files'));
  PrintList('Forwarded', Parser.Leftovers);
end.
