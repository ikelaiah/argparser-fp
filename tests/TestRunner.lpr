program TestRunner;

{$mode objfpc}{$H+}{$J-}

uses
  consoletestrunner, ArgParser.Test, ArgParser.Usage.Test, ArgTokenizer.Test;

var
  Runner: TTestRunner;
begin
  Runner := TTestRunner.Create(nil);
  try
    Runner.Initialize;
    Runner.Run;
  finally
    Runner.Free;
  end;
end.
