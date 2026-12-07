program cliparamtest;

{$mode objfpc}{$H+}

uses
  consoletestrunner, oscliparamstest;

var
  Application: TTestRunner;

begin
  Application := TTestRunner.Create(nil);
  Application.Initialize;
  Application.Run;
  Application.Free;
end.
