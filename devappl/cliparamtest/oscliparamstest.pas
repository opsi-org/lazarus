unit oscliparamstest;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, oscliparams;

type
  TCliParamsTest = class(TTestCase)
  private
    procedure AssertOption(const arg: string; windowsStyle: boolean;
      const expectedName: string);
    procedure AssertNoOption(const arg: string; windowsStyle: boolean);
  published
    procedure When_DoubleDash_Then_OptionOnAllPlatforms;
    procedure When_SingleDash_Then_OptionOnlyOnUnix;
    procedure When_Slash_Then_OptionOnlyOnWindows;
    procedure When_PlainArgument_Then_NoOption;
    procedure When_AbsoluteUnixPath_Then_NoOptionOnUnix;
  end;

implementation

procedure TCliParamsTest.AssertOption(const arg: string; windowsStyle: boolean;
  const expectedName: string);
var
  name: string;
begin
  AssertTrue(arg, ParseCliOptionFor(arg, windowsStyle, name));
  AssertEquals(arg, expectedName, name);
end;

procedure TCliParamsTest.AssertNoOption(const arg: string; windowsStyle: boolean);
var
  name: string;
begin
  AssertFalse(arg, ParseCliOptionFor(arg, windowsStyle, name));
  AssertEquals(arg, '', name);
end;

procedure TCliParamsTest.When_DoubleDash_Then_OptionOnAllPlatforms;
begin
  AssertOption('--silent', False, 'silent');
  AssertOption('--silent', True, 'silent');
  AssertOption('--?', False, '?');
  AssertOption('--', True, '');
end;

procedure TCliParamsTest.When_SingleDash_Then_OptionOnlyOnUnix;
begin
  AssertOption('-silent', False, 'silent');
  AssertNoOption('-silent', True);
end;

procedure TCliParamsTest.When_Slash_Then_OptionOnlyOnWindows;
begin
  AssertOption('/silent', True, 'silent');
  AssertNoOption('/silent', False);
end;

procedure TCliParamsTest.When_PlainArgument_Then_NoOption;
begin
  AssertNoOption('', False);
  AssertNoOption('', True);
  AssertNoOption('script.opsiscript', False);
  AssertNoOption('C:\opsi\script.opsiscript', True);
end;

procedure TCliParamsTest.When_AbsoluteUnixPath_Then_NoOptionOnUnix;
begin
  AssertNoOption('/var/log/opsi-script.log', False);
end;

initialization
  RegisterTest(TCliParamsTest);
end.
