unit oscliparamstest;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fpcunit, testregistry, oscliparams;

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
    procedure When_UsageWithoutColor_Then_NoEscapeSequences;
    procedure When_UsageWithColor_Then_EscapeSequences;
    procedure When_UsageForNoGui_Then_NoGuiOnlyOptions;
    procedure When_UsageForGui_Then_GuiOnlyOptions;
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

procedure TCliParamsTest.When_UsageWithoutColor_Then_NoEscapeSequences;
begin
  AssertEquals(0, Pos(#27, CliUsage('opsi-script', '1.0', False, [cusAligned])));
end;

procedure TCliParamsTest.When_UsageWithColor_Then_EscapeSequences;
begin
  AssertTrue(Pos(#27 + '[', CliUsage('opsi-script', '1.0', False, [cusColor])) > 0);
end;

procedure TCliParamsTest.When_UsageForNoGui_Then_NoGuiOnlyOptions;
var
  usage: string;
begin
  usage := CliUsage('opsi-script', '1.0', False, []);
  AssertTrue(Pos('--silent', usage) > 0);
  AssertEquals(0, Pos('--lang', usage));
  AssertEquals(0, Pos('--normalwindow', usage));
end;

procedure TCliParamsTest.When_UsageForGui_Then_GuiOnlyOptions;
var
  usage: string;
begin
  usage := CliUsage('opsi-script-gui', '1.0', True, []);
  AssertTrue(Pos('--lang', usage) > 0);
  AssertTrue(Pos('--normalwindow', usage) > 0);
end;

initialization
  RegisterTest(TCliParamsTest);
end.
