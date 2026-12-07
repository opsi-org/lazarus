unit oscliparams;

// This code is part of the opsi.org project

// Copyright (c) uib gmbh (www.uib.de)
// This sourcecode is owned by the uib gmbh, D55118 Mainz, Germany
// and published under the Terms of the GNU Affero General Public License.
// Text of the AGPL: http://www.gnu.org/licenses/agpl-3.0-standalone.html

// Recognition of command line options.
// Options start with '--' on all platforms. For compatibility the legacy prefix
// of the platform is still accepted: '/' on Windows and '-' on Linux and macOS.

{$mode objfpc}{$H+}

interface

const
  // Prefix that is used in messages
  CliOptionPrefix = '--';

{ Tests whether arg is a command line option for the given platform style and
  returns its name without the prefix. }
function ParseCliOptionFor(const arg: string; windowsStyle: boolean;
  out name: string): boolean;

{ Same as ParseCliOptionFor for the platform this program was compiled for. }
function ParseCliOption(const arg: string; out name: string): boolean;

function IsCliOption(const arg: string): boolean;

implementation

function ParseCliOptionFor(const arg: string; windowsStyle: boolean;
  out name: string): boolean;
begin
  Result := True;
  if Copy(arg, 1, 2) = '--' then
    name := Copy(arg, 3, MaxInt)
  else if windowsStyle and (Copy(arg, 1, 1) = '/') then
    name := Copy(arg, 2, MaxInt)
  else if (not windowsStyle) and (Copy(arg, 1, 1) = '-') then
    name := Copy(arg, 2, MaxInt)
  else
  begin
    name := '';
    Result := False;
  end;
end;

function ParseCliOption(const arg: string; out name: string): boolean;
begin
  {$IFDEF WINDOWS}
  Result := ParseCliOptionFor(arg, True, name);
  {$ELSE}
  Result := ParseCliOptionFor(arg, False, name);
  {$ENDIF}
end;

function IsCliOption(const arg: string): boolean;
var
  name: string;
begin
  Result := ParseCliOption(arg, name);
end;

end.
