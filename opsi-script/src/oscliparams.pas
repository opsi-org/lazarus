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

type
  TCliUsageStyle = (
    cusColor,   // ANSI escape sequences for headings, options and placeholders
    cusAligned  // descriptions in a column; only for monospaced output
    );
  TCliUsageStyles = set of TCliUsageStyle;

{ Text of the command line help. guiOptions adds the options that only exist
  in the graphical version. }
function CliUsage(const progName, version: string; guiOptions: boolean;
  styles: TCliUsageStyles): string;

{ True if stdout is a terminal and the user did not turn colors off
  (NO_COLOR, TERM=dumb). Always False on Windows. }
function CliColorSupported: boolean;

{ Tests whether arg is a command line option for the given platform style and
  returns its name without the prefix. }
function ParseCliOptionFor(const arg: string; windowsStyle: boolean;
  out name: string): boolean;

{ Same as ParseCliOptionFor for the platform this program was compiled for. }
function ParseCliOption(const arg: string; out name: string): boolean;

function IsCliOption(const arg: string): boolean;

implementation

uses
  {$IFDEF UNIX}
  termio,
  {$ENDIF UNIX}
  SysUtils;

function CliColorSupported: boolean;
begin
  {$IFDEF UNIX}
  Result := (GetEnvironmentVariable('NO_COLOR') = '') and
    (GetEnvironmentVariable('TERM') <> 'dumb') and (IsATTY(StdOutputHandle) = 1);
  {$ELSE}
  Result := False;
  {$ENDIF UNIX}
end;

function CliUsage(const progName, version: string; guiOptions: boolean;
  styles: TCliUsageStyles): string;
const
  // width of the option and its placeholder, including the indent
  OptionColumn = 32;
  CodeHeading = '1;32';
  CodeOption = '1;36';
  CodePlaceholder = '36';
  CodeProgram = '1';
var
  useColor, aligned: boolean;

  function Paint(const code, text: string): string;
  begin
    if useColor and (text <> '') then
      Result := #27 + '[' + code + 'm' + text + #27 + '[0m'
    else
      Result := text;
  end;

  // option in a usage line
  function O(const name: string): string;
  begin
    Result := Paint(CodeOption, CliOptionPrefix + name);
  end;

  // placeholder in a usage line
  function A(const text: string): string;
  begin
    Result := Paint(CodePlaceholder, text);
  end;

  procedure Add(const line: string);
  begin
    Result := Result + line + LineEnding;
  end;

  procedure Heading(const text: string);
  begin
    Add('');
    Add(Paint(CodeHeading, text));
  end;

  procedure Row(const name, arg, desc: string);
  var
    line: string;
    plainLength: integer;
  begin
    line := '  ' + Paint(CodeOption, CliOptionPrefix + name);
    plainLength := 2 + Length(CliOptionPrefix + name);
    if arg <> '' then
    begin
      line := line + ' ' + Paint(CodePlaceholder, arg);
      plainLength := plainLength + 1 + Length(arg);
    end;
    if aligned then
      line := line + StringOfChar(' ', OptionColumn - plainLength)
    else
      line := line + '  -  ';
    Add(line + desc);
  end;

  procedure Argument(const name, desc: string);
  begin
    if aligned then
      Add('  ' + Paint(CodePlaceholder, name) +
        StringOfChar(' ', OptionColumn - 2 - Length(name)) + desc)
    else
      Add('  ' + Paint(CodePlaceholder, name) + '  -  ' + desc);
  end;

var
  prog, indent: string;
begin
  useColor := cusColor in styles;
  aligned := cusAligned in styles;
  Result := '';
  prog := Paint(CodeProgram, progName);
  indent := StringOfChar(' ', 2 + Length(progName) + 1);

  Add(prog + ' ' + version);
  Add('Run opsi-script scripts, locally or with products from the opsi service.');

  Heading('Usage:');
  Add('  ' + prog + ' ' + A('[OPTIONS]') + ' ' + A('SCRIPT[;SCRIPT]...') + ' ' +
    A('[LOGFILE]'));
  Add('  ' + prog + ' ' + O('opsiservice') + ' ' + A('[URL]') + ' ' +
    O('clientid') + ' ' + A('ID') + ' ' + O('username') + ' ' + A('USER'));
  Add(indent + O('password') + ' ' + A('PASSWORD') + ' ' + A('[OPTIONS]') + ' ' +
    A('[SCRIPT]'));
  Add('  ' + prog + ' ' + O('histolist') + ' ' + A('INIFILE'));
  Add('  ' + prog + ' ' + O('help'));

  Heading('Arguments:');
  Argument('SCRIPT', 'Script file, or script files separated by '';''.');
  Argument('LOGFILE', 'Log file, same as ' + CliOptionPrefix + 'logfile.');

  Heading('Options:');
  Row('batch', '', 'Run the script in batch mode.');
  Row('silent', '', 'Run without user interface.');
  Row('servicebatch', '', 'Like ' + CliOptionPrefix +
    'batch, and update the product state.');
  if guiOptions then
    Row('normalwindow', '', 'Keep the normal window.');
  Row('logfile', 'FILE', 'Write the log to FILE.');
  Row('productid', 'ID', 'Product ID of the script.');
  Row('logproductid', 'ID', 'Product ID that is used for the log.');
  Row('usercontext', 'USER', 'Run in the context of USER.');
  Row('parameter', 'STRING...', 'Pass the following arguments to the script.');
  Row('histolist', 'INIFILE', 'Show the history dialog.');
  if guiOptions then
    Row('lang', 'LANGCODE', 'Set the language, for example de or en.');
  Row('testsyntax', '', 'Only check the syntax.');
  Row('help', '', 'Show this help.');

  Heading('Options for the opsi service (use with ' + CliOptionPrefix +
    'opsiservice):');
  Row('opsiservice', '[URL]', 'URL of the opsi service (default: depot server).');
  Row('clientid', 'ID', 'Host ID of the client.');
  Row('username', 'USER', 'User name for the opsi service.');
  Row('password', 'PASSWORD', 'Password for the opsi service.');
  Row('sessionid', 'ID', 'Use an existing service session.');
  Row('credentialfile', 'FILE', 'Read user, password and session ID from FILE.');
  Row('depotpath', 'PATH', 'Path of the depot.');
  Row('productlist', 'ID,ID,...', 'Process these products.');
  Row('processproducts', 'ID,ID,...', 'Process these products.');
  Row('loginscripts', '', 'Run the login scripts of the current user.');
  Row('allloginscripts', '', 'Run the login scripts of all users.');

  Heading('Examples:');
  Add('  ' + prog + ' ' + O('silent') + ' ' + A('setup.opsiscript'));
  Add('  ' + prog + ' ' + O('batch') + ' ' + A('delinst.opsiscript') + ' ' +
    O('logfile') + ' ' + A('/tmp/delinst.log'));
  Add('  ' + prog + ' ' + O('opsiservice') + ' ' + A('https://opsi.example.org:4447'));
  Add(indent + O('clientid') + ' ' + A('pc01.example.org') + ' ' +
    O('credentialfile') + ' ' + A('/etc/opsi-cred'));
  Add(indent + O('productlist') + ' ' + A('firefox,7zip'));
end;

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
