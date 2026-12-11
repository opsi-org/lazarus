unit oswow64;

{$mode delphi}

// WOW64 views of the registry and the file system.
// The 32-bit build gets the 32-bit view from Windows. The 64-bit build has to
// provide it itself: it translates paths and starts programs of the selected view.
// See features/opsi-script-wow64 in the opsi-spec repository.

interface

{$IFDEF WINDOWS}
const
  KEY_WOW64_64KEY = $0100;
  KEY_WOW64_32KEY = $0200;

{ Switch the file system view to the native view. OldStatus has to be passed to
  Wow64RevertFsRedirection. Same contract as DSiDisableWow64FsRedirection. }
function Wow64DisableFsRedirection(var OldStatus: pointer): boolean;
function Wow64RevertFsRedirection(const OldStatus: pointer): boolean;

{ True if paths are currently translated to the 32-bit view (64-bit build only). }
function Wow64FsViewIs32: boolean;

{ False on a 64-bit system without WOW64 (for example Windows PE without the
  WOW64 component). There is no 32-bit view then: the 32-bit views are the native
  views, nothing is translated and the environment is not changed. }
function Wow64Available: boolean;

{ Resolve the program of a command line for the current view. The program is the
  first element of the command line, quoted or not. A path is translated like
  Wow64Path. A name without a path is searched like a 32-bit process does it. }
function Wow64ResolveCommandLine(const CommandLine: string): string;
{$ENDIF WINDOWS}

{ Translate a path to the current view.
  %windir%\Sysnative is translated to %windir%\System32 in both views.
  In the 32-bit view of the 64-bit build %windir%\System32 is translated to
  %windir%\SysWOW64 with the exceptions of Windows. The 32-bit build and the
  other platforms return the path unchanged. }
function Wow64Path(const Path: string): string;

implementation

{$IFDEF WINDOWS}
uses
  Windows,
  Classes,
  SysUtils;

var
  WindowsDir: string = '';
  {$IFDEF WIN64}
  HasWow64: boolean = True;
  FsViewIs32: boolean = True;
  NativeArch, NativePF, NativeCPF, X86PF, X86CPF: string;
  {$ENDIF WIN64}

{$IFDEF WIN32}
type
  TWow64Disable = function(var OldValue: pointer): BOOL; stdcall;
  TWow64Revert = function(OldValue: pointer): BOOL; stdcall;
  TIsWow64Process = function(hProcess: THandle; var Wow64: BOOL): BOOL; stdcall;

function IsWow64: boolean;
var
  fn: TIsWow64Process;
  r: BOOL;
begin
  Result := False;
  fn := TIsWow64Process(GetProcAddress(GetModuleHandle('kernel32.dll'),
    'IsWow64Process'));
  if Assigned(fn) then
  begin
    r := False;
    if fn(GetCurrentProcess, r) then
      Result := r;
  end;
end;
{$ENDIF WIN32}

{$IFDEF WIN64}
function GetEnvW(const Name: string): string;
var
  buf: array[0..32767] of WideChar;
  n: DWORD;
begin
  n := GetEnvironmentVariableW(PWideChar(UTF8Decode(Name)), @buf, Length(buf));
  if (n = 0) or (n >= Length(buf)) then
    Result := ''
  else
    Result := UTF8Encode(WideString(PWideChar(@buf)));
end;

procedure SetEnvW(const Name, Value: string);
begin
  if Value = '' then
    SetEnvironmentVariableW(PWideChar(UTF8Decode(Name)), nil)
  else
    SetEnvironmentVariableW(PWideChar(UTF8Decode(Name)), PWideChar(UTF8Decode(Value)));
end;

// The environment of a 32-bit process on 64-bit Windows differs from the native one.
procedure ApplyEnvironment(View32: boolean);
begin
  if (not HasWow64) or (X86PF = '') or (NativeArch = '') then
    exit;
  if View32 then
  begin
    SetEnvW('PROCESSOR_ARCHITECTURE', 'x86');
    SetEnvW('PROCESSOR_ARCHITEW6432', NativeArch);
    SetEnvW('ProgramFiles', X86PF);
    if X86CPF <> '' then
      SetEnvW('CommonProgramFiles', X86CPF);
  end
  else
  begin
    SetEnvW('PROCESSOR_ARCHITECTURE', NativeArch);
    SetEnvW('PROCESSOR_ARCHITEW6432', '');
    SetEnvW('ProgramFiles', NativePF);
    if NativeCPF <> '' then
      SetEnvW('CommonProgramFiles', NativeCPF);
  end;
end;
{$ENDIF WIN64}

function Wow64DisableFsRedirection(var OldStatus: pointer): boolean;
{$IFDEF WIN32}
var
  fn: TWow64Disable;
{$ENDIF WIN32}
begin
  {$IFDEF WIN64}
  OldStatus := pointer(PtrUInt(Ord(FsViewIs32)));
  FsViewIs32 := False;
  ApplyEnvironment(False);
  Result := True;
  {$ELSE WIN64}
  if IsWow64 then
  begin
    fn := TWow64Disable(GetProcAddress(GetModuleHandle('kernel32.dll'),
      'Wow64DisableWow64FsRedirection'));
    Result := Assigned(fn) and fn(OldStatus);
  end
  else
    Result := True;
  {$ENDIF WIN64}
end;

function Wow64RevertFsRedirection(const OldStatus: pointer): boolean;
{$IFDEF WIN32}
var
  fn: TWow64Revert;
{$ENDIF WIN32}
begin
  {$IFDEF WIN64}
  FsViewIs32 := PtrUInt(OldStatus) <> 0;
  ApplyEnvironment(FsViewIs32);
  Result := True;
  {$ELSE WIN64}
  if IsWow64 then
  begin
    fn := TWow64Revert(GetProcAddress(GetModuleHandle('kernel32.dll'),
      'Wow64RevertWow64FsRedirection'));
    Result := Assigned(fn) and fn(OldStatus);
  end
  else
    Result := True;
  {$ENDIF WIN64}
end;

function Wow64FsViewIs32: boolean;
begin
  {$IFDEF WIN64}
  Result := FsViewIs32;
  {$ELSE WIN64}
  Result := False;
  {$ENDIF WIN64}
end;

function Wow64Available: boolean;
begin
  {$IFDEF WIN64}
  Result := HasWow64;
  {$ELSE WIN64}
  // a 32-bit process cannot run without WOW64 on a 64-bit system
  Result := True;
  {$ENDIF WIN64}
end;

{$IFDEF WIN64}
function GetWindowsDir: string;
var
  buf: array[0..MAX_PATH] of char;
  n: DWORD;
begin
  if WindowsDir = '' then
  begin
    n := GetWindowsDirectory(@buf, MAX_PATH);
    if n > 0 then
      WindowsDir := ExcludeTrailingPathDelimiter(string(PChar(@buf)))
    else
      WindowsDir := 'C:\Windows';
  end;
  Result := WindowsDir;
end;

// True if prefix is at offset (1-based) of low and followed by the end or a separator.
function IsDirPrefix(const low, prefix: string; offset: integer): boolean;
begin
  Result := (length(low) >= offset + length(prefix) - 1) and
    (copy(low, offset, length(prefix)) = prefix) and
    ((length(low) = offset + length(prefix) - 1) or
    (low[offset + length(prefix)] = '\'));
end;

function IsNotRedirected(const rest: string): boolean;
const
  Exceptions: array[0..5] of string =
    ('catroot', 'catroot2', 'driverstore', 'drivers\etc', 'logfiles', 'spool');
var
  i: integer;
begin
  Result := False;
  for i := Low(Exceptions) to High(Exceptions) do
    if IsDirPrefix(rest, Exceptions[i], 1) then
    begin
      Result := True;
      exit;
    end;
end;

function Wow64Path(const Path: string): string;
var
  low, win, rest: string;
  k, n: integer;
begin
  Result := Path;
  if Path = '' then
    exit;
  low := LowerCase(StringReplace(Path, '/', '\', [rfReplaceAll]));
  win := LowerCase(GetWindowsDir);
  k := 1;
  if low[1] = '"' then
    k := 2;
  if copy(low, k, length(win)) <> win then
    exit;
  n := k + length(win);   // position of the separator after the windows directory
  if IsDirPrefix(low, '\sysnative', n) then
  begin
    Result := copy(Path, 1, n - 1) + '\System32' + copy(Path, n + 10, length(Path));
    exit;
  end;
  if not FsViewIs32 then
    exit;
  if IsDirPrefix(low, '\system32', n) then
  begin
    rest := copy(low, n + 10, length(low));
    if not IsNotRedirected(rest) then
      Result := copy(Path, 1, n - 1) + '\SysWOW64' + copy(Path, n + 9, length(Path));
  end
  else if IsDirPrefix(low, '\regedit.exe', n) then
    Result := copy(Path, 1, n - 1) + '\SysWOW64' + copy(Path, n, length(Path));
end;
{$ENDIF WIN64}

{$IFDEF WIN64}
function FindProgram(const Name: string): string;
var
  dirs: TStringList;
  i: integer;
  cand: string;
  hasExt: boolean;

  function Check(const dir: string): string;
  var
    c: string;
  begin
    Result := '';
    c := IncludeTrailingPathDelimiter(dir) + Name;
    if FileExists(c) then
      Result := c
    else if (not hasExt) and FileExists(c + '.exe') then
      Result := c + '.exe';
  end;

begin
  Result := '';
  hasExt := ExtractFileExt(Name) <> '';
  dirs := TStringList.Create;
  try
    // same order as the 32-bit process of the operating system uses
    dirs.Add(ExtractFilePath(ParamStr(0)));
    dirs.Add(GetCurrentDir);
    dirs.Add(GetWindowsDir + '\SysWOW64');
    dirs.Add(GetWindowsDir);
    cand := GetEnvW('PATH');
    while cand <> '' do
    begin
      i := pos(';', cand);
      if i = 0 then
        i := length(cand) + 1;
      dirs.Add(copy(cand, 1, i - 1));
      cand := copy(cand, i + 1, length(cand));
    end;
    for i := 0 to dirs.Count - 1 do
      if trim(dirs[i]) <> '' then
      begin
        Result := Check(Wow64Path(trim(dirs[i])));
        if Result <> '' then
          exit;
      end;
  finally
    dirs.Free;
  end;
end;

function Wow64ResolveCommandLine(const CommandLine: string): string;
var
  prog, rest: string;
  p: integer;
  quoted: boolean;
begin
  Result := CommandLine;
  if CommandLine = '' then
    exit;
  quoted := CommandLine[1] = '"';
  if quoted then
  begin
    p := pos('"', copy(CommandLine, 2, length(CommandLine)));
    if p <= 0 then
      exit;
    prog := copy(CommandLine, 2, p - 1);
    rest := copy(CommandLine, p + 2, length(CommandLine));
  end
  else
  begin
    p := pos(' ', CommandLine);
    if p > 0 then
    begin
      prog := copy(CommandLine, 1, p - 1);
      rest := copy(CommandLine, p, length(CommandLine));
    end
    else
    begin
      prog := CommandLine;
      rest := '';
    end;
  end;
  if (pos('\', prog) > 0) or (pos('/', prog) > 0) then
    prog := Wow64Path(prog)
  else if FsViewIs32 then
    // a name without a path: a 32-bit process finds the 32-bit program
    if FindProgram(prog) <> '' then
      prog := FindProgram(prog);
  if (pos(' ', prog) > 0) or quoted then
    Result := '"' + prog + '"' + rest
  else
    Result := prog + rest;
end;
{$ELSE WIN64}
function Wow64ResolveCommandLine(const CommandLine: string): string;
begin
  Result := CommandLine;
end;
{$ENDIF WIN64}

{$ENDIF WINDOWS}

{$IFNDEF WIN64}
function Wow64Path(const Path: string): string;
begin
  Result := Path;
end;
{$ENDIF WIN64}

{$IFDEF WIN64}
function DetectWow64: boolean;
type
  TGetSystemWow64DirectoryW = function(lpBuffer: PWideChar; uSize: UINT): UINT; stdcall;
var
  fn: TGetSystemWow64DirectoryW;
  buf: array[0..MAX_PATH] of WideChar;
  n: UINT;
  wowdir: string;
begin
  Result := False;
  fn := TGetSystemWow64DirectoryW(GetProcAddress(GetModuleHandle('kernel32.dll'),
    'GetSystemWow64DirectoryW'));
  if not Assigned(fn) then
    exit;
  n := fn(@buf, MAX_PATH);
  if (n = 0) or (n >= MAX_PATH) then
    exit;
  wowdir := UTF8Encode(WideString(PWideChar(@buf)));
  // The directory is also missing in a Windows PE without the WOW64 component.
  Result := DirectoryExists(wowdir) and FileExists(GetWindowsDir + '\System32\wow64.dll');
end;

initialization
  HasWow64 := DetectWow64;
  FsViewIs32 := HasWow64;
  NativeArch := GetEnvW('PROCESSOR_ARCHITECTURE');
  NativePF := GetEnvW('ProgramFiles');
  NativeCPF := GetEnvW('CommonProgramFiles');
  X86PF := GetEnvW('ProgramFiles(x86)');
  X86CPF := GetEnvW('CommonProgramFiles(x86)');
  ApplyEnvironment(FsViewIs32);
{$ENDIF WIN64}

end.
