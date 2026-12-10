unit ostlhelp32;

{$mode delphi}

// Process32First and Process32Next with a correct TProcessEntry32 for the 64-bit
// target. The record of the JEDI API units has a size of 300 instead of 304 bytes
// on 64-bit Windows, so that Process32First fails with ERROR_BAD_LENGTH.
// Add this unit after the JEDI units to the uses clause. It is empty on other targets.

interface

{$IFDEF WIN64}
uses
  Windows;

{$PACKRECORDS C}

type
  TProcessEntry32 = record
    dwSize: DWORD;
    cntUsage: DWORD;
    th32ProcessID: DWORD;
    th32DefaultHeapID: ULONG_PTR;
    th32ModuleID: DWORD;
    cntThreads: DWORD;
    th32ParentProcessID: DWORD;
    pcPriClassBase: LONG;
    dwFlags: DWORD;
    szExeFile: array[0..MAX_PATH - 1] of AnsiChar;
  end;

function Process32First(hSnapshot: THandle; var lppe: TProcessEntry32): BOOL;
  stdcall; external 'kernel32.dll' name 'Process32First';
function Process32Next(hSnapshot: THandle; var lppe: TProcessEntry32): BOOL;
  stdcall; external 'kernel32.dll' name 'Process32Next';
{$ENDIF WIN64}

implementation

end.
