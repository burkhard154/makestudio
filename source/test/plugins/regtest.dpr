library regtest;

// Writes its call and its size of a pointer into a file next to the DLL

uses
  System.SysUtils, Winapi.Windows;

function Call(const AText: string): HRESULT;
var
  T: TextFile;
begin
  AssignFile(T, ChangeFileExt(GetModuleName(HInstance), '.txt'));
  Rewrite(T);
  WriteLn(T, AText + ' ' + IntToStr(SizeOf(Pointer) * 8));
  CloseFile(T);
  Result := S_OK;
end;

function DllRegisterServer: HRESULT; stdcall;
begin
  Result := Call('register');
end;

function DllUnregisterServer: HRESULT; stdcall;
begin
  Result := Call('unregister');
end;

exports
  DllRegisterServer, DllUnregisterServer;

begin
end.
