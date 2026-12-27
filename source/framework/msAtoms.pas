(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Every program and DLL with the VCL adds names to the global atom table of
Windows and removes them in its finalization. A process which is ended hard
leaves them there until the user logs off. The table has 16384 entries for all
programs. If it is full, buttons in new Delphi programs do not react any more.
-----------------------------------------------------------------------------*)

unit msAtoms;

interface

uses
  Winapi.Windows;

// Removes what a process has left. It must have ended, and its handles must
// still be open, otherwise the numbers can already belong to another one
procedure DeleteAtoms(AProcessId, AMainThreadId: DWORD);

implementation

uses
  System.SysUtils, System.StrUtils;

procedure DeleteAtoms(AProcessId, AMainThreadId: DWORD);
var
  Buffer: array [0 .. 255] of Char;
  Name, Process, Thread: string;
  I, Count: Integer;
begin
  // the names in Vcl.Controls and Vcl.Dialogs
  Process := Format('Delphi%.8X', [AProcessId]);
  Thread := Format('%.8X', [AMainThreadId]);
  for I := $C000 to $FFFF do
  begin
    if GlobalGetAtomName(I, Buffer, Length(Buffer)) = 0 then
      Continue;
    Name := Buffer;
    if not SameText(Name, Process) and
      not((StartsText('ControlOfs', Name) or StartsText('WndProcPtr', Name)) and
      (Length(Name) >= 26) and EndsText(Thread, Name)) then
      Continue;
    // every DLL has counted it once
    Count := 0;
    while (GlobalFindAtom(PChar(Name)) = I) and (Count < 1000) do
    begin
      GlobalDeleteAtom(I);
      Inc(Count);
    end;
  end;
end;

end.
