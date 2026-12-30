(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Finds errors and warnings in the output of a program. Only for tools which have
no other way to report them. Plugins and Make Studio use this unit.
-----------------------------------------------------------------------------*)

unit msMessageParser;

interface

type
  TToolMessage = record
    Kind: Integer; // EMessageKind: 0 = error, 1 = warning, 2 = hint
    Text: string;
    Code: string;
    Filename: string;
    Line: Integer;
  end;

// Delphi, in every language:  Unit1.pas(12) Error: E2003 Undeclared identifier
function ParseDelphiMessage(const ALine: string; out AMessage: TToolMessage)
  : Boolean;
// The usual formats of compilers:
//   file.cs(12,5): error CS1002: text     MSBuild, Visual C++, C#
//   file.c:12:5: warning: text            GCC, Clang, Python tools
//   Error on line 12 in file.iss: text    Inno Setup
//   Error in script "file.nsi" on line 12  NSIS
//   error: text
function ParseToolMessage(const ALine: string; out AMessage: TToolMessage)
  : Boolean;

implementation

uses
  System.SysUtils, System.RegularExpressions;

var
  Delphi, MsBuild, Gcc, Inno, Nsis, Plain: TRegEx;

function KindOf(const S: string): Integer;
begin
  if S.ToLower.Contains('error') then
    Result := 0
  else if S.ToLower.Contains('warning') then
    Result := 1
  else
    Result := 2;
end;

function ParseDelphiMessage(const ALine: string; out AMessage: TToolMessage)
  : Boolean;
var
  M: TMatch;
begin
  AMessage := Default (TToolMessage);
  // the letter of the number is the same in all languages
  M := Delphi.Match(ALine);
  Result := M.Success;
  if not Result then
    Exit;
  AMessage.Filename := M.Groups[1].Value;
  AMessage.Line := StrToIntDef(M.Groups[2].Value, 0);
  AMessage.Code := M.Groups[3].Value;
  AMessage.Text := M.Groups[4].Value;
  case AMessage.Code[1] of
    'W', 'X':
      AMessage.Kind := 1;
    'H':
      AMessage.Kind := 2;
  end;
end;

function ParseToolMessage(const ALine: string; out AMessage: TToolMessage)
  : Boolean;
var
  M: TMatch;
begin
  if ParseDelphiMessage(ALine, AMessage) then
    Exit(True);
  // long lines are data and not messages
  if Length(ALine) > 2000 then
    Exit(False);
  M := MsBuild.Match(ALine);
  if M.Success then
  begin
    AMessage.Filename := M.Groups[1].Value.Trim;
    AMessage.Line := StrToIntDef(M.Groups[2].Value, 0);
    AMessage.Kind := KindOf(M.Groups[3].Value);
    AMessage.Code := M.Groups[4].Value;
    AMessage.Text := M.Groups[5].Value;
    Exit(True);
  end;
  M := Gcc.Match(ALine);
  if M.Success then
  begin
    AMessage.Filename := M.Groups[1].Value.Trim;
    AMessage.Line := StrToIntDef(M.Groups[2].Value, 0);
    AMessage.Kind := KindOf(M.Groups[3].Value);
    AMessage.Text := M.Groups[4].Value;
    Exit(True);
  end;
  M := Inno.Match(ALine);
  if M.Success then
  begin
    AMessage.Line := StrToIntDef(M.Groups[1].Value, 0);
    AMessage.Filename := M.Groups[2].Value;
    AMessage.Text := M.Groups[3].Value;
    Exit(True);
  end;
  M := Nsis.Match(ALine);
  if M.Success then
  begin
    AMessage.Filename := M.Groups[1].Value;
    AMessage.Line := StrToIntDef(M.Groups[2].Value, 0);
    AMessage.Text := ALine.Trim;
    Exit(True);
  end;
  M := Plain.Match(ALine);
  Result := M.Success;
  if Result then
  begin
    AMessage.Kind := KindOf(M.Groups[1].Value);
    AMessage.Code := M.Groups[2].Value;
    AMessage.Text := M.Groups[3].Value;
  end;
end;

initialization

Delphi := TRegEx.Create
  ('^\s*(?:(.+?)\((\d+)\)\s+)?[^\s:()]+(?: [^\s:()]+)?:\s+([EFWHX]\d{4})\b:?\s+(.+)$');
MsBuild := TRegEx.Create('^\s*(?:\d+>)?((?:[A-Za-z]:)?[^:()]*?(?:\([^()\d][^()]*\)[^:()]*?)*)' +
  '(?:\((\d+)(?:[,-]\d+)*\))?\s*:\s+(?:[\w-]+ )?(error|warning)\s+([A-Za-z]{1,8}\d+)\s*:\s*(.+)$',
  [roIgnoreCase]);
Gcc := TRegEx.Create('^\s*((?:[A-Za-z]:)?[^:]+):(\d+)(?::\d+)?:\s+' +
  '((?:fatal )?error|warning|note)\s*:\s*(.+)$', [roIgnoreCase]);
Inno := TRegEx.Create('^Error on line (\d+) in (.+?): (.+)$');
Nsis := TRegEx.Create('^Error in (?:script|macro) "?([^"]+?)"? on line (\d+)');
Plain := TRegEx.Create('^\s*((?:fatal )?error|warning)(?:\s+([A-Za-z]{0,8}\d+))?\s*:\s*(.+)$',
  [roIgnoreCase]);

end.
