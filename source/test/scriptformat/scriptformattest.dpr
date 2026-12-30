(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Tests of the readable script format (*.ms).

  scriptformattest                          syntax tests only
  scriptformattest <list.txt> [<folder>]    also convert all scripts of a list
                                            and compare them (one path per line)

Every script is converted, read back and compared twice: the parameters in the
file, and the parameters which the commands return after loading. For the
second comparison the program must be in the folder of the plugins.
Exit code: 0 = successful, 1 = error
-----------------------------------------------------------------------------*)

program scriptformattest;

{$APPTYPE CONSOLE}
{$R ..\..\framework\makestudio.tlb}

uses
  Winapi.Windows, System.SysUtils, System.Classes, System.StrUtils, System.IOUtils,
  makestudio_TLB, msExtensions, msProgram, msGlobals, msUtils, msScriptFormat, msForEach;

const
  Head = 'makestudio 5'#10;

var
  Failed: Integer;

procedure AddLogLine(S: string);
begin
end;

procedure AddLogLines(sl: TStringList);
begin
end;

procedure NoLog;
begin
end;

procedure Fail(const AName, AMessage: string);
begin
  Inc(Failed);
  Writeln('FAILED  ', AName, ': ', AMessage);
end;

function ShowCommand(ACommand: TScriptCommand): string;
var
  P: TScriptParam;
begin
  Result := ACommand.Identifier;
  if ACommand.Disabled then
    Result := Result + '|off';
  if ACommand.IgnoreError then
    Result := Result + '|ignore';
  if ACommand.SaveResult <> '' then
    Result := Result + '|SaveResult=' + ACommand.SaveResult;
  if ACommand.HasCaption then
    Result := Result + '|Caption=' + ACommand.Caption;
  for P in ACommand.Params do
    Result := Result + '|' + P.Name + '=' + P.Value;
  Result := Result.Replace(#13#10, '~');
end;

// Reads one or more commands and compares them with the expected parameters
procedure TestRead(const AText: string; const AExpected: array of string);
var
  Script: TScriptProgram;
  I: Integer;
begin
  Script := TScriptProgram.Create;
  try
    try
      Script.ReadScript(Head + AText, 'C:\scripts\test');
      if Script.Count <> Length(AExpected) then
        Fail(AText, Format('%d commands', [Script.Count]))
      else
        for I := 0 to Script.Count - 1 do
          if ShowCommand(Script[I]) <> AExpected[I] then
            Fail(AText, sLineBreak + '  ' + ShowCommand(Script[I]) +
              sLineBreak + '  ' + AExpected[I]);
    except
      on E: Exception do
        Fail(AText, E.Message);
    end;
  finally
    Script.Free;
  end;
end;

procedure TestError(const AText: string; ALine: Integer;
  const AMessage: string; const AHead: string = Head);
var
  Script: TScriptProgram;
begin
  Script := TScriptProgram.Create;
  try
    try
      Script.ReadScript(AHead + AText, 'C:\scripts\test');
      Fail(AText, 'no error');
    except
      on E: EScriptError do
        if (E.Line <> ALine) or not ContainsText(E.Message, AMessage) then
          Fail(AText, E.Message);
    end;
  finally
    Script.Free;
  end;
end;

// Old format -> expected text without the first two lines -> old format
procedure TestWrite(const AOld, AExpected: string);
var
  Script, Again: TScriptProgram;
  Lines: TStringList;
  Text: string;
  I: Integer;
begin
  Script := TScriptProgram.Create;
  Again := TScriptProgram.Create;
  Lines := TStringList.Create;
  try
    try
      Lines.Text := AOld.Replace('|', #13#10);
      Script.ReadOld(Lines);
      Text := Script.WriteScript('C:\scripts\test');
      Again.ReadScript(Text, 'C:\scripts\test');
      if Again.WriteScript('C:\scripts\test') <> Text then
        Fail(AOld, 'different if it is written again');
      I := Pos(#13#10#13#10, Text);
      Text := Copy(Text, I + 4).Replace(#13#10, #10);
      if Text <> AExpected then
        Fail(AOld, sLineBreak + Text + sLineBreak + AExpected);
    except
      on E: Exception do
        Fail(AOld, E.Message);
    end;
  finally
    Lines.Free;
    Again.Free;
    Script.Free;
  end;
end;

// The dialog of "for each" must not change the entries
procedure TestEntries(const AEntries: TArray<string>; const AText: string);
var
  Text: string;
begin
  Text := EntriesToText(AEntries);
  if Text.Replace(sLineBreak, '~') <> AText then
    Fail(AText, Text);
  if string.Join('|', TextToEntries(Text)) <> string.Join('|', AEntries) then
    Fail(AText, string.Join('|', TextToEntries(Text)));
  if Length(TextToEntries(Text)) <> Length(AEntries) then
    Fail(AText, 'number of entries');
end;

const
  SetTail = '|Versionfilename=|DateTimeFormat=YYYY-MM-DD HH:MM:SS' +
    '|VersionFormat=%V1.%V2.%V3.%V4|ReplaceVars=1';

procedure SyntaxTests;
begin
  // commands, comments and settings
  TestRead('', []);
  TestRead('# hello'#10'#'#10'#  two'#10'off # no', ['command.comment|Value=hello',
    'command.comment|Value=', 'command.comment|Value= two',
    'command.comment|off|Value=no']);
  TestRead('TRY'#10'Except'#10'finally'#10'end', ['block.try', 'block.except',
    'block.finally', 'block.end']);
  TestError('batch "a"'#10'warnings: ignore', 3, 'errors');
  TestError('batch "a"'#10'warnings: errors'#10'warnings: errors', 4, 'warnings');
  TestRead('off include "a.jmk"'#10'on-error: continue',
    ['block.include|off|ignore|Filename=C:\scripts\test\a.jmk']);
  TestRead('raise "say ""hello""" code: 5',
    ['command.raise|Message=say "hello"|Code=5']);
  TestRead('raise', ['command.raise|Message=|Code=1']);
  // parameters behind a comment belong to the command in front of it
  TestRead('raise "x"'#10'# why'#10'  code: 7',
    ['command.raise|Message=x|Code=7', 'command.comment|Value=why']);

  // paths
  TestRead('include "..\b.jmk"', ['block.include|Filename=C:\scripts\b.jmk']);
  TestRead('include "D:\b.jmk"', ['block.include|Filename=D:\b.jmk']);
  TestRead('include "\\srv\b.jmk"', ['block.include|Filename=\\srv\b.jmk']);
  TestRead('include "%X%\b.jmk"', ['block.include|Filename=%X%\b.jmk']);
  TestRead('include ".\%X%\b.jmk"',
    ['block.include|Filename=C:\scripts\test\%X%\b.jmk']);
  TestRead('include Filename: "b.jmk"', ['block.include|Filename=b.jmk']);

  // conditions and loops
  TestRead('if A >= 5', ['block.if|Condition=3|Varname=A|Value=5']);
  TestRead('if A="x y"', ['block.if|Condition=0|Varname=A|Value=x y']);
  TestRead('while A contains "x"',
    ['block.while|Condition=6|Varname=A|Value=x']);
  TestRead('if file-exists F', ['block.if|Condition=8|Varname=F|Value=']);
  TestRead('for N = -1 to 3', ['block.for|Varname=N|StartValue=-1|EndValue=3']);

  TestRead('for each F in FILES',
    ['block.foreach|Varname=F|Source=0|Value=FILES|Subfolders=0|' +
    'OnlyNew=|Key=|ForgetMissing=0|MinAge=0|KeepGoing=0|EntryCount=0']);
  TestRead('For Each F In [ "a" '#10'  "%B%", "c" ]',
    ['block.foreach|Varname=F|Source=1|Value=|Subfolders=0|' +
    'OnlyNew=|Key=|ForgetMissing=0|MinAge=0|KeepGoing=0|EntryCount=3|' +
    'Entry1=a|Entry2=%B%|Entry3=c']);
  TestRead('for each F in files("..\*.dpk")'#10'  subfolders: true',
    ['block.foreach|Varname=F|Source=2|Value=C:\scripts\*.dpk|Subfolders=1|' +
    'OnlyNew=|Key=|ForgetMissing=0|MinAge=0|KeepGoing=0|' +
    'EntryCount=0']);
  TestRead('for each F in folders( "%X%\*" )',
    ['block.foreach|Varname=F|Source=3|Value=%X%\*|Subfolders=0|' +
    'OnlyNew=|Key=|ForgetMissing=0|MinAge=0|KeepGoing=0|EntryCount=0']);
  TestEntries(nil, '');
  TestEntries(['a b', '%B%', 'c "d"'], 'a b~%B%~c "d"~');
  TestEntries(['', ' a ', '', ''], '""~" a "~""~""~');
  TestEntries(['"', '""', '"a"', '"a" b "c"', ' "'],
    '""""~""""""~"""a"""~"""a"" b ""c"""~" """~');
  // typed by the user
  if string.Join('|', TextToEntries(#13#10' a '#13#10#13#10'"a" "b"'#13#10 +
    '"'#13#10'"C:\x y"')) <> 'a|"a" "b"|"|C:\x y' then
    Fail('TextToEntries', 'typed text');
  // variables with the names of the new words
  TestRead('for each = 1 to 2',
    ['block.for|Varname=each|StartValue=1|EndValue=2']);
  TestRead('for each F in files("in\*.csv")'#10'  only-new: "in.done"'#10 +
    '  min-age: 60'#10'  keep-going: true',
    ['block.foreach|Varname=F|Source=2|Value=C:\scripts\test\in\*.csv|' +
    'Subfolders=0|OnlyNew=C:\scripts\test\in.done|Key=|ForgetMissing=0|' +
    'MinAge=60|KeepGoing=1|EntryCount=0']);
  TestRead('for each F in FILES'#10'  only-new: "%X%\a"'#10'  key: "id"'#10 +
    '  forget-missing: true',
    ['block.foreach|Varname=F|Source=0|Value=FILES|Subfolders=0|' +
    'OnlyNew=%X%\a|Key=id|ForgetMissing=1|MinAge=0|KeepGoing=0|EntryCount=0']);
  TestRead('for each files in files',
    ['block.foreach|Varname=files|Source=0|Value=files|Subfolders=0|' +
    'OnlyNew=|Key=|ForgetMissing=0|MinAge=0|KeepGoing=0|' +
    'EntryCount=0']);

  // variables
  TestRead('set A = "x"', ['jvcsmak.setvariable|Operation=0|Varname=A|' +
    'DataType=0|Value=x|Append=0' + SetTail]);
  TestRead('set A += "x"'#10'  replace-vars: false',
    ['jvcsmak.setvariable|Operation=0|Varname=A|DataType=0|Value=x|Append=1' +
    SetTail.Replace('Vars=1', 'Vars=0')]);
  TestRead('set A = 5', ['jvcsmak.setvariable|Operation=0|Varname=A|' +
    'DataType=2|Value=5|Append=0' + SetTail]);
  TestRead('set A = true', ['jvcsmak.setvariable|Operation=0|Varname=A|' +
    'DataType=1|Value=true|Append=0' + SetTail]);
  TestRead('set A = now("YYYY")', ['jvcsmak.setvariable|Operation=5|' +
    'Varname=A|DataType=0|Value=|Append=0|Versionfilename=|' +
    'DateTimeFormat=YYYY|VersionFormat=%V1.%V2.%V3.%V4|ReplaceVars=0']);
  TestRead('set A = file-version("a.exe")'#10'  format: "%V1"',
    ['jvcsmak.setvariable|Operation=6|Varname=A|DataType=0|Value=|Append=0|' +
    'Versionfilename=C:\scripts\test\a.exe|' +
    'DateTimeFormat=YYYY-MM-DD HH:MM:SS|VersionFormat=%V1|ReplaceVars=0']);

  // lists
  TestRead('set L = ["a" "%B%"]', ['command.setlist|Append=0|Varname=L|' +
    'Source=1|Value=|Subfolders=0|EntryCount=2|Entry1=a|Entry2=%B%']);
  TestRead('set L += [ ]', ['command.setlist|Append=1|Varname=L|Source=1|' +
    'Value=|Subfolders=0|EntryCount=0']);
  TestRead('set L=files("..\*.pas") subfolders: true',
    ['command.setlist|Append=0|Varname=L|Source=2|Value=C:\scripts\*.pas|' +
    'Subfolders=1|EntryCount=0']);
  TestRead('Set L += Folders( "%X%\*" )', ['command.setlist|Append=1|' +
    'Varname=L|Source=3|Value=%X%\*|Subfolders=0|EntryCount=0']);
  TestRead('set N = count( L )', ['command.setlist|Append=0|Varname=N|' +
    'Source=0|Value=L|Subfolders=0|EntryCount=0']);

  // input with several lines
  TestRead('input A = ""'#10'  type: lines', ['command.input|Varname=A|' +
    'HasDefault=1|Value=|DataType=lines|Description=|ValueCount=0']);

  // secret
  TestRead('secret A', ['command.secret|Varname=A|SecretName=|UserVariable=|' +
    'Description=|Optional=0']);
  TestRead('Secret A from "b c" user: D'#10'description: "x"',
    ['command.secret|Varname=A|SecretName=b c|UserVariable=D|Description=x|Optional=0']);
  TestRead('secret A user: D', ['command.secret|Varname=A|SecretName=|' +
    'UserVariable=D|Description=|Optional=0']);
  TestRead('secret A optional: true', ['command.secret|Varname=A|' +
    'SecretName=|UserVariable=|Description=|Optional=1']);

  // result of a command
  TestRead('batch "x"'#10'result: TAG', ['jvcsutils.batchinternal|SaveResult=TAG|' +
    'CheckExitCode=1|FindMessages=0|ReplaceVars=1|BatchLineCount=1|BatchLine1=x']);
  TestRead('my.command'#10'"result": "a" result: B', ['my.command|SaveResult=B|result=a']);

  // run
  TestRead('run "..\a.ms"', ['command.run|Filename=C:\scripts\a.ms|' +
    'InputCount=0|ResultCount=0']);
  TestRead('run "%X%\a.ms"'#10'inputs: ["A" -> "x\y" "B" -> "%C%"]'#10 +
    'results: ["R" -> "S"]', ['command.run|Filename=%X%\a.ms|InputCount=2|' +
    'InputName1=A|InputName2=B|InputValue1=x\y|InputValue2=%C%|' +
    'ResultCount=1|ResultName1=R|ResultVariable1=S']);

  // other programs
  TestRead('program "a\b.exe"'#10'arguments: ["x y" "%C%"]',
    ['command.program|Filename=a\b.exe|ArgumentCount=2|Argument1=x y|' +
    'Argument2=%C%|InputCount=0|ResultCount=0|FindMessages=0']);
  TestRead('python """'#10'  if a:'#10'    b'#10'  """',
    ['command.python|CodeLineCount=2|CodeLine1=if a:|CodeLine2=  b|Version=|' +
    'InputCount=0|ResultCount=0|FindMessages=0']);
  TestRead('python-file "a.py" version: "3.10"',
    ['command.pythonfile|Filename=C:\scripts\test\a.py|Version=3.10|' +
    'InputCount=0|ResultCount=0|FindMessages=0']);
  TestRead('powershell "1"', ['command.powershell|CodeLineCount=1|' +
    'CodeLine1=1|Version=5|InputCount=0|ResultCount=0|FindMessages=0']);
  TestRead('powershell-file "a.ps1" version: 7 results: ["R" -> "S"]',
    ['command.powershellfile|Filename=C:\scripts\test\a.ps1|Version=7|' +
    'InputCount=0|ResultCount=1|ResultName1=R|ResultVariable1=S|FindMessages=0']);

  // inputs and results
  TestRead('input A', ['command.input|Varname=A|HasDefault=0|Value=|' +
    'DataType=text|Description=|ValueCount=0']);
  TestRead('Input A="5" description: "x"', ['command.input|Varname=A|' +
    'HasDefault=1|Value=5|DataType=text|Description=x|ValueCount=0']);
  TestRead('input A = -5', ['command.input|Varname=A|HasDefault=1|Value=-5|' +
    'DataType=number|Description=|ValueCount=0']);
  TestRead('input A = true'#10'input B type: folder', ['command.input|' +
    'Varname=A|HasDefault=1|Value=true|DataType=bool|Description=|' +
    'ValueCount=0', 'command.input|Varname=B|HasDefault=0|Value=|' +
    'DataType=folder|Description=|ValueCount=0']);
  TestRead('input A = 5'#10'  type: text'#10'  values: ["5" "6"]',
    ['command.input|Varname=A|HasDefault=1|Value=5|DataType=text|' +
    'Description=|ValueCount=2|Value1=5|Value2=6']);
  TestRead('result A'#10'  description: "x"',
    ['command.result|Varname=A|Description=x']);

  // longer text
  TestRead('any.command'#10'  Text: """'#10'    a'#10#10'      b'#10'    """',
    ['any.command|Text=a~~  b']);
  TestRead('any.command'#10'  Text: """"'#10'  """'#10'  """"',
    ['any.command|Text="""']);
  TestRead('any.command "odd name": "x"', ['any.command|odd name=x']);

  // descriptions of the plugins
  TestRead('batch """'#10'  a'#10#10'  """', ['jvcsutils.batchinternal|' +
    'CheckExitCode=1|FindMessages=0|ReplaceVars=1|BatchLineCount=2|BatchLine1=a|BatchLine2=']);
  TestRead('delphi.install "a.dpk"', ['Delphi32.Module|' +
    'Filename=C:\scripts\test\a.dpk|Action=1|CompilerSwitch=|OutputDir=|' +
    'SearchPathCount=1|SearchPath1=C:\scripts\test|AllPlattforms=False|' +
    'EnglishLibrary=False']);
  TestRead('delphi.searchpath ['#10'  "a"'#10'  "b" ]'#10'all-platforms: true',
    ['Delphi32.Module|Filename=|Action=7|CompilerSwitch=|OutputDir=|' +
    'SearchPathCount=2|SearchPath1=C:\scripts\test\a|' +
    'SearchPath2=C:\scripts\test\b|AllPlattforms=True']);
  TestRead('delphi.version 13', ['Delphi32.SetDelphiVersion|Delphiversion=23']);
  TestRead('copy [ "a" -> "..\b" ]', ['jvcsutils.CopyFilesModule|FileCount=1|' +
    'Source1=C:\scripts\test\a|Target1=C:\scripts\b']);

  // errors with the number of the line
  TestError('', 1, 'first line', 'makestudio'#10);
  TestError('', 1, 'first line', ''#10);
  TestError('', 1, 'newer', 'makestudio 6'#10);
  TestError('code: 5', 2, 'does not belong');
  TestError('raise "x"'#10'  kode: 5', 3, 'kode');
  TestError('raise "x'#10, 2, 'closing quote');
  TestError('raise "x" "y"', 2, 'Unexpected');
  TestError('raise "x"'#10'code: 1'#10'code: 1', 4, 'twice');
  TestError('raise "x"'#10'code: "1"', 3, 'number');
  TestError('raise "x" # no', 2, 'Unexpected');
  TestError('raise "x"'#10'on-error: stop', 3, 'continue');
  TestError('include a.jmk', 2, 'quotes');
  TestError('include C:\a.jmk', 2, 'quotes');
  TestError('if A == 5', 2, 'operator');
  TestError('if A = x', 2, 'quotes');
  TestError('set A = 2.5', 2, 'Decimal');
  TestError('set A += 5', 2, 'quotes');
  TestError('set A = later("x")', 2, 'Unexpected');
  TestError('set A = ["a"', 2, 'closing');
  TestError('set A = [a]', 2, 'quotes');
  TestError('set A = [ "a" -> "b" ]', 2, '->');
  TestError('set A = files(a)', 2, 'quotes');
  TestError('set A = files("a"', 2, '")"');
  TestError('set A = count("a")', 2, 'name');
  TestError('set A = count(B', 2, '")"');
  TestError('set A += count(B)', 2, 'Unexpected');
  TestError('set A = ["a"]'#10'replace-vars: true', 3, 'replace-vars');
  TestError('input', 2, 'name');
  TestError('mkdir ["a"]'#10'result: A', 3, 'no result');
  TestError('batch "a" result: A result: B', 2, 'twice');
  TestError('batch "a" result: "A"', 2, 'name');
  TestError('run "a" inputs: ["A"]', 2, '->');
  TestError('input "A"', 2, 'name');
  TestError('input A =', 2, 'missing');
  TestError('input A = x', 2, 'quotes');
  TestError('input A = ["a"]', 2, 'list');
  TestError('input A'#10'type: date', 3, 'Possible values');
  TestError('input A'#10'default: 1', 3, 'default');
  TestError('result A = 1', 2, 'Unexpected');
  TestError('secret', 2, 'name');
  TestError('secret A = "x"', 2, 'must not be in the script');
  TestError('secret A from b', 2, 'quotes');
  TestError('secret A from', 2, 'quotes');
  TestError('secret A user: "b c"', 2, 'name');
  TestError('secret A optional: yes', 2, 'expected');
  TestError('for each F', 2, '"in"');
  TestError('for each F = 1 to 3', 2, '"in"');
  TestError('for each in FILES', 2, '"in"');
  TestError('for each F in', 2, 'list in [ ]');
  TestError('for each F in "a"', 2, 'list in [ ]');
  TestError('for each F in lines("a")', 2, 'list in [ ]');
  TestError('for each F in files(a)', 2, 'quotes');
  TestError('for each F in files("a"', 2, '")"');
  TestError('for each F in files("a") files("b")', 2, 'Unexpected');
  TestError('for each F in ['#10'"a"', 2, 'closing');
  TestError('for each F in [ "a" -> "b" ]', 2, '->');
  TestError('end "x"', 2, 'main value');
  TestError('batch """'#10'  a', 2, 'closing');
  TestError('batch """'#10' a'#10'  """', 3, 'indented');
  TestError('delphi.searchpath ['#10'"a"', 2, 'closing');
  TestError('delphi.searchpath ['#10'# a'#10']', 3, 'Comments');
  TestError('delphi.searchpath "a"', 2, 'list');
  TestError('delphi.version 99', 2, 'Possible values');
  TestError('copy [ "a" ]', 2, 'target');
  TestError('copy [ "a" -> "b" "c" ]', 2, 'target');

  // writing
  TestWrite('begin block.if|Condition=1|Varname=A|Value=2|end|' +
    'begin command.raise|Caption=raise|Message=x|Code=3|end|' +
    'begin block.else|end|begin command.comment|Value=c|end|begin block.end|end',
    'if A > 2'#10'  raise "x"'#10'    code: 3'#10'else'#10'  # c'#10'end'#10);
  TestWrite('begin block.foreach|Varname=F|Source=2|' +
    'Value=C:\scripts\test\src\*.dpk|Subfolders=1|EntryCount=0|end|' +
    'begin block.foreach|Varname=G|Source=1|Value=|Subfolders=0|EntryCount=2|' +
    'Entry1=a|Entry2=b "c"|end|begin block.end|end|begin block.end|end',
    'for each F in files("src\*.dpk")'#10'  subfolders: true'#10#10 +
    '  for each G in ['#10'    "a"'#10'    "b ""c"""'#10'  ]'#10 +
    '  end'#10'end'#10);
  TestWrite('begin block.foreach|Varname=F|Source=0|Value=FILES|' +
    'Subfolders=0|EntryCount=0|end|begin block.end|end',
    'for each F in FILES'#10'end'#10);
  TestWrite('begin command.setlist|Append=1|Varname=L|Source=1|Value=|' +
    'Subfolders=0|EntryCount=1|Entry1=a|end|begin command.setlist|Append=0|' +
    'Varname=L|Source=2|Value=C:\scripts\test\*.pas|Subfolders=1|' +
    'EntryCount=0|end|begin command.setlist|Append=0|Varname=N|Source=0|' +
    'Value=L|Subfolders=0|EntryCount=0|end',
    'set L += ['#10'  "a"'#10']'#10#10'set L = files("*.pas")'#10 +
    '  subfolders: true'#10#10'set N = count(L)'#10);
  TestWrite('begin my.command|SaveResult=B|Result=a|end',
    'my.command'#10'  "Result": "a"'#10'  result: B'#10);
  TestWrite('begin command.secret|Varname=A|SecretName=b|UserVariable=C|' +
    'Description=|Optional=1|end|begin command.secret|Varname=B|SecretName=|' +
    'UserVariable=|Description=x|Optional=0|end',
    'secret A from "b"'#10'  user: C'#10'  optional: true'#10#10'secret B'#10'  description: "x"'#10);
  TestWrite('begin command.run|Filename=C:\scripts\test\a.ms|InputCount=1|' +
    'InputName1=A|InputValue1=C:\scripts\test\"x"|ResultCount=0|end',
    'run "a.ms"'#10'  inputs: ['#10 +
    '    "A" -> "C:\scripts\test\""x"""'#10'  ]'#10);
  TestWrite('begin command.python|CodeLineCount=3|CodeLine1=if a:|' +
    'CodeLine2=    b("""x""")|CodeLine3=|Version=|InputCount=1|InputName1=A|' +
    'InputValue1=|ResultCount=0|end',
    'python """"'#10'  if a:'#10'      b("""x""")'#10#10'  """"'#10 +
    '  inputs: ['#10'    "A" -> ""'#10'  ]'#10);
  TestWrite('begin command.powershell|CodeLineCount=1|CodeLine1=1|Version=7|' +
    'InputCount=0|ResultCount=0|end|begin command.program|Filename=a|' +
    'ArgumentCount=0|InputCount=0|ResultCount=0|end',
    'powershell """'#10'  1'#10'  """'#10'  version: 7'#10#10'program "a"'#10);
  TestRead('ai.ask "Sum up"'#10'  text: """'#10'    a'#10'      b'#10 +
    '    """'#10'  save-as: "x.txt"'#10'  result: A',
    ['command.aiask|SaveResult=A|TaskLineCount=1|TaskLine1=Sum up|TextLineCount=2|' +
    'TextLine1=a|TextLine2=  b|Filename=|SaveAs=C:\scripts\test\x.txt|' +
    'Service=|Model=|MaxSize=200000|Timeout=300|ResultCount=0']);
  TestWrite('begin command.aiask|TaskLineCount=1|TaskLine1=a "b"|' +
    'TextLineCount=0|Filename=C:\scripts\test\in.txt|SaveAs=|Service=|Model=|' +
    'MaxSize=200000|Timeout=300|ResultCount=0|end',
    'ai.ask "a ""b"""'#10'  file: "in.txt"'#10);
  TestWrite('begin command.aiextract|TaskLineCount=2|TaskLine1=a|' +
    'TaskLine2=b|TextLineCount=1|TextLine1=%T%|Filename=|FieldLineCount=2|' +
    'FieldLine1=a: text|FieldLine2=b: number, x|IsList=1|Service=local|Model=m|' +
    'MaxSize=5|Timeout=6|ResultCount=1|ResultName1=TOKENS|ResultVariable1=T|' +
    'end', 'ai.extract """'#10'  a'#10'  b'#10'  """'#10'  text: "%T%"'#10 +
    '  fields: """'#10'    a: text'#10'    b: number, x'#10'    """'#10 +
    '  list: true'#10'  service: "local"'#10'  model: "m"'#10 +
    '  max-size: 5'#10'  timeout: 6'#10 +
    '  results: ['#10'    "TOKENS" -> "T"'#10'  ]'#10);
  TestWrite('begin command.input|Varname=A|HasDefault=1|Value=|DataType=text|' +
    'Description=|ValueCount=0|end|begin command.input|Varname=B|HasDefault=1|' +
    'Value=%A%|DataType=number|Description=|ValueCount=0|end|' +
    'begin command.input|Varname=C|HasDefault=1|Value=7|DataType=number|' +
    'Description=|ValueCount=0|end|begin command.input|Varname=D|' +
    'HasDefault=1|Value=7|DataType=text|Description=d|ValueCount=1|Value1=7|' +
    'end|begin command.input|Varname=E|HasDefault=0|Value=|DataType=file|' +
    'Description=|ValueCount=0|end|begin command.result|Varname=F|' +
    'Description=|end',
    'input A = ""'#10'input B = "%A%"'#10'  type: number'#10#10 +
    'input C = 7'#10'input D = "7"'#10'  description: "d"'#10 +
    '  values: ['#10'    "7"'#10'  ]'#10#10'input E'#10'  type: file'#10#10 +
    'result F'#10);
  // relative to an unknown folder, or no valid name of a variable
  TestWrite('begin block.foreach|Varname=F|Source=2|Value=a\*|Subfolders=0|' +
    'EntryCount=0|end', 'block.foreach'#10'  Varname: "F"'#10'  Source: "2"'#10 +
    '  Value: "a\*"'#10'  Subfolders: "0"'#10'  EntryCount: "0"'#10);
  TestWrite('begin block.foreach|Varname=F|Source=0|Value=A B|Subfolders=0|' +
    'EntryCount=0|end', 'block.foreach'#10'  Varname: "F"'#10'  Source: "0"'#10 +
    '  Value: "A B"'#10'  Subfolders: "0"'#10'  EntryCount: "0"'#10);
  // the option for the exit code did not exist before version 4.2
  TestWrite('begin jvcsutils.batchinternal|Caption=x|ReplaceVars=1|' +
    'BatchLineCount=3|BatchLine1=a|BatchLine2=|BatchLine3=  b|end',
    'batch """'#10'  a'#10#10'    b'#10'  """'#10'  check-exit-code: false'#10);
  // relative to the Delphi project, not to the script
  TestWrite('begin Delphi32.Module|Filename=C:\scripts\test\a.dpr|Action=8|' +
    'OutputDir=..\bin|SearchPathCount=0|end',
    'delphi.compile "a.dpr"'#10'  OutputDir: "..\bin"'#10);
  TestWrite('begin block.include|Filename=C:\scripts\test\%X%\a.jmk|end',
    'include ".\%X%\a.jmk"'#10);
  TestWrite('begin block.include|Filename=C:\scripts2\a.jmk|end',
    'include "C:\scripts2\a.jmk"'#10);
  // without a description, or if a parameter is not known
  TestWrite('begin my.command|Caption=c|Ignore=-1|A="|B=""x""|end',
    'off my.command'#10'  A: """'#10'    "'#10'    """'#10 +
    '  B: """""x"""""'#10'  caption: "c"'#10);
  TestWrite('begin block.end|IsIgnored=0|end', 'block.end'#10 +
    '  IsIgnored: "0"'#10);
  TestWrite('begin command.comment|Value=trailing |end', '# trailing '#10);
end;

// The state of the commands after loading, without the exceptions of the format
function LoadedState(const AFilename: string; out AState: string): Boolean;
var
  Lines: TStringList;
  Script: TScriptProgram;
  Command: TScriptCommand;
  P: TScriptParam;
  Value: string;
  Plain: Boolean;
begin
  AState := '';
  Result := Programhandler.LoadFromFile(AFilename);
  if not Result then
    Exit;
  Lines := TStringList.Create;
  Script := TScriptProgram.Create;
  try
    Programhandler.SaveToStrings(Lines);
    Script.ReadOld(Lines);
    for Command in Script do
    begin
      AState := AState + Command.Identifier + IfThen(Command.Disabled, ' off') +
        IfThen(Command.IgnoreError, ' ignore') + #10;
      // former default captions are replaced by the current ones
      Value := Command.Caption;
      if MatchStr(Value, ['Set Delphi32 Version', 'Delphi32 Version setzten']) then
        Value := 'Set Delphi Version'
      else if Value = 'Check Delphi32 Version' then
        Value := 'Check Delphi Version'
      else if Value = 'Versionsresourcen bearbeiten' then
        Value := 'Edit Version Resource'
      else if Value = 'Verzeichnisse erstellen' then
        Value := 'Create directories';
      AState := AState + '  ' + Value + #10;
      // nothing to replace without "%"
      Plain := SameText(Command.Identifier, 'jvcsmak.setvariable') and
        Command.FindParam('Operation', Value) and (Value = '0') and
        Command.FindParam('Append', Value) and not StrToBoolDef(Value, True) and
        Command.FindParam('Value', Value) and not Value.Contains('%');
      for P in Command.Params do
        if not Plain or (P.Name <> 'ReplaceVars') then
          AState := AState + '  ' + P.Name + '=' + P.Value + #10;
    end;
  finally
    Script.Free;
    Lines.Free;
  end;
end;

function FirstDifference(const A, B: string): string;
var
  X, Y: TArray<string>;
  I: Integer;
begin
  X := A.Split([#10]);
  Y := B.Split([#10]);
  for I := 0 to High(X) do
    if (I > High(Y)) or not SameText(X[I], Y[I]) then
    begin
      Result := '"' + X[I] + '" -> "';
      if I <= High(Y) then
        Result := Result + Y[I];
      Exit(Result + '"');
    end;
  Result := 'more lines';
end;

// AExpected: no error, the target must exist only in this case
procedure TestToOld(const AFolder, AText: string; AExpected: Boolean);
var
  Source, Target: string;
  Success: Boolean;
begin
  Source := TPath.Combine(AFolder, 'scriptformat-old.ms');
  Target := ChangeFileExt(Source, '.jmk');
  TFile.WriteAllText(Source, Head + AText);
  DeleteFile(Target);
  try
    ConvertScriptFile(Source, Target);
    Success := True;
  except
    on EScriptError do
      Success := False;
  end;
  if (Success <> AExpected) or (FileExists(Target) <> AExpected) then
    Fail(AText, 'converted to the old format');

  // the same in the editor
  DeleteFile(Target);
  Programhandler.LoadFromFile(Source);
  try
    Success := Programhandler.SaveToFile(Target);
  except
    on EScriptError do
      Success := False;
  end;
  if (Success <> AExpected) or (FileExists(Target) <> AExpected) then
    Fail(AText, 'saved in the old format');
  DeleteFile(Source);
  DeleteFile(Target);
end;

// Unknown commands: the file can be edited, but nothing is executed
procedure TestUnknown(const AFilename, AText: string; AExpected: Boolean);
begin
  TFile.WriteAllText(AFilename, AText);
  VarHandler.SetVar('RAN', 'no');
  if not Programhandler.LoadFromFile(AFilename) then
    Fail(AText, 'cannot be loaded')
  else if Programhandler.CheckSyntax <> AExpected then
    Fail(AText, 'check of the syntax')
  else if (Programhandler.Execute <> AExpected) or
    ((VarHandler.GetVar('RAN') = 'yes') <> AExpected) then
    Fail(AText, 'execution');
  DeleteFile(AFilename);
end;

// Commands of missing plugins must be saved without a change
procedure EditorTests(const AFolder: string);
const
  Unknown = 'begin missing.command|  Caption=c|  Ignore=-1|  IgnoreError=-1|' +
    '  SaveResult=V|  File=C:\a.txt|  Odd= x=y |end|begin missing.other|  Ignore=0|  A=|end';
var
  Lines, Saved: TStringList;
  Filename: string;
begin
  Lines := TStringList.Create;
  Saved := TStringList.Create;
  try
    Filename := TPath.Combine(AFolder, 'scriptformat-test.jmk');
    Lines.Text := '{796D9287-1850-46A8-9C28-24E627FBC446} Version=3'#13#10 +
      string(Unknown).Replace('|', #13#10);
    Lines.SaveToFile(Filename);
    Programhandler.LoadFromFile(Filename);
    Programhandler.SaveToFile(Filename);
    Saved.LoadFromFile(Filename);
    if Saved.Text <> Lines.Text then
      Fail('missing plugin', sLineBreak + Saved.Text);

    // after an error the name of the last file must be forgotten
    TFile.WriteAllText(Filename + '.ms', 'makestudio 5'#10'raise "x');
    if Programhandler.LoadFromFile(Filename + '.ms') or
      (Programhandler.Filename <> '') or (Programhandler.Count > 0) then
      Fail('file with an error', Programhandler.Filename);
    DeleteFile(Filename);
    DeleteFile(Filename + '.ms');

    TestUnknown(Filename + '.ms', Head + 'set RAN = "yes"'#10'no.command',
      False);
    TestUnknown(Filename + '.ms', Head + 'set RAN = "yes"'#10'off no.command',
      True);
    // old files work as before if the command is not reached
    TestUnknown(Filename, string('begin jvcsmak.setvariable|Varname=RAN|' +
      'Value=yes|Operation=0|end|begin block.if|Condition=0|Varname=RAN|' +
      'Value=no|end|begin no.command|end|begin block.end|end|')
      .Replace('|', #13#10), True);

    TestToOld(AFolder, 'raise "x"', True);
    TestToOld(AFolder, 'no.command'#10'  caption: "x"', True);
    TestToOld(AFolder, 'no.command'#10'  caption: """'#10'  a'#10'  end'#10 +
      '  """', False);
    TestToOld(AFolder, 'no.command'#10'  Text: """'#10'  a'#10'  b'#10 +
      '  """', False);
  finally
    Saved.Free;
    Lines.Free;
  end;
end;

// Where a new command goes, ASelected is the index of the selected command
procedure TestNew(const AFolder, AText: string; ASelected: Integer;
  const AIdentifier: string; AExpected: Integer);
var
  Lines: TStringList;
  Command: TCommand;
  Filename: string;
  I: Integer;
begin
  Filename := TPath.Combine(AFolder, 'scriptformat-new.ms');
  Lines := TStringList.Create;
  try
    TFile.WriteAllText(Filename, Head + AText);
    if not Programhandler.LoadFromFile(Filename) then
      Fail('new command', Programhandler.LoadError);
    Programhandler.ClearSelection;
    if ASelected >= 0 then
    begin
      Programhandler.Selected := Programhandler.Items[ASelected];
      Programhandler.Selected.Selected := True;
    end;
    Command := nil;
    for I := 0 to CommandTypes.Count - 1 do
    begin
      Command := Programhandler.CreateCommand(CommandTypes[I]);
      if SameText(Command.Identifier, AIdentifier) then
        Break;
      FreeAndNil(Command);
    end;
    if Command = nil then
    begin
      Fail('new command', AIdentifier);
      Exit;
    end;
    if SameText(AIdentifier, 'jvcsmak.setvariable') and
      not StrToBoolDef(Command.GetParam('ReplaceVars'), False) then
      Fail('new command', 'variables are not replaced');
    Programhandler.AddNew(Command);
    if Programhandler.IndexOf(Command) <> AExpected then
      Fail('new command', Format('%s, %d: %s is at %d', [AText, ASelected,
        AIdentifier, Programhandler.IndexOf(Command)]));
    if (Programhandler.Selected <> Command) or
      (Programhandler.SelectedCount <> 1) then
      Fail('new command', 'not selected');
  finally
    Lines.Free;
    DeleteFile(Filename);
  end;
end;

procedure NewCommandTests(const AFolder: string);
const
  Head2 = 'input A'#10'result B'#10'set B = "1"'#10'raise "x"';
  NoHead = '# Title'#10'set B = "1"'#10'raise "x"';
  IdSet = 'jvcsmak.setvariable';
begin
  // at the end, or below the selected command
  TestNew(AFolder, '', -1, IdSet, 0);
  TestNew(AFolder, Head2, -1, IdSet, 4);
  TestNew(AFolder, Head2, 2, IdSet, 3);
  TestNew(AFolder, Head2, 3, IdSet, 4);
  // not between inputs and results
  TestNew(AFolder, Head2, 0, IdSet, 2);
  // the head stays at the top
  TestNew(AFolder, '', -1, 'command.input', 0);
  TestNew(AFolder, Head2, -1, 'command.result', 2);
  TestNew(AFolder, Head2, 3, 'command.secret', 2);
  TestNew(AFolder, Head2, 0, 'command.input', 1);
  TestNew(AFolder, NoHead, -1, 'command.input', 1);
  TestNew(AFolder, NoHead, 2, 'command.description', 1);
  TestNew(AFolder, NoHead, 0, IdSet, 1);
  TestNew(AFolder, Head2, 0, 'command.comment', 1);
end;

// The extension is installed while a script which uses it is open
procedure TestInstallLater(const AFolder, AText, AExpected: string);
var
  Data, Extension, Filename, Text: string;
begin
  Data := GetEnvironmentVariable('APPDATA');
  Extension := TPath.Combine(AFolder, 'scriptformat-appdata');
  Filename := TPath.Combine(AFolder, 'scriptformat-later.ms');
  SetEnvironmentVariable('APPDATA', PChar(Extension));
  try
    ReloadInstalledExtensions;
    TFile.WriteAllText(Filename, AText);
    if not Programhandler.LoadFromFile(Filename) then
      Fail(AText, 'cannot be loaded without the extension');
    ForceDirectories(Extension + '\MakeStudio\extensions\later');
    TFile.WriteAllText(Extension + '\MakeStudio\extensions\later\run.ms',
      Head + 'input MY_FILE'#10'  type: file'#10'input COUNT = 1'#10 +
      'input ON = false'#10'input TEXT = ""'#10'result DONE');
    ReloadInstalledExtensions;
    CommandTypes.ShowExtensions(Programhandler.GetUsedExtensions);
    Programhandler.CreateUnknownCommands;
    if Programhandler.Modified then
      Fail(AText, 'is modified');
    if AExpected = '' then
      Exit; // stays unknown
    if not Programhandler.SaveToFile(Filename) then
      Fail(AText, 'cannot be saved');
    Text := TFile.ReadAllText(Filename).Replace(#13#10, #10);
    if Text <> Head + #10 + AExpected then
      Fail(AText, sLineBreak + Text);
  finally
    Programhandler.Clear;
    if DirectoryExists(Extension) then
      TDirectory.Delete(Extension, True);
    DeleteFile(Filename);
    SetEnvironmentVariable('APPDATA', PChar(Data));
    ReloadInstalledExtensions;
    CommandTypes.ShowExtensions(nil);
  end;
end;

procedure InstallTests(const AFolder: string);
begin
  TestInstallLater(AFolder, Head + 'result T'#10'later.run'#10 +
    '  count: 5'#10'  on: true'#10 +
    '  text: "x y"'#10'  result: T'#10,
    'result T'#10'later.run'#10'  count: 5'#10'  on: true'#10 +
    '  text: "x y"'#10'  result: T'#10);
  TestInstallLater(AFolder, Head + 'off later.run'#10 +
    '  on-error: continue'#10'  warnings: errors'#10,
    'off later.run'#10'  on-error: continue'#10'  warnings: errors'#10);
  // not possible with this plugin
  TestInstallLater(AFolder, Head + 'later.run'#10'  other: 1'#10, '');
end;

procedure ConvertAll(const AList, AFolder: string);
var
  Files: TStringList;
  Script, Again: TScriptProgram;
  Filename, Target, Before, After, BaseDir, Text: string;
  I, J, Commands, Short, OldLines, NewLines: Integer;
  Command: TScriptCommand;
begin
  InitGlobals(mkCommandLine);
  InitializeApplication;
  EditorTests(AFolder);
  NewCommandTests(AFolder);
  InstallTests(AFolder);
  Files := TStringList.Create;
  Commands := 0;
  Short := 0;
  OldLines := 0;
  NewLines := 0;
  try
    Files.LoadFromFile(AList, TEncoding.UTF8);
    for I := 0 to Files.Count - 1 do
    begin
      Filename := Files[I];
      // the target is in another folder, but the paths must start at the script
      BaseDir := ExtractFileDir(Filename);
      Target := TPath.Combine(AFolder, Format('%.3d_%s.ms',
        [I, TPath.GetFileNameWithoutExtension(Filename)]));
      Script := TScriptProgram.Create;
      Again := TScriptProgram.Create;
      try
        try
          LoadScriptFile(Script, Filename);
          Text := Script.WriteScript(BaseDir);
          SaveScriptText(Text, Target);
          Again.ReadScript(Text, BaseDir);
          for J := 0 to Script.Count - 1 do
            if Script[J].WrittenLine <> Again[J].Line then
            begin
              Fail(Filename, Format('line %d instead of %d',
                [Script[J].WrittenLine, Again[J].Line]));
              Break;
            end;
          if Again.WriteScript(BaseDir) <> Text then
            Fail(Filename, 'different if it is written again');
          Inc(Commands, Script.Count);
          for Command in Script do
            if Command.WrittenShort then
              Inc(Short)
            else
              Writeln('original names: ', Filename, ' (', Command.Line, ') ',
                Command.Identifier);
          Inc(OldLines, Length(TFile.ReadAllLines(Filename, TEncoding.ANSI)));
          Inc(NewLines, Length(Text.Split([#10])) - 1);

          // compare what the plugins have got; a copy with absolute paths is
          // loaded, because the script is not in its original folder
          if not LoadedState(Filename, Before) then
            Fail(Filename, 'cannot be loaded')
          else
          begin
            SaveScriptText(Again.WriteScript(''), Target + '.abs.ms');
            if not LoadedState(Target + '.abs.ms', After) then
              Fail(Filename, Programhandler.LoadError)
            else if not SameText(Before, After) then
              Fail(Filename, FirstDifference(Before, After));
            // saved by the editor
            Programhandler.SaveToFile(Target + '.abs.ms');
            if not LoadedState(Target + '.abs.ms', After) then
              Fail(Filename, 'saved: ' + Programhandler.LoadError)
            else if not SameText(Before, After) then
              Fail(Filename, 'saved: ' + FirstDifference(Before, After));
            DeleteFile(Target + '.abs.ms');
          end;
        except
          on E: Exception do
            Fail(Filename, E.Message);
        end;
      finally
        Again.Free;
        Script.Free;
      end;
    end;
    Writeln(Format('%d scripts, %d commands, %d with short names, ' +
      '%d lines -> %d lines', [Files.Count, Commands, Short, OldLines,
      NewLines]));
  finally
    Files.Free;
    FinalizeApplication;
    FreeGlobals;
  end;
end;

begin
  _AddLog := AddLogLine;
  _AddLogStrings := AddLogLines;
  _ClearLog := NoLog;
  _SaveLogAuto := NoLog;
  ProgramAddLog := AddLogLine;
  ProgramClearLog := NoLog;
  try
    SyntaxTests;
    if ParamCount > 0 then
      ConvertAll(ParamStr(1), IfThen(ParamCount > 1, ParamStr(2),
        TPath.GetTempPath));
  except
    on E: Exception do
      Fail(E.ClassName, E.Message);
  end;
  Writeln(Failed, ' failed');
  ExitCode := Ord(Failed > 0);
end.
