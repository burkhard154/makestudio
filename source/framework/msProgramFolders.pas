(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Where the parts of Make Studio are. Everything is below the folder of the
program, so it can be installed, unpacked or started from a stick:

  plugins\<name>      plugins, a DLL and what belongs to it
  extensions\<name>   extensions, folders with scripts
  help                help of Make Studio itself
  locale              translations of the user interface
-----------------------------------------------------------------------------*)

unit msProgramFolders;

interface

// With "\" at the end
function ProgramFolder: string;
function PluginsFolder: string;
function HelpFolder: string;

// Files in the folders of the plugins, for example '*.commands'
function FindPluginFiles(const AMask: string): TArray<string>;
// Subfolders with complete path, without the ones which begin with a dot
function FindFolders(const AFolder: string): TArray<string>;

implementation

uses
  System.SysUtils, System.StrUtils, System.Generics.Collections;

function ProgramFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0));
end;

function PluginsFolder: string;
begin
  Result := ProgramFolder + 'plugins\';
end;

function HelpFolder: string;
begin
  Result := ProgramFolder + 'help\';
end;

function FindFolders(const AFolder: string): TArray<string>;
var
  SR: TSearchRec;
  Path: string;
begin
  Result := nil;
  Path := IncludeTrailingPathDelimiter(AFolder);
  if FindFirst(Path + '*', faDirectory, SR) = 0 then
    try
      repeat
        if (SR.Attr and faDirectory <> 0) and not StartsStr('.', SR.Name) then
          Result := Result + [Path + SR.Name];
      until FindNext(SR) <> 0;
    finally
      FindClose(SR);
    end;
  TArray.Sort<string>(Result);
end;

function FindPluginFiles(const AMask: string): TArray<string>;
var
  SR: TSearchRec;
  Folder: string;
begin
  Result := nil;
  for Folder in FindFolders(PluginsFolder) do
    if FindFirst(Folder + '\' + AMask, faAnyFile, SR) = 0 then
      try
        repeat
          // *.jpl also finds longer extensions
          if (SR.Attr and faDirectory = 0) and SameText(ExtractFileExt(SR.Name),
            ExtractFileExt(AMask)) then
            Result := Result + [Folder + '\' + SR.Name];
        until FindNext(SR) <> 0;
      finally
        FindClose(SR);
      end;
end;

end.
