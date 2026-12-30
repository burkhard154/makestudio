(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Helper functions for plugins to store settings. Make Studio keeps them in the
registry or, if it runs from a stick, in a file beside the program.
-----------------------------------------------------------------------------*)

unit msPluginSettings;

interface

uses
  System.SysUtils, System.Variants, makestudio_TLB;

// ASection: for example "plugins\email". Values are texts or whole numbers
function ReadPluginSetting(const AApplication: IInterface;
  const ASection, AName, ADefault: string): string;
function ReadPluginNumber(const AApplication: IInterface;
  const ASection, AName: string; ADefault: Integer): Integer;
// Raises an exception if it is not possible, for example on a write-protected
// stick
procedure WritePluginSetting(const AApplication: IInterface;
  const ASection, AName: string; const AValue: OleVariant);
function IsPortableApplication(const AApplication: IInterface): Boolean;

implementation

function ReadPluginSetting(const AApplication: IInterface;
  const ASection, AName, ADefault: string): string;
var
  App: IJApplication7;
begin
  Result := ADefault;
  if Supports(AApplication, IJApplication7, App) then
    Result := VarToStr(App.ReadSetting(ASection, AName, ADefault));
end;

function ReadPluginNumber(const AApplication: IInterface;
  const ASection, AName: string; ADefault: Integer): Integer;
begin
  Result := StrToIntDef(ReadPluginSetting(AApplication, ASection, AName, ''),
    ADefault);
end;

procedure WritePluginSetting(const AApplication: IInterface;
  const ASection, AName: string; const AValue: OleVariant);
var
  App: IJApplication7;
begin
  if Supports(AApplication, IJApplication7, App) then
    App.WriteSetting(ASection, AName, AValue);
end;

function IsPortableApplication(const AApplication: IInterface): Boolean;
var
  App: IJApplication7;
begin
  Result := Supports(AApplication, IJApplication7, App) and App.IsPortable;
end;

end.
