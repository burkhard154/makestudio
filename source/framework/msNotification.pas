(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Notifications of Windows for programs without a window
-----------------------------------------------------------------------------*)

unit msNotification;

interface

// AFilename is opened by a click. Raises an exception if Windows does not show
// notifications of Make Studio
procedure ShowNotification(const ATitle, AText, AFilename: string);

implementation

uses
  System.SysUtils, System.Classes, System.IOUtils, System.NetEncoding,
  System.Win.Registry, System.Win.WinRT, Winapi.Windows, Winapi.ActiveX,
  Winapi.WinRT, Winapi.DataRT, Winapi.UI.Notifications;

resourcestring
  stdNotificationOff = 'The notifications of Make Studio are switched off in ' +
    'Windows';

const
  AppId = 'optiMEAS.MakeStudio';
  AppName = 'Make Studio';
  MaxLines = 4; // Windows does not show more
  MaxText = 500;

function XmlText(const S: string): string;
var
  I: Integer;
begin
  Result := S.Replace(#13, '');
  for I := 1 to Length(Result) do
    if (Result[I] < ' ') and (Result[I] <> #10) or (Result[I] >= #$FFFE) then
      Result[I] := ' ';
  Result := TNetEncoding.HTML.Encode(Result);
end;

function ShortText(const S: string): string;
var
  Lines: TArray<string>;
begin
  Lines := S.Replace(#13, '').Trim.Split([#10]);
  if Length(Lines) > MaxLines then
    Lines := Copy(Lines, 0, MaxLines - 1) + ['...'];
  Result := string.Join(#10, Lines);
  if Length(Result) > MaxText then
  begin
    Result := Result.Substring(0, MaxText);
    // not one half of a character
    if (Result[MaxText] >= #$D800) and (Result[MaxText] <= #$DBFF) then
      SetLength(Result, MaxText - 1);
    Result := Result + '...';
  end;
end;

// Windows only shows notifications of programs it knows
procedure RegisterApp;
var
  Registry: TRegistry;
begin
  Registry := TRegistry.Create;
  try
    if Registry.OpenKey('\Software\Classes\AppUserModelId\' + AppId, True) then
      Registry.WriteString('DisplayName', AppName);
  finally
    Registry.Free;
  end;
end;

procedure Show(const AXml: string);
var
  Document: Xml_Dom_IXmlDocument;
  Notifier: IToastNotifier;
  Id, Text: TWindowsString;
  IsOff: Boolean;
begin
  RegisterApp;
  Id := TWindowsString.Create(AppId);
  Text := TWindowsString.Create(AXml);
  Document := TToastNotificationManager.GetTemplateContent
    (ToastTemplateType.ToastText02);
  (Document as Xml_Dom_IXmlDocumentIO).LoadXml(Text);
  Notifier := TToastNotificationManager.CreateToastNotifier(Id);
  try
    IsOff := Notifier.Setting <> NotificationSetting.Enabled;
  except
    on E: Exception do
      IsOff := False; // not known before the first one
  end;
  if IsOff then
    raise Exception.Create(stdNotificationOff);
  Notifier.Show(TToastNotification.CreateToastNotification(Document));
end;

procedure ShowNotification(const ATitle, AText, AFilename: string);
var
  Xml, TestFile: string;
  IsInitialized: Boolean;
begin
  Xml := '<toast';
  if AFilename <> '' then
    Xml := Xml + ' activationType="protocol" launch="' +
      XmlText(AFilename) + '"';
  Xml := Xml + '><visual><binding template="ToastGeneric"><text>' +
    XmlText(ATitle) + '</text><text>' + XmlText(ShortText(AText)) +
    '</text></binding></visual></toast>';

  // the tests must not disturb the user
  TestFile := GetEnvironmentVariable('MAKESTUDIO_NOTIFICATION_FILE');
  if TestFile <> '' then
  begin
    TFile.AppendAllText(TestFile, Xml + sLineBreak, TEncoding.UTF8);
    Exit;
  end;

  IsInitialized := Succeeded(CoInitializeEx(nil, COINIT_MULTITHREADED));
  try
    Show(Xml);
  finally
    if IsInitialized then
      CoUninitialize;
  end;
end;

end.
