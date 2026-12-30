; Setup of Make Studio. It contains the program folder bin, nothing else. Build it
; with build.cmd, or build bin first and open this file in Inno Setup.

#define Bin "..\bin"
#define Skip "*.map,*.drc,*.rsm,*.tds,*.identcache"
#define Version GetVersionNumbersString(Bin + "\makestudio.exe")

[Setup]
AppName=Make Studio
AppVersion={#Version}
AppVerName=Make Studio {#Version}
AppCopyright=Burkhard Schranz, MIT License
AppSupportURL=https://github.com/burkhard154/makestudio
AppUpdatesURL=https://github.com/burkhard154/makestudio/releases
VersionInfoVersion={#Version}
OutputDir=output
OutputBaseFilename=MakeStudio-{#Version}-setup
DefaultDirName={commonpf}\optiMEAS\MakeStudio
DefaultGroupName=optiMEAS\MakeStudio
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
LicenseFile=License.rtf
Compression=lzma
SolidCompression=yes
AllowRootDirectory=no
AlwaysShowDirOnReadyPage=yes
ChangesAssociations=yes
UninstallDisplayIcon={app}\makestudio.exe

[Languages]
Name: en; MessagesFile: "compiler:Default.isl"
Name: de; MessagesFile: "compiler:Languages\German.isl"

[CustomMessages]
en.full=Full installation
en.custom=Custom installation
en.program=Make Studio
en.plugins=Plugins
en.extensions=Extensions (folders with scripts)
en.examples=Examples and files for authors of plugins
en.associatems=Open readable scripts (*.ms) with Make Studio
en.plugins_delphi32=Delphi: compile, install packages, search paths
en.plugins_dialogs=Dialogs: messages and questions
en.plugins_easybackup=Easy Backup
en.plugins_email=E-mail
en.plugins_helpandmanual=Help+Manual
en.plugins_innosetup=Inno Setup
en.plugins_msbuild=MSBuild (Visual Studio, .NET)
en.plugins_nsis=NSIS
en.plugins_passolo=Passolo (translation)
en.plugins_pscript=Pascal Script
en.plugins_utils=Batch files, copy files, create folders
en.plugins_resources=Version numbers in resources
en.plugins_wise=Wise Installation
en.plugins_zip=ZIP files
en.plugins_codewizard=Wizard for your own plugins
en.extensions_github=GitHub (releases)
en.extensions_http=HTTP (web servers, downloads)
en.extensions_signing=Signing (signtool)
en.extensions_trubus=Trubus (translation of programs)
de.full=Vollständige Installation
de.custom=Benutzerdefinierte Installation
de.program=Make Studio
de.plugins=Plugins
de.extensions=Erweiterungen (Ordner mit Skripten)
de.examples=Beispiele und Dateien für Entwickler von Plugins
de.associatems=Lesbare Skripte (*.ms) mit Make Studio öffnen
de.plugins_delphi32=Delphi: übersetzen, Packages installieren, Suchpfade
de.plugins_dialogs=Dialoge: Meldungen und Fragen
de.plugins_easybackup=Easy Backup
de.plugins_email=E-Mail
de.plugins_helpandmanual=Help+Manual
de.plugins_innosetup=Inno Setup
de.plugins_msbuild=MSBuild (Visual Studio, .NET)
de.plugins_nsis=NSIS
de.plugins_passolo=Passolo (Übersetzung)
de.plugins_pscript=Pascal Script
de.plugins_utils=Batch-Dateien, Dateien kopieren, Ordner anlegen
de.plugins_resources=Versionsnummern in Ressourcen
de.plugins_wise=Wise Installation
de.plugins_zip=ZIP-Dateien
de.plugins_codewizard=Assistent für eigene Plugins
de.extensions_github=GitHub (Releases)
de.extensions_http=HTTP (Webserver, Downloads)
de.extensions_signing=Signieren (signtool)
de.extensions_trubus=Trubus (Übersetzung von Programmen)

[Types]
Name: full; Description: "{cm:full}"
Name: custom; Description: "{cm:custom}"; Flags: iscustom

[Components]
Name: program; Description: "{cm:program}"; Types: full custom; Flags: fixed
Name: plugins; Description: "{cm:plugins}"; Types: full
Name: "plugins\delphi32"; Description: "{cm:plugins_delphi32}"; Types: full
Name: "plugins\dialogs"; Description: "{cm:plugins_dialogs}"; Types: full
Name: "plugins\easybackup"; Description: "{cm:plugins_easybackup}"; Types: full
Name: "plugins\email"; Description: "{cm:plugins_email}"; Types: full
Name: "plugins\helpandmanual"; Description: "{cm:plugins_helpandmanual}"; Types: full
Name: "plugins\innosetup"; Description: "{cm:plugins_innosetup}"; Types: full
Name: "plugins\msbuild"; Description: "{cm:plugins_msbuild}"; Types: full
Name: "plugins\nsis"; Description: "{cm:plugins_nsis}"; Types: full
Name: "plugins\passolo"; Description: "{cm:plugins_passolo}"; Types: full
Name: "plugins\pscript"; Description: "{cm:plugins_pscript}"; Types: full
Name: "plugins\utils"; Description: "{cm:plugins_utils}"; Types: full
Name: "plugins\resources"; Description: "{cm:plugins_resources}"; Types: full
Name: "plugins\wise"; Description: "{cm:plugins_wise}"; Types: full
Name: "plugins\zip"; Description: "{cm:plugins_zip}"; Types: full
Name: "plugins\codewizard"; Description: "{cm:plugins_codewizard}"; Types: full
Name: extensions; Description: "{cm:extensions}"; Types: full
Name: "extensions\github"; Description: "{cm:extensions_github}"; Types: full
Name: "extensions\http"; Description: "{cm:extensions_http}"; Types: full
Name: "extensions\signing"; Description: "{cm:extensions_signing}"; Types: full
Name: "extensions\trubus"; Description: "{cm:extensions_trubus}"; Types: full
Name: examples; Description: "{cm:examples}"; Types: full

[Tasks]
Name: associatems; Description: "{cm:associatems}"; Flags: unchecked
Name: desktopicon; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"; Flags: unchecked

[Files]
; everything which is not in one of the folders below
Source: "{#Bin}\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip},\plugins,\extensions,\examples,\source,\portable.txt,\userdata"; Components: program
Source: "{#Bin}\plugins\delphi32\*"; DestDir: "{app}\plugins\delphi32"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\delphi32
Source: "{#Bin}\plugins\dialogs\*"; DestDir: "{app}\plugins\dialogs"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\dialogs
Source: "{#Bin}\plugins\easybackup\*"; DestDir: "{app}\plugins\easybackup"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\easybackup
Source: "{#Bin}\plugins\email\*"; DestDir: "{app}\plugins\email"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\email
Source: "{#Bin}\plugins\helpandmanual\*"; DestDir: "{app}\plugins\helpandmanual"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\helpandmanual
Source: "{#Bin}\plugins\innosetup\*"; DestDir: "{app}\plugins\innosetup"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\innosetup
Source: "{#Bin}\plugins\msbuild\*"; DestDir: "{app}\plugins\msbuild"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\msbuild
Source: "{#Bin}\plugins\nsis\*"; DestDir: "{app}\plugins\nsis"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\nsis
Source: "{#Bin}\plugins\passolo\*"; DestDir: "{app}\plugins\passolo"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\passolo
Source: "{#Bin}\plugins\pscript\*"; DestDir: "{app}\plugins\pscript"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\pscript
Source: "{#Bin}\plugins\utils\*"; DestDir: "{app}\plugins\utils"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\utils
Source: "{#Bin}\plugins\resources\*"; DestDir: "{app}\plugins\resources"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\resources
Source: "{#Bin}\plugins\wise\*"; DestDir: "{app}\plugins\wise"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\wise
Source: "{#Bin}\plugins\zip\*"; DestDir: "{app}\plugins\zip"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\zip
Source: "{#Bin}\plugins\codewizard\*"; DestDir: "{app}\plugins\codewizard"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: plugins\codewizard
Source: "{#Bin}\extensions\github\*"; DestDir: "{app}\extensions\github"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: extensions\github
Source: "{#Bin}\extensions\http\*"; DestDir: "{app}\extensions\http"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: extensions\http
Source: "{#Bin}\extensions\signing\*"; DestDir: "{app}\extensions\signing"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: extensions\signing
Source: "{#Bin}\extensions\trubus\*"; DestDir: "{app}\extensions\trubus"; Flags: ignoreversion recursesubdirs createallsubdirs; Excludes: "{#Skip}"; Components: extensions\trubus
Source: "{#Bin}\examples\*"; DestDir: "{app}\examples"; Flags: ignoreversion recursesubdirs createallsubdirs; Components: examples
Source: "{#Bin}\source\*"; DestDir: "{app}\source"; Flags: ignoreversion recursesubdirs createallsubdirs; Components: examples

[Registry]
Root: HKCR; Subkey: ".jmk"; ValueType: string; ValueName: ""; ValueData: "makestudio"; Flags: uninsdeletevalue
Root: HKCR; Subkey: ".ms\OpenWithProgids"; ValueType: string; ValueName: "makestudio"; ValueData: ""; Flags: uninsdeletevalue uninsdeletekeyifempty
; other programs use .ms too, so only if the user wants it
Root: HKCR; Subkey: ".ms"; ValueType: string; ValueName: ""; ValueData: "makestudio"; Flags: uninsdeletevalue; Tasks: associatems
Root: HKCR; Subkey: "makestudio"; ValueType: string; ValueName: ""; ValueData: "Make Studio"; Flags: uninsdeletekey
Root: HKCR; Subkey: "makestudio\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\makestudio.exe,0"
Root: HKCR; Subkey: "makestudio\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\makestudio.exe"" ""%1"""

[Icons]
Name: "{group}\Make Studio"; Filename: "{app}\makestudio.exe"
Name: "{group}\{cm:UninstallProgram,Make Studio}"; Filename: "{uninstallexe}"
Name: "{userdesktop}\Make Studio"; Filename: "{app}\makestudio.exe"; Tasks: desktopicon

[Run]
Filename: "{app}\makestudio.exe"; Description: "{cm:LaunchProgram,Make Studio}"; Flags: nowait postinstall skipifsilent
