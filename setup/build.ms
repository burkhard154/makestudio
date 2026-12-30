makestudio 5

description "Builds Make Studio: the program folder bin, the setup and a ZIP file"
input DELPHI = "12"
  description: "Version of Delphi"
  values: ["12" "13"]
input VERSION = ""
  description: "New version number, for example 5.0.1.0. Empty: it stays"
result SETUPFILE
  description: "Path of the setup"
result ZIPFILE
  description: "Path of the ZIP file, a copy of the program folder"

# Start it with build.cmd: ms.exe in bin cannot replace itself

if DELPHI = "13"
  delphi.version 13
else
  delphi.version 12
end
# search-path: would change the settings of Delphi, so the folders are in switches:
delphi.platform win64
delphi.namespaces "System;System.Win;Winapi;Vcl;Vcl.Imaging;Vcl.Touch;Vcl.Samples;Vcl.Shell;Data;Datasnap;Web;Soap;Xml"

if VERSION <> ""
  version.set "..\source\framework\msver.rc"
    version: "%VERSION%"
end
delphi.resource "..\source\framework\msver.rc"

# bin is completely created here. Only your own settings of a portable start stay
powershell """
  $bin = Join-Path $env:MS_FOLDER '..\bin'
  if (Test-Path $bin) { Remove-Item "$bin\*" -Exclude portable.txt, userdata -Recurse -Force -ErrorAction Stop }
  """
  inputs: ["FOLDER" -> "%SCRIPTDIR%"]
mkdir ["..\bin" "..\lib" "output"]

delphi.compile "..\source\framework\makestudio.dpr"
  switches: "-B -V- -DRELEASE -N..\..\lib"
  output: "..\bin"
  english-library: true
delphi.compile "..\source\framework\ms.dpr"
  switches: "-B -V- -DRELEASE -N..\..\lib"
  output: "..\bin"
  english-library: true

set PLUGINS = """
  [
    {"name": "delphi32", "file": "plugindelphi32\\delphi32_Plugin.dpr"},
    {"name": "dialogs", "file": "plugindialogs\\dialogs_Plugin.dpr"},
    {"name": "easybackup", "file": "plugineasybackup\\EasyBackup_Plugin.dpr"},
    {"name": "email", "file": "pluginemail\\email_plugin.dpr"},
    {"name": "helpandmanual", "file": "pluginhelpandmanual\\helpandmanual_Plugin.dpr"},
    {"name": "innosetup", "file": "plugininnosetup\\innosetup_Plugin.dpr"},
    {"name": "msbuild", "file": "pluginmsbuild\\msbuild_plugin.dpr"},
    {"name": "nsis", "file": "pluginnsis\\nsis_Plugin.dpr"},
    {"name": "passolo", "file": "pluginpassolo\\passolo_Plugin.dpr"},
    {"name": "pscript", "file": "pluginpscript\\pscript_Plugin.dpr"},
    {"name": "utils", "file": "pluginutils\\utils_Plugin.dpr"},
    {"name": "resources", "file": "pluginversion\\resources_Plugin.dpr"},
    {"name": "wise", "file": "pluginwise\\wise_Plugin.dpr"},
    {"name": "zip", "file": "pluginzip\\zip_Plugin.dpr"},
    {"name": "codewizard", "file": "wizard\\codewizard.dpr"}
  ]
  """
for each PLUGIN in PLUGINS
  mkdir ["..\bin\plugins\%PLUGIN.name%"]
  delphi.compile "..\source\plugins\%PLUGIN.file%"
    switches: "-B -V- -DRELEASE -N..\..\..\lib -U..\..\framework;..\..\..\thirdparty\delphizip;..\..\..\thirdparty\pascalscript\Source"
    output: "..\bin\plugins\%PLUGIN.name%"
    english-library: true
end

batch-file "assemble.cmd"

powershell """
  $file = Join-Path $env:MS_FOLDER '..\bin\makestudio.exe'
  @{ NUMBER = (Get-Item $file).VersionInfo.FileVersion.Trim() } | ConvertTo-Json | Set-Content $env:MS_RESULTS
  """
  inputs: ["FOLDER" -> "%SCRIPTDIR%"]
  results: ["NUMBER" -> "NUMBER"]
innosetup "makestudio.iss"
  result: SETUPFILE
set ZIPFILE = "%SCRIPTDIR%\output\MakeStudio-%NUMBER%.zip"
powershell """
  # the ZIP file is portable, the setup is not
  Remove-Item $env:MS_ZIP -ErrorAction Ignore
  Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem
  $bin = (Resolve-Path (Join-Path $env:MS_FOLDER '..\bin')).Path.TrimEnd('\') + '\'
  $zip = [IO.Compression.ZipFile]::Open($env:MS_ZIP, 'Create')
  try {
    foreach ($file in Get-ChildItem $bin -Recurse -File) {
      $name = $file.FullName.Substring($bin.Length).Replace('\', '/')
      if ($name -eq 'portable.txt' -or $name -like 'userdata/*') { continue }
      [void][IO.Compression.ZipFileExtensions]::CreateEntryFromFile($zip, $file.FullName, $name)
    }
    [void][IO.Compression.ZipFileExtensions]::CreateEntryFromFile($zip, (Join-Path $env:MS_FOLDER 'portable.txt'), 'portable.txt')
  }
  finally { $zip.Dispose() }
  """
  inputs: ["FOLDER" -> "%SCRIPTDIR%" "ZIP" -> "%ZIPFILE%"]
