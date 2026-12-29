makestudio 5

description "Translates a program with Trubus and creates its language files"
input GROUP
  description: "Project group of Trubus (*.trgroup)"
  type: file
input STRICT = false
  description: "Open texts are an error"
input READONLY = false
  description: "Only creates the language files, changes nothing else and uses no translation service"
input PUSH = false
  description: "Sends new translations to the shared repository"
input REPORT = ""
  description: "File for the complete report (JSON), with all open texts"
  type: file
input SETTINGS = ""
  description: "Settings file of Trubus. Empty: the settings of the user"
  type: file
input EXTENSIONS = ""
  description: "Extensions of Trubus which are allowed to run, one per line"
  type: lines
input PROGRAM = ""
  description: "Path of trubusc.exe. Empty: it is searched"
  type: file
secret AIKEY
  description: "Key for the AI. Without a name here, the one in the settings of Trubus is used"
  optional: true
secret DEEPLKEY
  description: "Key for DeepL. Without a name here, the one in the settings of Trubus is used"
  optional: true
secret AZUREKEY
  description: "Key for Microsoft Translator. Without a name here, the one in the settings of Trubus is used"
  optional: true
result RESULT
  description: "JSON with open (number of open texts), languages and warnings"

powershell-file "build.ps1"
  inputs: [
    "GROUP" -> "%GROUP%"
    "STRICT" -> "%STRICT%"
    "READONLY" -> "%READONLY%"
    "PUSH" -> "%PUSH%"
    "REPORT" -> "%REPORT%"
    "SETTINGS" -> "%SETTINGS%"
    "EXTENSIONS" -> "%EXTENSIONS%"
    "PROGRAM" -> "%PROGRAM%"
    "AIKEY" -> "%AIKEY%"
    "DEEPLKEY" -> "%DEEPLKEY%"
    "AZUREKEY" -> "%AZUREKEY%"
  ]
  results: ["RESULT" -> "RESULT"]
