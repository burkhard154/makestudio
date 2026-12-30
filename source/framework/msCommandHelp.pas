(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Explanations and examples of the internal commands, in the format of the
*.commands files. They are read by people and by AI tools.
-----------------------------------------------------------------------------*)

unit msCommandHelp;

interface

const
  BuiltInHelp =
    '[#]'#10 +
    'help=Comment'#10 +
    'help.main=Text'#10 +
    'example=# Text'#10 +
    '[if]'#10 +
    'help=Runs the commands up to else or end if the condition is true. Conditions: = <> < > <= >= c' +
    'ontains not-contains, or file-exists / path-exists with the name of a variable'#10 +
    'example=if VERSION >= 5'#10 +
    'example=  set A = "new"'#10 +
    'example=else'#10 +
    'example=  set A = "old"'#10 +
    'example=end'#10 +
    'example=if file-exists SETUPFILE'#10 +
    'example=end'#10 +
    '[while]'#10 +
    'help=Repeats the commands up to end as long as the condition is true. The conditions are those ' +
    'of if'#10 +
    'example=set N = 1'#10 +
    'example=while N < 10'#10 +
    'example=  increment N'#10 +
    'example=end'#10 +
    '[for]'#10 +
    'help=Repeats the commands up to end, the variable counts'#10 +
    'example=for N = 1 to 3'#10 +
    'example=end'#10 +
    '[for each]'#10 +
    'help=Repeats the commands up to end for every entry: lines of a variable, a list, files or fold' +
    'ers'#10 +
    'help.subfolders=true: also files or folders in subfolders'#10 +
    'help.only-new=File in which the processed entries are noted. In the next run only new and ' +
    'changed ones follow, entries with an error are repeated. Delete it to begin again'#10 +
    'help.key=Only with only-new and JSON: value by which an entry is recognized, for example id'#10 +
    'help.forget-missing=true: only with only-new, an entry which is missing once is new when it ' +
    'comes back'#10 +
    'help.min-age=Seconds, skips files which were changed more recently'#10 +
    'help.keep-going=true: after an error continue with the next entry. The loop fails at the end'#10 +
    'example=for each FILE in files("data\*.csv")'#10 +
    'example=  subfolders: true'#10 +
    'example=end'#10 +
    'example=for each FILE in files("in\*.csv")'#10 +
    'example=  only-new: "in.done"'#10 +
    'example=  keep-going: true'#10 +
    'example=end'#10 +
    'example=for each NAME in ["one" "two"]'#10 +
    'example=end'#10 +
    'example=set NAMES = "one"'#10 +
    'example=for each NAME in NAMES'#10 +
    'example=end'#10 +
    '[else]'#10 +
    'help=Belongs to if'#10 +
    '[end]'#10 +
    'help=End of if, for, for each, while and try'#10 +
    '[try]'#10 +
    'help=Handles errors: after an error in try the commands of except run, those of finally always ' +
    'run. ErrorMessage contains the reason'#10 +
    'example=try'#10 +
    'example=  mkdir ["output"]'#10 +
    'example=except'#10 +
    'example=  raise "Failed: %ErrorMessage%"'#10 +
    'example=finally'#10 +
    'example=end'#10 +
    '[except]'#10 +
    'help=Belongs to try'#10 +
    '[finally]'#10 +
    'help=Belongs to try'#10 +
    '[raise]'#10 +
    'help=Stops with an error. Without a text in except: passes on the error'#10 +
    'help.main=Message'#10 +
    'help.code=Exit code'#10 +
    'example=raise "File is missing"'#10 +
    'example=  code: 5'#10 +
    '[warning]'#10 +
    'help=Adds a warning to the messages of the run, the script continues'#10 +
    'help.main=Message'#10 +
    'example=warning "The file is older than a week"'#10 +
    '[description]'#10 +
    'help=What the script does, for users and AI tools. At the beginning of the script'#10 +
    'help.main=Text'#10 +
    'example=description "Creates the setup"'#10 +
    '[use]'#10 +
    'help=Uses the scripts of a folder as commands. At the beginning of the script'#10 +
    'help.main=Folder of the extension'#10 +
    'example=use "tools\signing"'#10 +
    '[include]'#10 +
    'help=Runs another script with the same variables'#10 +
    'help.main=Script'#10 +
    'example=include "common.ms"'#10 +
    '[run]'#10 +
    'help=Runs another script with its own variables'#10 +
    'help.main=Script'#10 +
    'help.inputs=List of "input of the script" -> "value"'#10 +
    'help.results=List of "result of the script" -> "variable"'#10 +
    'example=run "sign.ms"'#10 +
    'example=  inputs: ["FILE" -> "setup.exe"]'#10 +
    'example=  results: ["SIGNED" -> "SIGNED_FILE"]'#10 +
    '[program]'#10 +
    'help=Starts a program and waits for its end. An exit code other than 0 is an error'#10 +
    'help.main=Program. Without a folder it is searched next to the script and in PATH'#10 +
    'help.arguments=List of the parameters. Not for passwords, other programs can see them'#10 +
    'help.inputs=List of "name" -> "value". The program reads it from the environment variable MS_na' +
    'me. Also for passwords'#10 +
    'help.results=List of "name" -> "variable". The program writes a JSON object with these names to' +
    ' the file in the environment variable MS_RESULTS'#10 +
    'help.find-messages=true: errors and warnings are searched in the output, in the usual formats of compilers'#10 +
    'example=program "git.exe"'#10 +
    'example=  arguments: ["describe" "--tags"]'#10 +
    'example=  result: TAG'#10 +
    '[python]'#10 +
    'help=Runs Python code. Values are passed with inputs and results, %NAME% in the code is not rep' +
    'laced'#10 +
    'help.main=Code'#10 +
    'help.inputs=List of "name" -> "value". The code reads it from the environment variable MS_name.' +
    ' Also for passwords'#10 +
    'help.results=List of "name" -> "variable". The code writes a JSON object with these names to th' +
    'e file in the environment variable MS_RESULTS'#10 +
    'help.version=Oldest possible version, for example "3.10"'#10 +
    'help.find-messages=true: errors and warnings are searched in the output, in the usual formats of compilers'#10 +
    'example=python """'#10 +
    'example=  import json, os'#10 +
    'example=  text = os.environ["MS_TEXT"]'#10 +
    'example=  with open(os.environ["MS_RESULTS"], "w") as f:'#10 +
    'example=    json.dump({"LENGTH": len(text)}, f)'#10 +
    'example=  """'#10 +
    'example=  inputs: ["TEXT" -> "hello"]'#10 +
    'example=  results: ["LENGTH" -> "LENGTH"]'#10 +
    '[python-file]'#10 +
    'help=Runs a Python file'#10 +
    'help.main=Python file (*.py)'#10 +
    'help.inputs=List of "name" -> "value". The code reads it from the environment variable MS_name.' +
    ' Also for passwords'#10 +
    'help.results=List of "name" -> "variable". The code writes a JSON object with these names to th' +
    'e file in the environment variable MS_RESULTS'#10 +
    'help.version=Oldest possible version, for example "3.10"'#10 +
    'help.find-messages=true: errors and warnings are searched in the output, in the usual formats of compilers'#10 +
    'example=python-file "check.py"'#10 +
    'example=  inputs: ["FILE" -> "data.csv"]'#10 +
    '[powershell]'#10 +
    'help=Runs PowerShell code. Values are passed with inputs and results, %NAME% in the code is not' +
    ' replaced'#10 +
    'help.main=Code'#10 +
    'help.inputs=List of "name" -> "value". The code reads it from the environment variable MS_name.' +
    ' Also for passwords'#10 +
    'help.results=List of "name" -> "variable". The code writes a JSON object with these names to th' +
    'e file in the environment variable MS_RESULTS'#10 +
    'help.version=5 = Windows PowerShell 5.1, 7 = PowerShell 7'#10 +
    'help.find-messages=true: errors and warnings are searched in the output, in the usual formats of compilers'#10 +
    'example=powershell """'#10 +
    'example=  @{ SIZE = (Get-Item $env:MS_FILE).Length } | ConvertTo-Json | Set-Content $env:MS_RES' +
    'ULTS'#10 +
    'example=  """'#10 +
    'example=  inputs: ["FILE" -> "%SCRIPTDIR%\data.csv"]'#10 +
    'example=  results: ["SIZE" -> "SIZE"]'#10 +
    '[powershell-file]'#10 +
    'help=Runs a PowerShell file'#10 +
    'help.main=PowerShell file (*.ps1)'#10 +
    'help.inputs=List of "name" -> "value". The code reads it from the environment variable MS_name.' +
    ' Also for passwords'#10 +
    'help.results=List of "name" -> "variable". The code writes a JSON object with these names to th' +
    'e file in the environment variable MS_RESULTS'#10 +
    'help.version=5 = Windows PowerShell 5.1, 7 = PowerShell 7'#10 +
    'help.find-messages=true: errors and warnings are searched in the output, in the usual formats of compilers'#10 +
    'example=powershell-file "check.ps1"'#10 +
    'example=  inputs: ["FILE" -> "data.csv"]'#10 +
    '[ai.ask]'#10 +
    'help=Sends a task and a text to the AI service of the user and returns its answer: summarize, ' +
    'draft, translate. The answer can be wrong and is different every time: check it, or save it as' +
    ' a draft. Never use it for calculations and never insert it into the code of batch or powershe' +
    'll'#10 +
    'help.main=What to do. The task and the text are sent to the service'#10 +
    'help.text=Text to work with. Only text: or file:, without both the AI only gets the task'#10 +
    'help.file=File to work with: text, PDF or picture (JPEG, PNG, GIF, WebP). Not Word or Excel'#10 +
    'help.save-as=Also writes the answer into this file'#10 +
    'help.service=Name of the AI service. Without it, the default of the computer is used. An error' +
    ' if it is not set up'#10 +
    'help.model=Another model of the service'#10 +
    'help.max-size=Longer texts are an error, in characters. They are never cut off. Not for PDF and ' +
    'pictures'#10 +
    'help.timeout=Seconds until it is an error'#10 +
    'help.results=List of "TOKENS" -> "variable" and "MODEL" -> "variable"'#10 +
    'example=ai.ask "Summarize this log in five sentences"'#10 +
    'example=  file: "build.log"'#10 +
    'example=  result: SUMMARY'#10 +
    'example=ai.ask "Translate into German" text: "Good morning" save-as: "translation.txt"'#10 +
    '[ai.extract]'#10 +
    'help=Like ai.ask, but the AI returns certain values as JSON: sort messages, read values out of' +
    ' a text. Use them with %NAME.field% and if NAME.field = "..."'#10 +
    'help.main=What to do. The task and the text are sent to the service'#10 +
    'help.text=Text to work with. Only text: or file:, without both the AI only gets the task'#10 +
    'help.file=File to work with: text, PDF or picture (JPEG, PNG, GIF, WebP). Not Word or Excel'#10 +
    'help.fields=One field per line: name, then text, number, yes/no or the allowed values, then an' +
    ' explanation after a comma. A text or number which is missing in the data is empty'#10 +
    'help.list=true: the text can contain several entries, the result is a list for for each'#10 +
    'help.service=Name of the AI service. Without it, the default of the computer is used. An error' +
    ' if it is not set up'#10 +
    'help.model=Another model of the service'#10 +
    'help.max-size=Longer texts are an error, in characters. They are never cut off. Not for PDF and ' +
    'pictures'#10 +
    'help.timeout=Seconds until it is an error'#10 +
    'help.results=List of "TOKENS" -> "variable" and "MODEL" -> "variable"'#10 +
    'example=ai.extract "Sort this customer message"'#10 +
    'example=  file: "mail.txt"'#10 +
    'example=  fields: """'#10 +
    'example=    kind: error | question | other'#10 +
    'example=    urgent: yes/no'#10 +
    'example=    summary: text, one sentence'#10 +
    'example=    """'#10 +
    'example=  result: MESSAGE'#10 +
    '[save-log]'#10 +
    'help=Saves the log up to now in a file'#10 +
    'help.main=File to write'#10 +
    'example=save-log "build.log"'#10 +
    '[set]'#10 +
    'help=Sets a variable. += adds to its value. %NAME% in the text is replaced by the variable NAME'#10 +
    'help.replace-vars=false: %NAME% in the value is not replaced'#10 +
    'example=set NAME = "text"'#10 +
    'example=set COUNT = 5'#10 +
    'example=set FILE = "%SCRIPTDIR%\%NAME%.txt"'#10 +
    'example=set FILE += ".bak"'#10 +
    '[set list]'#10 +
    'help=Is written as set: sets a variable to a list with one entry per line, or adds to it with +' +
    '=. count(NAME) returns the number of entries'#10 +
    'help.subfolders=true: also files or folders in subfolders'#10 +
    'example=set FILES = files("data\*.csv")'#10 +
    'example=  subfolders: true'#10 +
    'example=set FILES += ["one" "two"]'#10 +
    'example=set N = count(FILES)'#10 +
    '[now]'#10 +
    'help=Is written as set: date and time'#10 +
    'help.replace-vars=false: %NAME% in the value is not replaced'#10 +
    'example=set TODAY = now("YYYYMMDD")'#10 +
    '[file-version]'#10 +
    'help=Is written as set: version of a program file'#10 +
    'help.format=%V1 to %V4 are the four numbers'#10 +
    'help.replace-vars=false: %NAME% in the value is not replaced'#10 +
    'example=set VERSION = file-version("bin\app.exe")'#10 +
    'example=  format: "%V1.%V2"'#10 +
    '[input]'#10 +
    'help=Describes a value the script expects. Without a default value it is required. At the begin' +
    'ning of the script'#10 +
    'help.type=Type. Without it, the default value decides'#10 +
    'help.description=Explanation for users and AI tools'#10 +
    'help.values=List of the possible values'#10 +
    'example=input VERSION'#10 +
    'example=  description: "Version, for example 5.0.1"'#10 +
    'example=input CONFIG = "Release"'#10 +
    'example=  values: ["Debug" "Release"]'#10 +
    '[result]'#10 +
    'help=Describes a variable the script returns. The script must set it. At the beginning of the s' +
    'cript'#10 +
    'help.description=Explanation for users and AI tools'#10 +
    'example=result SETUPFILE'#10 +
    'example=  description: "Path of the setup"'#10 +
    'example=set SETUPFILE = "setup.exe"'#10 +
    '[secret]'#10 +
    'help=Reads a password from the Windows Credential Manager. The script only contains its name. A' +
    't the beginning of the script'#10 +
    'help.user=Variable for the user name'#10 +
    'help.description=What the password is for'#10 +
    'help.optional=true: the script also starts if it is not stored'#10 +
    'example=secret SIGN_PASSWORD from "signing"'#10 +
    'example=  description: "Password of the certificate"'#10 +
    '[increment]'#10 +
    'help=Adds to a number'#10 +
    'help.main=Name of the variable'#10 +
    'example=set N = 1'#10 +
    'example=increment N'#10 +
    '[decrement]'#10 +
    'help=Subtracts from a number'#10 +
    'help.main=Name of the variable'#10 +
    'example=set N = 1'#10 +
    'example=decrement N'#10;

implementation

end.
