# Readable script format (`.ms`)

Scripts can be saved in a text format that is easy to read, to edit and to compare in Git or SVN. The old format (`.jmk`) still works, and both formats can include each other.

```
makestudio 5

delphi.version 13
delphi.platform win32

# our own packages
delphi.searchpath [
  "om\omCore"
  "om\omData"
]
  all-platforms: true

delphi.install "om\omCore\omCoreDclD.dpk"
  switches: "-B -NU%SCRIPTDIR%\dcu"

if DEPLOY = true
  innosetup "setup\setup.iss"
    output: "setup\Output\Setup"
end
```

## Convert and run

In the editor, select the file type in *Save as*. With the command line:

```
ms script.ms
ms script.ms VERSION=5.0.1 /result result.json
ms /describe script.ms
ms /check script.ms
ms /convert old.jmk new.ms
ms /convert new.ms old.jmk
```

Existing files are not overwritten. The converter reads back every command and compares it. If a command does not fit its short form, it is written with its original names. So nothing is lost without notice.

## Text view in the editor

*View / Readable Script* (F11) shows the program in this format next to the list of commands, also if the file is saved in the old format. The text is read-only and follows every change.

- The lines of the selected commands are highlighted. A click in the text selects the command in the list.
- While a program is running, the current command is green. Included scripts are shown while they run.
- Ctrl+C copies the marked text.
- Relative paths start at the folder of the file. A program which is not saved yet shows full paths.

## Rules

- The first line is `makestudio 5`. The file is UTF-8.
- One command per line: the name, then its main value. More parameters follow as `name: value`, on their own lines or behind the main value.
- Parameters with their default value can be left out. Indentation is only for reading, except in longer text.
- Text is written in `"quotes"`. A quote inside is doubled (`""`), a backslash is a normal character. Whole numbers, `true`, `false` and fixed names such as `win32` need no quotes.
- Longer text is written between two lines with `"""`. The indentation of the closing line is removed from every line. If the text contains `"""`, use more quotes outside.
- Lists are written in `[ ]`, one entry per line, without comments inside.
- Comments start with `#` on their own line.
- `off` in front of a command disables it, `on-error: continue` ignores its errors, `warnings: errors` lets it fail if it reports a warning, `caption: "..."` changes its caption.
- Relative paths start at the folder of the script. In all other texts `%SCRIPTDIR%` contains this folder.
- `result: NAME` saves the result of a command in a variable, see [Results of commands](#results-of-commands).
- Names are not case-sensitive.

An error in a script is reported with the number of its line, and the script is not started. The same applies to unknown commands, for example if a plugin or an extension is missing, unless they are disabled with `off`. The editor can open and save such a script.

## Program control and variables

```
if VERSION >= 5
else
end

if file-exists SETUPFILE
end

for N = 1 to 3
end

for each FILE in files("packages\*.dpk")
  subfolders: true
end

while N < 10
  increment N
end

try
except
finally
end

raise "File is missing" code: 5
include "common.jmk"
save-log "build.log"

set NAME = "text"
set COUNT = 5
set ACTIVE = true
set TEXT += "more text"
set TODAY = now("YYYYMMDD")
set VERSION = file-version("bin\app.exe")
  format: "%V1.%V2"
decrement COUNT
```

Conditions: `=` `<>` `<` `>` `<=` `>=` `contains` `not-contains` `file-exists` `path-exists`. The last two expect the name of a variable that contains the path.

`%NAME%` in a value of `set` is replaced. `replace-vars: false` prevents this.

### for each

Repeats the commands for every entry. The variable contains the current entry, for example `%FILE%`.

| Entries | Example |
|---|---|
| Lines of a variable | `for each NAME in NAMES` |
| Fixed list | `for each NAME in ["one" "two"]` |
| Files | `for each FILE in files("src\*.dpr")` |
| Folders | `for each FOLDER in folders("C:\Projects\*")` |

- The entries are determined once at the beginning. Changes in the loop have no effect on them.
- Files and folders have their full path and are sorted by name. `subfolders: true` also searches in all subfolders. A folder which does not exist is an error, no match is not.
- Empty lines of a variable are skipped. A variable which does not exist is an error.
- A variable gets several lines with a longer text, or from Pascal Script with `VarSet`:

```
set NAMES = """
  one
  two
  """
for each NAME in NAMES
  delphi.compile "%NAME%.dpr"
end
```

The old format supports `for each`, but not variables with several lines in the command `set`.

#### Only new entries

```
for each FILE in files("in\*.csv")
  only-new: "in.done"
  keep-going: true

  python-file "check.py"
    inputs: ["FILE" -> "%FILE%"]
end
```

`only-new:` names a file in which the processed entries are noted. The next run only gets those which are new.

- An entry is processed when all commands up to `end` were successful. It is noted immediately. After a crash only the entry which was running is repeated, so the commands must cope with a second run.
- After an error the entry stays new. An error which was handled by `except` in the loop counts as processed, `raise` at the end of `except` prevents this.
- A **file** is new if its path, its size or the time of its last change differs. The state before the commands counts: a file which is changed by the loop itself is new again in the next run. Write to another file, or move the file away.
- A **folder** is recognized by its path, any other entry by its complete text. For JSON one value is enough: `key: "id"`.
- `forget-missing: true` removes entries from the file which do not exist any more. If they come back, they are new. Use it for messages about a state, for example a limit: one message when it is exceeded, none while it stays like this.
- Files which another program has open for writing are left for the next run. `min-age: 60` also skips files changed within the last 60 seconds, this works without `only-new` too.
- Every loop needs its own file. It can only be used by one run at the same time, a second one ends with an error.
- The file is text with one line per entry and does not belong into Git. Delete it to begin again. Paths below its folder are relative, so it can be moved together with the files. Lines are only added.
- Passwords are not noted, an entry which contains one is an error.

#### Continue after an error

With `keep-going: true` the loop continues with the next entry after an error. At the end it fails with a summary, for example `2 of 14 entries failed`, followed by the first ten entries and their errors. A `try` in the loop is used first, one around the loop gets the summary. It works with and without `only-new`.

In the editor these are options in the dialog of *for each*.

### Lists

A list is a variable with one entry per line. Commands, Pascal Script and `for each` can use it like any other text.

```
set FILES = ["a.txt" "b.txt"]
set FILES += ["c.txt"]
set SOURCES = files("src\*.pas")
  subfolders: true
set FOLDERS = folders("C:\Projects\*")
set COUNT = count(FILES)
```

- `+=` with a list, `files` or `folders` adds entries. If the variable does not exist yet, it is created. `+=` with a text appends directly to the last entry.
- Variables in the entries are replaced. If a variable contains a list, all its entries are added: `set ALL = ["%FILES%" "%SOURCES%"]`.
- Empty entries are left out, spaces at the beginning and end of an entry are removed.
- `files` and `folders` work as in `for each`. `count` returns a number, a variable which does not exist is an error.
- In the editor the command is called *Set list*. It can also be saved in the old format, but versions before 5 do not know it.

### JSON

If a variable contains a JSON object or a JSON list, its values can be used directly. The JSON usually comes from [another program](#other-programs), but any text which is valid JSON works.

```
message "%RELEASE.url%"
message "%RELEASE.files.0.name%"

for each ROW in MEASUREMENTS
  if ROW.max > 9
    message "%ROW.name%: %ROW.max%"
  end
end
```

- The parts of the name are separated by dots, the first entry of a list is `0`. Upper and lower case only matter if two names differ in nothing else.
- `for each` goes through the entries of a list, also of a list inside: `for each FILE in RELEASE.files`. An object is one entry, because PowerShell writes a list with only one entry this way. `count` returns the number of entries.
- A value which does not exist is an error. If the variable does not contain JSON, `%NAME.value%` stays as it is.
- A variable with exactly this name comes first: after `set RELEASE.url = "x"`, `%RELEASE.url%` is `x`.
- Conditions compare numbers from JSON as numbers, so `10.5` is greater than `9`. `set MAX = "%ROW.max%"` keeps this. Numbers with decimals are written in quotes in a script: `if ROW.max > "9.5"`.
- `null` is an empty text, `true` and `false` can be compared with `true` and `false`.
- Results which contain JSON are written to the file of `/result` as JSON, not as text.
- Values cannot be changed, and there are no filters or calculations. Use Python or PowerShell for this.

## Inputs and results

A script can describe the variables which it expects and returns:

```
input VERSION
  description: "Version number, for example 5.0.1"
input CONFIG = "Release"
  values: ["Debug" "Release"]
input SIGN = true
input SOURCE = "src"
  type: folder
result SETUPFILE
  description: "Complete path of the setup"
```

- They are at the beginning of the script, only comments, `description` and `use` may be in front of them.
- `input NAME` must be given, `input NAME = value` has a default value. Variables in the default value are replaced, inputs above it can be used too.
- `type:` is `text`, `number` (whole number), `bool` (`true` or `false`), `file`, `folder` or `lines`, which is a text with several lines in the dialog. Without it, the type follows from the default value: `5` is a number, `true` is a bool, all others are text.
- `values:` lists the possible values. Upper and lower case do not matter, the variable gets the spelling of the list.
- Relative paths of `file` and `folder` start at the folder of the script for default values, and at the current folder on the command line. It is not checked if they exist.
- `result NAME`: the script must set this variable. Otherwise the run ends with an error.
- Do not use inputs for passwords, use [`secret`](#passwords). The command line is visible to other programs, and the values are written to the log and stored by the editor.

On the command line, the values follow the name of the script. Texts with spaces need quotes: `"TITLE=My program"`. A missing input, an unknown name or a wrong value is an error, and the script is not started.

A script which is started with `include` uses the variables of its caller if they exist, otherwise the default values.

In the editor the commands are called *Input* and *Result*. Before the start, a dialog asks for the values. It is created from the descriptions:

- It shows the values of the last run of this script. Only values that differ from the default value are remembered, so a changed default value in the script is used at the next start.
- The values are handled like default values: variables are replaced, and relative paths start at the folder of the script.
- *Run*, *Debug next* and *Run from selected command* ask for the values. `makestudio.exe script /r` starts without the dialog and uses the default values.

### Run another script

`include` executes a script with the same variables. `run` executes it with its own variables:

```
run "sign.ms"
  inputs: ["FILE" -> "%SETUPFILE%" "LEVEL" -> "2"]
  results: ["SIGNED" -> "SETUP_SIGNED"]
```

- The script only gets the listed inputs and the variables of the system, for example `TempdataFolder`. It cannot see or change the variables of the caller.
- `inputs:` is a list of `"input" -> "value"`. Variables are replaced, relative paths of `file` and `folder` start at the folder of the calling script. Numbers are also written in quotes.
- `results:` is a list of `"result" -> "variable"`. The listed results are saved in variables of the caller if the script was successful.
- A missing input, an unknown name or a wrong value is an error of the command `run`, and the script is not started. An error in the script is passed on with its own file and line, like with `include`.
- Only variables are separate. Settings of a plugin, for example the selected Delphi version, and the current folder remain changed.
- In the editor the command is called *Run script*. It can also be saved in the old format, but versions before 5 do not know it.

### Extensions

A folder with scripts is an extension, and every script in it is a command:

```
description "Builds and signs the setup"
use "tools\signing"
input VERSION

signing.sign "%SETUPFILE%"
  timestamp-url: "http://timestamp.example.com"
  password: "customer-certificate"
  result: THUMBPRINT
```

- `use` makes the commands of the folder available. It is at the beginning of the script, and variables are not possible in the path. Extensions in `%APPDATA%\MakeStudio\extensions` do not need it.
- `signing.sign` executes `sign.ms` in this folder, with the same rules as `run`. The first input is the main value, the others are parameters in lower case with `-` instead of `_`.
- A password is the name of a stored password.
- `result:` saves the first result, `results: ["NAME" -> "VARIABLE"]` several.
- Missing extensions and passwords, unknown names and wrong values are noticed before the script starts. A value with a variable is checked when the command runs. Passwords of commands in blocks, for example in `if`, are also only checked then.
- `description` says what a script does. It is shown by `ms /describe`, and in the dialog if the script is a command of an extension.

`ms /extension new <folder>` creates an extension, `ms /extension check <folder>` checks it, `ms /extension list` shows the installed ones. `ms /extension search`, `install`, `update` and `remove` use the [catalog](extensions.md#the-catalog), in the editor it is *Extra / Extensions*. How to write one is described in [extensions.md](extensions.md).

### Other programs

`python` and `powershell` contain code, `python-file` and `powershell-file` the path of a file. `program` starts any other program. Values are passed in both directions:

```
python """
  import json, os, statistics
  values = [float(v) for v in os.environ["MS_VALUES"].splitlines()]
  with open(os.environ["MS_RESULTS"], "w") as f:
    json.dump({"MEAN": statistics.mean(values)}, f)
  """
  version: "3.10"
  inputs: ["VALUES" -> "%VALUES%"]
  results: ["MEAN" -> "MEAN"]

powershell """
  $file = Get-Item $env:MS_FILE
  @{ SIZE = $file.Length } | ConvertTo-Json | Set-Content $env:MS_RESULTS
  """
  inputs: ["FILE" -> "%SETUPFILE%"]
  results: ["SIZE" -> "SIZE"]

program "tools\check.exe"
  arguments: ["--strict" "%SETUPFILE%"]
  result: OUTPUT
```

- **Inputs** are environment variables with `MS_` in front of the name. Variables are replaced in the values, but not in the code: a value can never become code.
- **Passwords** are passed the same way, `inputs: ["PASSWORD" -> "%SIGN_PASSWORD%"]`. Other programs can see `arguments:` while the program runs, inputs not.
- **Results** are written by the program to the file named in `MS_RESULTS`, as one JSON object. `results:` is a list of `"result" -> "variable"`, a missing one is an error. A list of texts becomes a list for `for each`, other lists and objects are saved as JSON text. Numbers with decimals are saved as text with a point.
- `result: NAME` saves the output of the program, without its error messages.
- **Errors:** every exit code except 0 is an error. The message is the last line of the error output.
- **Messages:** for errors, warnings and hints in the list of messages, the program writes one JSON object per line to the file named in `MS_MESSAGES`: `{"kind": "warning", "text": "No name", "code": "W1", "file": "data.csv", "line": 5}`. Only `text` is necessary, `kind` is `error`, `warning` or `hint`. In PowerShell use `ConvertTo-Json -Compress`. `find-messages: true` searches the output for the usual formats of compilers instead, for programs which cannot do this. Messages do not decide whether the command fails.
- The current folder is the folder of the script. A `program` without a folder in its name is searched there and in the `PATH`, others are relative to the script. Batch files need `batch-file`.
- UTF-8 output is recognized. Programs cannot ask questions, their input is empty. If you stop the script, the program and all programs started by it are stopped too.

`python` uses the virtual environment `.venv` in the folder of the script. Without one, it uses the newest Python 3 of the launcher `py`, then the ones in the `PATH`. `version:` is the oldest possible version. Make Studio does not install Python or packages.

`powershell` is Windows PowerShell 5.1 with 64 bit, `version: 7` uses PowerShell 7. A failed command ends the code with an error, for example `Get-Item` of a missing file. If the last program started by the code failed, its exit code is an error too, `exit 0` at the end prevents this. Profiles are not loaded.

### Warnings

```
if FILES = 0
  warning "There are no new files"
end
delphi.compile "app.dpr"
  warnings: errors
```

`warning` adds a warning to the messages, the script continues. The variables `ErrorCount` and `WarningCount` contain the numbers of the run up to now. See [error-handling.md](error-handling.md#messages).

### AI

`ai.ask` and `ai.extract` let an AI service do a single step, for example summarize a log or sort messages. You have to set up the service first, see [AI in scripts](ai.md).

### Results of commands

Some commands return a result. `result:` saves it in a variable:

```
batch """
  git describe --tags
  """
  result: TAG

innosetup "setup.iss"
  result: SETUPFILE
```

| Command | Result |
|---|---|
| `batch`, `batch-file` | Output of the commands, also their error messages. The command lines themselves are not part of it, and they are not in the log either if `result:` is used. |
| `program`, `python`, `powershell` and the commands for files | Output of the program without its error messages |
| `innosetup` | Path of the setup. Options for quiet mode like `/Q` are ignored if `result:` is used, because the compiler would not print the path. |
| `ai.ask`, `ai.extract` | Answer of the [AI](ai.md) as text, or JSON with the fields |
| `unzip` | All files of the archive with their path after extracting, as a list for `for each` |

- The variable is only set if the command was successful. After an ignored error it keeps its former value.
- `result:` is an error if the command has no result. For plugins without a description this is only known when the command runs.
- Text is taken over like it appears in the log. Some programs, for example `dir`, use a different character set for umlauts. For lists of files use `files("...")`.
- In the editor: *Save result...* in the context menu of a command.

### Passwords

The script only contains the name of a password. The password itself is stored in the Windows Credential Manager, encrypted for the user.

```
secret SIGN_PASSWORD from "signing"
  user: SIGN_USER
  description: "Password of the certificate"

batch """
  signtool sign /f cert.pfx /p "%SIGN_PASSWORD%" setup.exe
  """
```

Store it once for every user and computer:

```
ms /secret set signing
ms /secret set signing /user "account name"
ms /secret list
ms /secret delete signing
```

The editor shows the same list in *Extra / Passwords...*. A stored password is never shown.

- `set` asks for the password without showing it. It can also read the first line of a pipe. The password is never a parameter, because other programs can see the command line.
- `secret` is at the beginning of the script, together with `input` and `result`. Without `from`, the name is the same as the variable. `user:` is optional, the variable is empty if no user name is stored.
- With `optional: true` the script also starts if the password is not stored, and the variable is empty. Without `from`, an optional password is only used if a script which calls this one as the command of an extension names it.
- All passwords are read before the first command. If one is missing, the script is not started. The editor asks for it and stores it, also for scripts which are started by `include` or `run`. `ms.exe` and the editor with `/r` never ask.
- In Windows the entry is called `MakeStudio/signing`. Scripts cannot read other entries.
- Build servers can use environment variables instead, they have priority: `MAKESTUDIO_SECRET_SIGNING` and `MAKESTUDIO_USER_SIGNING`. The name is in capital letters, all characters except A-Z and 0-9 become `_`.
- `include` and `run`: every script describes its own passwords.

Make Studio replaces passwords by `***` in the log, in error messages, in the file of `/result` and in the list of variables, no matter which variable contains them. A `result` of the script which contains a password is an error.

`batch` writes its commands to a temporary file. Passwords are not written there, the command prompt gets them as environment variables with the same name. In the script nothing changes. This needs `replace-vars: true`, which is the default.

What it does not protect against:

- A malicious script. Every program of the user can read the entries.
- A password which a program prints in another form, for example encoded.
- Command lines: while a program runs, other programs can see its parameters.
- Files which other commands write, for example the compiler options of `delphi.compile` in `dcc32.cfg`.
- Very short passwords are also replaced where they are part of another word. For fewer than four characters there is a warning.
- Passwords with several lines: lines with fewer than four characters are not replaced on their own if there are longer ones.

### For other programs

`/result` writes a JSON file at the end, also after an error. A file of an earlier run is deleted at the start.

```json
{
  "success": false,
  "results": {},
  "error": {
    "message": "Undeclared identifier: 'Foo'",
    "code": 1,
    "command": "delphi.compile",
    "line": 9,
    "file": "C:\\project\\build.ms"
  },
  "errors": 1,
  "warnings": 0,
  "hints": 0,
  "messages": [
    {
      "kind": "error",
      "text": "Undeclared identifier: 'Foo'",
      "code": "E2003",
      "source_file": "Unit1.pas",
      "source_line": 12,
      "command": "delphi.compile",
      "line": 9,
      "file": "C:\\project\\build.ms"
    }
  ]
}
```

After a successful run, `results` contains the described results and `error` is missing. `line` is the line in the file, `ErrorLine` in a script is the number of the command. If a file cannot be read, both are the line in the file.

`messages` contains up to 100 messages, errors first if there are more. `source_file` and `source_line` are the place the tool reports, `file` and `line` the command. An error after which the script continued has `"handled": true`.

`/describe` writes the inputs, the results and the names of the passwords as JSON to the output, without running the script and without loading plugins. `/check` loads the script and reports syntax errors and unknown commands as `file(line): message`. Scripts which are started with `include` or `run` are not checked. The exit code is 1 if there is an error.

`/unattended` is for runs without a user: a message box is an error instead of waiting for a click. `/log <file>` writes the log into a file. `/inputs <file>` reads inputs from a JSON file, for example `{"TEXT": "with \"quotes\""}`, for values which are difficult on a command line. `ms /schedule` starts scripts at certain times. See [schedule.md](schedule.md).

`ms /mcp` is a server for AI tools, see [mcp-server.md](mcp-server.md).

## Commands of the plugins

| Command | Main value | Parameters |
|---|---|---|
| `delphi.version` | `5` to `13` |  |
| `delphi.check-version` | `5` to `13` | `variable:` |
| `delphi.platform` | `osx32` to `android64` |  |
| `delphi.namespaces` | text |  |
| `delphi.resource` | path | `options:` |
| `delphi.compile` | path | `switches:` `output:` `search-path:` `all-platforms:` |
| `delphi.install` | path | `switches:` `output:` `search-path:` `all-platforms:` |
| `delphi.uninstall` | path | `search-path:` `all-platforms:` |
| `delphi.install-expert` | path | `switches:` `output:` `search-path:` `all-platforms:` |
| `delphi.searchpath` | list of paths | `all-platforms:` |
| `delphi.remove-searchpath` | list of paths | `all-platforms:` |
| `delphi.remove-searchpath-tree` | list of paths | `all-platforms:` |
| `delphi.reset-searchpath` |  | `search-path:` `all-platforms:` |
| `delphi.remove-user-packages` |  | `search-path:` `all-platforms:` |
| `delphi.delete-bpl` | path | `search-path:` `all-platforms:` |
| `delphi.delete-dcp` | path | `search-path:` `all-platforms:` |
| `delphi.register-com-dll` | path | `search-path:` `all-platforms:` |
| `delphi.unregister-com-dll` | path | `search-path:` `all-platforms:` |
| `delphi.register-com-exe` | path | `search-path:` `all-platforms:` |
| `delphi.unregister-com-exe` | path | `search-path:` `all-platforms:` |
| `delphi.run-batch` | path | `search-path:` `all-platforms:` |
| `batch` | longer text | `check-exit-code:` `replace-vars:` |
| `batch-file` | path | `check-exit-code:` |
| `copy` | list of `"source" -> "target"` |  |
| `mkdir` | list of paths |  |
| `pascal` | longer text |  |
| `innosetup` | path | `output:` `options:` |
| `version.increase` | path | `part:` `key:` |
| `version.set` | path | `version:` `key:` |
| `unzip` | path | `verbose:` `trace:` `update:` `to:` |
| `zip.folder` | path | `verbose:` `trace:` `update:` `folder:` |
| `zip.files` | path | `verbose:` `trace:` `update:` `files:` |
| `zip.tree` | path | `verbose:` `trace:` `update:` `files:` |
| `message` | text | `buttons:` `symbol:` `variable:` |

- `batch` checks the exit code. Use `check-exit-code: false` to switch this off. Batch commands run in the data folder of Make Studio, not in the folder of the script.
- `delphi.compile` and `delphi.install` add the folder of a package (`.dpk`) to the search path. `search-path: [ ]` prevents this.
- In `unzip` and `zip.folder` the first entry of `to:` and `folder:` is used.

## Original names

Every parameter can also be written with its original name. The value is then passed on unchanged, also a relative path. For example, this folder is relative to the Delphi project and not to the script:

```
delphi.compile "source\app.dpr"
  OutputDir: "..\bin"
```

Commands without a description are written completely with their original names. So the format works with every plugin:

```
my.command
  Filename: "C:\data\file.txt"
  Mode: "3"
```

## Descriptions for plugins

The short names are in a text file next to the plugin, for example `zip_Plugin.commands` for `zip_Plugin.jpl`. All files `*.commands` in the folders of the plugins are loaded, the source is in `source/plugins`. A line `result=...` describes what the command returns, without it `result:` is not possible. `help=` explains the command, `help.main=` its main value, `help.name=` the parameter `name`, and `example=` is a line of an example. AI tools read them over the [server for AI tools](mcp-server.md). The syntax is explained in `source/framework/msScriptFormat.pas` at `TCommandDescriptions.LoadFromStrings`.

## Limits

- Empty lines are not kept if a script is saved by the editor.
- While a script is running, the log shows the number of the command, not the line in the file.

## Tests

`source/test/scriptformat/scriptformattest.dpr` checks the syntax. With a list of scripts it converts all of them, reads them back and compares the parameters in the file and in the plugins. `source/test/errorhandling/run.ps1 -Convert` runs the tests of the error handling in the new format. `source/test/commandline/run.ps1` checks inputs, results and passwords, `source/test/external/run.ps1` the commands for other programs, `source/test/pluginfolders/run.ps1` plugins without a DLL, `source/test/includedplugins/run.ps1` the included ones, `source/test/toolplugins/run.ps1` the plugins for Help & Manual, Passolo, Wise and Trubus, `source/test/plugininstall/run.ps1` the catalog and the installation, `source/test/emailplugin/run.ps1` the password of the e-mail plugin, `source/test/schedule/run.ps1` runs without a user and [schedules](schedule.md), `source/test/mcp/run.ps1` the [server for AI tools](mcp-server.md).
