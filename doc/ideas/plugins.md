# Draft: plugins without a DLL

Status: December 2026, draft. Step 3 of the [direction for version 5](ideas.md). The [questions](#questions) at the end are open.

## Why

A new command needs a Delphi DLL today: a project, a dialog, a type library and a build for every change. Most new commands only call another program or a web service. A few lines of Python or PowerShell are enough for this, and AI tools write them well.

## Idea

**A plugin is a folder with scripts, and every script in it is a command.** Step 1 and 2 already contain what a command needs: described inputs and results, a dialog created from them, own variables, passwords, errors with file and line. A plugin gives such a script a short name.

Only two things are missing: commands which run Python and PowerShell, and a folder in which Make Studio finds the scripts.

## Python and PowerShell in a script

```
python """
  import os, statistics
  values = [float(v) for v in os.environ["MS_VALUES"].splitlines()]
  print("mean:", statistics.mean(values))
  """
  inputs: ["VALUES" -> "%VALUES%"]

powershell-file "tools\sign.ps1"
  inputs: ["FILE" -> "%SETUPFILE%"]
  results: ["THUMBPRINT" -> "CERTIFICATE"]
```

`python` and `powershell` contain the code, `python-file` and `powershell-file` the path of a file, like `batch` and `batch-file`.

- **Inputs** are environment variables with `MS_` in front of the name. Without the prefix an input called `PATH` would break the program.
- **`%NAME%` is not replaced in the code.** It would be a character with another meaning in Python, and a value with a quote could become code. Values are only passed with `inputs:`.
- **Passwords** are passed the same way: `inputs: ["PASSWORD" -> "%SIGN_PASSWORD%"]`. They are never written to a file.
- **Results** are written to the file named in `MS_RESULTS`, as a JSON object. `results:` saves them in variables like in `run`. A listed result which is missing is an error.
- **`result: NAME`** saves the output, like in `batch`.
- **Errors:** every exit code except 0 is an error. The message is the last text of the error output.
- **Current folder** is the folder of the script.

### What Make Studio has to take care of

Tried out on Windows 11 with Python 3.13, PowerShell 5.1 and 7.7:

| Problem | Solution |
|---|---|
| Make Studio reads the output of programs in the old DOS character set. UTF-8 output shows wrong umlauts | Own start for these commands, which reads UTF-8. Python gets `PYTHONUTF8=1` |
| PowerShell 5.1 reads a file without a byte order mark as ANSI, umlauts in the code are wrong | A short start script reads the file as UTF-8 |
| In PowerShell a failed command, for example `Get-Item` of a missing file, ends with exit code 0 | The start script sets `$ErrorActionPreference = "Stop"` and passes on the exit code of the last program |
| If Make Studio was started from PowerShell 7, PowerShell 5.1 inherits its module path and does not find its own commands | The variable `PSModulePath` is removed for PowerShell 5.1 |

An environment variable with one million characters arrived completely in Python, so long lists are possible.

### Which Python and which PowerShell

- `powershell` is Windows PowerShell 5.1. Every Windows has it, so a script behaves the same on every computer. `version: 7` uses PowerShell 7, and is an error if it is not installed.
- `python` is found with the launcher `py`, then in the `PATH`. The placeholder of Windows which only opens the Microsoft Store is skipped. `version: "3.10"` is the oldest possible version.
- If the folder of the script contains `.venv`, its Python is used.
- Make Studio does not install Python or packages. The error message says what is missing.

## A plugin

```
plugins\signing\
  sign.ms
  verify.ms
  sign.ps1
  README.md
```

The folder is the first part of the name, the file the second one. `sign.ms` is the command `signing.sign`:

```
makestudio 5

description "Signs a file with a certificate"
input FILE
  type: file
input TIMESTAMP_URL = "http://timestamp.digicert.com"
secret PASSWORD from "signing"
result THUMBPRINT

powershell-file "sign.ps1"
  inputs: ["FILE" -> "%FILE%" "URL" -> "%TIMESTAMP_URL%" "PASSWORD" -> "%PASSWORD%"]
  results: ["THUMBPRINT" -> "THUMBPRINT"]
```

Somebody who uses it does not see that it is a script:

```
signing.sign "%SETUPFILE%"
  timestamp-url: "http://timestamp.example.com"
  password: "customer-certificate"
  result: THUMB
```

- The first input is the main value. All others are parameters in lower case, `_` becomes `-`.
- `password:` is the name of another stored password. It is a fixed text, so a missing password is still noticed before the start.
- The first `result` is the result for `result:`. `results:` returns several.
- It is executed like `run`, with its own variables. All rules for inputs, errors and passwords stay the same.
- The first lines are read when Make Studio starts, nothing is executed. An incorrect plugin is reported in the log and does not prevent the start.
- In the editor the command is in the list like every other one, with the folder as category. The dialog is created from the inputs and shows the `description`.
- A command can also consist only of Make Studio commands, without Python or PowerShell.
- To test it, start the script itself: `ms sign.ms FILE=setup.exe`.

## Where plugins are

| Folder | For |
|---|---|
| `plugins` in the program folder | Included with Make Studio, installed for all users |
| `%APPDATA%\MakeStudio\plugins` | Own plugins of the user, no administrator is needed |
| Any folder, named in the script: `use "tools\signing"` | Plugins of a project. They are in Git together with the script, and a build server needs no installation |

`use` is at the beginning of the script. If two plugins have the same name, the one of the script is used. The same name in both other folders is an error in the log, and the included one is used.

An unknown command says which plugin is missing: *Plugin "signing" is not installed*.

## Install later

A plugin is installed by copying its folder. `ms /plugin list` shows all plugins with their folder and commands. Installing from a file or from GitHub, updates and version numbers follow later, when there are enough plugins for it.

## Safety

- A plugin can do everything the user can do, like a DLL or a batch command today. `use` does not change this, because the script itself could contain the same code.
- It gets only its inputs, its own passwords and no other variables of the script.
- Make Studio never downloads a plugin on its own.

## First plugins

| Plugin | Commands | Uses |
|---|---|---|
| `signing` | `sign`, `verify` | `signtool` from the Windows SDK |
| `github` | `release`, `upload` | GitHub command line `gh` |
| `http` | `get`, `post`, `download` | PowerShell |

With them the first of the two test sequences is possible: build a setup, sign and publish it. For the second one, check new measurement files and create a report, `python` is enough.

Existing plugins with a DLL stay as they are.

## Steps

1. `python`, `python-file`, `powershell` and `powershell-file` with inputs, results and dialogs
2. Plugin folders, `description`, `use`, commands in the editor, `ms /plugin list`
3. The plugins `signing`, `http` and `github`, included in the setup

Every step has its own tests and documentation.

## Questions

| Question | Suggestion | Reason |
|---|---|---|
| What is a plugin? | A folder, every `.ms` file in it is a command | No second description format, and the dialog, checks and passwords already exist |
| How does code get its values? | Only with `inputs:`, not with `%NAME%` in the code | A value can never become code |
| Which PowerShell? | 5.1, version 7 only if the script says so | Same behaviour on every computer |
| Python packages? | Not installed by Make Studio, but `.venv` is used | An installation in the background changes the computer and needs the internet |
| Plugins next to a script? | Yes, but only with `use` | It is visible in the script where a command comes from |
