# Plugins

> Since December 30, 2026 the plugins without a DLL are called **extensions**: folder `extensions`, `ms /extension`, *Extra / Extensions*, see [extensions.md](../extensions.md). Every plugin (DLL) has a folder of its own in `plugins`. This draft still uses the former names.

Status: December 2026. Step 3 of the [direction for version 5](ideas.md). The concept is decided, see the [decisions](#decisions) at the end.

## Two kinds of plugins

| | Plugin as DLL | External plugin |
|---|---|---|
| Runs | inside Make Studio | as its own program |
| Languages | Delphi, C#, C++ | every language |
| Is found | file name in the program folder, then a fixed function or class | folder with scripts |
| Can | everything: own dialogs, menu items, access to variables and program | commands with inputs and results. The dialog is created from the description |
| After a crash | Make Studio can crash too | only the command fails |

**One question decides: does the plugin have to change Make Studio itself**, with an own window, a menu item or access while a program runs? If not, it is an external plugin. This is the normal case.

Existing plugins stay as they are. Both kinds return their results as variables, so the next command does not see where a value comes from:

```
innosetup "setup.iss"
  result: SETUPFILE
signing.sign "%SETUPFILE%"
  result: THUMBPRINT
message "Signed: %THUMBPRINT%"
```

## Plugins as DLL

| Language | Support |
|---|---|
| Delphi | template in the wizard, documentation, automatic test |
| C# | the same, for the .NET Framework 4 |
| C++, also Qt | documented interface and an example, which is built and loaded before every release |

- **C#** works with the .NET Framework 4, which is part of Windows. Before version 5 only plugins for 2.0 to 3.5 could be loaded. The example is in `source/examples/csharp`, its test in `source/test/csharpplugin`. DLLs for .NET 5 and later cannot be loaded, programs can be external plugins.
- **64 bit:** Version 5 is a 64-bit program, so are the DLLs. Plugins of version 4 must be built again. If a plugin for 32 bit is found, the log says so. See [Upgrade from version 4](../../res/help/en/upgrade.html).
- **Stable interface:** existing methods are never changed. New ones get a new interface, like `IJApplication5`.
- **Tests:** `source/test/wizard` creates plugins with the templates of the wizard for Delphi and C#, builds them and runs their commands. `source/test/cppplugin` does the same with the example in `source/examples/cpp`.

## External plugins

**The plugin is a folder, and every script in it is a command.** Step 1 and 2 already contain what a command needs: described inputs and results, a dialog created from them, own variables, passwords, errors with file and line. A plugin gives such a script a short name.

Missing are commands which run programs in a defined way, and a folder in which Make Studio finds the scripts.

## Programs in a script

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

`python` and `powershell` contain the code, `python-file` and `powershell-file` the path of a file, like `batch` and `batch-file`. `program` starts any other program with the same rules, for example one in Rust, Kotlin, Swift, Go, C++ or .NET, or Java with `java -jar`:

```
program "tools\check.exe"
  arguments: ["--strict"]
  inputs: ["FILE" -> "%SETUPFILE%"]
  results: ["STATE" -> "STATE"]
```

- **Inputs** are environment variables with `MS_` in front of the name. Without the prefix an input called `PATH` would break the program.
- **`%NAME%` is not replaced in the code.** It would be a character with another meaning in Python, and a value with a quote could become code. Values are only passed with `inputs:`.
- **Passwords** are passed the same way: `inputs: ["PASSWORD" -> "%SIGN_PASSWORD%"]`. They are never written to a file.
- **Results** are written to the file named in `MS_RESULTS`, as a JSON object. `results:` saves them in variables like in `run`. A listed result which is missing is an error. Large data stays in a file, and only its path is a result.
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
| `Set-Content` and `Out-File` of PowerShell 5.1 write ANSI or UTF-16 | The file with the results is read in all usual character sets |
| If Make Studio was started from PowerShell 7, PowerShell 5.1 inherits its module path and does not find its own commands | The variable `PSModulePath` is removed for PowerShell 5.1 |

An environment variable with one million characters arrived completely in Python, so long lists are possible.

### Which Python and which PowerShell

- `powershell` is Windows PowerShell 5.1, with 64 bit. Every Windows has it, so a script behaves the same on every computer. `version: 7` uses PowerShell 7, and is an error if it is not installed.
- `python` is found with the launcher `py`, then in the `PATH`. The placeholder of Windows which only opens the Microsoft Store is skipped. `version: "3.10"` is the oldest possible version.
- If the folder of the script contains `.venv`, its Python is used.
- Make Studio does not install Python or packages. The error message says what is missing.

## Lists, tables and JSON

A result can be a text, a number, a bool, a list of texts, or any other JSON value. A list of texts becomes a list with one entry per line, like today. Everything else is saved as **JSON** text. Make Studio recognizes it by the content, so it also works for the output of a program. Existing plugins see it as text.

```
github.release "v5.0"
  result: RELEASE
message "%RELEASE.url%"

for each ROW in MEASUREMENTS
  message "%ROW.name%: %ROW.max%"
end
```

- `%RELEASE.url%` reads a value, `%RELEASE.files.0.name%` the first entry of a list.
- Dots are already possible in names. If there is a variable with exactly this name, it is used.
- A name which does not exist in the JSON value is an error, because it is usually a typing error.
- `for each` goes through the entries of a JSON list.
- There are no commands to filter or calculate. This is done in Python, otherwise the script format becomes a programming language.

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
- The first lines are read when Make Studio starts, or with `use` when the script is opened. Nothing is executed. An incorrect plugin is reported in the log and does not prevent the start.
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

## Help for developers

- `ms /plugin new signing` creates a folder with a working example and a test, for Python or PowerShell.
- `ms /plugin check signing` checks descriptions, names and files.
- `ms /plugin list` shows all plugins with their folder and commands.
- A short guide which is complete enough for an AI tool to write a plugin with it.
- For DLLs: the wizard with renewed templates for Delphi and C#.

## Marketplace

The core stays open source. Plugins can be installed later, step by step:

1. Copy the folder.
2. `ms /plugin install signing` installs from a public catalog, which is a Git repository. Every entry has a version and a checksum.
3. A website, when there are enough plugins.

Only checked entries are in the catalog, and the source is visible, because a plugin can do everything the user can do. Compiled files are rejected. Before plugins are sold, the licenses have to be clarified: the core contains files under MIT and MPL 1.1.

### Idea: compiled plugins in the catalog

Not decided and not started. The catalog only contains scripts now, plugins as DLL come with the setup or are copied by hand. For a marketplace they would be useful:

- First only plugins of the project itself. Plugins of others only if the project builds them from the visible source and signs them.
- Make Studio checks the signature in addition to the checksum, and the dialog marks the plugin as compiled.
- A loaded DLL is locked. A new version is stored next to it and exchanged at the next start.
- The catalog names the version of the interface and 64 bit, so that a plugin which does not fit is not offered.
- The catalog of a company can contain compiled files, there the company decides.

## Safety

- A plugin can do everything the user can do, like a DLL or a batch command today. `use` does not change this, because the script itself could contain the same code.
- It gets only its inputs, its own passwords and no other variables of the script.
- Make Studio never downloads a plugin without a command of the user.

## First plugins

| Plugin | Commands | Uses |
|---|---|---|
| `signing` | `sign`, `verify` | `signtool` from the Windows SDK, `verify` only PowerShell |
| `github` | `release`, `upload` | GitHub command line `gh` |
| `http` | `get`, `post`, `download` | PowerShell |

With them the first of the two test sequences is possible: build a setup, sign and publish it. For the second one, check new measurement files and create a report, `python` is enough.

Existing plugins with a DLL stay as they are.

## Steps

1. Done: load C# plugins for the .NET Framework 4, example and test
2. Done: `program`, `python` and `powershell` with inputs, results and dialogs. How they work is described in [script-format.md](../script-format.md#other-programs)
3. Done: JSON in variables, see [script-format.md](../script-format.md#json)
4. Done: plugin folders, `description`, `use`, commands in the editor, `ms /plugin new`, `check` and `list`, see [extensions.md](../extensions.md). New templates for DLLs in Delphi and C#, example in C++
5. Done: the plugins `signing`, `http` and `github`, included in the setup, see [plugins.md](../extensions.md#included-plugins)
6. Done: catalog, `ms /plugin install` and *Extra / Plugins* in the editor, see [plugins.md](../extensions.md#the-catalog)

Every step has its own tests and documentation.

## Decisions

| Question | Decision | Reason |
|---|---|---|
| DLL or external? | Both. A DLL only if Make Studio itself has to be changed | External plugins are easier to write, and possible in every language |
| Languages for DLLs? | Delphi and C#, an example for C++. Lazarus is not supported any more | Only Delphi would exclude most developers |
| Java, Kotlin, Rust, Swift? | As external plugins | Every program which reads environment variables and writes JSON is possible |
| Own dialogs in external plugins? | No, the dialog is created | Who needs an own dialog writes a DLL |
| Tables as result? | JSON in variables, access with `%NAME.value%` | Existing plugins still see a text |
| How does code get its values? | Only with `inputs:`, not with `%NAME%` in the code | A value can never become code |
| Which PowerShell? | 5.1, version 7 only if the script says so | Same behaviour on every computer |
| Python packages? | Not installed by Make Studio, but `.venv` is used | An installation in the background changes the computer and needs the internet |
| Plugins next to a script? | Yes, but only with `use` | It is visible in the script where a command comes from |
