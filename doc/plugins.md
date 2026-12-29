# Write a plugin

[Included plugins](#included-plugins) are at the end of this page.

A plugin without a DLL is a folder with scripts. Every script (`*.ms`) is a command, and Make Studio creates the dialog, the checks and the documentation from its first lines. The work can be done by Make Studio commands, Python, PowerShell or any other program.

You only need a [DLL](#plugins-with-a-dll) if Make Studio itself has to be changed, for example for an own dialog or a menu item.

## In five minutes

In the editor: *Extra / Plugins... / New plugin...* creates a working example, and *Help / Introduction* leads through it step by step. The same on the command line:

```
ms /plugin new textfile
ms textfile\test\test.ms
ms /plugin check textfile
```

`new` creates a working example with PowerShell, `ms /plugin new textfile /python` one with Python:

```
textfile\
  count-lines.ms      the command textfile.count-lines
  count-lines.ps1     does the work
  README.md
  test\
    test.ms           uses the command and checks the result
    lines.txt
```

A script uses it like every other command:

```
makestudio 5

use "textfile"

textfile.count-lines "readme.txt"
  skip-empty: true
  result: LINES
message "%LINES%"
```

## The script of a command

```
makestudio 5

description "Counts the lines of a text file"
input FILE
  description: "Text file"
  type: file
input SKIP_EMPTY = false
  description: "Do not count empty lines"
result LINES
  description: "Number of lines"

powershell-file "count-lines.ps1"
  inputs: [
    "FILE" -> "%FILE%"
    "SKIP_EMPTY" -> "%SKIP_EMPTY%"
  ]
  results: ["LINES" -> "LINES"]
```

The first part describes the command:

| Line | Meaning |
|---|---|
| `description "..."` | What the command does. It is shown in the dialog and by `ms /plugin list` |
| `input NAME` | A value which must be given |
| `input NAME = value` | A value with a default |
| `secret NAME from "name"` | A password from the Windows Credential Manager. With `optional: true` the command also works without it |
| `result NAME` | A variable which the script must set |

`type:` of an input is `text`, `number` (whole number), `bool`, `file`, `folder` or `lines` (a text for which the dialog has several lines, for example a list). `values: ["a" "b"]` lists the possible values. All details are in [script-format.md](script-format.md#inputs-and-results).

After it, all commands are possible, also the ones of other plugins. `use ".."` and `use "."` work too.

### How it is called

| In the plugin | In the script which uses it |
|---|---|
| Folder `signing`, file `sign.ms` | `signing.sign` |
| The first `input` | The main value behind the name: `signing.sign "setup.exe"` |
| Other inputs, `TIMESTAMP_URL` | Lower case, `-` instead of `_`: `timestamp-url: "http://..."` |
| `secret PASSWORD from "signing"` | `password: "customer"` uses another stored password. Without it, `signing` is used |
| `secret TOKEN` with `optional: true` | `token: "customer"`. Without it, no password is used, `TOKEN` is empty. Use this if the password is sent somewhere the caller decides |
| The first `result` | `result: VARIABLE` |
| All results | `results: ["NAME" -> "VARIABLE"]` |

- Names of folders and files consist of letters, digits, `-` and `_`. The name of a folder must not be the first part of another command, for example `zip`.
- `RESULT`, `RESULTS`, `CAPTION` and `ON_ERROR` are not possible as names of inputs and passwords, except for the first input.
- A script whose name begins with `_` is not a command, for example one that is only used with `run`. Scripts in subfolders are not commands either.

## What the script can rely on

- It has its own variables and does not see the ones of the caller, only its inputs, its passwords and the variables of the system. Use [`run`](script-format.md#run-another-script) as a comparison, the rules are the same.
- Inputs are checked before it starts. A `file` or `folder` is a complete path, but it is not checked if it exists.
- The current folder of Python, PowerShell and other programs is the folder of the plugin.
- If it ends with an error, the command has failed. The message is shown to the user, so say what is wrong: `raise "The file is not signed"`.

### Nobody is there

With `ms <file> /unattended`, and in a [scheduled run](schedule.md), the environment variable `MS_UNATTENDED` has the value `1`. Then nobody can answer a question. Do not open a window, end with an error which says what is missing.

Make Studio closes message boxes of DLL plugins itself, and the command fails. A form of your own is not closed. In Delphi, call `CannotAsk` of `msPluginErrors.pas` before you show it.

## Python and PowerShell

Inputs are environment variables with `MS_` in front of the name. Results are written as one JSON object to the file in `MS_RESULTS`.

```python
import json
import os

path = os.environ["MS_FILE"]
with open(os.environ["MS_RESULTS"], "w", encoding="utf-8") as file:
    json.dump({"SIZE": os.path.getsize(path)}, file)
```

```powershell
$file = Get-Item $env:MS_FILE
@{ SIZE = $file.Length } | ConvertTo-Json | Set-Content $env:MS_RESULTS
```

- All inputs are texts. A bool is `True` or `False`, PowerShell compares without upper and lower case, in Python use `.lower() == "true"`.
- Every input which the code needs must be in `inputs:`, also passwords.
- A result can be a text, a number, a list or an object. A list of texts can be used with `for each`, objects with `%NAME.value%`.
- Every exit code except 0 is an error, the message is the last line of the error output. In Python: `sys.exit("The file is empty")`.
- PowerShell is version 5.1, except with `version: 7`.
- If the folder of the plugin contains `.venv`, Python uses it. Make Studio does not install packages, write in the README what is needed.

Other programs work the same way with [`program`](script-format.md#other-programs).

## Several languages

Write the script in English. Translations are files in the folder `lang`, one per language, named after its code: `de.json`, `fr.json`, `pt-BR.json`. Make Studio shows them in the dialog of the command and in the list of plugins if the user has selected this language.

```json
{
  "format": 1,
  "plugin": "Dateien in den Shop laden",
  "commands": {
    "upload": {
      "description": "Lädt eine Datei hoch",
      "inputs": { "FILE": "Datei, die hochgeladen wird" },
      "secrets": { "TOKEN": "Zugriffstoken" },
      "results": { "URL": "Adresse der Datei" }
    }
  }
}
```

- `plugin` describes the plugin in the list. Below `commands` are the names of the scripts without `.ms`.
- Save the file as UTF-8.
- Names of commands, inputs and results are never translated, because they are part of the scripts.
- Everything which is missing is shown in English. `ms /plugin check` reports missing texts as warnings, and incorrect files or unknown names as errors.
- `ms.exe` and the MCP server always use the English texts. If an AI tool wants to run a script, the window for the approval shows the script itself and no translations.
- **Messages of your program:** the environment variable `MS_LANGUAGE` contains the language, for example `de` or `en`. You do not have to use it. It is `en` if `ms.exe` runs the script.

A script which uses the plugin should compare `ErrorCode` or a result, not the text of `ErrorMessage`. It can be translated.

## Test and check

- `ms sign.ms FILE=setup.exe` starts the script of a command directly.
- `ms /plugin check <folder>` checks the descriptions, the syntax of all scripts and if the used files exist. The exit code is 1 if there is an error. Missing descriptions are only warnings.
- `ms /describe sign.ms` shows inputs, results and passwords as JSON.
- Write a script in `test` which uses the command with `use ".."` and ends with `raise` if the result is wrong. `ms` returns the exit code 1 then, so a build server can run it.

## Where plugins are

| Folder | For |
|---|---|
| Any folder with `use "tools\signing"` | Plugins of a project, in Git together with the script |
| `%APPDATA%\MakeStudio\plugins` | Plugins of the user, no `use` is needed |
| `plugins` in the program folder | Included with Make Studio |

- `use` is at the beginning of the script. The path starts at the folder of the script, variables are not possible.
- If a plugin is installed and named with `use`, the one of `use` is taken.
- If the name exists in both installed folders, the included one is taken and the log contains a message.
- Installed plugins are read at the start of Make Studio and after changes in *Extra / Plugins*. An incorrect one is reported in the log.

## Rules for good plugins

- One command does one thing. Name it like a verb: `sign`, `upload`.
- Give inputs a default value if there is a usual one.
- Use `secret` for passwords, never `input`. Do not pass them in `arguments:`, other programs could see them there.
- Do not ask questions and do not show windows, the script can run on a build server.
- Return paths and numbers as `result`, not only as text in the log.
- A plugin can do everything the user can do. Say in the README if it uses the internet or changes files.

## The catalog

*Extra / Plugins* in the editor shows the installed plugins and the ones in the catalog, and installs, updates and removes them. The command line does the same:

```
ms /plugin search csv
ms /plugin install csv
ms /plugin update
ms /plugin remove csv
```

- `update` without a name updates all plugins from the catalog.
- If files of an installed plugin were changed or added, `update` and `remove` stop. The editor asks, on the command line `/force` overwrites them. A virtual environment (`.venv`) is kept.
- Included plugins and copied folders are never changed.
- A package is only installed if its SHA-256 checksum is the one of the catalog and the plugin has no errors. If something fails, the old version stays.
- If a script is opened in the editor and a plugin is missing, the editor offers to search for it.

The public catalog is the repository [makestudio-plugins](https://github.com/burkhard154/makestudio-plugins). It is not public before the release of version 5. How to submit a plugin is described there.

A company can have its own catalog. It needs a `catalog.json` and the packages, on an `https` address or in a folder; `build.py` of the repository creates both. The public catalog only accepts visible source, no programs and DLLs; for your own one there is `build.py --allow-binaries`. `ms /plugin catalog <address or folder>` or *Catalog...* in the dialog selects it, `ms /plugin catalog default` sets it back. The environment variable `MAKESTUDIO_CATALOG` has priority, for example on a build server.

## Included plugins

They are installed by the setup in the folder `plugins` and need no `use`. They are also examples: every command is one short script and one PowerShell file.

| Plugin | Commands | Needs |
|---|---|---|
| [signing](../bin/plugins/signing/README.md) | `signing.sign`, `signing.verify` | Windows SDK to sign |
| [http](../bin/plugins/http/README.md) | `http.get`, `http.post`, `http.download` | nothing |
| [github](../bin/plugins/github/README.md) | `github.release`, `github.upload` | GitHub command line `gh` |
| [trubus](../bin/plugins/trubus/README.md) | `trubus.build` | [Trubus](https://github.com/burkhard154/trubus) |

Build a setup, sign and publish it:

```
makestudio 5

innosetup "setup.iss"
  result: SETUPFILE
signing.sign "%SETUPFILE%"
  certificate: "My Company"
github.release "v5.0"
  repo: "owner/name"
  files: "%SETUPFILE%"
  draft: true
```

## Plugins with a DLL

They can add own dialogs and menu items, and must be built for 64 bit. The interface is described in the help under *Creating plugins*.

| Language | Start with |
|---|---|
| Delphi | The wizard in the menu *Extra* creates a project for Delphi 12 and 13 |
| C# (.NET Framework 4) | The same wizard, or the example in [source/examples/csharp](../source/examples/csharp/README.md) |
| C++ | The example in [source/examples/cpp](../source/examples/cpp/README.md) |

### Short names: the file `.commands`

A command from a DLL has names like `dialogs.msgbox` and `ReturnValue`. A text file next to the plugin gives it short ones, for example `zip_Plugin.commands` for `zip_Plugin.jpl`. Make Studio loads all files `*.commands` in the program folder.

```
[message]
type=dialogs.msgbox
caption=Messagebox
main=Text, text
symbol=Style, enum(none=0|information=1|question=2|warning=3|error=4), default=0
variable=ReturnValue, text
help=Shows a message and waits for the user
help.main=Text
help.symbol=Symbol next to the text
example=message "Finished"
example=  symbol: information
```

In a script this command is `message "Finished"`. The file has nothing to do with the dialog, the DLL draws it. Without the file the command works as well, but with the original names, without `result:`, and an AI tool gets no explanation. A plugin without a DLL does not need it, everything is in the script.

You do not have to begin with an empty file:

- The wizard in the menu *Extra* creates it together with the project.
- `ms /plugin commands <plugin> [<file>]` writes a draft for a plugin which is already in the program folder, for example `ms /plugin commands nsis_Plugin`. It asks the DLL for the names and default values of the parameters. What they mean, which values are possible and whether there is a result is only known to you: add it, copy the file next to the plugin and start Make Studio again.

| Line | Meaning |
|---|---|
| `[name]` | Name of the command in a script |
| `type=` | Identifier of the command in the DLL (`GetIdentifier`) |
| `main=Parameter, type` | The value behind the name of the command |
| `short=Parameter, type[, default=value]` | Every other parameter. The default value is not written into scripts |
| `short=Count/Param#, type` | A list which is saved as `Count`, `Param1`, `Param2`... |
| `caption=` | The caption of a new command, it is not written into scripts either. Without this line no caption is written, for commands which create it from their values |
| `result=` | What `result:` returns. Only if the plugin calls `SetResult` |
| `help=`, `help.main=`, `help.short=` | Explanations of the command and its parameters |
| `example=` | One line of an example |

| Type | Value in a script |
|---|---|
| `text`, `int` | Text in quotes, number |
| `path` | Like `text`, but a relative path starts at the folder of the script |
| `name` | Name of a variable |
| `bool(False\|True)` | `true` and `false`. In brackets: what the plugin saves for false and true |
| `enum(name=value\|name=value)` | One of the names |
| `lines` | Text with several lines |
| `texts`, `paths` | Lists, only together with `Count/Param#` |

There are more types for special cases, see `TCommandDescriptions.LoadFromStrings` in `source/framework/msScriptFormat.pas`. The files of the included plugins in `bin` are good examples.

### Language

`IJApplication2.ApplicationLanguage` returns the language of Make Studio, for example `de`, and `en` in `ms.exe`. A plugin which wants to be translated reads it in `RegisterPlugin`:

| Language | How |
|---|---|
| Delphi | GnuGetText with a file of its own, `locale\<language>\LC_MESSAGES\<plugin>.mo` next to the DLL. Add `gnugettext.pas` and `msLanguage.pas` from `source/framework` to the project, call `StartTranslation('<plugin>', Language)` and derive the forms from `TLocalizedForm` |
| C# | `Thread.CurrentThread.CurrentUICulture = new CultureInfo(language)`, the texts are in `.resx` files |
| C++ | The plugin selects its texts itself |

What is saved in a script must be the same in every language, for example the caption of a command or a selected value. Make Studio translates only what it shows.
