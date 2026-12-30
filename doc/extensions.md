# Write an extension

[Included extensions](#included-extensions) are at the end of this page.

An extension is a folder with scripts. Every script (`*.ms`) is a command, and Make Studio creates the dialog, the checks and the documentation from its first lines. The work can be done by Make Studio commands, Python, PowerShell or any other program.

You only need a [plugin](plugins.md), a DLL, if Make Studio itself has to be changed, for example for an own dialog or a menu item.

## In five minutes

In the editor: *Extra / Extensions... / New extension...* creates a working example, and *Help / Introduction* leads through it step by step. The same on the command line:

```
ms /extension new textfile
ms textfile\test\test.ms
ms /extension check textfile
```

`new` creates a working example with PowerShell, `ms /extension new textfile /python` one with Python:

```
textfile\
  count-lines.ms      the command textfile.count-lines
  count-lines.ps1     does the work
  help\en\
    index.html        page in the help of Make Studio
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
| `description "..."` | What the command does. It is shown in the dialog and by `ms /extension list` |
| `input NAME` | A value which must be given |
| `input NAME = value` | A value with a default |
| `secret NAME from "name"` | A password from the Windows Credential Manager. With `optional: true` the command also works without it |
| `result NAME` | A variable which the script must set |

`type:` of an input is `text`, `number` (whole number), `bool`, `file`, `folder` or `lines` (a text for which the dialog has several lines, for example a list). `values: ["a" "b"]` lists the possible values. All details are in [script-format.md](script-format.md#inputs-and-results).

After it, all commands are possible, also the ones of other extensions. `use ".."` and `use "."` work too.

### How it is called

| In the extension | In the script which uses it |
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
- The current folder of Python, PowerShell and other programs is the folder of the extension.
- If it ends with an error, the command has failed. The message is shown to the user, so say what is wrong: `raise "The file is not signed"`.

### Nobody is there

With `ms <file> /unattended`, and in a [scheduled run](schedule.md), the environment variable `MS_UNATTENDED` has the value `1`. Then nobody can answer a question. Do not open a window, end with an error which says what is missing.

Make Studio closes message boxes of plugins itself, and the command fails. A form of your own is not closed. In Delphi, call `CannotAsk` of `msPluginErrors.pas` before you show it.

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
- For warnings and further errors, write JSON lines to the file in `MS_MESSAGES`, see [Other programs](script-format.md#other-programs). In a script, use `warning`.
- If the folder of the extension contains `.venv`, Python uses it. Make Studio does not install packages, write in the README what is needed.

Other programs work the same way with [`program`](script-format.md#other-programs).

## Several languages

Write the script in English. Translations are files in the folder `lang`, one per language, named after its code: `de.json`, `fr.json`, `pt-BR.json`. Make Studio shows them in the dialog of the command and in the list of extensions if the user has selected this language.

```json
{
  "format": 1,
  "extension": "Dateien in den Shop laden",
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

- `extension` describes the extension in the list. Below `commands` are the names of the scripts without `.ms`.
- Save the file as UTF-8.
- Names of commands, inputs and results are never translated, because they are part of the scripts.
- Everything which is missing is shown in English. `ms /extension check` reports missing texts as warnings, and incorrect files or unknown names as errors.
- `ms.exe` and the MCP server always use the English texts. If an AI tool wants to run a script, the window for the approval shows the script itself and no translations.
- **Messages of your program:** the environment variable `MS_LANGUAGE` contains the language, for example `de` or `en`. You do not have to use it. It is `en` if `ms.exe` runs the script.

A script which uses the extension should compare `ErrorCode` or a result, not the text of `ErrorMessage`. It can be translated.

## Help

The help of Make Studio shows a page for every extension. `help\en\index.html` in the folder of the extension is the first one, `help\de\index.html` the German one. The descriptions of the commands from the scripts are added automatically, so the page only explains what is not obvious: what is needed, examples, limits. Further pages, links and pictures are described on the page [Help pages](../res/help/en/help_pages.html) of the help. Without a page only the descriptions are shown.

## Test and check

- `ms sign.ms FILE=setup.exe` starts the script of a command directly.
- `ms /extension check <folder>` checks the descriptions, the syntax of all scripts and if the used files exist. The exit code is 1 if there is an error. Missing descriptions are only warnings.
- `ms /describe sign.ms` shows inputs, results and passwords as JSON.
- Write a script in `test` which uses the command with `use ".."` and ends with `raise` if the result is wrong. `ms` returns the exit code 1 then, so a build server can run it.

## Where extensions are

| Folder | For |
|---|---|
| Any folder with `use "tools\signing"` | Extensions of a project, in Git together with the script |
| `%APPDATA%\MakeStudio\extensions` | Extensions of the user, no `use` is needed. In a [portable](portable.md) Make Studio: `userdata\extensions` beside the program |
| `extensions` in the program folder | Included with Make Studio |

- `use` is at the beginning of the script. The path starts at the folder of the script, variables are not possible.
- If an extension is installed and named with `use`, the one of `use` is taken.
- If the name exists in both installed folders, the included one is taken and the log contains a message.
- Installed extensions are read at the start of Make Studio and after changes in *Extra / Extensions*. An incorrect one is reported in the log.

## Rules for good extensions

- One command does one thing. Name it like a verb: `sign`, `upload`.
- Give inputs a default value if there is a usual one.
- Use `secret` for passwords, never `input`. Do not pass them in `arguments:`, other programs could see them there.
- Do not ask questions and do not show windows, the script can run on a build server.
- Return paths and numbers as `result`, not only as text in the log.
- An extension can do everything the user can do. Say in the README if it uses the internet or changes files.

## The catalog

*Extra / Extensions* in the editor shows the installed extensions and the ones in the catalog, and installs, updates and removes them. The command line does the same:

```
ms /extension search csv
ms /extension install csv
ms /extension update
ms /extension remove csv
```

- `update` without a name updates all extensions from the catalog.
- If files of an installed extension were changed or added, `update` and `remove` stop. The editor asks, on the command line `/force` overwrites them. A virtual environment (`.venv`) is kept.
- Included extensions and copied folders are never changed.
- A package is only installed if its SHA-256 checksum is the one of the catalog and the extension has no errors. If something fails, the old version stays.
- If a script is opened in the editor and an extension is missing, the editor offers to search for it.

The public catalog is the repository [makestudio-extensions](https://github.com/burkhard154/makestudio-extensions). It is not public before the release of version 5. How to submit an extension is described there.

A company can have its own catalog. It needs a `catalog.json` and the packages, on an `https` address or in a folder; `build.py` of the repository creates both. The public catalog only accepts visible source, no programs and DLLs; for your own one there is `build.py --allow-binaries`. `ms /extension catalog <address or folder>` or *Catalog...* in the dialog selects it, `ms /extension catalog default` sets it back. The environment variable `MAKESTUDIO_CATALOG` has priority, for example on a build server.

## Included extensions

They are installed by the setup in the folder `extensions` and need no `use`. They are also examples: every command is one short script and one PowerShell file.

| Extension | Commands | Needs |
|---|---|---|
| [signing](../source/extensions/signing/help/en/index.html) | `signing.sign`, `signing.verify` | Windows SDK to sign |
| [http](../source/extensions/http/help/en/index.html) | `http.get`, `http.post`, `http.download` | nothing |
| [github](../source/extensions/github/help/en/index.html) | `github.release`, `github.upload` | GitHub command line `gh` |
| [trubus](../source/extensions/trubus/help/en/index.html) | `trubus.build` | [Trubus](https://github.com/burkhard154/trubus) |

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
