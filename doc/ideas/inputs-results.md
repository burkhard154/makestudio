# Draft: inputs, results and lists

Status: December 2026. Step 1 of the [direction for version 5](ideas.md). The last section contains the decisions. All steps are implemented, see [Readable script format](../script-format.md).

## Why

A script is hard to use from outside today. Nobody can see which variables it expects, they cannot be passed on the command line, and the only answer is the exit code. Commands pass their results to the next command with text files or variables with fixed names.

With described inputs and results the same script can be started in the editor, on a build server, from another script and by an AI tool.

## Example

```
makestudio 5

input VERSION
  description: "Version number, for example 5.0.1"
input CONFIG = "Release"
  values: ["Debug" "Release"]
input SIGN = true
result SETUPFILE
  description: "Complete path of the setup"

delphi.compile "source\app.dpr"
  switches: "-B -D%CONFIG%"

set FILES = files("bin\*.exe")
if SIGN = true
  for each FILE in FILES
    run "sign.ms"
      inputs: ["FILE" -> "%FILE%"]
  end
end

innosetup "setup\setup.iss"
  output: "setup\Output\Setup_%VERSION%"
set SETUPFILE = "%SCRIPTDIR%\setup\Output\Setup_%VERSION%.exe"
```

```
ms build.ms VERSION=5.0.1 SIGN=false
```

## Inputs

- `input NAME` must be given. `input NAME = value` has a default value.
- The type follows from the default value: text, whole number, `true` or `false`. `type: file` and `type: folder` are for paths, `type: number` and `type: bool` for inputs without a default value. Without a type it is text.
- `values: [ ]` lists the possible values, `description:` explains the input.
- Inputs and results are at the beginning of the script, only comments may be in front of them. So they can be read without running anything.
- A missing input, an unknown name and a wrong value are errors, and the script is not started. A typing error on the command line must not be ignored.
- Relative paths of `type: file` and `type: folder` start at the current folder on the command line, and at the folder of the script for default values.
- In the editor a dialog asks for the inputs before the start. It is created from the description and shows the values of the last run.

## Results of a script

`result NAME` describes a variable which contains a result at the end. If it does not exist after a successful run, this is an error.

```
ms build.ms VERSION=5.0.1 /result build-result.json
```

The file contains everything another program needs:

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
  }
}
```

It is also written after an error. The exit code stays 0 or 1.

## Describe and check without running

```
ms /describe build.ms
ms /check build.ms
```

- `/describe` returns inputs and results as JSON. The MCP server uses the same function later.
- `/check` reads the script and reports syntax errors and unknown commands.

## Run another script

`include` stays as it is: both scripts use the same variables. This is good for common settings, but a script can change variables of the other one by mistake.

`run` executes a script with its own variables:

```
run "sign.ms"
  inputs: ["FILE" -> "%SETUPFILE%"]
  results: ["SIGNED" -> "SETUP_SIGNED"]
```

- The script only gets its inputs and the system variables. Afterwards the variables of the caller are restored, and only the listed results are added.
- An error is passed on to the caller, as with `include`.
- Settings within a plugin, for example the selected Delphi version, are not variables. They remain changed after `run`.

If a script with inputs is started with `include`, variables with these names are used if they exist, otherwise the default values.

## Lists

A list is a text with one entry per line, as `for each` already uses it. So Pascal Script, batch commands and existing plugins can work with lists without a change.

```
set FILES = ["a.txt" "b.txt"]
set FILES = files("src\*.pas")
  subfolders: true
set FILES += ["c.txt"]
set COUNT = count(FILES)
```

- `+=` with a list adds entries. `+=` with a text still appends directly to the last line, as before.
- An entry cannot be empty and cannot contain a line break. Spaces at its beginning and end are removed.
- If an entry contains the name of another list, all its entries are added: `["%A%" "%B%"]`
- Not part of this step: a variable in place of a list parameter, for example `files: FILES` in `zip.files`. The plugins expect the entries when the script is loaded. Until then `for each` helps.

## Results of commands

Every command can store its result in a variable:

```
batch """
  git describe --tags
  """
  result: TAG
```

- `result:` belongs to the command like `on-error:`, plugins do not store the name themselves.
- A plugin calls the new function `IJApplication4.SetResult(Value)` before `ExecuteItem` returns, like `SetErrorInfo` today. Lists are passed as text with one entry per line.
- With `IJApplication4.ResultWanted` a plugin knows whether the result is used. `batch` then does not print the command lines, otherwise they would be part of the result.
- The file `*.commands` describes the result, so the editor, the documentation and AI tools know it. If a command has no result, `result:` is an error.
- First commands: `batch` and `batch-file` (output), `innosetup` (path of the setup), `unzip` (files). `message` keeps `variable:`.

## Old format and old versions

`input`, `result` and `run` are normal commands and can also be saved as `.jmk`, but versions before 5 do not know them. `ms script.jmk` without further parameters works as before.

## Passwords

Inputs must not be used for passwords: the command line is visible to other programs, and `set` writes the value to the log. Step 2 adds passwords which are stored in Windows. The type `secret` is reserved for this.

## Steps

1. Lists in `set`: `[ ]`, `files`, `folders`, `count`, `+=`
2. `input` and `result`, command line, `/describe`, `/check`, `/result`
3. Dialog for the inputs in the editor
4. `run`
5. `result:` for commands and `SetResult` for plugins

Every step is useful on its own and gets its own tests, documentation and pull request.

## Decisions

| Question | Decision | Reason |
|---|---|---|
| What is a list? | Text with one entry per line | Plugins and Pascal Script work without a change |
| Call another script | New command `run` with its own variables, `include` unchanged | A script cannot change variables of the other one by mistake |
| Missing or unknown input | Error before the start | A typing error is noticed |
| Result that is not set | Error at the end | The caller can rely on it |
