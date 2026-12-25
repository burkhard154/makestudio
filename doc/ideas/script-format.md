# Draft: a readable script format

Status: December 2026. Steps 1 to 3 and the conversion with `ms.exe` are implemented, see [Readable script format](../script-format.md). That document describes the current state, this one the reasons and the next steps.

Different from this draft: `for each`, `folder:` and the folder of the script as working directory of batch commands are still missing. Batch commands run in the data folder of Make Studio as before.

## Goals

- Easy to read and to write, by people and by AI tools
- Changes are easy to see in Git and SVN
- The editor and existing plugins keep working, plugins do not have to be changed
- Old `.jmk` files can still be opened and executed

## Example

The test `30_batch_exit_code.jmk`, 61 lines today, in the new format:

```
makestudio 5

# the exit code of a batch command is an error
set TRACE = ""
try
  batch """
    exit 3
    """
  set TRACE += "x;"
except
  set TRACE += "c:%ErrorCode%;"
end
```

Installing Delphi packages:

```
makestudio 5

set DCU = "%SCRIPTDIR%\dcu\d37\win32"

delphi.version 13
delphi.platform win32

delphi.searchpath [
  "om\omCore"
  "om\omData"
]
  all-platforms: true

delphi.compile "om\omCore\omCoreD.dpk"
  switches: "-B -NU%DCU%"

delphi.install "om\omCore\omCoreDclD.dpk"
  switches: "-B -NU%DCU%"

if DEPLOY = true
  innosetup "setup\setup.iss"
    output: "setup\Output\Setup_%VERSION%"
end
```

## Rules

1. **First line:** `makestudio 5`. The number is the version of the format.
2. **One command per line:** name, then the main value. `delphi.install "a.dpk"`
3. **More parameters** follow as `name: value`, one per line. Parameters with default values are left out.
4. **Indentation** is only for reading. A line starting with `name:` belongs to the command above it.
5. **Text** is written in double quotes. A backslash is a normal character, so Windows paths need no escaping. A quote inside a text is doubled: `"say ""hello"""`.
6. **Numbers, `true`, `false` and fixed values** such as `win32` are written without quotes.
7. **Lists** are written in `[ ]`, one entry per line. There are no counters and no numbered names any more.
8. **Longer text** such as batch commands or Pascal Script is written between `"""`. The indentation of the closing line is removed from every line. If the text itself contains `"""`, use four quotes outside.
9. **Variables** stay as they are: `%NAME%` inside a text.
10. **Comments** start with `#` on a line of their own. They are shown in the editor and are not lost when saving.
11. **Relative paths** start at the folder of the script, also in include files. `"om\omCore\omCoreD.dpk"` works on every drive.
12. **Encoding** is UTF-8. Names of commands and variables are not case-sensitive.

A path inside another text, for example in compiler switches, cannot be recognized. The variable `%SCRIPTDIR%` contains the folder of the script for this purpose.

Relative paths need the description of the plugin (see below), because only the description says which parameters are paths. They are converted to full paths before the plugin gets them. Old scripts are not changed. In batch commands the working directory is the folder of the script.

## Program control

```
if VERSION >= 5            # also  =  <>  <  >  <=  contains
else
end

if file-exists SETUPFILE   # name of a variable, also path-exists
end

for N = 1 to 3
end

for each FILE in FILES      # new command, a list from a previous command
end

while N < 10
end

try
except
finally
end

raise "File is missing" code: 5
include "common.jmk"       # old and new format can include each other
```

The comments at the end of the lines above are only for this document, see rule 10.

## Variables

```
set NAME = "text"
set COUNT = 5
set LIST += "more text"
set TODAY = now("YYYYMMDD")
set VERSION = file-version("bin\app.exe")
```

## Settings for a single command

- **Disabled command:** put `off` in front of it: `off delphi.install "a.dpk"`
- **Ignore errors:** `on-error: continue`

## How it works with the plugins

Every command in Make Studio has a type (`Delphi32.Module`) and a list of parameters. This stays the same, the new format is only another way to load and save them.

- **Description per plugin:** a text file next to the plugin contains the short names, default values, fixed values and which parameters are paths, for example `delphi.install` = `Delphi32.Module` with `Action=1`. The same file can be used for the documentation, for completion in an editor and for the AI interface.
- **Without a description:** the command is written with its original names. So every plugin works, including old ones.

```
resources.EditVersion
  Filename: "%BASEPATH%\source\framework\msver.rc"
  IncreaseType: "3"
```

## Compatibility

- Old files are recognized by their first line and work as before. Make Studio keeps the format when saving. Converting is a separate function (*Save as*, or `ms.exe` with an option).
- **New files need their own extension.** Older versions of Make Studio do not recognize the new format. They would load an empty program, report success and overwrite the file when saving. It is `.ms`, like the program `ms.exe`. 3ds Max uses the same extension for its scripts (MAXScript). So the setup must not take over an existing assignment of `.ms` without asking. GitHub takes `.ms` for other languages, a line in `.gitattributes` corrects this.
- The converter has to write `check-exit-code: false` for batch commands from scripts before 4.2, because the default for new commands is `true`.
- Batch commands from old scripts run in the data folder of Make Studio. The converter has to keep this, for example with `folder:`.
- Captions are not saved if the plugin creates them itself. Captions changed by hand are kept as `caption:`.

## First check

A simple test converter was run on 305 existing scripts with 6018 commands:

| | Today | New |
|---|---|---|
| Lines, all scripts | 54534 | 16395 |
| `setup/build.jmk` | 339 | 124 |

About 94 % of the commands could be written in a short form, the others with their original names. This only showed that the format is sufficient.

The final reader and writer were tested with 358 scripts and 6722 commands. All were converted, read back and compared without a difference. 99.6 % of the commands have a short form, 61321 lines became 18751.

## Decisions

- Short names are in English only.
- Common default values for several commands, so that `switches:` is not repeated for every package, are useful but come later.
- The editor shows the text next to the list, at first read-only. Editing the text follows later.

## Suggested steps

1. Agree on this draft
2. Reader and writer with tests: convert every old script, read it back and compare all parameters
3. Descriptions for the included plugins
4. *Save as* in the editor, conversion with `ms.exe`
5. Text view in the editor, read-only
6. Editing the text, common default values
