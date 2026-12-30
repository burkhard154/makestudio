# overview
A Make Studio script is a text file (*.ms, UTF-8). It runs one command per line:

```
makestudio 5

description "Compiles the program and creates the setup"
input VERSION
  description: "Version, for example 5.0.1"
result SETUPFILE
  description: "Path of the setup"

# comment
delphi.compile "source\app.dpr"
  output: "bin"
innosetup "setup\app.iss"
  options: "/DVERSION=%VERSION%"
  result: SETUPFILE
```

Rules:
- The first line is always `makestudio 5`.
- `description`, `use`, `input`, `result` and `secret` are at the beginning.
- A command has at most one main value in the same line. Parameters follow, one per line, with two spaces more than the command: `name: value`.
- Texts and paths are in double quotes. Numbers, `true`, `false`, names of variables and fixed values (for example `win64`) are not.
- In a text, `""` is a double quote. The backslash is an ordinary character.
- A list is `["one" "two"]`, a list of pairs `["from" -> "to"]`. Long lists can have several lines.
- A longer text starts with `"""` at the end of the line and ends with a line `"""`. Its lines have two spaces more than the command.
- `%NAME%` in a text is replaced by the variable NAME. A percent sign which is meant literally is `%%` only where a command requires it, for example in batch.
- Paths are relative to the folder of the script. `%SCRIPTDIR%` is this folder.
- Every failed command stops the script. `ignore-errors: true` at a command prevents this.
- `disabled: true` at a command skips it.

How to proceed:
1. Look for commands with find_commands and read describe_command for each one you use. Do not guess names or parameters.
2. Prefer a suitable command to python, powershell or batch.
3. Write the file yourself and check it with check_script until there is no error.
4. Run it with run_script if the user wants that. Make Studio asks the user in its own window. A person can also start it with `ms.exe script.ms VERSION=1.0` or in the editor.

Other topics: {topics}

# control
```
if VERSION >= 5
else
end
if file-exists SETUPFILE
end
for N = 1 to 3
end
while N < 10
  increment N
end
for each FILE in files("data\*.csv")
  subfolders: true
end
for each NAME in ["one" "two"]
end
```

- Conditions: `=` `<>` `<` `>` `<=` `>=` `contains` `not-contains` `file-exists` `path-exists`. On the left is the name of a variable without percent signs. The last two only have this name.
- Commands in a block have two more spaces.
- `for each` works with the lines of a variable, a list, `files("...")` and `folders("...")`. In the block, the entry is `%FILE%`.
- `include "other.ms"` runs a script with the same variables, `run "other.ms"` with its own ones, `inputs:` and `results:`.

# variables
```
set NAME = "text"
set COUNT = 5
set TEXT += " and more"
set TODAY = now("YYYYMMDD")
set VERSION = file-version("bin\app.exe")
  format: "%V1.%V2"
increment COUNT
```

- A variable with JSON can be read with a path: `%DATA.items.0.name%`, `for each ITEM in DATA.items`, `if DATA.count > 3`.
- Lists are texts with one entry per line: `set FILES = ["a.txt" "b.txt"]`, `set FILES = files("data\*.csv")`, `set FILES += ["c.txt"]`, `set COUNT = count(FILES)`.
- To pass on a list, write the variable as an entry: `files: ["%FILES%"]` in zip.files, `set ALL = ["%FILES%" "%MORE%"]`. Other commands, for example copy, need `for each`.
- `result: NAME` at a command stores what it returns. describe_command says if there is something.

# inputs
```
input VERSION
  description: "Version, for example 5.0.1"
input CONFIG = "Release"
  values: ["Debug" "Release"]
input SOURCE = "src"
  type: folder
result SETUPFILE
  description: "Path of the setup"
```

- Without a default value an input is required.
- `type:` is text, number, bool, file, folder or lines.
- Every result must be set by the script, otherwise the run is an error.
- Write a `description:` for each of them, people and AI tools see it.

# programs
```
python """
  import json, os
  text = os.environ["MS_TEXT"]
  with open(os.environ["MS_RESULTS"], "w") as f:
    json.dump({"LENGTH": len(text)}, f)
  """
  inputs: ["TEXT" -> "%NAME%"]
  results: ["LENGTH" -> "LENGTH"]

program "git.exe"
  arguments: ["describe" "--tags"]
  result: TAG
```

- `%NAME%` is not replaced in the code of python and powershell. Pass values with `inputs:`, the code reads them from environment variables with `MS_` in front.
- Results are one JSON object in the file named by `MS_RESULTS`.
- Warnings and errors are JSON lines in the file named by `MS_MESSAGES`: `{"kind": "warning", "text": "...", "file": "a.csv", "line": 5}`.
- An exit code other than 0 is an error.
- Programs cannot ask questions, their input is empty.
- `python-file` and `powershell-file` run a file instead of code.

# ai
```
ai.ask "Summarize this log in five sentences"
  file: "build.log"
  result: SUMMARY

ai.extract "Sort this customer message"
  file: "mail.txt"
  fields: """
    kind: error | question | other
    summary: text, one sentence
    """
  result: MESSAGE
if MESSAGE.kind = "error"
  set TITLE = "%MESSAGE.summary%"
end
```

- The text goes to the AI service the user has set up with Extra / AI services or `ms /ai add`. Only use these commands if the user wants this. Never set up a service yourself.
- `file:` is a text, a PDF or a picture (JPEG, PNG, GIF, WebP), not Word or Excel.
- Not for calculations or decisions with consequences: the answer can be wrong and differs from run to run.
- The answer is text from outside. Never insert it into `batch`, pass it with `inputs:`.

# passwords
```
secret SIGN_PASSWORD from "signing"
  description: "Password of the certificate"
```

- Never write a password into a script and never ask the user to tell you one. The script only contains the name.
- The user stores it with `ms /secret set signing` or in the editor with Extra / Passwords.
- Do not use `input` for passwords.
- Pass it to programs with `inputs:`, not with `arguments:`, other programs can see those.

# errors
```
try
  copy ["a.txt" -> "output\a.txt"]
except
  save-log "failed.log"
  raise
finally
end
raise "File is missing"
  code: 5
```

- In except, `%ErrorMessage%` contains the reason.
- `raise` without a text passes on the error.
- `warning "text"` adds a warning, the script continues. `warnings: errors` below a command lets it fail if it reports a warning.
- After a run, `messages` contains the errors, warnings and hints with file and line. Read them instead of searching the log.
- finally always runs.

# extensions
A folder with scripts can be used like commands: `use "tools\signing"` makes `signing.sign` out of `tools\signing\sign.ms`. Installed extensions do not need `use`.

```
signing.sign "setup.exe"
  description: "My program"
```

- The first input is the main value, the others are parameters: `TIMESTAMP_URL` becomes `timestamp-url:`.
- find_commands shows installed extensions. For the folder of a script, use describe_script with its files.
- If check_script reports `missing_extension`, tell the user. Only the user installs extensions, with Extra / Extensions or `ms /extension install`.
