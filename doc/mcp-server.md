# Server for AI tools

AI tools such as Claude Code or Codex can use Make Studio over MCP (Model Context Protocol). They find out which commands exist, read scripts, check what they have written and run scripts. **Before a script is started, Make Studio asks the user in its own window.** A script can also become a [tool of its own](#scripts-as-tools).

## Set up

Claude Code, for all projects of the user:

```
claude mcp add --scope user makestudio -- "C:\path\to\ms.exe" /mcp
```

Codex, in `%USERPROFILE%\.codex\config.toml`:

```
[mcp_servers.makestudio]
command = 'C:\path\to\ms.exe'
args = ["/mcp", 'V:\projects']
```

Other tools need the same two details: the program `ms.exe` and the parameter `/mcp`. The AI tool starts the server and ends it. There is no network port and no service.

`ms /mcp [<folder> ...]`: only scripts in these folders and their subfolders can be used. Without a folder it is the current folder, in Claude Code this is the project. In Git Bash write `-mcp`, because it changes `/mcp` to a path.

## Tools

| Tool | Answer |
|---|---|
| `find_commands` | Commands with one line about each, also those of plugins and extensions. `query` contains words which must all be there |
| `describe_command` | Main value, parameters, possible values, result and an example |
| `guide` | How a script is written, by topic |
| `read_script` | Text of a script. The old format (`.jmk`) is shown in the readable one |
| `describe_script` | Description, inputs, results and names of the passwords, like `ms /describe` |
| `check_script` | First error with its line and the name of a missing plugin or extension, or warnings about files which do not exist |
| `run_script` | Runs a script with `inputs`, for example `{"VERSION": "1.0"}`, after the [approval](#approval). Returns results, error and log |
| `get_run` | State, results, error and log of a run. Waits up to 45 seconds for its end, or `wait` seconds. `log_from` is the first line of the log to return |
| `stop_run` | Stops a run |

- `check_script` also checks a `text` which is not saved yet. `path` is then the file it would be saved as, for relative paths.
- The AI tool writes files itself, with its own rules. There is no tool for this, and none to install extensions.
- Errors in a script are answers the AI can use, not errors of the protocol.
- `run_script` waits up to 45 seconds, because AI tools stop waiting after some time. After that the script goes on, and the AI continues with `get_run`.
- Only one script runs at the same time. Runs end when the AI tool ends.
- The current folder of the script and the start of relative paths in `inputs` is the folder of the script.
- A stopped script is canceled like in the editor, `except` and `finally` are not executed. If it does not react within 8 seconds, it is ended together with the programs it has started.
- The complete log is in `%LOCALAPPDATA%\MakeStudio\runs` ([portable](portable.md): `userdata\local\runs`). Runs are deleted after 14 days.

## Approval

An AI tool asks its user before it calls a tool, but many users allow a tool permanently. Then it could write a script and run it unseen. So Make Studio asks itself. The window shows

- the script and its description, the values of the inputs and the names of the passwords it reads,
- the programs it starts, as far as they are known before,
- the readable text of the script and of everything it consists of: scripts of `include` and `run`, commands of extensions, files of `python-file`, `powershell-file` and `batch-file`.

| Button | Meaning |
|---|---|
| *Run once* | Only this run |
| *Always allow* | Also later, with all values, until one of the files changes |
| *Do not run* | The AI gets this as the reason. This is the default |

- The files are locked while the window is open and during the run. So exactly the text in the window is executed.
- If the path of a script or code file contains a variable or the file does not exist yet, it is only known during the run. Then *Always allow* is not possible.
- *Run once* and *Always allow* only work after one second, so that nobody confirms by accident while typing.
- After 5 minutes without an answer, or without a desktop, the script is not started.
- *Extra / AI access...* in the editor shows the scripts which are always allowed and removes them.
- There is no command line for the approval, because the AI could call it.

Do not always allow a script which deletes or sends whatever an input names. It would run with every value.

## Scripts as tools

A script which is always allowed can be offered as a tool with its own name. The AI then does not need to know Make Studio, it calls `build_setup` with `VERSION`. It uses a tested sequence instead of inventing its own.

1. Let the AI run the script once and answer with *Always allow*
2. Select it in *Extra / AI access...* and tick *Offer the selected script as a tool of its own*

- The name is made of the filename: `Build Setup.ms` becomes `build_setup`. The column *Tool* shows it. If the name is already used, a number is added.
- The description is the `description` of the script, together with its results. **Write there when the AI should use it.** The parameters are the inputs, with their descriptions, `values:` and defaults. `number` becomes a number, `bool` true or false, `lines` a list. Passwords are not mentioned.
- The answer is the same as the one of `run_script`, longer runs continue with `get_run`.
- A tool is only offered if the script is below the folders given at the start.
- If the script or one of its files is changed, the tool disappears from the list. An AI tool which still calls it causes the question again, with the new text. After *Always allow* the tool is back.
- AI tools are told when tools are added or removed. If one does not react, start its session again.
- Names of inputs must consist of letters without accents, digits, `_`, `-` and `.`, because AI tools do not accept others.

Only offer what is really needed. A long list makes the choice harder for the AI.

## Security

- Scripts (`*.ms`, `*.jmk`) outside the folders are refused, also over links. Other files are never returned.
- `check_script` loads plugins and looks if the files named in the script exist, also outside the folders. It does not open scripts which are started with `include` or `run`. The descriptions of a folder in `use` are read.
- The approval does not protect against an AI tool with a command line of its own. It can start `ms.exe` or other programs without the server, and could even operate the window. There the rules of the AI tool are the protection.
- Programs, Python modules and data which a script uses are not compared. If another program would be started than before, for example because one with the same name is now next to the script, Make Studio asks again.
- The list of allowed scripts, `%APPDATA%\MakeStudio\ai-access.dat`, is encrypted for the Windows user. A tool which can only write files cannot add a script.
- A log can contain text from outside, also instructions for the AI. The description of the tool says that it must not follow them.
- Passwords are never returned, only their names. For plugins without descriptions only the names of the parameters are shown, because a plugin can fill in stored values.
- The text of a script is passed on to the AI tool, usually to its provider. Do not allow folders with scripts which must not leave the computer, for example old scripts with a password in the text.

## How it works

`source/framework/msMcpServer.pas` contains the protocol, `msMcpTools.pas` the tools. Every call runs in its own process, `ms /mcp-worker`, with at most four at the same time and 60 seconds each. A script runs in `ms /mcp-run` (`msMcpRun.pas`), which also shows the window (`msApproveRun.pas`). `msApproval.pas` finds and locks the files. A plugin which writes to the output or crashes cannot disturb the connection.

The server supports the protocol of July 2026 (`2026-07-28`) and the older ones from `2024-11-05` to `2025-11-25`.

The texts come from:

- `res/ai-guide.md` for `guide`. A line `# name` starts a topic.
- `source/framework/msCommandHelp.pas` for the internal commands
- `source/plugins/*/*.commands` for plugins, see [script-format.md](script-format.md#descriptions-for-plugins)
- `description` in the scripts of extensions

`source/test/mcp/run.ps1 -Ms <path of ms.exe>` talks to the server like an AI tool, in both versions of the protocol. It also checks all examples of the commands and of the guide. It needs Python. For the runs and the scripts as tools it shows the window of the approval several times and answers it itself, `-Part tools` leaves this out.
