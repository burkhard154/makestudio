# Server for AI tools

AI tools such as Claude Code or Codex can use Make Studio over MCP (Model Context Protocol). They find out which commands exist, read scripts and check what they have written. **Nothing is started or changed by the server.** Running scripts after an approval is the next step, see the [draft](ideas/mcp-server.md).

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
| `find_commands` | Commands with one line about each, also those of installed plugins. `query` contains words which must all be there |
| `describe_command` | Main value, parameters, possible values, result and an example |
| `guide` | How a script is written, by topic |
| `read_script` | Text of a script. The old format (`.jmk`) is shown in the readable one |
| `describe_script` | Description, inputs, results and names of the passwords, like `ms /describe` |
| `check_script` | First error with its line and the name of a missing plugin, or warnings about files which do not exist |

- `check_script` also checks a `text` which is not saved yet. `path` is then the file it would be saved as, for relative paths.
- The AI tool writes files itself, with its own rules. There is no tool for this, and none to install plugins.
- Errors in a script are answers the AI can use, not errors of the protocol.

## Security

- Scripts (`*.ms`, `*.jmk`) outside the folders are refused, also over links. Other files are never returned.
- `check_script` loads plugins and looks if the files named in the script exist, also outside the folders. It does not open scripts which are started with `include` or `run`. The descriptions of a folder in `use` are read.
- Passwords are never returned, only their names. For plugins without descriptions only the names of the parameters are shown, because a plugin can fill in stored values.
- The text of a script is passed on to the AI tool, usually to its provider. Do not allow folders with scripts which must not leave the computer, for example old scripts with a password in the text.

## How it works

`source/framework/msMcpServer.pas` contains the protocol, `msMcpTools.pas` the tools. Every call runs in its own process, `ms /mcp-worker`, with at most four at the same time and 60 seconds each. A plugin which writes to the output or crashes cannot disturb the connection.

The server supports the protocol of July 2026 (`2026-07-28`) and the older ones from `2024-11-05` to `2025-11-25`.

The texts come from:

- `bin/ai-guide.md` for `guide`. A line `# name` starts a topic.
- `source/framework/msCommandHelp.pas` for the internal commands
- `bin/*.commands` for plugins with a DLL, see [script-format.md](script-format.md#descriptions-for-plugins-with-a-dll)
- `description` in the scripts of plugin folders

`source/test/mcp/run.ps1 -Ms <path of ms.exe>` talks to the server like an AI tool, in both versions of the protocol. It also checks all examples of the commands and of the guide. It needs Python.
