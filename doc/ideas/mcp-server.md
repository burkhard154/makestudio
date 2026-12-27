# MCP server

Status: December 2026. Decided. Step 4 of the [direction for version 5](ideas.md). The first two of the three [steps](#steps) are implemented, see [Server for AI tools](../mcp-server.md).

## What it is for

MCP (Model Context Protocol) is the common way for AI tools such as Claude Code, Claude Desktop or Codex to use other programs. With a server in Make Studio the AI can

1. find out which commands exist and how they are written,
2. check a script and read the errors with file and line,
3. run a script after approval and read its results,
4. later: use approved scripts as its own tools, for example `build_setup`.

An AI tool with a command line can already call `ms /check` and `ms script.ms`. The server adds what is missing there: the list of commands, answers which are easy to evaluate, long runs, and an approval that does not come from the AI tool.

## Start

```
claude mcp add --scope user makestudio -- "C:\Program Files\...\ms.exe" /mcp
```

The AI tool starts `ms.exe /mcp` and talks to it over standard input and output. There is no network port and no service. When the AI tool ends, the server ends too.

- `ms /mcp [<folder> ...]`: only scripts in these folders can be used. Without a folder it is the current one, which has to be tested with every AI tool, because each one starts the server in its own way.
- `-mcp` is also possible, because Git Bash changes `/mcp` to a path.

## Tools

Few tools with clear names, because every description costs the AI space.

| Tool | What it does | Changes something |
|---|---|---|
| `find_commands` | Search in the names and descriptions of all commands, also of the plugins | no |
| `describe_command` | Main value, parameters, possible values, result and an example | no |
| `guide` | Short description of the script format, by topic | no |
| `read_script` | Text of a script. Files in the old format (`.jmk`) are shown in the readable one | no |
| `describe_script` | Inputs, results and names of the passwords, like `ms /describe` | no |
| `check_script` | Checks a file, or a text which is not saved yet | no |
| `run_script` | Runs a script with inputs after approval | yes |
| `get_run` | State, results, error and log of a run, can wait for its end | no |
| `stop_run` | Stops a run | yes |

- There is no tool to write a file. Claude Code and Codex do this themselves, with their own rules.
- There is no tool to install plugins. `check_script` says which one is missing, and the user installs it.
- Errors of a script are results the AI can read and correct, not errors of the protocol.

### Long runs

A build can take many minutes, and AI tools stop waiting at different times. The documentation of Codex names 60 seconds as the default. So `run_script` waits for a limited time, for example 45 seconds. If the script is still running, it returns a number, and `get_run` continues with it. This works with every AI tool and does not need the extension for tasks, which is new in the protocol.

### Output

A log can be very long. The answer contains the results, the error with file and line, the last lines of the log and the path of the complete log. `get_run` returns other parts of it.

## Approval

**The AI must not be able to approve its own script.** The AI tool asks its user before it calls a tool, but many users allow a tool permanently. Then `run_script` would run everything, also a script the AI has just written.

So Make Studio asks in its own window before the start:

- the path of the script, its description and the values of the inputs,
- the names of the passwords it reads,
- the readable text of the script,
- *Run once*, *Always allow this script* and *Do not run*. The default is *Do not run*.

*Always* is valid until something changes. Make Studio stores a checksum of the script and of everything it includes: scripts of `include` and `run`, plugins, and the files of `python-file` and `powershell-file`. If the path of such a file contains a variable, it is not known before the start, and only *Run once* is possible. The files are locked from the approval to the end of the run, so nothing can be exchanged in between. Approved scripts are listed in *Extra / AI access...* and can be removed there.

If nobody answers within a few minutes, or if there is no desktop, the script is not started and the AI gets this as the reason. There is no command line for the approval, because the AI could call it.

### What it does not protect against

- **AI tools with a command line** can start `ms.exe` or any other program without the server. There the rules of the AI tool are the protection. Make Studio cannot replace them.
- **Changed data:** an approved script can process files from elsewhere, and programs it starts can change. Only the scripts are compared.
- **Values:** an approved script runs with every input. A script which deletes a folder from an input must not be allowed permanently. The window says so.
- **Text from outside:** a log or a downloaded file can contain instructions for the AI. The server marks them as output, but only the approval outside of the AI is reliable.

## Passwords

- The server never returns a password. It only names it and says if it is stored.
- If one is missing, the user stores it with `ms /secret set` or in *Extra / Passwords...*. The server does not ask for it in the AI tool: the protocol forbids asking for passwords in forms.
- Results and logs replace passwords with `***`, as they do today. The [limits](passwords.md#what-it-does-not-protect-against) stay the same.

## Scripts as tools

Later step. A script which is always allowed can also be offered as a tool with its own name. The user selects it in *Extra / AI access...*.

- The name and the description come from the script, the parameters from its inputs: `number`, `bool` and `values:` become the matching types, passwords are not visible.
- The AI then does not need to know Make Studio at all. It calls `build_setup` with `VERSION`.
- If the script is changed, the tool disappears until it is approved again.

This is the most useful part for companies: AI uses tested sequences instead of inventing its own.

## How it is built

- **A small server, and one process per call.** `ms /mcp` only speaks the protocol. For checking and running it starts another `ms.exe`. Plugins write to the standard output or can crash, and both would destroy the connection. An update of a plugin is also effective at once.
- **Two versions of the protocol.** The version of July 2026 (`2026-07-28`) has no handshake any more, every request stands alone. Older programs still need it. A test with Claude Code 2.1.358 showed that it asks for the new version first and then uses `2025-11-25`. So the server supports both. The answers are nearly the same.
- **Without a library.** Only a few messages are needed, as one line of JSON each. The Delphi units for JSON are already in use.
- **Stopping:** the script is canceled like in the editor, without `except` and `finally`. If it does not react, after a few seconds the process and everything it has started are ended. If the AI tool itself is closed, there may be no time for this.
- **Descriptions of the commands** are the largest gap. The `*.commands` files contain names and types but almost no explanations, and some plugins have no such file. They get explanations for commands and parameters. The editor and the help can use them too.

## Steps

1. Done: reading and checking: protocol, `find_commands`, `describe_command`, `guide`, `read_script`, `describe_script`, `check_script`, descriptions of the commands
2. Done: running: window for the approval, `run_script`, `get_run`, `stop_run`, list in *Extra / AI access...*
3. Scripts as tools

Every step has its own tests and documentation. The tests talk to the server like an AI tool, in both versions of the protocol. At the end of a step it is tried with Claude Code and Codex.

## Decisions

| Question | Decision | Reason |
|---|---|---|
| Who approves a run? | Make Studio in its own window, in addition to the AI tool | Permanent permission in the AI tool would allow every script |
| How long is it valid? | Once, or until the script or its parts change | Asking every time leads to clicking without reading |
| Which scripts can be used? | Only those below the folders given at the start | The AI does not need the rest of the computer |
| Can the server write scripts? | No, only check them, also as text | AI tools can write files themselves. It can be added if one cannot |
| Which scripts become tools? | Only those the user selects | A long list makes the AI worse, and the user keeps the overview |

## Sources

- [Protocol, version 2026-07-28](https://modelcontextprotocol.io/specification/2026-07-28/changelog), [versions](https://modelcontextprotocol.io/specification/2026-07-28/basic/versioning), [standard input and output](https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/stdio), [asking the user](https://modelcontextprotocol.io/specification/2026-07-28/client/elicitation)
- [Claude Code](https://code.claude.com/docs/en/mcp), [Codex](https://developers.openai.com/codex/mcp)
