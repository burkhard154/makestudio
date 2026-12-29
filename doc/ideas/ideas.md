# Ideas for Make Studio

Collected in December 2026 after version 4.2. These are ideas, not decisions, unless marked as decided.

## Direction (decided)

Make Studio is a general automation tool: build software, sign, translate, process data. Delphi stays important, but it is one area of several.

**People and AI tools create repeatable sequences together, Make Studio runs them reliably.** AI writes, checks and explains a script. Make Studio runs it the same way every time, handles errors, protects passwords and keeps a log.

Data processing shows what is missing. Make Studio has already been extended in-house with plugins which download measurement files, convert them, calculate, check limits and create a report. Today AI writes such a calculation as a short Python script, a compiled plugin is not needed for it. The sequence around it is still needed, and it is the same everywhere: get new items, process each of them, check, report, notify.

What was learned from it:

- **Lists and results:** the list of files was passed from command to command as a text file
- **Only new items:** a list of events with the states "new", "repeated" and "removed" prevented repeated messages
- **Passwords:** they were stored in the script. They belong in the Windows Credential Manager, the script only contains a name
- **Own editions without a copy:** own plugins, name, icon and a selection of plugins, with the same core. It needed a copy of the complete source code
- **Run without supervision:** schedule, log for every run, message after an error

## Order for version 5 (decided)

Already available: [readable script format](script-format.md), text view in the editor, `for each`.

1. **Inputs, results and lists** for scripts and commands. Draft: [inputs-results.md](inputs-results.md)
2. **Passwords** in the Windows Credential Manager, before AI tools read scripts. See [passwords.md](passwords.md)
3. **Plugins without a DLL**, in Python or PowerShell. First examples: code signing, Git and GitHub, HTTP. See [plugins.md](plugins.md)
4. **MCP server** for AI tools: first read and check, run only after approval. Implemented, see [mcp-server.md](mcp-server.md)
5. **Only new items**, schedule, message after an error. Draft: [unattended.md](unattended.md)
6. **AI as a command** in a script. Draft: [ai-commands.md](ai-commands.md)

Before the release also: **several languages**, see [languages.md](languages.md).

Two sequences are the test for the general core. Both should work without a new DLL:

- Build a setup, sign and publish it
- Check new measurement files and create a report

Delphi, signing, translation and data become separate packages of plugins on the same core.

## AI

1. **AI operates Make Studio:** list commands, write, check and start scripts, evaluate errors
2. **Scripts as tools for AI:** a script with described inputs and results can be called by AI. It only starts sequences which were approved
3. **AI as a command:** for example translate texts, draft a change log, summarize a report. The result is checked or approved afterwards. Calculations and limits stay normal code

## Troubleshooting

More important than a nice report: finding the cause if something fails.

- After an error save everything needed to find the cause in one file: full command line, working directory, variables, complete output, exit code
- Delphi: also the search paths. For "unit not found" show where it was searched
- The file must be useful for people and for AI tools. No passwords in it

## Interfaces

- **AI interface (MCP server):** list commands and parameters, write and check scripts, run them, read errors. MCP servers which compile Delphi projects already exist. We have not found one which installs components into the IDE
- **Command line:** pass variables to `ms.exe`, check the syntax without running, machine-readable output
- **Start:** by schedule, if files in a folder change, or from other programs

## Plugins

- **Installed later:** the setup contains a basic set, further plugins are added when they are needed, without a new setup. Today every installation has all plugins
- **Without a DLL:** a folder with a description and a PowerShell or Python script. The dialog is created from the description
- **Git and GitHub:** clone, commit, tag, create a release and upload files
- **HTTP/REST and JSON:** call web services and use the result
- **SFTP and SSH:** copy files, execute commands on devices and servers
- **Code signing**

## Delphi

- **Safety net for the IDE:** check that Delphi is closed, save packages and registry before the start and restore them after an error, start the IDE at the end and report missing packages
- **Only build what has changed:** saves time, but needs the dependencies. A component skipped by mistake is hard to find. Low priority
- **One script for all Delphi versions:** rejected. Most users have one version, and the real work is in the packages and include files of the components

## Clean up

| Plugin | Suggestion | Reason |
|---|---|---|
| Wise | keep, updated | version 10 is available again |
| JVCS | removed | replaced by Git |
| Help & Manual | keep, updated | in use, current version is 10 |
| Passolo | keep, updated | in use, current version is 2022 |
| NSIS | keep | still widely used, for example by electron-builder |

Scripts with a removed command must show a clear message with the name of the missing plugin.

## Community

- **Message:** "New computer, new Delphi: install all components with one click, for free." General automation follows with the plugins
- **Collection of scripts:** a public repository with scripts for free components such as JEDI, SynEdit, ICS and Python4Delphi, for Delphi 12 and 13. Can start with version 4.2
- **Easy to try:** `winget` package, short video, examples in the setup
- **Make it known:** articles in Delphi forums, in German and English
