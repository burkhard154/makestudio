# Ideas for Make Studio

Collected in December 2026 after version 4.2. These are ideas, not decisions, unless marked as decided.

## Direction

Make Studio started as a tool to set up the Delphi IDE. Today it automates sequences of any kind. How useful it is depends on the plugins, the commands and the interfaces to operate it.

Data processing is an example outside of Delphi: Make Studio has already been extended in-house with plugins which download measurement files, convert them, calculate, check limits and create a report. It needed a copy of the complete source code. This shows what is missing:

- **Lists:** `for each` is available in version 5. Still missing: commands which return a list. Pass a list of files or devices from one command to the next. Today this is done with text files
- **Results of commands:** every command can return values, for example the number of files found
- **Passwords:** save them in the Windows Credential Manager, the script only contains a name
- **Own editions without a copy:** own plugins, name, icon and a selection of plugins, with the same core
- **Run without supervision:** schedule, log for every run, message after an error

## Suggested main topics for version 5

1. **Readable script format:** a small script language, decided. Draft: [script-format.md](script-format.md)
2. **AI interface**
3. **Simple plugins without a DLL**

They belong together: the description of the commands is needed for all three.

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
| Wise | remove | not used any more |
| JVCS | remove | replaced by Git |
| Help & Manual | remove | help is now written in HTML |
| Passolo | remove | would have to be updated, no longer used |
| NSIS | keep | still widely used, for example by electron-builder |

Scripts with a removed command must show a clear message with the name of the missing plugin.

## Community

- **Message:** "New computer, new Delphi: install all components with one click, for free." General automation follows with the plugins
- **Collection of scripts:** a public repository with scripts for free components such as JEDI, SynEdit, ICS and Python4Delphi, for Delphi 12 and 13. Can start with version 4.2
- **Easy to try:** `winget` package, short video, examples in the setup
- **Make it known:** articles in Delphi forums, in German and English
