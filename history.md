# History - Makestudio

## Version 5.0 (in development)

Make Studio is now a tool for all kinds of automation, Delphi is one area of many. Most programs of version 4 run without a change. What to check is described in the help, page "Upgrade from version 4" ([source](res/help/en/upgrade.html)).

**Scripts**

- New readable format `*.ms`, easy to edit and to compare in Git, see [doc/script-format.md](doc/script-format.md). `*.jmk` files still work, `ms /convert` converts in both directions
- Inputs and results: Make Studio asks for the inputs, `ms.exe` takes them as `NAME=value` and returns the results as JSON
- Lists and JSON in variables, "for each" for lists, files and folders, also only for new entries
- "run" executes another script with its own inputs and results
- `result:` saves the result of a command in a variable
- New commands for programs, Python and PowerShell with inputs, results and error messages
- Passwords come from the Windows Credential Manager and are hidden in the log
- AI as a command: ask questions and read data from texts, PDF documents and pictures, see [doc/ai.md](doc/ai.md)

**Running**

- Commands report errors, warnings and hints themselves, with file and line. The editor shows them in a list, `ms.exe` at the end. The file `makestudio.kwd` is no longer used
- "Warnings are errors" for single commands, new command "warning"
- Schedule with a log for every run and a message after errors, see [doc/schedule.md](doc/schedule.md)
- `ms.exe`: `/check`, `/describe`, `/result`, `/log`, `/unattended` and more, see `ms /?`
- Server for AI tools such as Claude Code and Codex (`ms /mcp`). Scripts only start after your approval, see [doc/mcp-server.md](doc/mcp-server.md)

**Extensions and plugins**

- Extensions are folders with scripts, no DLL is needed, see [doc/extensions.md](doc/extensions.md). They can be installed from a catalog. GitHub, HTTP, signing and Trubus are included
- Every plugin has its own folder below `plugins`
- C# plugins for the .NET Framework 4, new templates for Delphi and C#, example for C++
- Plugin interface: IJApplication4 to IJApplication7 for results, passwords, messages and settings, see [doc/plugins.md](doc/plugins.md)
- The plugins for Help & Manual, Passolo and Wise support the current versions
- The JVCS plugin was removed

**Program**

- Only available with 64 bit. Plugins of version 4 must be built again
- German user interface and help, prepared for more languages
- Larger texts in all windows, *Extra / Text size*
- Introduction in the editor, *Help / Introduction*
- Text view of the program next to the list, *View / Readable Script*
- The help opens in the browser and contains the pages of all installed plugins and extensions
- ZIP file which runs without an installation, for example from a stick, see [doc/portable.md](doc/portable.md)
- The newest Delphi version is selected at the first start. Without Delphi nobody is asked for it

**Fixed**

- The condition `<>` in "if" and "while" was never true
- The version number in `*.res` files could not be changed
- Commands of missing plugins were lost when a program was saved
- After an error while opening a file, "Save" could overwrite the file opened before with an empty one
- Selecting a command could fail while another program used the clipboard

## Dec 2026 - Version 4.2

- Error handling: new commands "try", "except", "finally" and "raise error", see [doc/error-handling.md](doc/error-handling.md)
- "Ignore errors" for single commands
- New variables ErrorMessage, ErrorCode, ErrorCommand, ErrorLine and ErrorFile
- Batch commands: new option "An exit code other than 0 is an error". On for new commands, off in existing programs
- The command line version ms.exe returns the exit code 1 after an error
- Syntax errors are reported with the line number
- Plugin interface: IJApplication3 with SetErrorInfo. Existing plugins work without changes
- Fixed: after a canceled program the next command line call was canceled, too
- Fixed: two programs running at the same time could execute the internal batch commands of each other
- The function `Exec` in Pascal Script works again
- New help. Every plugin has its own help file, which is merged into the main help
- Support for scaled monitors
- Packages and experts for the 64-bit IDE of Delphi 13
- Inno Setup 7
- Make Studio is released under the MIT License. Some files remain under the MPL 1.1, see [THIRD-PARTY.md](THIRD-PARTY.md)

## Oct 2025 - Versions 4.1.5.9 to 4.1.5.12

- Support for Delphi 13
- Pascal Script updated
- Fixed: Make Studio became unresponsive after editing an internal batch command list

## Nov 2023 - Versions 4.1.5.4 and 4.1.5.5

- Support for Delphi 12, also in "Delphi CheckVersion"
- Support for Inno Setup 6
- Third party libraries included as submodules
- The path of .dpk files is checked

## Nov 2022 - Versions 4.1.4.5 and 4.1.4.6

- Built with Delphi 11.2
- madExcept is no longer required
- Fixed: invalid compiler directive

## Mar 2022

- Fixed: link and dialog for the HTML Help Workshop

## Oct 2021 - Version 4.1.4.4

- Detailed log when cleaning up the IDE
- Fixed: quotation marks in LIBSUFFIX

## Sep 2021 - Version 4.1.4

- Support for Delphi 11

## Dez 2020 ##
Changes in parsing .dpk files. {$LIBSUFFIX AUTO} now provides the appropriate results as of Delphi 10.4.


## Mar 2020

- Search Replace Dialog
- Replace all "ActiveScriptDir" with the placeholder variable
- The newest Pascal Script branch on Github is unstable - roll back to a version from 2019/05
- Registering search paths in Delphi now possible on all platforms with only one command
- Registered internal Variable "ActiveScriptDir" - which contains the folder where the active file is placed. This variable can be used to make a script independent from the place where it is stored.
- Moved to GitHub



## 2019

Updated to Delphi 10.3 Rio
(Re-)Started with moving the project to GitHub.
...

## Dez. 2014

Moved from "Jedi Make" to MakeStudio.
Modified DLL Interface
New installation directory