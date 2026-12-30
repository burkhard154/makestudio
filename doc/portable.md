# Portable: from a ZIP file or a stick

Setup and ZIP file contain the same program. The ZIP file additionally contains `portable.txt`. If this file is next to `makestudio.exe` and `ms.exe`, everything is stored in the folder `userdata` beside them:

| | Installed | Portable, in `userdata` |
|---|---|---|
| Settings, also of plugins, last inputs of the scripts | `HKCU\Software\optimeas\makestudio` | `settings.json` |
| Position of the window, last files | the same key | `window.ini` |
| Extensions of the user | `%APPDATA%\MakeStudio\extensions` | `extensions` |
| AI services, scripts allowed for AI, encrypted for the user | `%APPDATA%\MakeStudio` | `protected\<user and computer>` |
| Runs of the schedule and of AI, pages of the help | `%LOCALAPPDATA%\MakeStudio` | `local` |
| Saved logs | public documents, `MakeStudio` | `documents` |

- An update is unpacked over the old version, `userdata` is not part of the ZIP file. Deleting `portable.txt` ends the portable operation, settings are not copied.
- Not on the stick: passwords and keys are in the Windows Credential Manager of every computer. Tasks of the schedule are in the Task Scheduler of the computer and contain the complete path of the program. For its notifications, Windows needs an entry in the registry.
- The Delphi commands change the settings of Delphi, which are always in the registry.
- On a write-protected stick scripts run, but settings are not saved and the help cannot be opened, because its pages are put together in `userdata`.
- If `settings.json` cannot be read, Make Studio starts with the default settings and keeps the file as `settings.json.damaged` when it saves the next time.

Plugins use `ReadSetting` and `WriteSetting` of `IJApplication7`, for Delphi there is the unit `msPluginSettings.pas`. A plugin which writes to `ApplicationRegKey` itself works, but its settings are not on the stick.
