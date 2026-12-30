# Write a plugin

A plugin is a DLL. It can add own dialogs and menu items. For a command which only starts another program or uses Python or PowerShell, an [extension](extensions.md) is less work: a folder with scripts.

Every plugin has a folder of its own in `plugins`, below the program folder. It contains the DLL (`*.jpl`, or `jpl.*.dll` for .NET) and what belongs to it: `*.commands`, other DLLs, `help`, `locale`. It must be built for 64 bit. `ms /plugin list` shows the loaded ones.

| Language | Start with |
|---|---|
| Delphi | The wizard in the menu *Extra* creates a project for Delphi 12 and 13 |
| C# (.NET Framework 4) | The same wizard, or the example in [source/examples/csharp](../source/examples/csharp/README.md) |
| C++ | The example in [source/examples/cpp](../source/examples/cpp/README.md) |

## Short names: the file `.commands`

A command from a DLL has names like `dialogs.msgbox` and `ReturnValue`. A text file next to the plugin gives it short ones, for example `zip_Plugin.commands` for `zip_Plugin.jpl`. Make Studio loads the files `*.commands` in the folders of the plugins.

```
[message]
type=dialogs.msgbox
caption=Messagebox
main=Text, text
symbol=Style, enum(none=0|information=1|question=2|warning=3|error=4), default=0
variable=ReturnValue, text
help=Shows a message and waits for the user
help.main=Text
help.symbol=Symbol next to the text
example=message "Finished"
example=  symbol: information
```

In a script this command is `message "Finished"`. The file has nothing to do with the dialog, the DLL draws it. Without the file the command works as well, but with the original names, without `result:`, and an AI tool gets no explanation. An extension does not need it, everything is in the script.

You do not have to begin with an empty file:

- The wizard in the menu *Extra* creates it together with the project.
- `ms /plugin commands <plugin> [<file>]` writes a draft for a plugin which is already installed, for example `ms /plugin commands nsis_Plugin`. It asks the DLL for the names and default values of the parameters. What they mean, which values are possible and whether there is a result is only known to you: add it, copy the file next to the plugin and start Make Studio again.

| Line | Meaning |
|---|---|
| `[name]` | Name of the command in a script |
| `type=` | Identifier of the command in the DLL (`GetIdentifier`) |
| `main=Parameter, type` | The value behind the name of the command |
| `short=Parameter, type[, default=value]` | Every other parameter. The default value is not written into scripts |
| `short=Count/Param#, type` | A list which is saved as `Count`, `Param1`, `Param2`... |
| `caption=` | The caption of a new command, it is not written into scripts either. Without this line no caption is written, for commands which create it from their values |
| `result=` | What `result:` returns. Only if the plugin calls `SetResult` |
| `help=`, `help.main=`, `help.short=` | Explanations of the command and its parameters |
| `example=` | One line of an example |

| Type | Value in a script |
|---|---|
| `text`, `int` | Text in quotes, number |
| `path` | Like `text`, but a relative path starts at the folder of the script |
| `name` | Name of a variable |
| `bool(False\|True)` | `true` and `false`. In brackets: what the plugin saves for false and true |
| `enum(name=value\|name=value)` | One of the names |
| `lines` | Text with several lines |
| `texts`, `paths` | Lists, only together with `Count/Param#` |

There are more types for special cases, see `TCommandDescriptions.LoadFromStrings` in `source/framework/msScriptFormat.pas`. The files of the included plugins in `source/plugins` are good examples.

## Errors and warnings

A command fails if `ExecuteItem` returns `False` or raises an exception. `SetErrorInfo` sets the message, `AddMessage` of `IJApplication6` reports errors, warnings and hints with file and line. For Delphi, `msPluginErrors.pas` and `msPluginMessages.pas` contain functions for both, for C# see the example. More in [error-handling.md](error-handling.md#plugins).

## Settings

`IJApplication7.ReadSetting` and `WriteSetting` store texts and whole numbers in a section of your own, for example `plugins\myplugin`. They are in the registry or, if Make Studio is [portable](portable.md), beside the program. `IsPortable` tells a plugin that nothing should be stored on the computer. For Delphi, `msPluginSettings.pas` contains functions. Passwords do not belong there.

## Help

A folder `help` next to the DLL contains the pages for the help of Make Studio, `help\en\index.html` and one folder for each further language. The commands of the `.commands` file are added to the first page. F1 on a command in the editor opens it, `ShowHelp("plugins/myplugin")` opens it from a dialog. See the page [Help pages](../res/help/en/help_pages.html) of the help.

## Language

`IJApplication2.ApplicationLanguage` returns the language of Make Studio, for example `de`, and `en` in `ms.exe`. A plugin which wants to be translated reads it in `RegisterPlugin`:

| Language | How |
|---|---|
| Delphi | GnuGetText with a file of its own, `locale\<language>\LC_MESSAGES\<plugin>.mo` next to the DLL. Add `gnugettext.pas` and `msLanguage.pas` from `source/framework` to the project, call `StartTranslation('<plugin>', Language)` and derive the forms from `TLocalizedForm` |
| C# | `Thread.CurrentThread.CurrentUICulture = new CultureInfo(language)`, the texts are in `.resx` files |
| C++ | The plugin selects its texts itself |

What is saved in a script must be the same in every language, for example the caption of a command or a selected value. Make Studio translates only what it shows.
