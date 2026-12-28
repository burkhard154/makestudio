# Several languages

Status: December 2026. Draft, the direction is decided. Nothing of it is implemented yet.

Make Studio is only available in English. This describes how other languages are added, also for plugins.

## What is translated

| Part | Translated |
| --- | --- |
| Menus, dialogs, messages and log of Make Studio | yes |
| Names of the commands in the list, help for the commands and their parameters | yes |
| Dialogs and messages of plugins | yes, by the plugin |
| Keywords and short names in `.ms`, names of variables, inputs and results | no |
| Output of `ms.exe` for other programs (`/check`, JSON), everything the MCP server sends | no |
| Output of other programs, such as compilers | no, it is shown as it is |

A script runs in the same way on every computer, whatever the language is. That is why nothing which is stored in a script or read by a program is translated.

A missing translation is shown in English. A plugin without translations works as before.

## Languages

1. German, to test the technique
2. French, Italian and Spanish
3. Chinese and Japanese. Fonts and the width of the dialogs need a check of their own

The language is the one of Windows, or the one selected in the settings. If Make Studio does not have it, English is used. A change applies after a restart.

## Make Studio

There are about 950 messages in resource strings and about 1200 texts in dialogs, including the plugins which are part of the setup.

- **GnuGetText**, one file per language: `locale\de\LC_MESSAGES\makestudio.mo`. The English text is the key, so the source code stays readable. The license has to be checked and listed in `THIRD-PARTY.md`
- The sources of the translations (`.po`) are in the repository. Everyone can correct them or add a language, without Delphi
- **`.commands` files:** `caption=`, `help=` and `example=` stay English. The translations are in the same `.po` files. The caption also finds commands in old scripts, there only the English one counts
- **Texts in the source code** which are not in resource strings have to be found and moved first
- Dialogs need space: German and French are often a third longer

## Plugins as DLL

- **Make Studio tells the language.** The interface for plugins gets one more function, which returns for example `de` or `zh-CN`. Older plugins do not call it and stay English
- **Delphi:** GnuGetText with a file of its own next to the DLL. The plugins of the setup are done in this way, and the wizard prepares it for new ones
- **C#:** the resources of .NET (`.resx`), set to this language
- **C++:** the plugin selects its texts itself

## External plugins

The dialog is created by Make Studio from the script, so the plugin does not have to do anything for it. The English texts stay in the script, translations are in one file per language next to it:

```
ms-plugins\shop\
  upload.ms
  lang\de.json
```

```json
{
  "format": 1,
  "plugin": "Dateien in den Shop laden",
  "commands": {
    "upload": {
      "description": "Lädt eine Datei hoch",
      "inputs": { "FILE": "Datei, die hochgeladen wird" },
      "results": { "URL": "Adresse der Datei" }
    }
  }
}
```

- The file is UTF-8
- Names which do not exist in the plugin are reported by `ms /plugin check`, and also missing translations
- **Messages of the program:** Make Studio passes the language in the environment variable `MS_LANGUAGE`. The author decides whether the plugin uses it
- The approval window for AI tools always shows the English text of the script and never a translation. Otherwise a file which is not part of the approval could change what the user reads
- The catalog shows the languages of a plugin

## Steps

1. **Before the release of version 5:** the function for DLL plugins, `MS_LANGUAGE`, the format of `lang\*.json` and the check. Otherwise authors would have to change their plugins afterwards
2. GnuGetText in Make Studio, moving the remaining texts, German
3. The plugins of the setup and the templates of the wizard
4. The other languages, shortly before the release or later. Until then the texts change too often

A translation by a machine is a good start, but somebody who speaks the language has to read it before it is published.
