# Translations of the user interface

Make Studio uses GnuGetText. The English text is the key, there is one file per language:

| File | Content |
| --- | --- |
| `localize/<language>.po` | The translations. Any text editor or PO editor can change them |
| `res/locale/<language>/LC_MESSAGES/makestudio.mo` | The same for the program, written by `texts.py`. It is in the repository too |
| `localize/sources.txt` | Source files whose texts are translated |
| `localize/same.txt` | Texts which are the same in every language, for example names of programs |
| `localize/library.txt` | Texts of the Delphi libraries which the user sees |

You only need Python, not Delphi:

```
python localize/texts.py            after changes of the source code or a .po file
python localize/texts.py --check    fails if something is missing or not up to date
python localize/texts.py --new fr   starts a language
```

## Rules for translators

- Placeholders (`%s`, `%d`, `%0:s`) stay as they are and in the same order. A translation with other placeholders is not used
- `&` stands in front of the access key. Within a dialog every key is only used once
- What a user writes into a script stays English: `"only-new"`, `"fields:"`, `ms /ai add`
- The text should not be much longer than the English one. `source/test/language/run.py` finds texts which do not fit

## Rules for the source code

- Texts for the user are in `resourcestring` or in the form. Forms are derived from `TLocalizedForm` in `msLanguage.pas`. It translates them before `OnCreate`
- **What is stored in a script, compared, or read by a program must not be translated.** Keywords are constants. The caption of a command is written between `BeginEnglish` and `EndEnglish`
- Plugins of the setup use the same file. They call `StartTranslation` at the end of `RegisterPlugin`, the names registered before stay English and are translated by Make Studio. Extensions have files of their own, see `doc/extensions.md`
- `ms.exe`, the MCP server and the runs of the Task Scheduler stay English. Only `makestudio.exe` and the approval window call `StartTranslation`

`python source/test/language/run.py <folder> --dialogs <pictures>` saves a picture of every dialog in every language.

`MAKESTUDIO_LANGUAGE=de` selects the language for one start, without changing the settings. `MAKESTUDIO_TEXTSIZE=150` does the same for the text size in percent.
