# trubus

Translates a program with [Trubus](https://github.com/burkhard154/trubus) and creates its language files, for example before the setup is built.

```
trubus.build "myprogram.trgroup"
  strict: true
  result: LANGUAGES
message "Open texts: %LANGUAGES.open%"
```

Needs Trubus with its command line program `trubusc.exe`. It is searched in the folders for programs and in the `PATH`. For the portable version use `program: "D:\Trubus\trubusc.exe"`.

- Which languages and which services are used is part of the project in Trubus. **A build can send texts to an AI or a translation service, and that can cost money.** With `readonly: true` this never happens.
- With `strict: true` open texts are an error, otherwise they are only counted.
- The result is JSON: `open`, `languages` with `project`, `language`, `total`, `new`, `removed`, `open`, `machineTranslated` and `review`, and `warnings`.
- `report: "report.json"` keeps the complete report with all open texts.
- The keys of the services come from the settings of Trubus. On a build computer store them with `ms /secret set deepl` and use them with `deeplkey: "deepl"`, in the same way `aikey` and `azurekey`.
