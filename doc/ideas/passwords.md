# Passwords

Status: December 2026, decided. Step 2 of the [direction for version 5](ideas.md). All [steps](#steps) are implemented, see [script-format.md](../script-format.md#passwords).

## Why

Today a password for signing, uploading or sending mail is in the script, in a variable or in the settings of a plugin. So it ends up in Git, in the log and in the hands of everybody who gets the script. AI tools shall read scripts and logs in a later step. Before that, passwords have to be out of both.

The script only contains a name. The password itself is in the Windows Credential Manager, where Windows stores it encrypted for the user.

## Example

```
makestudio 5

input SETUPFILE
  type: file
secret SIGN_PASSWORD from "signing"
  description: "Password of the certificate"

batch """
  signtool sign /f cert.pfx /p "%SIGN_PASSWORD%" "%SETUPFILE%"
  """
```

The password is stored once per computer and user:

```
ms /secret set signing
```

## In the script

- `secret VARIABLE from "name"` is at the beginning of the script, together with `input` and `result`. Without `from` the name is the same as the variable.
- `user: VARIABLE` also reads the user name, if one is stored. It is stored with `ms /secret set <name> /user <user name>`.
- All passwords are read before the first command runs. A missing one is an error before the start, not after twenty minutes of building.
- `%SIGN_PASSWORD%` is used like every other variable, so existing plugins work without a change.
- There is no way to write the password itself into this command. `from` instead of `=` avoids that somebody enters it there by mistake.

## Store passwords

- **Command line:** `ms /secret set <name>` asks for the password without showing it. `ms /secret list` shows only names, `ms /secret delete <name>` removes one. The password is never a parameter, because other programs can see the command line.
- **Editor:** *Extra / Passwords...* shows the names, with *Add*, *Change* and *Delete*. A stored password is never shown. If one is missing at the start, the editor asks for it and stores it. `ms.exe` never asks when it runs a script.
- **Name in Windows:** `MakeStudio/<name>`. Scripts can only read entries with this prefix, not the other passwords of the user.
- **Another user:** the entries belong to one Windows user. A scheduled task or a service with its own account needs its own entry.
- **Build servers:** if the environment variable `MAKESTUDIO_SECRET_SIGNING` is set, it is used instead, and `MAKESTUDIO_USER_SIGNING` for the user name. GitHub Actions and similar services pass their secrets this way.

## Not visible in the output

Make Studio replaces the value of every password that was read by `***`, until the program has ended:

- in the logbook, on the console and in a saved log
- in error messages, also in `%ErrorMessage%` and in the file of `/result`
- in the list of variables

This applies to the text, no matter which variable contains it. So `set OTHER = "x%SIGN_PASSWORD%"` and the output of a called program are covered too.

If a described result of the script contains a password, this is an error.

`/describe` lists the names of the passwords and whether they are stored, never a value.

## Batch commands

Today `batch` replaces the variables and writes the commands to a temporary file. This file is in the public documents, where other users of the computer can read it. A password must not get there.

So `batch` does not replace passwords. It passes them to the command prompt as environment variables with the same name. In the script nothing changes, `%SIGN_PASSWORD%` is then replaced by the command prompt itself. They are only passed to commands which use them.

Plugins without a DLL (step 3) will get passwords in the same way.

## Included and called scripts

- `include`: the script describes its own passwords, they are read when it starts.
- `run`: the same. The called script gets the password by its name and not from the caller. This is why inputs do not need a type for passwords.

## What it does not protect against

- **A malicious script:** everything that runs as the user can read the entries of the user. Protection against this is the approval before the start, planned for step 4.
- **Changed values:** a password which a program prints in another form, for example encoded or split into two lines, is not recognized.
- **Very short passwords:** the value would also be replaced where it is part of another word. For fewer than four characters there is a warning.
- **Command lines:** many programs expect the password as a parameter. While they run, other programs of the same user and administrators can see it. This depends on the called program.

## Existing passwords

The e-mail plugin stored the password of the mail server unencrypted in the registry. Now it is in the Credential Manager with the name `email-plugin`: at the first start it is taken over and deleted from the registry. JVCS also stores passwords in scripts, but this plugin will be removed.

## Steps

1. Done: `secret`, `ms /secret`, replacing in the output, environment variables for `batch`
2. Done: *Extra / Passwords...* and the question before the start in the editor
3. Done: e-mail plugin

Every step has its own tests and documentation. Tests use their own entries and delete them at the end.

## Decisions

| Question | Decision | Reason |
|---|---|---|
| How is it written? | `secret NAME from "name"` | With `=` it would look as if the password belongs there |
| When is it read? | Before the first command | A missing password is noticed at once |
| Which entries can be read? | Only `MakeStudio/...` | A script cannot read the other passwords of the user |
| Build server | Environment variable is possible and has priority | There is nobody who could store an entry |
| `run` | The called script reads the password itself | It is not passed through inputs and logs |
