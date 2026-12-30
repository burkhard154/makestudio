# Start scripts by schedule

Make Studio 5 can start scripts at certain times. The Windows Task Scheduler does this, there is no service of Make Studio.

```
ms /schedule add check.ms every 15m
ms /schedule add check.ms every 1h at 06:30 "FOLDER=D:\Data"
ms /schedule add check.ms every 1d at 06:00 /time-limit 30m
ms /schedule add check.ms weekly mon,fri at 06:00
ms /schedule list
ms /schedule run check.ms
ms /schedule remove check.ms
ms /schedule on-error notify.ms
```

- **Times** are written as `15m`, `1h` or `1d`, up to 30 days. `every 1h at 06:30` starts at half past every hour. Without `at`, the first start is after one interval.
- Every script has one schedule. `add` for the same script replaces it.
- `run` starts the script at once, in the same way as Windows does later. Use it to try a new schedule.
- `list` shows the inputs, the next start, the result of the last run with the error message, whether a message was sent, and the path of the log.
- The tasks are in the folder `Make Studio` of the Task Scheduler and can also be changed there. If the times were changed to something which cannot be written here, `list` shows `as set in the Task Scheduler`.

## In the editor

*Extra / Schedule...* offers the same without the command line. The list shows the next start, the last start and its result, and is updated while a script runs.

- *Add...* suggests the script which is open in the editor. The dialog reads the inputs of the script, and asks for passwords which are not stored yet.
- *Schedule is active* switches a schedule off without removing it. `ms /schedule add` switches it on again.
- *After an error...* is the setting for all schedules, see [below](#message-after-an-error).
- Times which were set in the Task Scheduler and cannot be shown are kept together with the other settings made there, unless you select other times. Otherwise only the values in the dialog are kept.

Tasks which were created with *Schedule Sequence* of version 4 are not in this list. They are still in the Task Scheduler. Delete them there and add the scripts again.

## Inputs

`NAME=value` works as on the command line. The values are checked when the schedule is added; relative files start at the current folder and are stored with the complete path.

- Passwords are refused, because everybody who can see the task could read them. Use [`secret`](script-format.md#passwords) and store the password with `ms /secret set`.
- Values with quotes, several lines, `$(` or two `%` are not possible, because Windows would change them. Write such a value into a small script which starts the other one with `run`.

## What happens at a start

- The script runs as the user who has added it, and only while this user is logged on. A locked screen is fine.
- No window appears, neither a console nor a message box.
- A missed start is made up for as soon as possible, for example after the computer was off. A notebook also starts scripts on battery.
- If the script is still running at the next start, it is not started a second time.
- The run is ended after 12 hours, together with the programs it has started. `/time-limit` sets another time.
- Drives which are not connected at this moment do not exist. Paths like `\\server\share` are safer than drive letters.

## Message after an error

Without a setting, Windows shows a notification when a scheduled script fails. A click opens the log. A script can send the message somewhere else:

```
ms /schedule on-error mail.ms TO=someone@example.com
ms /schedule on-error mail.ms TO=someone@example.com /repeat 1d
ms /schedule on-error             shows the setting
ms /schedule on-error off         notification of Windows again
```

It applies to all schedules of the user. A single schedule can use another script: `ms /schedule add check.ms every 1h /on-error other.ms`.

- **The same error is reported once,** not at every start. When the script works again, there is one more message. Another error counts as new. With `/repeat 1d` the same error is reported again every day.
- Errors are the same if their text is the same. Times like `12:01:33` are ignored, and also the total in `2 of 14 entries failed` of [`keep-going`](script-format.md#continue-after-an-error). A text with other changing parts, for example a random file name, is reported every time.
- If the message cannot be sent, `list` shows the reason, Windows shows a notification once, and the next failed run tries it again.
- `ms /schedule run` also sends messages. A computer which is switched off cannot report anything.

The script is a normal script. It gets these inputs, as far as it declares them:

| Input | Content |
|---|---|
| `SCRIPT` | file of the script |
| `STATE` | `failed`, `repeated` or `recovered` |
| `MESSAGE` | error message, for `recovered` the one which is over |
| `LINE`, `COMMAND` | where it happened, `0` and empty if it is not known |
| `LOG` | log of the run |
| `COMPUTER` | name of the computer |
| `TIME` | start of the run, for example `2026-12-28 06:30:00` |

Its other inputs need a default or a value in `on-error`. Passwords come from `secret`. Values with quotes or variables are only possible in the common setting, a script for a single schedule needs defaults. It is ended after 10 minutes. Until it has finished, the failed script is not started again.

Two examples are in [source/examples/schedule](../source/examples/schedule), in the setup in the folder `examples\schedule`:

- `mail.ms` sends an e-mail. The mail server is set in the editor with *Extra / Network / Email*
- `chat.ms` writes into a chat over a webhook, for example Slack or Mattermost, with `FORMAT=card` for Teams

Both send a test if they are started directly: `ms mail.ms TO=someone@example.com`. Copy them before you change them, an update of Make Studio replaces them.

## Nobody is there

A scheduled run never waits for a click. A command which opens a message box or asks for something fails, and the text of the window is the error message. `try` and `except` work as usual.

This is also available without a schedule, for example on a build server:

```
ms build.ms /unattended /log build.txt /result build.json
```

- `/unattended`: message boxes are closed with *Cancel*, *No* or, if there is nothing else, *OK*. They are never answered with *Yes*. This includes message boxes of plugins. If a window cannot be closed within 10 seconds, the run ends.
- Other windows are not touched, they can show a progress. A plugin which asks in its own window should read the environment variable `MS_UNATTENDED`, see [extensions](extensions.md#nobody-is-there).
- Windows of other programs which the script starts are not closed. For them there is the time limit.
- `/log` writes the log line by line into a file (UTF-8). Passwords are replaced by `***`, as everywhere.

## Runs

Every run has a folder in `%LOCALAPPDATA%\MakeStudio\runs` ([portable](portable.md): `userdata\local\runs`):

| File | Content |
|---|---|
| `run.json` | script, start, end, success and error message |
| `log.txt` | log |
| `result.json` | the file of [`/result`](script-format.md#for-other-programs) |
| `message.txt`, `message.json` | log and result of the script which sent the message |
| `message-inputs.json` | its inputs |

They are deleted after 14 days or 200 runs of the same script. The last run and the last one with an error are kept.

## Only the checked text

A scheduled script also runs after it was changed, without a question. If other people or an AI tool can write to the folder, this can be prevented:

```
ms /schedule add check.ms every 1h /only-approved
```

`on-error` has the same option. In `add` it also covers the script of `/on-error`, but not the common one.

After a change the script does not start any more and the run shows an error. Check the change and add the schedule again. This covers the script, files used by `include`, `run`, `run-batch`, `batch-file`, `python-file` and `powershell-file`, and the scripts of extensions. It does not cover data, programs, and modules which Python or PowerShell code loads itself. This is not possible for scripts which build the name of such a file during the run.

AI tools cannot add, change or start schedules.

## Tests

`source/test/schedule/run.ps1` checks `/unattended`, messages and schedules. It creates tasks in a folder of its own and removes them.
