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
```

- **Times** are written as `15m`, `1h` or `1d`, up to 30 days. `every 1h at 06:30` starts at half past every hour. Without `at`, the first start is after one interval.
- Every script has one schedule. `add` for the same script replaces it.
- `run` starts the script at once, in the same way as Windows does later. Use it to try a new schedule.
- `list` shows the inputs, the next start, the result of the last run with the error message and the path of the log.
- The tasks are in the folder `Make Studio` of the Task Scheduler and can also be changed there. If the times were changed to something which cannot be written here, `list` shows `as set in the Task Scheduler`.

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

## Nobody is there

A scheduled run never waits for a click. A command which opens a message box or asks for something fails, and the text of the window is the error message. `try` and `except` work as usual.

This is also available without a schedule, for example on a build server:

```
ms build.ms /unattended /log build.txt /result build.json
```

- `/unattended`: message boxes are closed with *Cancel*, *No* or, if there is nothing else, *OK*. They are never answered with *Yes*. This includes message boxes of plugins. If a window cannot be closed within 10 seconds, the run ends.
- Other windows are not touched, they can show a progress. A plugin which asks in its own window should read the environment variable `MS_UNATTENDED`, see [plugins](plugins.md#nobody-is-there).
- Windows of other programs which the script starts are not closed. For them there is the time limit.
- `/log` writes the log line by line into a file (UTF-8). Passwords are replaced by `***`, as everywhere.

## Runs

Every run has a folder in `%LOCALAPPDATA%\MakeStudio\runs`:

| File | Content |
|---|---|
| `run.json` | script, start, end, success and error message |
| `log.txt` | log |
| `result.json` | the file of [`/result`](script-format.md#for-other-programs) |

They are deleted after 14 days or 200 runs of the same script. The last run and the last one with an error are kept.

## Only the checked text

A scheduled script also runs after it was changed, without a question. If other people or an AI tool can write to the folder, this can be prevented:

```
ms /schedule add check.ms every 1h /only-approved
```

After a change the script does not start any more and the run shows an error. Check the change and add the schedule again. This covers the script, files used by `include`, `run`, `run-batch`, `batch-file`, `python-file` and `powershell-file`, and the scripts of plugins without a DLL. It does not cover data, programs, and modules which Python or PowerShell code loads itself. This is not possible for scripts which build the name of such a file during the run.

AI tools cannot add, change or start schedules.

## Tests

`source/test/schedule/run.ps1` checks `/unattended` and schedules. It creates tasks in a folder of its own and removes them.
