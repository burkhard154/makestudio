# Only new items, schedule, message after an error

Status: December 2026. All [steps](#steps) are implemented, only starting without logging on is postponed, see [script format](../script-format.md#only-new-entries) and [schedule](../schedule.md). Step 5 of the [order for version 5](ideas.md#order-for-version-5-decided).

A script which checks new files every hour needs three things: it must know what it has already processed, it must start by itself, and someone must notice when it fails.

## Example

```
makestudio 5
description "Checks new measurement files"

for each FILE in files("in\*.csv")
  only-new: "in.done"
  keep-going: true

  python-file "check.py"
    inputs: ["FILE" -> "%FILE%"]
end
```

```
ms /schedule add check.ms every 1h
ms /schedule on-error notify.ms
```

## Only new items

`only-new:` is a new option of `for each`. It works for files, folders, lists and JSON.

- **The value is a file** in which Make Studio notes the processed entries, relative to the script. It is visible and moves with the project. Deleting it starts from the beginning. It does not belong into Git
- **An entry is processed when the commands in the loop have ended without an error.** It is noted immediately, not at the end of the loop. After a crash or a power failure only the entry which was running is repeated. The commands must therefore cope with a second run for the same entry
- **After an error the entry stays new** and is tried again in the next run. An error handled by `except` in the loop counts as processed, as everywhere else. `raise` at the end of `except` prevents this
- **What is the same entry?**

| Entries | Same if |
|---|---|
| Files | path, size and time of the last change are the same. A changed file is new |
| Folders, lines of a list | the text is the same |
| JSON | the complete entry is the same, or only one value: `key: "id"` |

- **Files which are still being written** are left for the next run, if another program has them open for writing. Not every program keeps the file open: `min-age: 60` also skips files changed in the last 60 seconds
- **Entries which come back:** with `forget-missing: true` an entry which is not in the list any more is removed from the file. If it returns, it is new. This is for messages about a state, for example a limit: one message when it is exceeded, none while it stays like this, one the next time
- **At the same time:** a second run with the same file ends with an error instead of processing everything twice

The variable of the loop is unchanged, so existing loops only need the additional line. In the editor these are fields in the dialog of `for each`, with a button *Forget all*.

The file belongs to one loop and only grows. A file which the loop changes itself is new again.

### Continue after an error

`keep-going: true` works with and without `only-new`. If an entry fails, the error is written to the log and the next one follows. At the end the loop fails with a summary, for example `2 of 14 entries failed`, followed by their names and errors. One damaged file does not stop the others, and the error is not lost.

If the user cancels, the loop ends immediately.

## Schedule

**The Windows Task Scheduler starts the scripts.** Make Studio does not get a service of its own: Windows already handles restarts, missed starts and permissions.

*Extra / Schedule Sequence* of version 4 created a task over the old interface of Windows and with the window of Windows for the times. The task started `MakeStudioe.exe`, a file which the setup does not contain. The function is replaced.

```
ms /schedule add <script> every 15m|1h|1d [at 06:00] [NAME=value ...]
ms /schedule add <script> weekly mon,fri at 06:00 [NAME=value ...]
ms /schedule list
ms /schedule run|remove <script>
```

The dialog *Extra / Schedule...* offers the same and shows for each script the next start, the last result and the log.

- The tasks are in a folder `Make Studio` of the Task Scheduler. Everything can also be seen and changed there. Tasks in other places are not touched
- **Inputs** are checked when the task is created, like on the command line. Passwords are not allowed there, scripts use `secret`
- **Settings which differ from the default of Windows:** a missed start is made up for, a notebook on battery also starts, and a script which is still running is not started a second time. Windows stops a task after 72 hours, this becomes a setting with 12 hours as default
- **No start when files change.** Every few minutes with `only-new` has the same effect, and it also finds files which arrived while the computer was off

### Under which user

| | Only while the user is logged on (default) | Also without logging on |
|---|---|---|
| Password of Windows | not needed | must be entered, Windows stores it |
| Network drives, `secret` | available | to be tested |
| Windows (user interface) | possible | not possible |

Windows also has a way without logging on and without a password. According to Microsoft it has no access to the network or to encrypted files, so it is not offered.

A locked screen counts as logged on. For a build computer or a server the second column is needed, it follows after the first one has proved itself.

### Nobody is there

- A scheduled run must never wait for a click. `message` and other dialogs end the script with an error which names the command. `ms.exe` gets an option `/unattended` for this, which can also be used on a build server
- Some plugins open their own message boxes, for example the one for Delphi if a path is missing. They have to be found and changed. For others the time limit is the last resort
- No console window appears in front of the user

### Log

Every scheduled run gets its own folder with log and result, in the place where the runs of the MCP server already are. Old ones are deleted after some time, the last failed run of each script is kept. Passwords are masked as usual.

## Message after an error

**A script is the message.** It is called after a failed scheduled run and gets what it needs as inputs, as far as it declares them:

| Input | Content |
|---|---|
| `SCRIPT` | file which has failed |
| `STATE` | `failed`, `repeated` or `recovered` |
| `MESSAGE` | error message |
| `LINE`, `COMMAND` | where it happened |
| `LOG` | path of the log |

- E-mail, Teams, a ticket: everything commands and plugins can do. No second settings dialog for mail servers, and the password is in `secret`. An example for e-mail and one for a web service are part of the setup
- One script for all schedules, another one for a single schedule: `ms /schedule add ... on-error other.ms`
- **No flood:** it is called for the first failure and when the script works again. With the same error every 15 minutes there is one message, not 96 per day. A different error, also another file in the summary of `keep-going`, counts as new. `on-repeat: daily` reminds once a day
- Without such a script Make Studio shows a notification of Windows, if the user is logged on
- If the message itself fails, this is in the log and in the list of the schedules

**What it cannot notice:** a computer which is switched off, or a task which somebody has deactivated, does not send anything. The list shows schedules which are overdue, but somebody has to look. A daily message about success is possible in the script itself.

## AI tools

- The MCP server cannot create, change or start schedules. This stays with the user
- **A scheduled script runs without a question, also after a change.** An AI tool which can write files could change it. For this reason a schedule can be bound to the approved text, as with *Always allow*: `only-approved`. After a change it does not start and reports this as an error. It is switched off by default, because otherwise every own change stops the schedule
- Later: a tool which reads the last runs, so that an AI can look for the cause of an error

## Steps

1. Done: `only-new`, `keep-going` and the other options of `for each`
2. Done: `/unattended`, folders for the runs, `/schedule` on the command line, see [schedule](../schedule.md). Without logging on is postponed
3. Done: message after an error, see [schedule](../schedule.md#message-after-an-error). `on-repeat` became `/repeat <time>`
4. Done: dialog in the editor, replaces the old function, see [schedule](../schedule.md#in-the-editor)

Every step is useful on its own and gets its own tests. The tests use their own folder in the Task Scheduler and remove it.

## Decisions

| Question | Decision | Reason |
|---|---|---|
| Where is the list of processed entries? | In a file named in the script | Visible, moves with the project, easy to reset |
| What happens to an entry with an error? | Stays new, is tried again in every run | Nothing is lost. A permanently damaged file reports `repeated`, not a new error |
| Own service or Task Scheduler? | Task Scheduler | Less code, administrators know it |
| How is the message sent? | By a script | Every channel, no settings of its own |
| Does a changed script still run by schedule? | Yes, unless `only-approved` is set | Own changes should not stop anything silently |

The console window is avoided because the task starts `makestudio.exe`, which runs `ms.exe` without a window. Still to be tested: `secret` and network drives in a task without logging on.
