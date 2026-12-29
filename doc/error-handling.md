# Error handling

Available since version 4.2.

Without error handling a program stops at the first command that fails. With the commands below a program can react to an error, clean up and continue.

## try, except, finally

The commands are in the category *Program control*. A block starts with `try` and ends with `end`. It contains `except`, `finally` or both, in this order:

```
try
  commands
except
  executed only if a command in the try section failed
finally
  executed in any case
end
```

- After `except` the error is handled, the program continues after `end`.
- With `finally` alone the error is not handled: the commands are executed, then the error is passed on to the surrounding `try` block. Without a surrounding block the program stops with the error.
- If a command fails after `except`, the new error replaces the first one. `finally` is still executed.
- Blocks can be nested and combined with `if`, `for` and `while`. An error leaves the loops within the `try` section.
- An error in an include file is passed on to the program that includes it.
- If the user cancels the program, it ends immediately. `except` and `finally` are not executed.

## raise error

`raise error` stops the program with an error or continues at the next `except` or `finally`. Message and error code can be entered, the message may contain variables.

If the message is empty, the current error is raised again. This is useful after `except`, for example to write a log and pass on the error.

## Ignore errors

*Ignore errors* in the context menu of the program list applies to a single command. The program continues if this command fails. These lines are marked with "errors are ignored". The variables below contain the error, so the next command can check it.

If the error of a `for`, `for each` or `while` is ignored, the program continues after the `end` of the loop.

## Variables

| Variable | Content |
|---|---|
| `ErrorMessage` | Message of the error, in the language of the editor. Compare `ErrorCode` instead of this text |
| `ErrorCode` | Error code, for example the exit code of a batch file |
| `ErrorCommand` | Name of the command that failed |
| `ErrorLine` | Line in the program |
| `ErrorFile` | File name of the program or include file |

They are empty (`ErrorCode` and `ErrorLine` are 0) as long as there is no error. After an inner `try` block they describe the error of the outer block again.

## Batch commands

*An exit code other than 0 is an error* is a new option of both batch commands. It is switched on for new commands. In programs saved by older versions it is off, they run as before.

## Command line

`ms.exe` returns the exit code 0 after a successful run and 1 after an error, also for syntax errors and missing files. An error handled by `except` counts as success.

## Older versions

Programs that do not use the new commands can still be opened with older versions. Programs with `try` cannot be executed there, they are rejected with "Too many End-Instructions in the sequence!".

## Plugins

Existing plugins work without changes. A failed command then has the general message `Command "<name>" failed`.

To provide a message and a code, a plugin calls `IJApplication3.SetErrorInfo(Code, Text)` before `ExecuteItem` returns `False`. For Delphi plugins the unit `source/framework/msPluginErrors.pas` contains

- `SetPluginError(Application, Code, Message)`, which does nothing in older versions of Make Studio
- `PluginSafeCallException`, to be called in an overridden `SafeCallException` of the command class. Without it the message of an exception is lost.

## Tests

`source/test/errorhandling` contains test programs. `run.ps1` runs them with `ms.exe` and checks the results.
