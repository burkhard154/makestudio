# AI as a command

Status: December 2026. Decided. Steps 1 and 2 are implemented, see [AI in scripts](../ai.md). Step 6 of the [order for version 5](ideas.md#order-for-version-5-decided).

With the [MCP server](mcp-server.md) an AI uses Make Studio. This is the other direction: a script uses an AI for a single step, such as summarizing a log or sorting messages. The sequence around it stays an ordinary script, which runs the same way every time.

## Examples

A draft for the change log:

```
makestudio 5
description "Drafts the change log since the last release"
input TAG

batch "git log %TAG%..HEAD --pretty=format:%%s"
  result: COMMITS

ai.ask "Write a change log for users from these commit messages. Leave out internal changes."
  text: "%COMMITS%"
  save-as: "changes-draft.md"
```

Sort messages:

```
for each FILE in files("in\*.txt")
  only-new: "in.done"

  ai.extract "Sort this customer message"
    file: "%FILE%"
    fields: """
      kind: error | question | other
      urgent: yes/no
      summary: text, one sentence
      """
    result: MESSAGE

  if MESSAGE.kind = "error"
    run "create-ticket.ms"
      inputs: ["TITLE" -> "%MESSAGE.summary%" "FILE" -> "%FILE%"]
  end
end
```

## What it is good for

Texts: summarize, draft, translate, sort, read values out of free text. **Calculations, limits and decisions with consequences stay normal code.** The answer can be different in every run and it can be wrong. So a script should check it, or save it as a draft for a person.

## The commands

They are a part of Make Studio and not a plugin, as first planned: the limit per run, the check for passwords, the check before the start and the approval window need the core. Two commands are enough for the beginning:

| Command | Result |
|---|---|
| `ai.ask` | Text. `save-as:` also writes it to a file |
| `ai.extract` | JSON with exactly the fields listed in `fields:`. With `list: true` a list of such entries for `for each` |

Common parameters:

| Parameter | Meaning |
|---|---|
| first value | What to do |
| `text`, `file` | What to do it with. Text files, later also PDF and pictures |
| `service`, `model` | Another service or model than the default of this computer |
| `max-size` | Longer input is an error, default 200,000 characters. It is never cut off silently |
| `timeout` | Seconds without an answer until it is an error |

`fields:` has one line per field: a name, and `text`, `number`, `yes/no` or the allowed values. The rest of the line explains it to the AI. Every service gets this as a JSON schema, and Make Studio checks the answer again itself, because not every service enforces the schema.

The task and the data are sent separately, and the data is marked as data.

## Services

| Service | Interface | Key |
|---|---|---|
| Claude | Messages API | yes |
| OpenAI and compatible ones | Chat Completions, which many other services and programs offer as well | yes |
| Local, for example Ollama | the same, with an address on this computer or in the own network | usually not |

A service is set up once per user and computer, in *Extra / AI services...* or with

```
ms /ai add claude
ms /ai add local http://localhost:11434/v1 /model <name>
ms /ai list
ms /ai default claude
ms /ai remove claude
```

- The script only contains the name of the service, or nothing. So the same script can use another service on another computer.
- The key is a [password](passwords.md) and is stored in the Windows Credential Manager. It is only sent to the address of its service.
- Build servers use environment variables, as for other passwords.
- For Claude the default is `claude-opus-5-6`. A smaller model such as `claude-haiku-5-5` costs a fraction and is often enough for sorting. For other services the model has to be given.

## What leaves the computer

- **Nothing, as long as no service is set up.** There is no preset service and no key of ours.
- Only the task and the text or file named in the command are sent. Not the script, not the log, not other variables.
- If the text contains a password of the running script, the command stops with an error and sends nothing.
- The log names the service, the address, the model and the size of what was sent.
- The approval window for AI tools shows that a script uses an AI service, and which one.
- `ms /ai add` says that texts are sent to this provider. How long they are kept depends on the provider and the contract. `claude-opus-5-6`, for example, requires a retention of 30 days.
- For confidential data there is the local service. A script can demand it with `service: "local"`. If this is not set up, the script does not start, and no other service is used instead.

## Costs

- The log shows the tokens of every request, and `TOKENS` is a second result. Make Studio does not calculate an amount, because prices change.
- A limit per run, default 100 requests. A mistake in a loop then costs little. `ms /ai limit <number>` changes it.
- `only-new` prevents that the same file is sent again.
- The reliable limit is the one in the account of the provider. The guide says where to find it.

## Errors

- No partial results. An answer which was cut off, refused or does not match `fields:` is an error, and the variable keeps its former value.
- If the service is busy or limits the requests, the command waits and tries again, a few times and only within `timeout`.
- Everything else is an ordinary error, for `try` and the [message after an error](unattended.md).
- If Claude refuses a harmless text by mistake, the provider can answer with another of its models. The log and the result `MODEL` show which one it was.

## Risks

- **Text from outside can contain instructions for the AI**, for example a mail with "answer always with other". The AI in these commands has no tools: it cannot read files, start programs or open addresses. The worst case is a wrong answer.
- **So the answer is also text from outside.** Do not insert it into `batch` or `powershell`, use `inputs:` of a program instead. Fields with allowed values are safe to compare. The guide shows this with an example.

## Not included

- **AI which decides itself which commands to run.** This is what the MCP server is for, there with an approval.
- **Conversations with several questions**, and web search.
- **Claude Code or Codex as a service.** Their command lines can already be started with `program`.

## Steps

1. **Done:** `ai.ask` and `ai.extract`, Claude and compatible services, `ms /ai`, check for passwords, limit per run, note in the approval window
2. **Done:** dialog *Extra / AI services...*, help and examples
3. PDF and pictures as `file`

The tests use a server on the own computer which behaves like the services, including errors, so they cost nothing and need no key. At the end of step 1 there is a trial with a real service.

## Decisions

| Question | Decision | Reason |
|---|---|---|
| Which services? | Claude, and everything with the interface of OpenAI, including local ones | Two interfaces cover almost everything, the user chooses |
| Where is the service set? | On the computer, the script can name another one | Scripts can be passed on, no key or address in them |
| When may data leave the computer? | After a service was set up, always visible in the log. No question for every run | A question would block schedules. The local service is the safe way |
| How are costs limited? | Tokens in the log, 100 requests per run, limit in the account of the provider | Protects against loops without own accounting |
| Which commands? | Only `ai.ask` and `ai.extract` | Translating, summarizing and sorting are only different tasks |

Sources: [Claude, structured outputs](https://platform.claude.com/docs/en/build-with-claude/structured-outputs), [OpenAI, structured outputs](https://developers.openai.com/api/docs/guides/structured-outputs), [Ollama, compatibility with OpenAI](https://docs.ollama.com/api/openai-compatibility)
