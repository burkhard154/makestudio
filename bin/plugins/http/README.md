# http

Reads from web servers and sends data to them. Needs no other programs.

```
http.get "https://api.example.com/status"
  token: "example"
  result: STATUS
message "%STATUS.version%"

http.post "https://chat.example.com/hook"
  body: "{""text"": ""Build is ready""}"

http.download "https://example.com/tool.zip"
  file: "tool.zip"
  sha256: "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08"
```

| Command | What it does | Results |
|---|---|---|
| `http.get` | Reads a text | `BODY`, `STATUS` |
| `http.post` | Sends a text or a file, `method:` also `PUT`, `PATCH`, `DELETE` | `RESPONSE`, `STATUS` |
| `http.download` | Saves a file | `CHECKSUM` (SHA-256), `SIZE` |

- JSON in a result can be used directly: `%STATUS.version%`.
- **Login:** `token: "name"` uses a password which was stored with `ms /secret set name`. It is sent as `Authorization: Bearer`. If it was stored with a user name (`/user`), user and password are sent (`Basic`). For other headers: `token-header: "X-API-Key"`. Do not write tokens in `headers:`, they would be visible in the script and in the log.
- **Headers:** `headers:` contains one per line, `Accept: application/json`.
- An answer like 404 is an error. With `allow-errors: true` it is not, and `STATUS` contains the number.
- `timeout:` is the time without any answer in seconds, not the time of the complete download.
- If a server redirects to another one, the token and the headers are not sent there. A redirection from `https` to `http` is an error.
- `http.download` only replaces an existing file if the download is complete and the checksum is correct.
