# github

Creates releases on GitHub and uploads files.

```
github.release "v5.0"
  repo: "owner/name"
  notes: "See the change log"
  files: "%SETUPFILE%"
  draft: true
  result: RELEASE
message "%RELEASE.url%"

github.upload "manual.pdf"
  tag: "v5.0"
  repo: "owner/name"
```

Needs the GitHub command line [gh](https://cli.github.com). Log in once with `gh auth login`, or store an access token with `ms /secret set github` and use it with `token: "github"`.

- The tag must exist. With `target: "main"` GitHub creates it, there or at the given commit.
- `files:` is a list with complete paths, for example from `set FILES = files("output\*.exe")`. The characters `#`, `[` and `]` are not possible in them.
- With `draft: true` only you can see the release until you publish it on the website.
- The result of `github.release` is JSON: `url`, `tag`, `draft` and `files` with `name`, `url` and `size`.
- `github.upload` fails if there is a file with the same name, except with `overwrite: true`.
