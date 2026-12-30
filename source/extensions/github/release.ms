makestudio 5

description "Creates a release on GitHub and uploads files"
input TAG
  description: "Tag of the release, for example v5.0"
input REPO
  description: "Repository: owner/name"
input TITLE = ""
  description: "Empty: the tag"
input NOTES = ""
  description: "Text of the release (Markdown)"
  type: lines
input FILES = ""
  description: "Files to upload with their complete path, one per line"
  type: lines
input TARGET = ""
  description: "Creates the tag there: a branch or the complete number of a commit. Empty: the tag must exist"
input DRAFT = false
  description: "Only a draft, nobody else can see it"
input PRERELEASE = false
  description: "Not the latest release, for example a beta version"
secret TOKEN
  description: "Access token. Without a name here, the login of the program gh is used"
  optional: true
result RELEASE
  description: "JSON with url, tag, draft and files (name, url, size)"

powershell-file "release.ps1"
  inputs: [
    "TAG" -> "%TAG%"
    "REPO" -> "%REPO%"
    "TITLE" -> "%TITLE%"
    "NOTES" -> "%NOTES%"
    "FILES" -> "%FILES%"
    "TARGET" -> "%TARGET%"
    "DRAFT" -> "%DRAFT%"
    "PRERELEASE" -> "%PRERELEASE%"
    "TOKEN" -> "%TOKEN%"
  ]
  results: ["RELEASE" -> "RELEASE"]
