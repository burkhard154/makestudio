makestudio 5

description "Adds a file to a release on GitHub"
input FILE
  description: "File to upload"
  type: file
input TAG
  description: "Tag of the release, for example v5.0"
input REPO
  description: "Repository: owner/name"
input OVERWRITE = false
  description: "Replace a file with the same name"
secret TOKEN
  description: "Access token. Without a name here, the login of the program gh is used"
  optional: true
result URL
  description: "Address of the file"

powershell-file "upload.ps1"
  inputs: [
    "FILE" -> "%FILE%"
    "TAG" -> "%TAG%"
    "REPO" -> "%REPO%"
    "OVERWRITE" -> "%OVERWRITE%"
    "TOKEN" -> "%TOKEN%"
  ]
  results: ["URL" -> "URL"]
