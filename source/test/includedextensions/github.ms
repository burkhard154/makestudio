makestudio 5

use "..\..\..\bin\extensions\github"
input DIR
  type: folder
input MODE
result TEXT

if MODE = "release"
  set FILES = files("%DIR%\*.txt")
  github.release "v1.0"
    repo: "owner/name"
    title: "A ""quoted"" title \"
    notes: """
      # News
      Größe "x"
      """
    files: "%FILES%"
    draft: true
    token: "makestudio-test-user"
    result: RELEASE
  set TEXT = "%RELEASE.url% %RELEASE.tag% %RELEASE.draft% %RELEASE.files.0.name% %RELEASE.files.1.size%"
end
if MODE = "target"
  github.release "v1.0"
    repo: "owner/name"
    target: "main"
    prerelease: true
    result: TEXT
end
if MODE = "upload"
  github.upload "%DIR%\old.txt"
    tag: "v1.0"
    repo: "owner/name"
    overwrite: true
    result: TEXT
end
if MODE = "renamed"
  github.upload "%DIR%\a b.txt"
    tag: "v1.0"
    repo: "owner/name"
    result: TEXT
end
if MODE = "bad"
  github.upload "%DIR%\old.txt"
    tag: "v-bad"
    repo: "owner/name"
end
if MODE = "option"
  github.release "--help"
    repo: "owner/name"
end
if MODE = "repo"
  github.release "v1.0"
    repo: "name"
end
if MODE = "relative"
  github.release "v1.0"
    repo: "owner/name"
    files: "old.txt"
end
