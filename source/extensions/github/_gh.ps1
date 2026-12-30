# Used by release.ps1 and upload.ps1

if ($env:MS_TOKEN) { $env:GH_TOKEN = $env:MS_TOKEN }
$env:GH_PROMPT_DISABLED = '1'
$env:GH_NO_UPDATE_NOTIFIER = '1'
$gh = Get-Command gh.exe -CommandType Application -ErrorAction SilentlyContinue |
  Select-Object -First 1
if (-not $gh) {
  throw 'The GitHub command line gh was not found. It is available at https://cli.github.com'
}

if ($env:MS_TAG -notmatch '^[^-\s]\S*$') { throw "This is not a possible tag: $env:MS_TAG" }
if ($env:MS_REPO -notmatch '^[\w.-]+(/[\w.-]+){1,2}$') {
  throw "The repository needs the form owner/name: $env:MS_REPO"
}

# Windows PowerShell does not protect quotes in arguments
function Protect-Argument([string]$text) {
  $text = $text -replace '(\\*)"', '$1$1\"'
  if ($text -match '\s') { $text = $text -replace '(\\+)$', '$1$1' }
  $text
}

function Test-Asset([string]$file) {
  if (-not [IO.Path]::IsPathRooted($file)) { throw "The complete path is needed: $file" }
  if (-not (Test-Path -LiteralPath $file -PathType Leaf)) { throw "The file does not exist: $file" }
  # gh takes the text behind it for a label, and brackets for a pattern
  if ($file -match '[#\[\]]') { throw "The characters # [ ] are not possible in the path: $file" }
}

function Get-Release {
  $text = & $gh.Source release view $env:MS_TAG --repo $env:MS_REPO --json 'url,tagName,isDraft,assets'
  if ($LASTEXITCODE) { exit $LASTEXITCODE }
  $text | Out-String | ConvertFrom-Json
}
