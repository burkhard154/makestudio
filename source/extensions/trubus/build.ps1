# Starts "trubusc build" with the project group MS_GROUP

function Find-Trubus {
  if ($env:MS_PROGRAM) {
    if (Test-Path -LiteralPath $env:MS_PROGRAM -PathType Leaf) { return $env:MS_PROGRAM }
    throw "The file does not exist: $env:MS_PROGRAM"
  }
  $folders = @($env:ProgramW6432, ${env:ProgramFiles(x86)}, "$env:LOCALAPPDATA\Programs")
  foreach ($folder in $folders) {
    if ($folder -and (Test-Path -LiteralPath "$folder\Trubus\trubusc.exe")) {
      return "$folder\Trubus\trubusc.exe"
    }
  }
  $command = Get-Command trubusc.exe -CommandType Application -ErrorAction SilentlyContinue |
    Select-Object -First 1
  if ($command) { return $command.Source }
  throw 'Trubus was not found. Install it, or name the path of trubusc.exe with "program"'
}

# A quote is not possible in a path, and a backslash at the end would hide one
function Get-Path([string]$text) {
  $path = $text.Trim().Replace('"', '')
  if ($path.EndsWith('\')) { throw "This is a folder, not a file: $path" }
  $path
}

$program = Find-Trubus
$group = Get-Path $env:MS_GROUP
if (-not (Test-Path -LiteralPath $group -PathType Leaf)) { throw "The file does not exist: $group" }
if ($env:MS_READONLY -eq 'True' -and $env:MS_PUSH -eq 'True') {
  throw '"readonly" and "push" are not possible together'
}

$report = Get-Path "$env:MS_REPORT"
$temporary = -not $report
if ($temporary) { $report = Join-Path ([IO.Path]::GetTempPath()) "trubus-$([guid]::NewGuid()).json" }
# an old report must not look like the new one
elseif (Test-Path -LiteralPath $report -PathType Leaf) { Remove-Item -LiteralPath $report -ErrorAction Stop }

$arguments = @('build', $group, '--report', $report)
if ($env:MS_STRICT -eq 'True') { $arguments += '--strict' }
if ($env:MS_READONLY -eq 'True') { $arguments += '--read-only' }
if ($env:MS_PUSH -eq 'True') { $arguments += '--push' }
if ($env:MS_SETTINGS) { $arguments += '--settings', (Get-Path $env:MS_SETTINGS) }
foreach ($id in "$env:MS_EXTENSIONS" -split '\r?\n') {
  if ($id.Trim()) { $arguments += '--allow-extension', $id.Trim() }
}
if ($env:MS_AIKEY) { $env:TRUBUS_AI_KEY = $env:MS_AIKEY }
if ($env:MS_DEEPLKEY) { $env:TRUBUS_DEEPL_KEY = $env:MS_DEEPLKEY }
if ($env:MS_AZUREKEY) { $env:TRUBUS_AZURE_KEY = $env:MS_AZUREKEY }

try {
  & $program $arguments
  $exit = $LASTEXITCODE
  $data = $null
  if (Test-Path -LiteralPath $report) {
    $data = [IO.File]::ReadAllText($report) | ConvertFrom-Json
  }
}
finally {
  if ($temporary) { Remove-Item -LiteralPath $report -ErrorAction SilentlyContinue }
}

# 2: texts are open, only with --strict
if ($exit -eq 2 -and $data) { throw "Trubus: $($data.open) texts are not translated" }
if ($exit) {
  $reason = if ($data -and $data.errors) { @($data.errors)[0] } else { "exit code $exit" }
  throw "Trubus has failed: $reason"
}
if (-not $data) { throw 'Trubus has not written a report' }

$result = [ordered]@{
  open      = $data.open
  languages = @($data.languages | Select-Object project, language, total, new, removed, open,
    machineTranslated, review)
  warnings  = @($data.warnings)
}
@{ RESULT = ($result | ConvertTo-Json -Depth 4 -Compress) } | ConvertTo-Json |
  Set-Content $env:MS_RESULTS -Encoding UTF8
