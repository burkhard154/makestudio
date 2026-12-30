# Creates the release MS_TAG in MS_REPO
. "$PSScriptRoot\_gh.ps1"

$files = @($env:MS_FILES -split '\r?\n' | ForEach-Object { $_.Trim() } | Where-Object { $_ })
foreach ($file in $files) { Test-Asset $file }

$arguments = @('release', 'create', $env:MS_TAG) + $files + @('--repo', $env:MS_REPO)
$title = if ($env:MS_TITLE) { $env:MS_TITLE } else { $env:MS_TAG }
$arguments += '--title', (Protect-Argument $title)
if ($env:MS_TARGET) { $arguments += '--target', (Protect-Argument $env:MS_TARGET) }
else { $arguments += '--verify-tag' }
if ($env:MS_DRAFT -eq 'True') { $arguments += '--draft' }
if ($env:MS_PRERELEASE -eq 'True') { $arguments += '--prerelease' }

$notes = [IO.Path]::GetTempFileName()
try {
  [IO.File]::WriteAllText($notes, $env:MS_NOTES)
  & $gh.Source $arguments --notes-file $notes
  if ($LASTEXITCODE) { exit $LASTEXITCODE }
}
finally { Remove-Item -LiteralPath $notes }

$release = Get-Release
@{
  RELEASE = @{
    url   = $release.url
    tag   = $release.tagName
    draft = $release.isDraft
    files = @($release.assets | ForEach-Object { @{ name = $_.name; url = $_.url; size = $_.size } })
  }
} | ConvertTo-Json -Depth 5 | Set-Content $env:MS_RESULTS -Encoding UTF8
