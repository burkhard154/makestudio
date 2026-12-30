# Adds MS_FILE to the release MS_TAG in MS_REPO
. "$PSScriptRoot\_gh.ps1"

Test-Asset $env:MS_FILE
$arguments = @('release', 'upload', $env:MS_TAG, $env:MS_FILE, '--repo', $env:MS_REPO)
if ($env:MS_OVERWRITE -eq 'True') { $arguments += '--clobber' }
& $gh.Source $arguments
if ($LASTEXITCODE) { exit $LASTEXITCODE }

# GitHub changes some characters in the name, the newest file is the right one then
$assets = @((Get-Release).assets)
$asset = @($assets | Where-Object { $_.name -eq (Split-Path $env:MS_FILE -Leaf) })
if (-not $asset) { $asset = @($assets | Sort-Object { [datetime]$_.createdAt } -Descending) }
if (-not $asset) { throw 'The file was uploaded, but GitHub does not list it' }
@{ URL = $asset[0].url } | ConvertTo-Json | Set-Content $env:MS_RESULTS -Encoding UTF8
