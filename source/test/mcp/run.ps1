# Talks to "ms /mcp" like an AI tool, in both protocol versions
#   run.ps1 -Ms <path of ms.exe> [-Part tools|runs]
# "runs" shows the window of the approval several times and answers it itself
param([Parameter(Mandatory)][string]$Ms, [string]$Part)
$ErrorActionPreference = 'Stop'
$Ms = (Resolve-Path $Ms).Path
$failed = 0
foreach ($p in 'tools', 'runs') {
  if ($Part -and $Part -ne $p) { continue }
  python -B (Join-Path $PSScriptRoot "$p.py") $Ms
  if ($LASTEXITCODE) { $failed = 1 }
}
exit $failed
