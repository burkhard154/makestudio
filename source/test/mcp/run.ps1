# Talks to "ms /mcp" like an AI tool, in both protocol versions
#   run.ps1 -Ms <path of ms.exe>
param([Parameter(Mandatory)][string]$Ms)
$ErrorActionPreference = 'Stop'
$Ms = (Resolve-Path $Ms).Path
python (Join-Path $PSScriptRoot 'client.py') $Ms
exit $LASTEXITCODE
