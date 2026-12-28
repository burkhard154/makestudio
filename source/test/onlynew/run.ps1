# "for each" with only-new and keep-going. Needs Python
#   run.ps1 -Ms <path of ms.exe>
param([Parameter(Mandatory)][string]$Ms)
python -B (Join-Path $PSScriptRoot 'onlynew.py') (Resolve-Path $Ms).Path
exit $LASTEXITCODE
