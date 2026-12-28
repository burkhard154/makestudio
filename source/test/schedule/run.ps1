# Runs without a user and schedules. Needs Python
#   run.ps1 -Ms <path of ms.exe>   (makestudio.exe and the plugins must be in the same folder)
param([Parameter(Mandatory)][string]$Ms)
python -B (Join-Path $PSScriptRoot 'schedule.py') (Resolve-Path $Ms).Path
exit $LASTEXITCODE
