# ai.ask, ai.extract and "ms /ai" with a server on this computer which behaves
# like the AI services. Needs Python, no key, sends nothing to the internet
#   run.ps1 -Ms <path of ms.exe>
param([Parameter(Mandatory)][string]$Ms)
python -B (Join-Path $PSScriptRoot 'ai.py') (Resolve-Path $Ms).Path
exit $LASTEXITCODE
