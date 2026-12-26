# UTF-8 without a mark
@{ TEXT = "ü $(Split-Path $PSScriptRoot -Leaf) $(Split-Path $PSCommandPath -Leaf) $(Split-Path (Get-Location) -Leaf)" } |
  ConvertTo-Json | Set-Content $env:MS_RESULTS -Encoding UTF8
