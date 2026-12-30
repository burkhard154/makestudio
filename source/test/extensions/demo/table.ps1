# the current folder is the one of the extension
if (-not (Test-Path 'show.ms')) { throw 'wrong folder' }
'{ "ROWS": [ { "name": "a", "max": 1.5 }, { "name": "b", "max": 2 } ] }' | Set-Content $env:MS_RESULTS
