# Tests "ms /extension install", "update", "remove", "search" and "catalog". Needs
# Python. Extensions are installed in a temporary folder, nothing is loaded from
# the internet. The setting of the user is not changed
param([Parameter(Mandatory)][string]$Ms)

$Ms = (Resolve-Path $Ms).Path
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-extensioninstall-$PID"
$null = New-Item "$work\catalogs" -ItemType Directory
$c = "$work\catalogs"
$failed = 0
$saved = $env:APPDATA, $env:MAKESTUDIO_CATALOG
$server = $null

function Test($name, $isOk, $detail = '') {
  if ($isOk) { "ok      $name" } else { $script:failed++; "FAILED  $name`n          $("$detail".Trim() -replace "`r?`n", "`n          ")" }
}
# Every user has an own folder, so independent tests cannot disturb each other
function Use-User($name) {
  $env:APPDATA = "$work\$name"
  $script:extensions = "$work\$name\MakeStudio\extensions"
}
function Extension($catalog) {
  $env:MAKESTUDIO_CATALOG = $catalog
  $script:out = (& $Ms /extension @args 2>&1 | Out-String)
  $script:exit = $LASTEXITCODE
}
# exit code and output (wildcards), and what else has to be true
function Check($name, $code, $like, $isOk = $true) { Test $name (($exit -eq $code) -and ($out -like $like) -and $isOk) "exit=$exit, $isOk`n$out" }
function Get-Version { (Get-Content "$extensions\greet\installed.json" -Raw | ConvertFrom-Json).version }
function Get-Rest { @(Get-ChildItem $extensions -Force -Directory -ErrorAction Ignore | Where-Object Name -like '.*').Count }

try {
  $server = Start-Process python -ArgumentList "`"$PSScriptRoot\catalogs.py`" `"$c`" `"$work\port`"" -PassThru -WindowStyle Hidden
  for ($i = 0; $i -lt 100 -and -not (Test-Path "$work\port"); $i++) { Start-Sleep -Milliseconds 100 }
  Start-Sleep -Milliseconds 200
  $url = "http://127.0.0.1:$(Get-Content "$work\port")"

  Use-User main
  Extension "$c\one" search; Check 'search' 0 "*greet 1.9`r`n*Test greet*other 1.0*"
  Extension "$c\one" search GREET; Check 'search with a text' 0 '*greet*' ($out -notlike '*other*')
  Extension "$c\one" search nothing; Check 'search without a match' 0 '*No extension matches*'
  Extension "$c\one" remove greet; Check 'remove, not installed' 1 '*"greet" is not installed*'
  Extension "$c\one" update greet; Check 'update, not installed' 1 '*"greet" is not installed*'
  Extension "$c\one" install missing; Check 'install, not in the catalog' 1 '*does not contain an extension "missing"*'
  Extension "$c\one" install GREET; Check 'install' 0 '*"greet" 1.9 was installed*' ((Test-Path "$extensions\greet\sub\old.txt") -and (Get-Rest) -eq 0)
  "makestudio 5`nresult T`ngreet.hello`n  result: T" | Set-Content "$work\greet.ms"
  $null = & $Ms "$work\greet.ms" /result "$work\greet.json"
  Test 'the command runs' ((Get-Content "$work\greet.json" -Raw | ConvertFrom-Json).results.T -eq 'one')
  Test 'list' ((& $Ms /extension list | Out-String) -like '*greet 1.9 (*greet.hello: Says hello*')
  $g = "$extensions\greet"
  Test 'content of the first version' ((Get-Content "$g\hello.ms" -Raw) -like '*"one"*')
  Extension "$c\one" install greet; Check 'install again' 0 '*1.9 is already installed*'
  Extension "$c\one" update; Check 'nothing to update' 0 '*up to date*'
  Extension "$c\two" search; Check 'search shows the update' 0 '*greet 1.10 (1.9 installed)*'
  Extension "$c\partly" update; Check 'one update fails' 1 '*checksum is wrong*' ((Get-Version) -eq '1.9')

  # own changes
  $null = New-Item "$g\.venv", "$g\__pycache__", "$g\sub\__pycache__" -ItemType Directory
  'x' | Set-Content "$g\.venv\python.txt"; 'x' | Set-Content "$g\sub\__pycache__\a.pyc"
  'mine' | Set-Content "$g\mine.txt"; 'changed' | Set-Content "$g\sub\data.txt"
  Extension "$c\two" update greet; Check 'update does not delete changes' 1 '*mine.txt*sub/data.txt*/force*' ((Get-Version) -eq '1.9' -and (Test-Path "$g\mine.txt") -and $out -notlike '*pyc*' -and $out -notlike '*venv*')
  Extension "$c\two" remove greet; Check 'remove does not delete changes' 1 '*mine.txt*' (Test-Path "$g\mine.txt")
  Remove-Item "$g\mine.txt"; Remove-Item "$g\sub\old.txt"; [IO.File]::WriteAllText("$g\sub\data.txt", 'data')
  $open = [IO.File]::Open("$g\hello.ms", 'Open', 'Read', 'Read')
  Extension "$c\two" update greet; $open.Close()
  Check 'a file is in use' 1 '*still in use*' ((Get-Version) -eq '1.9' -and (Test-Path "$g\.venv\python.txt") -and (Get-Rest) -eq 0)
  Extension "$c\two" update; Check 'update' 0 '*"greet" 1.10 was installed*' ((Get-Version) -eq '1.10' -and (Test-Path "$g\.venv\python.txt") -and -not (Test-Path "$g\sub\old.txt") -and (Get-Rest) -eq 0)
  Test 'content of the second version' ((Get-Content "$g\hello.ms" -Raw) -like '*"two"*')
  Extension "$c\one" update; Check 'no way back' 0 '*up to date*' ((Get-Version) -eq '1.10')
  'changed' | Set-Content "$g\sub\data.txt"
  Extension "$c\two" install greet /force; Check 'repair with /force' 0 '*was installed*' ((Get-Content "$g\sub\data.txt" -Raw) -eq 'data')
  # a link must not delete the files behind it
  $null = New-Item "$work\behind" -ItemType Directory; 'x' | Set-Content "$work\behind\keep.txt"
  $null = New-Item "$g\link" -ItemType Junction -Target "$work\behind"
  Extension "$c\two" remove greet; Check 'a link is a change' 1 '*link*'
  Extension "$c\two" remove greet /force; Check 'remove with /force' 0 '*was removed*' (-not (Test-Path $g) -and (Test-Path "$work\behind\keep.txt") -and (Get-Rest) -eq 0)

  # copied by the user
  $null = New-Item "$extensions\greet" -ItemType Directory; Copy-Item "$extensions\other\run.ms" "$extensions\greet" -ErrorAction Ignore; "makestudio 5" | Set-Content "$extensions\greet\own.ms"
  Extension "$c\one" install greet /force; Check 'install over an own folder' 1 '*was not installed from a catalog*' (Test-Path "$extensions\greet\own.ms")
  Extension "$c\one" remove greet /force; Check 'remove an own folder' 1 '*was not installed from a catalog*' (Test-Path "$extensions\greet\own.ms")

  # incorrect catalogs and packages
  Use-User bad
  $bad = [ordered]@{
    badhash = '*checksum is wrong*'; badname = '*incorrect (name)*'; badpackage = '*incorrect (package)*'; badaddress = '*incorrect (package)*'
    badversion = '*incorrect (version)*'; slip = '*"../../evil.txt" is not possible*'; slip2 = '*evil.txt" is not possible*'; absolute = '*"C:/evil.txt" is not possible*'
    stream = '*"a.txt:evil" is not possible*'; device = '*"nul.txt" is not possible*'; twice = '*"RUN.ms" is not possible*'; record = '*"installed.json" is not possible*'
    empty = '*does not contain a script*'; broken = '*run.ms(*planet*'; body = '*run.ms*Line*quote is missing*'; newer = '*newer version of Make Studio*'; double = '*in it twice*'; nojson = '*not a catalog*'
    missing = '*cannot be read*'
  }
  foreach ($name in $bad.Keys) { Extension "$c\$name" install other; Check "bad catalog: $name" 1 $bad[$name] (-not (Test-Path "$extensions\other") -and (Get-Rest) -eq 0) }
  Extension "$c\used" install zip; Check 'name of an included plugin' 1 '*already used*' (-not (Test-Path "$extensions\zip"))
  Extension "$c\one" install greet
  Extension "$c\body2" update greet; Check 'an incorrect script does not replace the old version' 1 '*quote is missing*' ((Test-Path "$extensions\greet\sub\old.txt") -and (Get-Rest) -eq 0)
  Extension "$c\refers" update greet; Check 'commands of the same and of a missing extension' 0 '*greet*2.0*' (Test-Path "$extensions\greet\later.ms")
  Test 'nothing outside of the folder' (-not (Get-ChildItem $work -Recurse -Filter 'evil*'))

  # web server
  Use-User web
  Extension "$url/one/catalog.json" install greet; Check 'web server' 0 '*was installed*'
  Extension "$url/moved/catalog.json" search; Check 'forwarded' 0 '*greet 1.9*'
  Extension "$url/moved/catalog.json" install other; Check 'forwarded: package' 0 '*was installed*'
  Extension "$url/missing/catalog.json" search; Check 'web: missing' 1 '*404*'
  Extension "$url/insecure/catalog.json" search; Check 'web: forwarded without encryption' 1 '*must begin with https*'
  Extension "$url/file/catalog.json" search; Check 'web: forwarded to a file' 1 '*cannot be read*' ($out -notlike '*fonts*')
  Extension "$url/circle/catalog.json" search; Check 'web: circle' 1 '*forwards too often*'
  Extension "$url/huge/catalog.json" search; Check 'web: too large' 1 '*larger than 10 MB*'
  Extension "http://example.com/catalog.json" search; Check 'web: no encryption' 1 '*must begin with https*'
  Extension "$c\one" catalog; Check 'shows the address' 0 "*$c\one*"

  Extension "$c\one" install; Check 'usage: no name' 1 '*Usage*'
  Extension "$c\one" install a b; Check 'usage: two names' 1 '*Usage*'
  Extension "$c\one" install /forced; Check 'usage: wrong option' 1 '*Usage*'
  Extension "$c\one" catalog /force; Check 'usage: catalog' 1 '*Usage*'
}
finally {
  $env:APPDATA, $env:MAKESTUDIO_CATALOG = $saved
  if ($server -and -not $server.HasExited) { $server.Kill(); $server.WaitForExit() }
  if (Test-Path "$work\main\MakeStudio\extensions\greet\link") { [IO.Directory]::Delete("$work\main\MakeStudio\extensions\greet\link") }
  Remove-Item $work -Recurse -Force
}
"$failed failed"
exit [int]($failed -gt 0)
