# Tests of the commands program, python and powershell. Python has to be installed
#   .\run.ps1 [-Ms <path of ms.exe>]
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe")

$Ms = (Resolve-Path $Ms).Path
$dir = $PSScriptRoot
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-external-$PID"
$null = New-Item -ItemType Directory $work
$password = 'G%TEMP%äß 9"'
$env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_EXTERNAL = $password
$quote = 'a" + ''b'' ä€漢 %NOTHING%'
$leftOver = "$([IO.Path]::GetTempPath())makestudio-*.json"
$before = @(Get-ChildItem $leftOver).Count

Copy-Item "$dir\venv.ms" $work
$null = New-Item -ItemType Directory "$work\new"
Copy-Item "$dir\newvenv.ms" "$work\new"
python -m venv --without-pip "$work\.venv"
if ($LASTEXITCODE) { throw 'The virtual environment cannot be created' }

# MODE, exit code, expression, expected value.
# $r = content of the file of /result, $x = TEXT with / instead of line breaks, $out = output
$tests = @(
  @('values', 0, { $x }, "$quote||%MODE%|5|5000000000|1.5|True||ä/b c|[1,2]|{""name"":""ü"",""size"":2}"),
  @('output', 0, { "$x $($out -match 'warning')" }, "ä€漢/progress 2/$dir True"),
  @('python error', 1, { "$($r.error.message)|$($r.error.code)|$($r.error.line)|$($r.error.command)" }, 'ValueError: böse|1|51|python'),
  @('exit code', 0, { $x }, '7|last|exit code'),
  @('exit only', 1, { "$($r.error.message)|$($r.error.code)" }, 'The program ended with an error|4'),
  @('no result', 1, { "$($r.error.message)|$($r.results.TEXT)" }, 'The program did not return the result "B"|'),
  @('no file', 1, { $r.error.message -like 'The program did not write its results*' }, $true),
  @('no json', 1, { $r.error.message }, 'The results of the program are not a JSON object'),
  @('too old', 1, { $r.error.message -match '^Python 3\.999 or later is needed\. Found: 3\.\d+\.\S+ \(.*python.*\.exe\)' }, $true),
  @('version', 0, { $x }, 'True'),
  @('bad version', 1, { $r.error.message }, 'The Python version "3.x" is not valid, for example 3.10'),
  @('python file', 0, { $x }, 'file.py 1 external ü'),
  @('missing file', 1, { $r.error.message }, "File ""$dir\sub\nothing.py"" not found"),
  @('long', 0, { $x }, '1000000'),
  @('lines', 0, { $x }, '20000'),
  @('password', 1, { "$($out -match 'in \*\*\* out') $($out -match "check $($password.Length) False") $($out.Contains('G%TEMP'))" }, 'True True False'),
  @('powershell', 0, { $x -replace 'WARN\w*: x', 'WARN' }, "ü €|a/b|5 8 SHA256 ä€漢 $quote/WARN|ü"),
  @('powershell 7', 0, { $x -replace 'WARN\w*', 'WARN' }, '7/WARN: gelb'),
  @('powershell version', 1, { $r.error.message }, 'The PowerShell version must be 5 or 7'),
  @('cmdlet', 1, { "$($r.error.message -like '*C:\nothing\here*') $($out -match 'before') $($out -match 'after') $($out.Contains('Line 2: Get-Item'))" }, 'True True False True'),
  @('throw', 1, { "$($r.error.message)|$($r.error.code)" }, 'bad ü|1'),
  @('syntax', 1, { "$($r.error.message -like 'Line 2: *') $($out -match 'never')" }, 'True False'),
  @('native', 1, { "$($r.error.code) $($out -match 'after')" }, '5 True'),
  @('native ok', 0, { $x }, 'after 5'),
  @('powershell file', 0, { $x }, 'ü sub file.ps1 external'),
  @('powershell file error', 1, { $out.Contains("$dir\sub\error.ps1 Line 3: Get-Item") }, $true),
  @('program', 0, { $x }, 'a b||c\|d e\|f"g|\"h|program|ä€|x'),
  @('program name', 0, { $x }, 'ü'),
  @('program missing', 1, { $r.error.message -like 'Program "sub\test.bat" not found.*"batch"' }, $true),
  @('reserved', 1, { $r.error.message }, 'The name "results" is not possible for an input'),
  @('twice', 1, { $r.error.message }, 'The input "a" is given twice'),
  @('background', 0, { $p = Get-Process -Id $x; "$($p.ProcessName -like 'python*') $($seconds -lt 30)"; $p.Kill() }, 'True True'),
  @('noisy background', 0, { $p = Get-Process -Id ($x -split '/' -match '^\d+$')[0] -ErrorAction Ignore; "$($seconds -lt 15)"; if ($p) { $p.Kill() } }, 'True'),
  @('called', 0, { $x }, 'file.py called sub ü'),
  @('venv', 0, { $x }, 'True'),
  @('new venv', 0, { $x }, 'True'),
  @('venv too old', 1, { "$($r.error.message -like '*3.999 or later*') $($r.error.message.Contains("$work\.venv")) $($r.error.message -match '\x29, ')" }, 'True True False')
)

$failed = 0
function Check($name, $value, $expected, $details) {
  if ("$value" -ceq "$expected") { "ok      $name" }
  else { $script:failed++; "FAILED  ${name}: $value"; "          expected $expected"; $details | ForEach-Object { "          $_" } }
}

# Start eight programs at a time
for ($n = 0; $n -lt $tests.Count; $n += 8) {
  $running = foreach ($t in $tests[$n..([Math]::Min($n + 7, $tests.Count - 1))]) {
    $base = Join-Path $work $t[0].Replace(' ', '-')
    $arguments = switch ($t[0]) {
      'venv' { "`"$work\venv.ms`"" }
      'new venv' { "`"$work\new\newvenv.ms`"" }
      'venv too old' { "`"$work\venv.ms`" VERSION=3.999" }
      default { "`"$dir\external.ms`" `"MODE=$_`"" }
    }
    $p = Start-Process $Ms -ArgumentList "$arguments /result `"$base.json`"" -WorkingDirectory $work -RedirectStandardOutput "$base.out" -RedirectStandardError "$base.err" -NoNewWindow -PassThru
    $null = $p.Handle # otherwise the exit code is not available
    [pscustomobject]@{ Test = $t; Process = $p; Base = $base }
  }
  foreach ($y in $running) {
    $t = $y.Test
    if ($y.Process.WaitForExit(60000)) { $y.Process.WaitForExit(); $exit = $y.Process.ExitCode }
    else { $y.Process.Kill(); $y.Process.WaitForExit(); $exit = 'timeout' }
    $seconds = ($y.Process.ExitTime - $y.Process.StartTime).TotalSeconds
    $out = [string](Get-Content "$($y.Base).out" -Raw -Encoding oem)
    $r = $null
    if (Test-Path "$($y.Base).json") { $r = Get-Content "$($y.Base).json" -Raw | ConvertFrom-Json }
    $x = "$($r.results.TEXT)".Replace("`r`n", '/')
    try { $value = & $t[2] } catch { $value = "$_" }
    Check $t[0] "$exit $value" "$($t[1]) $($t[3])" ($out -split "`r?`n" | Select-Object -Last 8)
  }
}

# The program ends together with Make Studio
$p = Start-Process $Ms -ArgumentList "`"$dir\external.ms`" MODE=sleep `"WORK=$work`"" -RedirectStandardOutput "$work\sleep.out" -NoNewWindow -PassThru
for ($i = 0; $i -lt 100 -and -not (Get-Content "$work\sleep.txt" -ErrorAction Ignore); $i++) { Start-Sleep -Milliseconds 100 }
$id = [int](Get-Content "$work\sleep.txt")
$before2 = [bool](Get-Process -Id $id -ErrorAction Ignore)
$p.Kill()
$p.WaitForExit()
Start-Sleep -Milliseconds 500
Check 'closed' "$before2 $([bool](Get-Process -Id $id -ErrorAction Ignore))" 'True False'
# the file of this run cannot be deleted by Make Studio, it was never written
Check 'temporary files' (@(Get-ChildItem $leftOver).Count) $before

Remove-Item $work -Recurse
Remove-Item Env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_EXTERNAL
"$failed failed"
exit [int]($failed -gt 0)
