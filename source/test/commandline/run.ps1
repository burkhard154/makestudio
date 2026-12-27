# Tests of the command line: inputs, passwords, /result, /describe and /check
#   .\run.ps1 [-Ms <path of ms.exe>]
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe")

$Ms = (Resolve-Path $Ms).Path
$dir = $PSScriptRoot
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-commandline-$PID"
$null = New-Item -ItemType Directory $work
# is started with a relative path
Copy-Item "$dir\folder.ms", "$dir\sub" $work -Recurse

# Stored in Windows for the time of the tests. "%TEMP%" must not be replaced
$password = 'G%TEMP%äß 9'
# batch writes in the code page of the console, other programs in the same
# console (dotnet) can change it to UTF-8
function Written($file, $text) {
  'oem', 'utf8' | ForEach-Object { (Get-Content "$work\$file" -Raw -Encoding $_).Trim() } | Where-Object { $_ -ceq $text } | Measure-Object | ForEach-Object { $_.Count -gt 0 }
}
$variablePassword = 'from-environment'
$password | & $Ms /secret set makestudio-test /user tester | Out-Null
if ($LASTEXITCODE) { throw 'The password cannot be stored' }
$env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_ENV = $variablePassword
$env:MAKESTUDIO_USER_MAKESTUDIO_TEST_ENV = 'server'
$env:SECRETTEST = $work
# every line is shorter than the shortest one which is normally hidden
$env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_LINES = "abc`nxyz"
# no password in the output, neither as it is nor in another character set
function Hidden { "$($out.Contains('G%TEMP%') -or $out.Contains($variablePassword)) $(([regex]::Matches($out, '(?<!\*)\*\*\*(?!\*)')).Count)" }

# Name, script, parameters, exit code, expected value of the expression.
# $r = content of the file of /result, $out = output of the program
$tests = @(
  @('defaults', 'inputs.ms', 'VERSION=5.0', 0, { $r.results.TEXT }, "5.0|Release|3|True|$dir\src\app.txt|$dir\Release\out"),
  @('types', 'inputs.ms', 'VERSION=5', 0, { "$($r.success) $($r.results.TOTAL.GetType().Name) $($r.results.TOTAL) $($r.results.SIGNED.GetType().Name) $($r.results.SIGNED)" }, 'True Int64 3 Boolean True'),
  @('given', 'inputs.ms', '"version=a b=c" config=debug COUNT=-7 SIGN=False SOURCE=x.txt TARGET=C:\t', 0, { "$($r.results.TEXT) $($r.results.SIGNED)" }, "a b=c|Debug|-7|False|$work\x.txt|C:\t False"),
  @('percent', 'inputs.ms', '"VERSION=100%" SOURCE=', 0, { $r.results.TEXT }, "100%|Release|3|True||$dir\Release\out"),
  @('missing', 'inputs.ms', '', 1, { "$($r.success)|$($r.error.message)|$($r.error.line)|$($r.error.command)" }, 'False|Missing input: VERSION|4|input'),
  @('unknown', 'inputs.ms', 'VERSION=1 CONFG=Debug', 1, { $r.error.message }, 'Unknown input "CONFG". Possible inputs: VERSION, CONFIG, COUNT, SIGN, SOURCE, TARGET'),
  @('value', 'inputs.ms', 'VERSION=1 CONFIG=Test', 1, { "$($r.error.message)|$($r.error.line)" }, 'Input "CONFIG": "Test" is not possible here. Possible values: Debug, Release|6'),
  @('number', 'inputs.ms', 'VERSION=1 COUNT=1.5', 1, { $r.error.message }, 'Input "COUNT": a whole number is expected instead of "1.5"'),
  @('number hex', 'inputs.ms', 'VERSION=1 COUNT=x7', 1, { $r.error.message }, 'Input "COUNT": a whole number is expected instead of "x7"'),
  @('bool', 'inputs.ms', 'VERSION=1 SIGN=1', 1, { $r.error.message }, 'Input "SIGN": "true" or "false" is expected instead of "1"'),
  @('result given', 'inputs.ms', 'VERSION=1 TEXT=1', 1, { $r.error.message -like 'Unknown input "TEXT"*' }, $true),
  @('twice', 'inputs.ms', 'VERSION=1 version=2', 1, { $r.error.message }, 'The input "version" is given twice'),
  @('parameter', 'inputs.ms', 'VERSION', 1, { $r.error.message }, 'Unexpected parameter "VERSION"'),
  @('no inputs', 'plain.jmk', 'A=1', 1, { $r.error.message }, 'Unknown input "A". The program does not describe any inputs'),
  @('plain', 'plain.jmk', '', 0, { "$($r.success) $(@($r.results.psobject.Properties).Count)" }, 'True 0'),
  @('no file', 'nothing.ms', '', 1, { $r.success -eq $false -and $r.error.message -ne '' }, $true),
  @('error', 'fails.ms', '', 1, { "$($r.error.message)|$($r.error.code)|$($r.error.command)|$($r.error.line)|$($r.error.file)" }, "Größe falsch|7|raise|8|$dir\fails.ms"),
  @('error in include', 'fails.ms', 'MODE=include', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.file)" }, "inner|4|$dir\_broken.ms"),
  @('result not set', 'fails.ms', 'MODE=none', 1, { "$($r.error.message)|$($r.error.line)" }, 'The program did not set the result "DONE"|4'),
  @('handled', 'fails.ms', 'MODE=handled', 0, { "$($r.success) $($r.results.DONE) $($r.error)" }, 'True yes '),
  @('include', 'include.ms', '', 0, { $r.results.TEXT }, 'default 1;caller 1;Input "NUMBER": a whole number is expected instead of "x"'),
  @('include missing', 'include-input.ms', 'MODE=missing', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.command)|$($r.error.code)|$($r.error.file)" }, "Missing input: REQUIRED|4|input|1|$dir\_required.ms"),
  @('include value', 'include-input.ms', 'MODE=value', 1, { "$($r.error.line)|$($r.error.command)|$($r.error.file)" }, "4|input|$dir\_included.ms"),
  @('include position', 'include-input.ms', 'MODE=position', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.file)" }, "Inputs, results and secrets must be at the beginning of the program|5|$dir\position.ms"),
  @('include quote', 'include-input.ms', 'MODE=quote', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.file)" }, "The closing quote is missing|3|$dir\quote.ms"),
  @('include encoding', 'include-input.ms', 'MODE=encoding', 1, { "$($r.error.message -like '*UTF-8*')|$($r.error.line)|$($r.error.file)" }, "True||$dir\_encoding.ms"),
  @('include handled', 'include-input.ms', 'MODE=handled', 1, { "$($r.error.message)|$($r.error.command)" }, "3 $dir\quote.ms The closing quote is missing|raise"),
  @('relative', '.\folder.ms', '', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.command)|$($r.error.file)" }, "after $work|5|raise|$work\folder.ms"),
  @('run', 'run.ms', '', 0, { "$($r.results.TEXT) $($r.results.TOTAL)" }, "<caller>|1|$dir\sub\a.txt|$dir\x|caller|outer|%LOCAL%|%NUMBER%|%COUNT%|%CALLER%  $dir 6"),
  @('json values', 'json.ms', '"MODE=values"', 0, { $r.results.TEXT }, 'https://example.com/ä|False|True||5000000000|10.5|point|1|2|https://example.com/ä|b.zip|c:\x|{"name":"a.zip","size":10}|own variable|%PLAIN.x%|%NOTHING.x%|%MODE%'),
  @('json result', 'json.ms', '"MODE=values"', 0, { "$($r.results.TABLE[1].name) $($r.results.TABLE[0].max -eq 10.5)" }, 'B True'),
  @('json table', 'json.ms', '"MODE=table"', 0, { $r.results.TEXT -replace "\r?\n", "/" }, 'A=10.5;a.zip;b.zip;x;y z;10.5;9;single;<one/two><three><><True>'),
  @('json conditions', 'json.ms', '"MODE=conditions"', 0, { $r.results.TEXT }, '12345678'),
  @('json lists', 'json.ms', '"MODE=lists"', 0, { $r.results.TEXT }, 'ABCsingle 3 4'),
  @('json copy', 'json.ms', '"MODE=copy"', 0, { $r.results.TEXT }, '1234'),
  @('json exact', 'json.ms', '"MODE=exact"', 0, { $r.results.TEXT }, 'bigger<>< a ><b><[1, 2]>3'),
  @('json batch', 'json.ms', '"MODE=batch"', 0, { $r.results.TEXT }, 'a.zip'),
  @('json missing', 'json.ms', '"MODE=missing"', 1, { "$($r.error.message)|$($r.error.line)" }, '"RELEASE.nme" does not exist, "RELEASE" has no value "nme"|150'),
  @('json missing condition', 'json.ms', '"MODE=missing condition"', 1, { "$($r.error.message)|$($r.error.line)" }, '"RELEASE.nme" does not exist, "RELEASE" has no value "nme"|154'),
  @('json missing each', 'json.ms', '"MODE=missing each"', 1, { "$($r.error.message)|$($r.error.line)" }, '"RELEASE.files.7" does not exist, "RELEASE" has no value "files.7"|159'),
  @('json handled', 'json.ms', '"MODE=handled"', 0, { $r.results.TEXT }, '"ROWS.9.name" does not exist, "ROWS" has no value "9.name"'),
  @('run missing', 'run.ms', 'MODE=missing', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.command)|$($r.error.file)" }, "Missing input: NAME|19|run|$dir\run.ms"),
  @('run unknown', 'run.ms', 'MODE=unknown', 1, { "$($r.error.message)|$($r.error.line)" }, 'Unknown input "NAM". Possible inputs: NAME, NUMBER, PATH, TARGET, BAD|22'),
  @('run twice', 'run.ms', 'MODE=twice', 1, { "$($r.error.message)|$($r.error.line)" }, 'The input "name" is given twice|26'),
  @('run value', 'run.ms', 'MODE=value', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.file)" }, "Input ""NUMBER"": a whole number is expected instead of ""b""|30|$dir\run.ms"),
  @('run result', 'run.ms', 'MODE=result', 1, { "$($r.error.message)|$($r.error.line)" }, "The script ""$dir\_called.ms"" does not describe a result ""LOCAL""|34"),
  @('run file', 'run.ms', 'MODE=file', 1, { "$($r.error.message)|$($r.error.line)" }, "Script ""$dir\nothing.ms"" not found!|39"),
  @('run error', 'run.ms', 'MODE=error', 1, { "$($r.error.message)|$($r.error.line)|$($r.error.file)" }, "from called|16|$dir\_called.ms"),
  @('run default', 'run.ms', 'MODE=default', 1, { "$($r.error.line)|$($r.error.command)|$($r.error.file)" }, "3|input|$dir\_calledbad.ms"),
  @('run handled', 'run.ms', 'MODE=handled', 0, { $r.results.TEXT }, "from called|10|caller|outer|%LOCAL%|first|%CALLER%  $dir"),
  @('run system', 'run.ms', 'MODE=system', 0, { $x = $r.results.TEXT -split '\|'; "$(($x[0..2] -join '|') -eq ($x[3..5] -join '|')) $($x[0..2] -notlike '*%*' -ne '' | Measure-Object | ForEach-Object Count) $($x[1] -eq $x[7]) $($x[6])" }, "True 3 True $dir\_system.ms"),
  @('run old', 'run.ms', 'MODE=old', 0, { "$($r.success)" }, 'True'),
  @('run self', 'run.ms', 'MODE=self', 1, { $r.error.message -like 'Too many*' }, $true),
  @('result', 'result.ms', '', 0, { $r.results.TEXT -replace "`r`n", '/' }, 'one//two /three '),
  @('result empty', 'result.ms', 'MODE=quiet', 0, { "<$($r.results.TEXT)>" }, '<>'),
  @('result file', 'result.ms', 'MODE=file', 0, { $r.results.TEXT -replace "`r`n", '/' }, "args  /$dir\sub"),
  @('result file parameters', 'result.ms', 'MODE=args', 0, { $r.results.TEXT -replace "`r`n", '/' }, "args first ""second one""/$dir\sub"),
  @('result list', 'result.ms', 'MODE=each', 0, { $r.results.TEXT }, '<x><y>'),
  @('result failed', 'result.ms', 'MODE=failed', 0, { $r.results.TEXT }, 'old 3'),
  @('result none', 'result.ms', 'MODE=none', 1, { "$($r.error.message -like '*did not return a result')|$($r.error.line)" }, 'True|51'),
  @('result off', 'result.ms', 'MODE=off', 0, { $r.results.TEXT }, 'old'),
  @('result of mkdir', 'noresult.ms', '', 1, { "$($r.error.message)|$($r.error.line)" }, 'The command "mkdir" has no result|4'),
  @('secret', 'secret.ms', '', 0, { "$($r.results.TEXT) $(Written "password.txt" $password) $(Hidden) $($out.Contains('password.txt" echo %PW%'))" }, 'tester True False 1 True'),
  @('secret echo', 'secret.ms', 'MODE=echo', 0, { Hidden }, 'False 1'),
  @('secret derived', 'secret.ms', 'MODE=derived', 0, { "$(Written "derived.txt" ('"<' + $password + '>"')) $(Hidden) $($out.Contains('echo "%OTHER%">"%SECRETTEST%'))" }, 'True False 1 True'),
  @('secret once', 'secret.ms', 'MODE=once', 0, { "$($r.results.TEXT)" }, 'no'),
  @('secret error', 'secret.ms', 'MODE=error', 1, { "$($r.error.message)|$($r.error.line) $((Hidden).Split(' ')[0])" }, 'bad ***|41 False'),
  @('secret handled', 'secret.ms', 'MODE=handled', 0, { $r.results.TEXT }, 'bad ***'),
  @('secret result', 'secret.ms', 'MODE=result', 1, { "$($r.error.message)|$($r.error.line) $((Hidden).Split(' ')[0])" }, 'The result "TEXT" contains a password|5 False'),
  @('secret output', 'secret.ms', 'MODE=output', 0, { Hidden }, 'False 1'),
  @('secret run', 'secret.ms', 'MODE=run', 0, { "$($r.results.TEXT) $(Hidden) $($out -like '*echo kept*')" }, '%PW% False 2 True'),
  @('secret run missing', 'secret.ms', '"MODE=run missing"', 1, { "$($r.error.message -like 'Missing password: makestudio-test-missing, B.*')|$($r.error.line)|$($r.error.file)" }, "True|3|$dir\secretmissing.ms"),
  @('secret missing', 'secretmissing.ms', '', 1, { "$($r.error.message)|$($r.error.line)|$($out -like '*started*')" }, 'Missing password: makestudio-test-missing, B. Store it with "ms /secret set <name>"|3|False'),
  @('secret optional', 'secretoptional.ms', '', 0, { $r.results.TEXT }, 'yes<><><>'),
  @('describe secret optional', '/describe', 'secretoptional.ms', 0, { $j = $out | ConvertFrom-Json; ($j.secrets | ForEach-Object { "$($_.name):$($_.from):$($_.required):$($_.stored)" }) -join ' ' }, 'A:makestudio-test-missing:False:False B::False:False C:makestudio-test:False:True'),
  @('secret as input', 'secret.ms', 'PW=x', 1, { $r.error.message }, 'Unknown input "PW". Possible inputs: MODE'),
  @('secret environment', 'secretenv.ms', '', 0, { "$($r.results.TEXT) $(Hidden)" }, 'server False 2'),
  @('secret lines', 'secretlines.ms', '', 1, { "$($r.error.message) $($out -match 'abc|xyz')" }, 'The result "TEXT" contains a password False'),
  @('secret lines in batch', 'secretlines.ms', 'MODE=batch', 0, { "$($out.Contains('rem lines %PW%')) $($out -match 'abc|xyz')" }, 'True False'),
  @('describe secrets', '/describe', 'secretmissing.ms', 0, { $j = $out | ConvertFrom-Json; ($j.secrets | ForEach-Object { "$($_.name):$($_.from):$($_.stored)" }) -join ' ' }, 'A:makestudio-test-missing:False B:B:False C:makestudio-test:True'),
  @('describe secret user', '/describe', 'secret.ms', 0, { $j = $out | ConvertFrom-Json; "$($j.inputs.Count) $($j.results.Count) $($j.secrets[0].user) $((Hidden))" }, '1 1 ACCOUNT False 0'),
  @('check secret', '/check', 'secretmissing.ms', 0, { $out -like '*No errors*' }, $true),
  @('syntax', 'quote.ms', '', 1, { "$($r.error.message)|$($r.error.line)" }, 'The closing quote is missing|3'),
  @('describe', '/describe', 'inputs.ms', 0, {
      $j = $out | ConvertFrom-Json
      ($j.inputs | ForEach-Object { "$($_.name):$($_.type):$($_.required):$($_.default):$($_.values -join '/')" }) -join ' '
    }, 'VERSION:text:True:: CONFIG:text:False:Release:Debug/Release COUNT:number:False:3: SIGN:bool:False:True: SOURCE:file:False:src\app.txt: TARGET:folder:False:%CONFIG%\out:'),
  @('describe results', '/describe', 'inputs.ms', 0, { $j = $out | ConvertFrom-Json; "$($j.results.name) $($j.results[0].description) $($j.inputs[0].description)" }, 'TEXT TOTAL SIGNED All inputs Version number'),
  @('describe old', '/describe', 'plain.jmk', 0, { $j = $out | ConvertFrom-Json; "$($j.inputs.Count) $($j.results.Count)" }, '0 0'),
  @('describe error', '/describe', 'position.ms', 1, { "$out$err" }, 'Line 5: Inputs, results and secrets must be at the beginning of the program'),
  @('check', '/check', 'inputs.ms', 0, { $out -like '*No errors*' }, $true),
  @('check position', '/check', 'position.ms', 1, { $out.Contains("$dir\position.ms(5): Inputs, results and secrets must") }, $true),
  @('check default', '/check', 'default.ms', 1, { $out.Contains("$dir\default.ms(3): Input ""A"": a whole number") }, $true),
  @('check command', '/check', 'unknown.ms', 1, { $out.Contains("$dir\unknown.ms(6): ") -and $out.Contains('other.command') }, $true),
  @('check quote', '/check', 'quote.ms', 1, { $out.Contains("$dir\quote.ms(3): The closing quote is missing") }, $true)
)

# Start eight programs at a time
$failed = 0
for ($n = 0; $n -lt $tests.Count; $n += 8) {
  $running = foreach ($t in $tests[$n..([Math]::Min($n + 7, $tests.Count - 1))]) {
    $base = Join-Path $work $t[0].Replace(' ', '-')
    if ($t[1].StartsWith('/')) { $arguments = "$($t[1]) `"$dir\$($t[2])`"" }
    else {
      # a file of an earlier run must be replaced
      Set-Content "$base.json" '{"old":1}'
      $script = if ($t[1].StartsWith('.')) { $t[1] } else { "$dir\$($t[1])" }
      $arguments = "`"$script`" $($t[2]) /result $(Split-Path $base -Leaf).json"
    }
    $p = Start-Process $Ms -ArgumentList $arguments -WorkingDirectory $work -RedirectStandardOutput "$base.out" -RedirectStandardError "$base.err" -NoNewWindow -PassThru
    $null = $p.Handle # otherwise the exit code is not available
    [pscustomobject]@{ Test = $t; Process = $p; Base = $base }
  }
  foreach ($x in $running) {
    $t = $x.Test
    if ($x.Process.WaitForExit(30000)) { $x.Process.WaitForExit(); $exit = $x.Process.ExitCode }
    else { $x.Process.Kill(); $x.Process.WaitForExit(); $exit = 'timeout' }
    $out = [string](Get-Content "$($x.Base).out" -Raw -Encoding oem)
    $err = "$(Get-Content "$($x.Base).err" -Raw -Encoding oem)".Trim()
    $r = $null
    if (Test-Path "$($x.Base).json") { $r = Get-Content "$($x.Base).json" -Raw | ConvertFrom-Json }
    try { $value = & $t[4] } catch { $value = "$_" }
    if ("$exit" -eq "$($t[3])" -and "$value" -ceq "$($t[5])") { "ok      $($t[0])" }
    else {
      $failed++
      "FAILED  $($t[0]): exit=$exit, $value"
      "          expected exit=$($t[3]), $($t[5])"
      ($out -split "`r?`n" | Select-Object -Last 8) + $err | ForEach-Object { "          $_" }
    }
  }
}
Remove-Item $work -Recurse
Remove-Item Env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_ENV, Env:MAKESTUDIO_USER_MAKESTUDIO_TEST_ENV, Env:SECRETTEST, Env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_LINES

# The commands for passwords
function Check($name, $value, $expected) {
  if ("$value" -ceq "$expected") { "ok      $name" }
  else { $script:failed++; "FAILED  ${name}: $value"; "          expected $expected" }
}
Check 'secret list' (@(& $Ms /secret list) -contains 'makestudio-test') 'True'
$null = & $Ms /secret delete makestudio-test
Check 'secret delete' "$LASTEXITCODE $(@(& $Ms /secret list) -contains 'makestudio-test')" '0 False'
$null = & $Ms /secret delete makestudio-test
Check 'secret delete again' $LASTEXITCODE '1'
$null = & $Ms /secret set makestudio-test secret
Check 'secret on the command line' "$LASTEXITCODE $(@(& $Ms /secret list) -contains 'makestudio-test')" '1 False'
$null = '' | & $Ms /secret set makestudio-test
Check 'secret empty' $LASTEXITCODE '1'
$null = 'x' | & $Ms /secret set 'a*'
Check 'secret name' $LASTEXITCODE '1'
"$failed failed"
exit [int]($failed -gt 0)
