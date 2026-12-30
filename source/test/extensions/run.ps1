# Tests the extensions, folders with scripts
param([Parameter(Mandatory)][string]$Ms)

$Ms = (Resolve-Path $Ms).Path
$dir = $PSScriptRoot
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-extensionfolders-$PID"
$null = New-Item "$work\MakeStudio" -ItemType Directory
Copy-Item "$dir\installed" "$work\MakeStudio\extensions" -Recurse

# Only for the started programs: the installed extensions, a password. A stored
# TOKEN must not be used without its name
$env:MAKESTUDIO_SECRET_TOKEN = 'geheim3'
$appdata = $env:APPDATA
$env:APPDATA = $work
$env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_ENV = 'geheim'
$env:MAKESTUDIO_USER_MAKESTUDIO_TEST_ENV = 'user1'
$env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST = 'geheim2'
$env:MAKESTUDIO_USER_MAKESTUDIO_TEST = 'user2'

$text = { "$($r.results.TEXT)" }
$message = { "$($r.error.message)|$($r.error.line)" }
$output = { "$out$err" }
# name, script or option, arguments, exit code, value, expected ("*" at the end: only the start)
$tests = @(
  @('values', 'main.ms', '', 0, $text, "$dir\sub\a b.txt|5|True|slow|$dir\demo\slow\out|*|user2|42|hidden|*"),
  @('defaults', 'main.ms', 'MODE=defaults', 0, $text, "$dir\x.txt|3|False|fast|$dir\demo\fast\out|%OUTER%|user2"),
  @('password', 'main.ms', 'MODE=password', 0, $text, "$dir\x.txt|3|False|fast|$dir\demo\fast\out|%OUTER%|user1"),
  @('json', 'main.ms', 'MODE=json', 0, $text, 'a=1.5;b=2;'),
  @('installed', 'main.ms', 'MODE=installed', 0, $text, 'hello world'),
  @('parameter', 'main.ms', 'MODE=parameter', 0, $text, 'hello youa b'),
  @('head, number, folder called extension', 'head.ms', '', 0, $text, 'b|extension c|number'),
  @('error', 'main.ms', 'MODE=error', 1, $message, 'from show|*'),
  @('handled', 'main.ms', 'MODE=handled', 0, $text, 'from show|7'),
  @('value at the start', 'main.ms', 'MODE=value', 1, $message, '*COUNT*'),
  @('missing password', 'secret.ms', '', 1, $message, '*makestudio-test-missing*|4'),
  @('no password', 'optional.ms', '', 0, $text, 'none'),
  @('optional password', 'optional.ms', 'MODE=with', 0, $text, 'user1'),
  @('missing optional password', 'optionalmissing.ms', '', 1, $message, '*makestudio-test-missing*|4'),
  @('not installed', 'notinstalled.ms', '', 1, $message, '*"missing"*'),
  @('not installed, no value', 'notinstalled2.ms', '', 1, $message, '*"missing"*'),
  @('no command', 'nocommand.ms', '', 1, $message, '*has no command "nothing"*'),
  @('used one wins', 'covered.ms', '', 1, $message, '*has no command "other"*'),
  @('broken', 'usebroken.ms', '', 1, $message, "*$dir\demo\broken.ms(4)*"),
  @('use missing', 'usemissing.ms', '', 1, $message, '*nothing" does not exist*'),
  @('use empty', 'useempty.ms', '', 1, $message, '*does not contain a script*'),
  @('use twice', 'usetwice.ms', '', 1, $message, '*"demo"*|4'),
  @('use late', 'uselate.ms', '', 1, $message, '*must be at the beginning*|*'),
  @('use variable', 'usevariable.ms', '', 1, $message, '*%*'),
  @('use off, installed one', 'useoff.ms', '', 1, $message, '*has no main value*'),
  @('missing input', 'missing.ms', '', 1, $message, '*FILE*|4'),
  @('wrong value', 'wrong.ms', '', 1, $message, '*COUNT*|4'),
  @('unknown parameter', 'unknown.ms', '', 1, $message, '*counts*'),
  @('unknown result', 'unknownresult.ms', '', 1, $message, '*TXT*|4'),
  @('result', 'noresult.ms', '', 0, { $exit }, '0'),
  @('check', '/check', "`"$dir\main.ms`"", 0, { $exit }, '0'),
  @('check missing input', '/check', "`"$dir\missing.ms`"", 1, $output, '*FILE*'),
  @('describe', '/describe', "`"$dir\main.ms`"", 0, { ($out | ConvertFrom-Json).description }, 'Uses the commands of extensions'),
  @('list', '/extension list', '', 0, $output, "*tool.hello: Says hello*bad\bad.ms(3): *`"zip`" is already used*"),
  @('extension check', '/extension check', "`"$dir\demo`"", 1, $output, '*broken.ms(4)*reserved.ms*RESULT*late.ms(4)*demo.show: ok*demo.table: ok*'),
  @('extension check installed', '/extension check', 'tool', 0, $output, '*tool.hello: ok*'),
  @('extension languages', '/extension check', "`"$dir\languages`"", 1, $output, '*de_DE.json: "de_DE"*es.json: *newer*fr.json: "other"*"copy.description" does*"copy.inputs.TXT" does*"copy.inputs.KEY" does*"copy.help"*"paste"*it.json: *JSON*de.json: "copy.inputs.COUNT" is not translated*fr.json: "copy.description" is not*copy: ok*'),
  @('extension included', '/extension check', 'http', 0, { "$exit$out" -replace '\s', '' }, '0http.download:okhttp.get:okhttp.post:ok'),
  @('extension included 2', '/extension check', 'github', 0, { "$exit$out" -replace '\s', '' }, '0github.release:okgithub.upload:ok'),
  @('extension included 3', '/extension check', 'signing', 0, { "$exit$out" -replace '\s', '' }, '0signing.sign:oksigning.verify:ok'),
  @('extension included 4', '/extension check', 'trubus', 0, { "$exit$out" -replace '\s', '' }, '0trubus.build:ok'),
  @('extension check unknown', '/extension check', 'nothing', 1, $output, '*nothing*'),
  @('extension new', '/extension new', 'ps', 0, $output, '*was created*'),
  @('extension new python', '/extension new', 'py /python', 0, $output, '*was created*'),
  @('extension new name', '/extension new', 'a.b', 1, $output, '*a.b*'),
  @('extension new, name is used', '/extension new', 'MakeStudio\extensions\http', 1, $output, '*http*'),
  @('draft', '/plugin commands', 'EasyBackup_Plugin.jpl draft.commands', 0, $output, '*draft.commands was created*'),
  @('convert', '/convert', "`"$dir\main.ms`" main.jmk", 0, { $exit }, '0'),
  @('old format, removed plugin', 'removed.jmk', '', 1, { "$($r.error.message)|$($r.error.line)|$out" }, 'The plugin or extension "jvcs" is not installed*|5|*The plugin or extension "jvcs" is not installed*'),
  @('extension usage', '/extension', 'something', 1, $output, '*Usage*'),
  @('plugin list', '/plugin list', '', 0, $output, '*utils_Plugin.jpl*'),
  @('plugin usage', '/plugin', 'something', 1, $output, '*Usage*')
)
# need the files of the tests above
$created = @(
  @('extension new again', '/extension new', 'ps', 1, $output, '*already exists*'),
  @('created check', '/extension check', 'ps', 0, $output, '*ps.count-lines: ok*'),
  @('created python check', '/extension check', 'py', 0, $output, '*py.count-lines: ok*'),
  @('created test', '.\ps\test\test.ms', '', 0, { $exit }, '0'),
  @('convert back', '/convert', 'main.jmk main2.ms', 0, { ((Get-Content "$work\main2.ms" | Where-Object { $_ }) -join "`n").Replace("$dir\", '') -eq ((Get-Content "$dir\main.ms" | Where-Object { $_ }) -join "`n") }, 'True'),
  @('old format', '.\main.jmk', 'MODE=handled', 0, $text, 'from show|7'),
  @('created python test', '.\py\test\test.ms', '', 0, { $exit }, '0')
)

$failed = 0
# Eight programs at a time
function Run($tests) {
  for ($n = 0; $n -lt $tests.Count; $n += 8) {
    $running = foreach ($t in $tests[$n..([Math]::Min($n + 7, $tests.Count - 1))]) {
      $base = Join-Path $work ($t[0] -replace '\W', '-')
      if ($t[1].StartsWith('/')) { $arguments = "$($t[1]) $($t[2])" }
      else {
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
      try { $value = "$(& $t[4])" } catch { $value = "$_" }
      # "[" would be a wildcard too
      $pattern = $t[5].Replace('[', '`[')
      if ("$exit" -eq "$($t[3])" -and $value -clike $pattern) { "ok      $($t[0])" }
      else {
        $script:failed++
        "FAILED  $($t[0]): exit=$exit, $value"
        "          expected exit=$($t[3]), $($t[5])"
        ($out -split "`r?`n" | Select-Object -Last 6) + $err | ForEach-Object { "          $_" }
      }
    }
  }
}
try {
  Run $tests
  Run $created
}
finally {
  $env:APPDATA = $appdata
  Remove-Item Env:MAKESTUDIO_SECRET_TOKEN, Env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST_ENV, Env:MAKESTUDIO_USER_MAKESTUDIO_TEST_ENV, Env:MAKESTUDIO_SECRET_MAKESTUDIO_TEST, Env:MAKESTUDIO_USER_MAKESTUDIO_TEST
  Remove-Item $work -Recurse
}
"$failed failed"
exit [int]($failed -gt 0)
