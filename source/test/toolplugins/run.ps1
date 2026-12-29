# Tests the plugins for Help & Manual, Passolo, Wise and Trubus. A small program
# takes the place of all of them, the real ones are not needed and not started.
# The programs which a user has selected in the dialogs would be used instead
param([Parameter(Mandatory)][string]$Ms)

$Ms = (Resolve-Path $Ms).Path
$dir = $PSScriptRoot
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-toolplugins-$PID"
$null = New-Item $work -ItemType Directory
$failed = 0
$old = @{}
foreach ($name in 'ProgramW6432', 'ProgramFiles(x86)', 'MAKESTUDIO_SECRET_ZZ_TEST') { $old[$name] = [Environment]::GetEnvironmentVariable($name) }

foreach ($key in 'help_manual\CompilerPath', 'passolo\ProgramPath') {
  $path = "HKCU:\Software\optimeas\makestudio\plugins\$(Split-Path $key)"
  if ((Get-ItemProperty $path -ErrorAction Ignore).$(Split-Path $key -Leaf)) { throw "A program is selected in $path, the test would start it" }
}

$old_help = @'
{796D9287-1850-46A8-9C28-24E627FBC446} Version=3
begin helpman.compile
  Ignore=0
  Filename=DIR\p.hmxz
  Outputfile=DIR\x\
  OutputOpt=2
end
'@
$old_passolo = @'
{796D9287-1850-46A8-9C28-24E627FBC446} Version=3
begin passolo.translate
  Ignore=0
  Filename=DIR\p.lpu
end
'@
$old_wise = @'
{796D9287-1850-46A8-9C28-24E627FBC446} Version=3
begin wise.wiseinstaller
  Ignore=0
  ExecName=C:\Programme\Wise InstallBuilder 8.1\WISE32.EXE
  OutputDir=DIR\x\
  ProjectsCount=2
  Project1=DIR\p.wse
  Project2=DIR\q.wse
end
'@

# relative paths start at the current folder, the output of Help & Manual at the project
$relative = {
  param($type, $names)
  "{796D9287-1850-46A8-9C28-24E627FBC446} Version=3`nbegin $type`n  Ignore=0`n$(($names | ForEach-Object { "  $_`n" }) -join '')end"
}

# name, projects, script, exit code, result or error, arguments of the program
$tests = @(
  @('help chm', 'p.hmxz', "help-manual `"p.hmxz`"`n  result: R", 0, 'DIR\p.chm', 'helpandmanual10 helpman [p.hmxz][/stdout][/CHM=p.chm]'),
  @('help pdf', 'my p.hmxz', "help-manual `"my p.hmxz`"`n  format: pdf`n  output: `"a b\c.pdf`"`n  options: `"/I=%V% /V=`"`"x y.txt`"`"`"`n  result: R", 0, 'DIR\a b\c.pdf', '*[my p.hmxz][/stdout][/PDF=a b\c.pdf][/I=val][/V=x y.txt]'),
  @('help html', 'p.hmxz', "help-manual `"p.hmxz`"`n  format: html`n  result: R", 0, 'DIR\p\index.html', '*[/HTML=p\index.html]'),
  @('help folder', 'p.hmxz', "help-manual `"p.hmxz`"`n  format: docx`n  output: `"x\`"`n  result: R", 0, 'DIR\x\p.docx', '*[/DOCX=x\p.docx]'),
  @('help project decides', 'nofile.hmxz', 'help-manual "nofile.hmxz"', 0, '', '*[nofile.hmxz][/stdout][/CHM]'),
  @('help warnings', 'exit2.hmxz', "help-manual `"exit2.hmxz`"`n  result: R", 0, 'DIR\exit2.chm', '*'),
  @('help errors', 'exit3.hmxz', 'help-manual "exit3.hmxz"', 1, '*reported errors (exit code 3)', '*'),
  @('help nothing created', 'nofile.hmxz', "help-manual `"nofile.hmxz`"`n  output: `"a.chm`"", 1, '*not created the file: DIR\a.chm', '*'),
  @('help winhelp', 'p.hmxz', "help-manual `"p.hmxz`"`n  format: hlp", 1, '*WinHelp*', ''),
  @('help no project', '', 'help-manual "p.hmxz"', 1, '*does not exist: DIR\p.hmxz', ''),
  @('help old file', 'p.hmxz', $old_help, 0, '', '*[p.hmxz][/stdout][/HTML=x\index.html]'),
  @('passolo', 'my p.lpu', 'passolo "%F%"', 0, '', 'passolo 2022 pslcmd [my p.lpu][/batch]'),
  @('passolo commands', 'p.lpu', "passolo `"p.lpu`"`n  commands: `"/update /generate lang:%V%`"", 0, '', '*[p.lpu][/update][/generate][lang:val]'),
  @('passolo error', 'exit5.lpu', 'passolo "exit5.lpu"', 1, '*translated file could not be created (exit code 5)', '*'),
  @('passolo license', 'exit98.lpu', 'passolo "exit98.lpu"', 1, '*no free license*', '*'),
  @('passolo old file', 'p.lpu', $old_passolo, 0, '', '*[p.lpu][/batch]'),
  @('wise', 'p.wse', "wise [`"p.wse`"]`n  options: `"/d_V_=%V%`"`n  result: R", 0, 'DIR\p.exe', 'wise wise32 [/c][/s][/d_V_=val][p.wse]'),
  @('wise folder', 'p.wse|q.wsi', "wise [`"p.wse`" `"q.wsi`"]`n  output-dir: `"x`"`n  result: R", 0, "DIR\x\p.exe`nDIR\x\q.msi", '*[p.wse]*wfwi [q.wsi][/c][/o][x\q.msi]'),
  @('wise same folder', 'p.wse', "wise [`"p.wse`"]`n  output-dir: `".`"`n  result: R", 0, 'DIR\p.exe', '*'),
  @('wise error', 'exit7.wse', 'wise ["exit7.wse"]', 1, '*exit code 7*', '*'),
  @('wise other name', 'nofile.wse', 'wise ["nofile.wse"]', 0, '', '*'),
  @('wise nothing created', 'nofile.wse', "wise [`"nofile.wse`"]`n  output-dir: `"x`"", 1, '*not created the file*', '*'),
  @('wise no project', '', 'wise ["p.wse"]', 1, '*does not exist: DIR\p.wse', ''),
  @('wise old file', 'p.wse|q.wse', $old_wise, 0, '', '*[/c][/s][p.wse]*[/c][/s][q.wse]'),
  @('help relative', 'sub\p.hmxz', (& $relative 'helpman.compile' 'Filename=sub\p.hmxz', 'Outputfile=x\a.chm', 'OutputOpt=1'), 0, '', '*[p.hmxz][/stdout][/CHM=x\a.chm]'),
  @('passolo relative', 'sub\p.lpu', (& $relative 'passolo.translate' 'Filename=sub\p.lpu'), 0, '', '*[p.lpu][/batch]'),
  @('wise relative', 'sub\p.wse|sub\q.wse', (& $relative 'wise.wiseinstaller' 'ExecName=sub\Wise32.exe', 'OutputDir=x', 'ProjectsCount=2', 'Project1=sub\p.wse', 'Project2=sub\q.wse'), 0, '', 'sub wise32 *[p.wse]*sub wise32 *[q.wse]'),
  @('trubus', 'p.trgroup', "trubus.build `"p.trgroup`"`n  result: R", 0, '*"open":*3*de-DE*', 'trubus trubusc [build][p.trgroup][--report][*]   '),
  @('trubus options', 'my p.trgroup', "trubus.build `"my p.trgroup`"`n  strict: true`n  push: true`n  report: `"r.json`"`n  settings: `"s.xml`"`n  extensions: `"a.b`"`n  deeplkey: `"zz_test`"", 0, '',
    '*[build][my p.trgroup][--report][r.json][--strict][--push][--settings][s.xml][--allow-extension][a.b]  test-password '),
  @('trubus readonly', 'p.trgroup', "trubus.build `"p.trgroup`"`n  readonly: true", 0, '', '*[--read-only]   '),
  @('trubus both', 'p.trgroup', "trubus.build `"p.trgroup`"`n  readonly: true`n  push: true", 1, '*not possible together*', ''),
  @('trubus open texts', 'exit2.trgroup', "trubus.build `"exit2.trgroup`"`n  strict: true", 1, 'Trubus: 3 texts are not translated*', '*'),
  @('trubus error', 'exit1.trgroup', 'trubus.build "exit1.trgroup"', 1, 'Trubus has failed: source is missing*', '*'),
  @('trubus wrong program', 'p.trgroup', "trubus.build `"p.trgroup`"`n  program: `"no.exe`"", 1, '*does not exist: DIR\no.exe*', '')
)

try {
  $null = & "$env:WINDIR\Microsoft.NET\Framework64\v4.0.30319\csc.exe" /nologo "/out:$work\tool.exe" "$dir\faketool.cs"
  if (-not (Test-Path "$work\tool.exe")) { throw 'faketool.cs could not be compiled' }
  foreach ($file in 'pf\EC Software\HelpAndManual9\HELPMAN.EXE', 'pf86\EC Software\HelpAndManual8\HELPMAN.EXE',
    'pf\EC Software\HelpAndManual10\HELPMAN.EXE', 'pf86\SDL\SDL Passolo\Passolo 2018\psl.exe',
    'pf\RWS\Passolo\Passolo 2022\psl.exe', 'pf\RWS\Passolo\Passolo 2022\pslcmd.exe',
    'pf86\Wise\Wise32.exe', 'pf86\Wise\WfWI.exe', 'pf\Trubus\trubusc.exe') {
    $null = New-Item (Split-Path "$work\$file") -ItemType Directory -Force
    Copy-Item "$work\tool.exe" "$work\$file"
  }
  $env:ProgramW6432 = "$work\pf"
  ${env:ProgramFiles(x86)} = "$work\pf86"
  $env:MAKESTUDIO_SECRET_ZZ_TEST = 'test-password'

  for ($n = 0; $n -lt $tests.Count; $n += 8) {
    $running = foreach ($t in $tests[$n..([Math]::Min($n + 7, $tests.Count - 1))]) {
      $folder = "$work\$($t[0])"
      $null = New-Item $folder -ItemType Directory
      foreach ($p in $t[1] -split '\|') { if ($p) { $null = New-Item (Split-Path "$folder\$p") -ItemType Directory -Force; Set-Content "$folder\$p" 'x' } }
      if ($t[0] -eq 'wise relative') { Copy-Item "$work\tool.exe" "$folder\sub\Wise32.exe" }
      if ($t[2].StartsWith('{')) { $script = "$folder\old.jmk"; $text = $t[2].Replace('DIR', $folder) }
      else {
        $script = "$folder\test.ms"
        $text = "makestudio 5`n" + $(if ($t[2] -match 'result: R') { "result R`n" }) + "set V = `"val`"`nset F = `"$folder\$($t[1])`"`n$($t[2])`n"
      }
      [IO.File]::WriteAllText($script, $text)
      $x = Start-Process $Ms -ArgumentList "`"$script`" /result `"$folder\result.json`"" -WorkingDirectory $folder -RedirectStandardOutput "$folder\out.txt" -RedirectStandardError "$folder\err.txt" -NoNewWindow -PassThru
      $null = $x.Handle # otherwise the exit code is not available
      [pscustomobject]@{ Test = $t; Process = $x; Folder = $folder }
    }
    foreach ($x in $running) {
      $t = $x.Test
      if ($x.Process.WaitForExit(60000)) { $x.Process.WaitForExit(); $exit = $x.Process.ExitCode }
      else { $x.Process.Kill(); $exit = 'timeout' }
      $r = Get-Content "$($x.Folder)\result.json" -Raw -ErrorAction Ignore | ConvertFrom-Json
      $value = if ($exit) { $r.error.message } else { $r.results.R }
      if ($value -isnot [string] -and $value) { $value = $value | ConvertTo-Json -Depth 5 -Compress }
      $value = "$value".Replace("`r", '').Replace($x.Folder, 'DIR')
      $log = (Get-ChildItem $x.Folder -Filter *.log -Recurse | Sort-Object Name | ForEach-Object { (Get-Content $_ -Raw) }) -join '|'
      $log = $log.Replace($x.Folder + '\', '').Replace('=sub\', '=')
      $out = Get-Content "$($x.Folder)\out.txt" -Raw -Encoding oem
      $hidden = $out -notmatch 'test-password'
      $wanted = $t[5].Replace('[', '`[').Replace(']', '`]')
      if ("$exit" -eq "$($t[3])" -and $hidden -and $value -clike $t[4] -and $log -clike $wanted) { "ok      $($t[0])" }
      else {
        $failed++
        "FAILED  $($t[0]): exit=$exit, password hidden=$hidden"
        "          $value"
        "          $log"
        ($out -split "`r?`n" | Select-Object -Last 8) | ForEach-Object { "          $_" }
      }
    }
  }
}
finally {
  foreach ($name in $old.Keys) { [Environment]::SetEnvironmentVariable($name, $old[$name]) }
  Remove-Item $work -Recurse -Force
}
"$failed failed"
exit [int]($failed -gt 0)
