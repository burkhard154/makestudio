# Runs all test scripts with the command line version of Make Studio.
# The first comment of a script contains the expected exit code and the
# expected content of the variable TRACE.
#   .\run.ps1 [-Ms <path of ms.exe>] [-Filter <name>] [-Convert]
# -Convert: convert the scripts into the readable format (*.ms) and run these
# Scripts which are not possible in the old format are stored as *.ms
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe", [string]$Filter = '*', [switch]$Convert)

$failed = 0
$folder = $PSScriptRoot
$extensions = '.jmk', '.ms'
if ($Convert) {
  $folder = Join-Path ([IO.Path]::GetTempPath()) "makestudio-test-$PID"
  $null = New-Item -ItemType Directory $folder
  # the scripts include these files with their old names
  Copy-Item "$PSScriptRoot\_*.jmk" $folder
  Copy-Item "$PSScriptRoot\$Filter.ms" $folder
  foreach ($file in Get-ChildItem $PSScriptRoot -Filter "$Filter.jmk" | Where-Object Name -NotLike '_*') {
    & $Ms /convert $file.FullName "$folder\$($file.BaseName).ms" | Out-Null
    if ($LASTEXITCODE) { $failed++; "FAILED  $($file.BaseName): not converted" }
  }
}
foreach ($file in Get-ChildItem $folder -Filter "$Filter.*" | Where-Object { $_.Extension -in $extensions -and $_.Name -notlike '_*' } | Sort-Object Name) {
  $expect = [regex]::Match((Get-Content $file.FullName -Raw), 'EXPECT exit=(\d+) trace=([^\r\n]*)')
  $log = [IO.Path]::GetTempFileName()
  $p = Start-Process $Ms -ArgumentList "`"$($file.FullName)`"" -RedirectStandardOutput $log -NoNewWindow -PassThru
  $null = $p.Handle # otherwise the exit code is not available
  if (-not $p.WaitForExit(30000)) { $p.Kill(); $exit = 'timeout' } else { $p.WaitForExit(); $exit = $p.ExitCode }
  $output = Get-Content $log -Encoding oem
  Remove-Item $log
  $trace = [regex]::Matches(($output -join "`n"), 'Variable "TRACE" set to "([^"]*)"')
  $trace = if ($trace.Count) { $trace[$trace.Count - 1].Groups[1].Value } else { '' }
  if ("$exit" -eq $expect.Groups[1].Value -and $trace -eq $expect.Groups[2].Value) {
    "ok      $($file.BaseName)"
  }
  else {
    $failed++
    "FAILED  $($file.BaseName): exit=$exit trace=$trace, expected $($expect.Value)"
    $output | Select-Object -Last 15 | ForEach-Object { "          $_" }
  }
}

# Two programs at the same time must not use the batch file of the other one
if ('parallel' -like $Filter) {
  $running = foreach ($code in 3, 5) {
    $log = [IO.Path]::GetTempFileName()
    $p = Start-Process $Ms -ArgumentList "`"$PSScriptRoot\_parallel_$code.jmk`"" -RedirectStandardOutput $log -NoNewWindow -PassThru
    $null = $p.Handle
    [pscustomobject]@{ Code = $code; Process = $p; Log = $log }
    Start-Sleep -Milliseconds 700
  }
  $ok = $true
  foreach ($r in $running) {
    if (-not $r.Process.WaitForExit(30000)) { $r.Process.Kill(); $r.Process.WaitForExit() }
    if (-not (Select-String -Path $r.Log -SimpleMatch "Variable `"TRACE`" set to `"c:$($r.Code);`"" -Quiet)) {
      $ok = $false
      Get-Content $r.Log -Encoding oem | Select-Object -Last 15 | ForEach-Object { "          $_" }
    }
    Remove-Item $r.Log
  }
  if ($ok) { 'ok      parallel' } else { $failed++; 'FAILED  parallel' }
}
if ($Convert) { Remove-Item $folder -Recurse }
"$failed failed"
exit [int]($failed -gt 0)
