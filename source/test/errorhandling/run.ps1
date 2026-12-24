# Runs all test scripts with the command line version of Make Studio.
# The first comment of a script contains the expected exit code and the
# expected content of the variable TRACE.
#   .\run.ps1 [-Ms <path of ms.exe>] [-Filter <name>]
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe", [string]$Filter = '*')

$failed = 0
foreach ($file in Get-ChildItem $PSScriptRoot -Filter "$Filter.jmk" | Where-Object Name -NotLike '_*' | Sort-Object Name) {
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
"$failed failed"
exit [int]($failed -gt 0)
