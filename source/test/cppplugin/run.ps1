# Builds the C++ example and loads it with a copy of Make Studio
#   .\run.ps1 [-Ms <path of ms.exe>]   (with the folder "plugins")
# Needs Visual Studio or its build tools with the C++ compiler for x64
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe")

$root = (Resolve-Path "$PSScriptRoot\..\..\..").Path
$folder = Split-Path (Resolve-Path $Ms).Path
$temp = Join-Path ([IO.Path]::GetTempPath()) "MakeStudioCpp$PID"
$script:failed = 0
function Check($name, $ok) {
  if ($ok) { "ok      $name" } else { $script:failed++; "FAILED  $name`n$out" }
}

$vswhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
$studio = if (Test-Path $vswhere) {
  & $vswhere -latest -products '*' -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath
}
if (-not $studio) { 'FAILED  no C++ compiler found'; '1 failed'; exit 1 }

try {
  $null = mkdir "$temp\src", "$temp\bin\plugins\cpp"
  Copy-Item "$root\source\examples\cpp\*" "$temp\src"
  Copy-Item $Ms "$temp\bin"; Copy-Item "$folder\plugins\utils" "$temp\bin\plugins" -Recurse

  # the command of README.md
  $command = (Select-String "$temp\src\README.md" -Pattern '^cl .*').Line.Replace('..\..\framework', "`"$root\source\framework`"")
  Set-Content "$temp\src\build.cmd" -Encoding oem "@call `"$studio\VC\Auxiliary\Build\vcvars64.bat`" >nul`r`n@cd /d `"%~dp0`"`r`n$command /WX"
  $out = (& "$temp\src\build.cmd" 2>&1) -join "`n"
  Check 'build' ($LASTEXITCODE -eq 0)
  Copy-Item "$temp\src\cpp_Plugin.jpl" "$temp\bin\plugins\cpp" -ErrorAction Ignore

  $out = (& "$temp\bin\ms.exe" "$PSScriptRoot\cpp.ms" /result "$temp\result.json" 2>&1) -join "`n"
  Check 'exit code' ($LASTEXITCODE -eq 0)
  $r = Get-Content "$temp\result.json" -Raw -ErrorAction Ignore | ConvertFrom-Json
  Check 'variable and result' ($r.results.LENGTH -eq 11)
  Check 'result in the next command' ($r.results.OUTPUT -match 'length 11')
  Check 'reason of an error' ($r.results.REASON -match 'The text is empty')
} finally { Remove-Item $temp -Recurse -Force -ErrorAction Ignore }
"$script:failed failed"
exit [int]($script:failed -gt 0)
