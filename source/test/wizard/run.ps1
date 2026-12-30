# Creates plugins with the templates of the wizard, builds and runs them
#   .\run.ps1 -Test <wizardtest.exe> -Ms <ms.exe> [-Bds 23.0]
# Needs Delphi and the .NET SDK. wizardtest.dpr must be built for 64 bit before.
param([Parameter(Mandatory)][string]$Test, [Parameter(Mandatory)][string]$Ms, [string]$Bds = '23.0')

foreach ($file in $Test, $Ms) { if (-not (Test-Path $file)) { throw "There is no $file" } }
$env:DOTNET_NOLOGO = '1'; $env:DOTNET_GENERATE_ASPNET_CERTIFICATE = 'false'
$delphi = "${env:ProgramFiles(x86)}\Embarcadero\Studio\$Bds"
$temp = Join-Path ([IO.Path]::GetTempPath()) "MakeStudioWizard$PID"
$script:failed = 0
function Check($name, $ok) {
  if ($ok) { "ok      $name" } else { $script:failed++; "FAILED  $name`n$out" }
}

try {
  $target = "$temp\bin\plugins\test"
  $null = mkdir $target
  Copy-Item $Ms "$temp\bin\ms.exe"
  $out = (& $Test $temp 2>&1) -join "`n"
  Check 'create' ($LASTEXITCODE -eq 0)
  $rest = Get-ChildItem $temp -Recurse -Include *.pas, *.dfm, *.dpr, *.dproj, *.cs, *.csproj, *.commands |
    Select-String '%[A-Z]+%|BLOCK[A-Z]+' | Where-Object Line -notmatch '%NAME%'
  $out = $rest -join "`n"
  Check 'all parameters are replaced' (-not $rest)

  # all four at the same time
  $builds = foreach ($name in 'dfull', 'dsmall', 'cfull', 'csmall') {
    $program, $arguments = if ($name[0] -eq 'd') {
      "$delphi\bin\dcc64.exe"
      "--no-config -B -Q -NSSystem;Winapi;System.Win;Vcl -N0. -E..\bin\plugins\test `"-U$delphi\lib\win64\release`" ${name}plugin.dpr"
    } else { 'dotnet'; 'build -c Release -v q -o out' }
    $p = Start-Process $program $arguments -WorkingDirectory "$temp\$name" -NoNewWindow -PassThru -RedirectStandardOutput "$temp\$name.txt" -RedirectStandardError "$temp\$name.err"
    $null = $p.Handle # otherwise the exit code is not available
    [pscustomobject]@{ Name = $name; Process = $p }
  }
  foreach ($b in $builds) {
    $b.Process.WaitForExit()
    $out = Get-Content "$temp\$($b.Name).txt" -Raw
    Check "$($b.Name) build" ($b.Process.ExitCode -eq 0)
    if ($b.Name[0] -eq 'c') { Copy-Item "$temp\$($b.Name)\out\jpl.plugin.*.dll" $target -ErrorAction Ignore }
  }

  $out = (& "$temp\bin\ms.exe" "$PSScriptRoot\wizard.ms" /result "$temp\result.json" 2>&1) -join "`n"
  Check 'exit code' ($LASTEXITCODE -eq 0)
  $r = Get-Content "$temp\result.json" -Raw -ErrorAction Ignore | ConvertFrom-Json
  Check 'Delphi result' ($r.results.D -ceq 'a b')
  Check 'C# result' ($r.results.C -ceq 'a b')
  Check 'Delphi error' ($r.results.DERROR -match 'The value is empty')
  Check 'C# error' ($r.results.CERROR -match 'The value is empty')
  # small: without a result, the message contains the caption
  Check 'Delphi caption' ($r.results.DCAPTION -match 'My caption')
  Check 'C# caption' ($r.results.CCAPTION -match 'My caption')

  # descriptions: a draft from the DLL, then the files of the wizard
  function Short($name) {
    $script:out = (& "$temp\bin\ms.exe" "$PSScriptRoot\commands.ms" /result "$temp\result.json" 2>&1) -join "`n"
    Check "$name exit code" ($LASTEXITCODE -eq 0)
    $r = Get-Content "$temp\result.json" -Raw -ErrorAction Ignore | ConvertFrom-Json
    Check "$name result" ($r.results.D -ceq 'a b' -and $r.results.C -ceq 'a b')
  }
  $plugins = [ordered]@{ dfull = 'dfullplugin'; dsmall = 'dsmallplugin.jpl'; cfull = 'jpl.plugin.cfull'; csmall = 'jpl.plugin.csmall.dll' }
  $drafts = @($plugins.Keys | ForEach-Object { "$temp\draft-$_.commands" })
  foreach ($name in $plugins.Keys) {
    $draft = "$temp\draft-$name.commands"
    $out = (& "$temp\bin\ms.exe" /plugin commands $plugins[$name] $draft 2>&1) -join "`n"
    Check "$name draft" ($LASTEXITCODE -eq 0 -and $out -match "$name\.count")
  }
  $out = Get-Content $drafts[0] -Raw
  Check 'draft parameter' ($out -match '(?m)^main=TestEntry, text\r?$' -and $out -match "(?m)^caption=It's `"new`"\r?$")
  $out = (& "$temp\bin\ms.exe" /plugin commands dfullplugin $drafts[0] 2>&1) -join "`n"
  Check 'draft is not overwritten' ($LASTEXITCODE -eq 1 -and $out -match 'already exists')
  $out = (& "$temp\bin\ms.exe" /plugin commands missing 2>&1) -join "`n"
  Check 'draft of a missing plugin' ($LASTEXITCODE -eq 1 -and $out -match 'dfullplugin.jpl')
  foreach ($draft in $drafts) {
    (Get-Content $draft) -replace '^;(help|result=|example=)', '$1' | Set-Content "$target\$(Split-Path $draft -Leaf)" -Encoding utf8
  }
  Short 'draft'
  $out = (& "$temp\bin\ms.exe" /plugin commands dfullplugin "$temp\x.commands" 2>&1) -join "`n"
  Check 'nothing to describe' ($LASTEXITCODE -eq 1 -and $out -match 'already have a description')
  Remove-Item "$target\*.commands"
  Copy-Item "$temp\*\*plugin.commands" $target
  Short 'wizard file'
} finally { Remove-Item $temp -Recurse -Force -ErrorAction Ignore }
"$script:failed failed"
exit [int]($script:failed -gt 0)
