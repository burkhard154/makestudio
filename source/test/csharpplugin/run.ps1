# Builds the C# example and loads it with a copy of Make Studio
#   .\run.ps1 [-Ms <path of ms.exe>]   (with the folder "plugins")
# Needs the .NET SDK. If the compiler of the .NET Framework 3.5 is installed, the
# example is also built with it, because such plugins must still work.
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe")

$env:DOTNET_NOLOGO = '1'; $env:DOTNET_GENERATE_ASPNET_CERTIFICATE = 'false'
$source = (Resolve-Path "$PSScriptRoot\..\..\examples\csharp").Path
$folder = Split-Path (Resolve-Path $Ms).Path
$temp = Join-Path ([IO.Path]::GetTempPath()) "MakeStudioCSharp$PID"
$script:failed = 0
function Check($name, $ok) {
  if ($ok) { "ok      $name" } else { $script:failed++; "FAILED  $name`n$out" }
}

try {
  mkdir "$temp\src", "$temp\bin\plugins\csharp" | Out-Null
  Copy-Item "$source\*.cs", "$source\*.csproj" "$temp\src"
  # stores and reads settings, beside the program and not in the registry
  $code = [IO.File]::ReadAllText("$temp\src\Plugin.cs").Replace('App = application;', @'
App = application;
            string section = @"plugins\csharp";
            application.WriteSetting(section, "Number", 42);
            application.WriteSetting(section, "Text", "a \"b\" \u00e4");
            application.LogMessage("settings " + application.ReadSetting(section, "NUMBER", 0) + "|" +
                application.ReadSetting(section, "Text", "") + "|" + application.ReadSetting(section, "None", "default") +
                "|" + application.GetIsPortable());
'@)
  [IO.File]::WriteAllText("$temp\src\Plugin.cs", $code)
  mkdir "$temp\bin\userdata" | Out-Null; '' | Set-Content "$temp\bin\portable.txt"
  Copy-Item $Ms "$temp\bin"; Copy-Item "$folder\plugins\utils" "$temp\bin\plugins" -Recurse

  $builds = [ordered]@{
    'net48' = { dotnet build "$temp\src" -c Release -v q -o "$temp\out" }
  }
  $csc = "$env:windir\Microsoft.NET\Framework\v3.5\csc.exe"
  if (Test-Path $csc) {
    $builds['net35'] = { & $csc /nologo /target:library /platform:anycpu "/out:$temp\out\jpl.example.csharp.dll" "$temp\src\*.cs" }
  } else { 'skipped net35, the compiler is not installed' }

  foreach ($name in $builds.Keys) {
    Remove-Item "$temp\out" -Recurse -ErrorAction Ignore; mkdir "$temp\out" | Out-Null
    $out = (& $builds[$name] 2>&1) -join "`n"
    Check "$name build" ($LASTEXITCODE -eq 0)
    Copy-Item "$temp\out\jpl.example.csharp.dll" "$temp\bin\plugins\csharp" -ErrorAction Ignore
    $out = (& "$temp\bin\ms.exe" "$PSScriptRoot\csharp.ms" /result "$temp\result.json" 2>&1) -join "`n"
    Check "$name exit code" ($LASTEXITCODE -eq 0)
    $r = Get-Content "$temp\result.json" -Raw -ErrorAction Ignore | ConvertFrom-Json
    Check "$name variable and result" ($r.results.LENGTH -eq 11)
    Check "$name result in the next command" ($r.results.OUTPUT -match 'length 11')
    Check "$name warning" ($r.warnings -eq 1 -and $r.messages[0].kind -eq 'warning' -and $r.messages[0].text -match 'Spaces')
    $s = Get-Content "$temp\bin\userdata\settings.json" -Raw -Encoding UTF8 -ErrorAction Ignore | ConvertFrom-Json
    Check "$name settings: file" ($s.'plugins\csharp'.Number -eq 42 -and $s.'plugins\csharp'.Text -eq "a ""b"" $([char]228)")
    Check "$name settings: read" ($out -match 'settings 42\|a "b" .+\|default\|True')
    Check "$name reason of an error" ($r.results.REASON -match 'The text is empty')
    Remove-Item "$temp\bin\plugins\csharp\jpl.example.csharp.dll", "$temp\result.json" -ErrorAction Ignore
  }

  # a plugin for 32 bit is not loaded, the reason must be in the output
  $null = dotnet build "$temp\src" -c Release -v q --no-incremental -o "$temp\out86" -p:PlatformTarget=x86
  Copy-Item "$temp\out86\jpl.example.csharp.dll" "$temp\bin\plugins\csharp"
  $out = (& "$temp\bin\ms.exe" "$PSScriptRoot\csharp.ms" 2>&1) -join "`n"
  Check 'x86 reason' ($LASTEXITCODE -ne 0 -and $out -match 'It was built for 32 bit')
} finally { Remove-Item $temp -Recurse -Force -ErrorAction Ignore }
"$script:failed failed"
exit [int]($script:failed -gt 0)
