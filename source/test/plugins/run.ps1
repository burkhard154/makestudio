# Tests of the plugins delphi32, zip and version. Delphi 12 has to be installed
#   .\run.ps1 [-Ms <path of ms.exe>]   (the plugins must be in the same folder)
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe")

$Ms = (Resolve-Path $Ms).Path
$dir = $PSScriptRoot
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-plugins-$PID"
$script:failed = 0
function Check($name, $ok) {
  if ($ok) { "ok      $name" } else { $script:failed++; "FAILED  $name`n$out" }
}

try {
  foreach ($platform in 'win32', 'win64') {
    $null = New-Item -ItemType Directory "$work\$platform"
    Copy-Item "$dir\regtest.dpr" "$work\$platform"
    $out = (& $Ms "$dir\delphi.ms" "DIR=$work\$platform" "PLATFORM=$platform" 2>&1) -join "`n"
    Check "$platform compile" ($LASTEXITCODE -eq 0 -and (Test-Path "$work\$platform\regtest.dll"))
    $text = Get-Content "$work\$platform\regtest.txt" -ErrorAction Ignore
    Check "$platform register" ($text -eq "register $($platform.Substring(3))")
  }

  $null = New-Item -ItemType Directory "$work\zip\files\sub" -Force
  Set-Content "$work\zip\files\a.txt" 'a'
  Set-Content "$work\zip\files\sub\b.txt" 'b'
  $out = (& $Ms "$dir\zip.ms" "DIR=$work\zip" 2>&1) -join "`n"
  Check 'zip' ($LASTEXITCODE -eq 0 -and (Test-Path "$work\zip\test.zip"))
  $files = Get-ChildItem "$work\zip\out" -Recurse -File -ErrorAction Ignore
  Check 'unzip' ((($files | Sort-Object Name | ForEach-Object { "$($_.Name)=$(Get-Content $_)" }) -join ' ') -eq 'a.txt=a b.txt=b')

  $null = New-Item -ItemType Directory "$work\version"
  $framework = "$dir\..\..\framework"
  Copy-Item "$framework\msver.rc" "$work\version\test.rc"
  & "${env:ProgramFiles(x86)}\Embarcadero\Studio\23.0\bin\brcc32.exe" "-fo$work\version\test.res" "$framework\msver.rc" | Out-Null
  Copy-Item "$work\version\test.res" "$work\version\other.res"
  $old = [version][regex]::Match((Get-Content "$framework\msver.rc" -Raw), '"FileVersion", "([\d.]+)').Groups[1].Value
  $new = "$($old.Major).$($old.Minor).$($old.Build).$($old.Revision + 1)"
  $out = (& $Ms "$dir\version.ms" "DIR=$work\version" 2>&1) -join "`n"
  Check 'version exit code' ($LASTEXITCODE -eq 0)
  Check 'version rc' ((Get-Content "$work\version\test.rc" -Raw).Contains("""FileVersion"", ""$new"))
  function Has($file, $version) { [Text.Encoding]::Unicode.GetString([IO.File]::ReadAllBytes("$work\version\$file")).Contains("$version`0") }
  Check 'version res' (Has 'test.res' $new)
  Check 'version set' (Has 'other.res' '7.8.9.10')
  Set-Content "$work\wrong.ms" "makestudio 5`nversion.set `"x.rc`" version: `"abc`""
  $out = (& $Ms /check "$work\wrong.ms" 2>&1) -join "`n"
  Check 'version wrong' ($LASTEXITCODE -eq 1 -and $out -match 'version number "abc"')
} finally { Remove-Item $work -Recurse -Force -ErrorAction Ignore }
"$script:failed failed"
exit [int]($script:failed -gt 0)
