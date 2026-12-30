# Tests the extensions in bin\extensions. Needs Python and the Windows SDK. GitHub is
# replaced by a small program, only the timestamp (-Online) needs the internet.
# -Part runs only some of them. Certificates for the test are in the store of the user while it runs
param([Parameter(Mandatory)][string]$Ms, [string[]]$Part = @('http', 'github', 'signing'), [switch]$Online)

$Ms = (Resolve-Path $Ms).Path
$dir = $PSScriptRoot
$extensions = (Resolve-Path "$dir\..\..\..\bin\extensions").Path
$work = Join-Path ([IO.Path]::GetTempPath()) "makestudio-includedextensions-$PID"
$null = New-Item "$work\gh", "$work\assets" -ItemType Directory
$signed = "$env:WINDIR\System32\where.exe"

$failed = 0
$certificates = @()
$path = $env:PATH
$token = $env:GH_TOKEN
$server = $null
$secrets = @{
  MAKESTUDIO_SECRET_MAKESTUDIO_TEST      = 'test-password'
  MAKESTUDIO_SECRET_MAKESTUDIO_TEST_USER = 'other-password'
  MAKESTUDIO_USER_MAKESTUDIO_TEST_USER   = 'tester'
  FAKEGH_LOG                             = "$work\gh.log"
}

function Get-Thumbprint($name) { (Get-AuthenticodeSignature "$work\$name").SignerCertificate.Thumbprint }
function Get-StoreState {
  # the test must not leave anything, and must not remove anything
  (Get-ChildItem Cert:\CurrentUser\My, Cert:\CurrentUser\CA | ForEach-Object Thumbprint | Sort-Object) -join ' '
}
function Get-KeyFiles {
  @(Get-ChildItem "$env:APPDATA\Microsoft\Crypto" -Recurse -File -Force).Count
}

# Eight programs at a time: name, script, arguments, exit code, value, expected
function Run($tests) {
  for ($n = 0; $n -lt $tests.Count; $n += 8) {
    $running = foreach ($t in $tests[$n..([Math]::Min($n + 7, $tests.Count - 1))]) {
      $base = Join-Path $work ($t[0] -replace '\W', '-')
      $script = if (Test-Path "$dir\$($t[1])") { "$dir\$($t[1])" } else { "$extensions\$($t[1])" }
      $p = Start-Process $Ms -ArgumentList "`"$script`" $($t[2]) /result `"$base.json`"" -WorkingDirectory $work -RedirectStandardOutput "$base.out" -RedirectStandardError "$base.err" -NoNewWindow -PassThru
      $null = $p.Handle # otherwise the exit code is not available
      [pscustomobject]@{ Test = $t; Process = $p; Base = $base }
    }
    foreach ($x in $running) {
      $t = $x.Test
      if ($x.Process.WaitForExit(60000)) { $x.Process.WaitForExit(); $exit = $x.Process.ExitCode }
      else { $x.Process.Kill(); $x.Process.WaitForExit(); $exit = 'timeout' }
      $out = [string](Get-Content "$($x.Base).out" -Raw -Encoding oem)
      $r = $null
      if (Test-Path "$($x.Base).json") { $r = Get-Content "$($x.Base).json" -Raw | ConvertFrom-Json }
      try { $value = "$(& $t[4])" } catch { $value = "$_" }
      $isHidden = $out -notmatch 'test-password|other-password'
      if ("$exit" -eq "$($t[3])" -and $isHidden -and $value -clike $t[5].Replace('[', '`[')) { "ok      $($t[0])" }
      else {
        $script:failed++
        "FAILED  $($t[0]): exit=$exit, password hidden=$isHidden, $value"
        "          expected exit=$($t[3]), $($t[5])"
        ($out -split "`r?`n" | Select-Object -Last 8) | ForEach-Object { "          $_" }
      }
    }
  }
}
function Check($name, $value, $expected) {
  if ("$value" -clike $expected) { "ok      $name" }
  else { $script:failed++; "FAILED  $name`: $value, expected $expected" }
}

$text = { $r.results.TEXT }
$message = { $r.error.message }
$body = { $r.results.BODY }
try {
  foreach ($name in $secrets.Keys) { Set-Item "Env:$name" $secrets[$name] }

  # never the real gh, its login could change something
  $env:GH_TOKEN = 'not-a-token'
  $null = & "$env:WINDIR\Microsoft.NET\Framework64\v4.0.30319\csc.exe" /nologo "/out:$work\gh\gh.exe" "$dir\fakegh.cs"
  if (-not (Test-Path "$work\gh\gh.exe")) { throw 'fakegh.cs could not be compiled' }

  if ('http' -in $Part) {
  # http
    $server = Start-Process py -ArgumentList '-3', "`"$dir\server.py`"", "`"$work\ports`"" -NoNewWindow -PassThru
    for ($i = 0; $i -lt 100 -and -not (Get-Content "$work\ports" -ErrorAction SilentlyContinue); $i++) { Start-Sleep -Milliseconds 100 }
    $port, $port2 = (Get-Content "$work\ports") -split ' '
    $url = "http://localhost:$port"
    [IO.File]::WriteAllText("$work\send.txt", 'from file')
    [IO.File]::WriteAllText("$work\kept.bin", 'old')
    $bytes = [byte[]]((0..255) * 4000)
    $checksum = [Convert]::ToHexString([Security.Cryptography.SHA256]::HashData($bytes)).ToLower()
    # JSON is an object in the file of /result
    $echo = { $j = @($r.results.TEXT, $r.results.BODY, $r.results.RESPONSE | Where-Object { $_ })[0]; $h = $j.headers; $s = "$($j.secret)".ToCharArray(); [Array]::Reverse($s); $s = -join $s }
    Run @(
      @('get', 'http\get.ms', "`"URL=$url/echo?a=1&b=%20`"", 0, { . $echo; "$($r.results.STATUS) $($j.method) $($j.query) $($h.'user-agent') <$s>" }, '200 GET a=1&b=%20 MakeStudio <>'),
      @('get charset', 'http\get.ms', "URL=$url/umlaut", 0, $body, 'Grüße'),
      @('get utf-8', 'http\get.ms', "URL=$url/utf8", 0, $body, 'Grüße €'),
      @('get gzip', 'http\get.ms', "URL=$url/gzip", 0, { "$($r.results.BODY.Length)" }, '6000'),
      @('get 404', 'http\get.ms', "URL=$url/missing", 1, $message, 'The server answered 404 Not Found: {"message": "no such thing"}'),
      @('get 404 allowed', 'http\get.ms', "URL=$url/missing ALLOW_ERRORS=true", 0, { $r.results.STATUS }, '404'),
      @('get slow', 'http\get.ms', "URL=$url/slow TIMEOUT=2", 1, $message, '*no answer for 2 seconds'),
      @('get stops', 'http\get.ms', "URL=$url/stops TIMEOUT=2", 1, $message, '*no answer for 2 seconds'),
      @('get short', 'http\get.ms', "URL=$url/short", 1, $message, '*Answer*'),
      @('get no end', 'http\get.ms', "URL=$url/chunks", 1, $message, '*Answer*'),
      @('get no server', 'http\get.ms', 'URL=http://localhost:1/x', 1, $message, 'GET http://localhost:1/x: *'),
      @('get circle', 'http\get.ms', "URL=$url/circle", 1, $message, 'The server redirects in a circle'),
      @('get unsafe', 'http\get.ms', "URL=$url/file-url", 1, $message, '*not safe: file:///*'),
      @('get no address', 'http\get.ms', 'URL=C:\Windows\win.ini', 1, $message, 'This is not an address*'),
      @('get wrong header', 'http\get.ms', "URL=$url/echo HEADERS=abc", 1, $message, 'A header needs*'),
      @('post', 'http\post.ms', "URL=$url/echo `"BODY=Grüße %PATH%`"", 0, { . $echo; "$($j.method) $($j.body) $($h.'content-type')" }, 'POST Grüße %PATH% application/json'),
      @('post file', 'http\post.ms', "URL=$url/echo `"FILE=$work\send.txt`" METHOD=PUT CONTENT_TYPE=text/plain", 0, { . $echo; "$($j.method) $($j.body) $($h.'content-type')" }, 'PUT from file text/plain'),
      @('post empty', 'http\post.ms', "URL=$url/echo METHOD=DELETE", 0, { . $echo; "$($j.method) $($j.size)" }, 'DELETE 0'),
      @('post both', 'http\post.ms', "URL=$url/echo BODY=x `"FILE=$work\send.txt`"", 1, $message, 'Use either*'),
      @('post redirect', 'http\post.ms', "URL=$url/same BODY=x", 0, { . $echo; "$($j.method) $($j.size)" }, 'GET 0'),
      @('post redirect 307', 'http\post.ms', "URL=$url/keep BODY=x", 0, { . $echo; "$($j.method) $($j.size)" }, 'POST 1'),
      @('token', 'token.ms', "URL=$url/echo", 0, { . $echo; "$s $($h.'x-one') $($h.accept)" }, 'Bearer test-password 1 text/x: y'),
      @('token redirect', 'token.ms', "URL=$url/same", 0, { . $echo; "$s $($h.'x-one')" }, 'Bearer test-password 1'),
      @('token other server', 'token.ms', "URL=$url/other", 0, { . $echo; "$($h.host) <$s> <$($h.'x-one')>" }, "localhost:$port2 <> <>"),
      @('token basic', 'token.ms', "URL=$url/echo MODE=basic", 0, { . $echo; "$s" }, 'Basic dGVzdGVyOm90aGVyLXBhc3N3b3Jk'),
      @('token header', 'token.ms', "URL=$url/echo MODE=header", 0, { . $echo; "$s $($j.body)" }, 'test-password a "quoted" text'),
      @('token none', 'token.ms', "URL=$url/echo MODE=none", 0, { . $echo; "<$s>" }, '<>'),
      @('download', 'http\download.ms', "URL=$url/file `"FILE=$work\new [1].bin`" SHA256=$($checksum.ToUpper())", 0, { "$($r.results.SIZE) $($r.results.CHECKSUM -eq (Get-FileHash -LiteralPath "$work\new [1].bin").Hash)" }, '1024000 True'),
      @('download without checksum', 'http\download.ms', "URL=$url/file `"FILE=$work\plain.bin`"", 0, { $r.results.SIZE }, '1024000'),
      @('download checksum', 'http\download.ms', "URL=$url/file `"FILE=$work\kept.bin`" SHA256=00", 1, $message, 'The checksum is*'),
      @('download 404', 'http\download.ms', "URL=$url/missing `"FILE=$work\kept2.bin`"", 1, $message, '*404*'),
      @('download short', 'http\download.ms', "URL=$url/short `"FILE=$work\kept2.bin`"", 1, $message, '*Answer*'),
      @('download folder', 'http\download.ms', "URL=$url/file `"FILE=$work\nothing\a.bin`"", 1, $message, 'The folder does not exist*')
    )
    Check 'download keeps the old file' "$(Get-Content "$work\kept.bin") $(Test-Path "$work\kept2.bin") $(@(Get-ChildItem $work -Filter *.part).Count)" 'old False 0'
  }

  if ('github' -in $Part) {
    # github
    [IO.File]::WriteAllText("$work\assets\a b.txt", 'abc')
    [IO.File]::WriteAllText("$work\assets\old.txt", 'abcd')
    $env:PATH = "$work\gh;$path"
    $assets = "`"DIR=$work\assets`""
    $log = { $x = (Get-Content "$work\gh.log" -Raw).Replace("$work\assets\", '') -replace '\r\n', "`n"; Remove-Item "$work\gh.log"; $x }
    Run @(, @('github release', 'github.ms', "$assets MODE=release", 0, $text, 'https://x/r v1.0 True a.b.txt 4'))
    Check 'github release arguments' (& $log) "*release][create][v1.0][a b.txt][old.txt][--repo][owner/name][--title][A `"quoted`" title \][--verify-tag][--draft][--notes-file]{# News`nGröße `"x`"} other-password*".Replace('[', '`[')
    Run @(, @('github target', 'github.ms', "$assets MODE=target", 0, { "$($r.results.TEXT -like '*https://x/r*')" }, 'True'))
    Check 'github target arguments' (& $log) '*[--title][v1.0][--target][main][--prerelease][--notes-file]{} *'.Replace('[', '`[')
    Run @(, @('github upload', 'github.ms', "$assets MODE=upload", 0, $text, 'https://x/old'))
    Check 'github upload arguments' (& $log) '*[release][upload][v1.0][old.txt][--repo][owner/name][--clobber]*'.Replace('[', '`[')
    Run @(
      @('github renamed', 'github.ms', "$assets MODE=renamed", 0, $text, 'https://x/new'),
      @('github error', 'github.ms', "$assets MODE=bad", 1, $message, 'release not found*'),
      @('github option as tag', 'github.ms', "$assets MODE=option", 1, $message, '*not a possible tag*'),
      @('github repository', 'github.ms', "$assets MODE=repo", 1, $message, '*owner/name*'),
      @('github relative', 'github.ms', "$assets MODE=relative", 1, $message, 'The complete path is needed*')
    )
    $env:PATH = $path
  }

  if ('signing' -in $Part) {
    # signing: root, intermediate and own certificate in a file, a second one in Windows
    $before = Get-StoreState
    $options = @{ CertStoreLocation = 'Cert:\CurrentUser\My'; NotAfter = (Get-Date).AddDays(2); KeyExportPolicy = 'Exportable' }
    $ca = @('2.5.29.19={text}CA=true')
    $root = New-SelfSignedCertificate @options -Subject 'CN=MakeStudio Test Root' -TextExtension $ca -KeyUsage CertSign, CRLSign
    $certificates += $root
    $middle = New-SelfSignedCertificate @options -Subject 'CN=MakeStudio Test Middle' -Signer $root -TextExtension $ca -KeyUsage CertSign, CRLSign
    $certificates += $middle
    $own = New-SelfSignedCertificate @options -Type CodeSigningCert -Subject 'CN=MakeStudio Test Own' -Signer $middle
    $certificates += $own
    $password = ConvertTo-SecureString 'test-password' -AsPlainText -Force
    $null = Export-PfxCertificate $own "$work\test.pfx" -Password $password -ChainOption BuildChain
    $signDir = "`"DIR=$work`""
    1..9 | ForEach-Object { Copy-Item "$work\gh\gh.exe" "$work\sign$_.exe" }

    # the certificate is already in Windows and must stay there with its key
    $keys = Get-KeyFiles
    Run @(, @('sign with installed file', 'signing.ms', "$signDir FILE=sign1.exe MODE=pfx", 0, $text, $own.Thumbprint))
    Check 'installed key is kept' "$((Get-Item "Cert:\CurrentUser\My\$($own.Thumbprint)").HasPrivateKey) $((Get-KeyFiles) - $keys)" 'True 0'
    Run @(
      @('sign thumbprint', 'signing.ms', "$signDir FILE=sign2.exe MODE=store THUMBPRINT=$($own.Thumbprint)", 0, $text, $own.Thumbprint),
      @('sign name', 'signing.ms', "$signDir FILE=sign3.exe MODE=store `"THUMBPRINT=makestudio test OWN`"", 0, $text, $own.Thumbprint),
      @('sign unknown name', 'signing.ms', "$signDir FILE=sign4.exe MODE=store THUMBPRINT=makestudio-nobody", 1, $message, 'Windows has no certificate "makestudio-nobody"*'),
      @('sign both', 'signing.ms', "$signDir FILE=sign4.exe MODE=both", 1, $message, 'Use either*'),
      @('sign no file', 'signing.ms', "$signDir FILE=nothing.exe MODE=pfx", 1, $message, 'The file does not exist*')
    )
    $second = New-SelfSignedCertificate @options -Type CodeSigningCert -Subject 'CN=MakeStudio Test Second'
    $certificates += $second
    Run @(, @('sign several', 'signing.ms', "$signDir FILE=sign4.exe MODE=store `"THUMBPRINT=MakeStudio Test`"", 1, $message, 'Several certificates*Own*Second*'))

    foreach ($c in $certificates) { Remove-Item "Cert:\CurrentUser\My\$($c.Thumbprint)" -DeleteKey }
    # Windows copies the certificates of a chain there
    Get-ChildItem Cert:\CurrentUser\CA | Where-Object Subject -Like 'CN=MakeStudio Test*' | Remove-Item
    $certificates = @()
    $keys = Get-KeyFiles
    Run @(, @('sign with file', 'signing.ms', "$signDir FILE=sign5.exe MODE=pfx", 0, $text, $own.Thumbprint))
    Run @(, @('sign wrong password', 'signing.ms', "$signDir FILE=sign4.exe MODE=`"wrong password`"", 1, $message, 'The certificate file cannot be opened*'))
    Check 'signed files' "$(1, 2, 3, 5 | ForEach-Object { (Get-Thumbprint "sign$_.exe") -eq $own.Thumbprint })" 'True True True True'
    $bytes = [IO.File]::ReadAllBytes("$work\sign5.exe")
    Check 'certificates between' "$([Text.Encoding]::ASCII.GetString($bytes).Contains('MakeStudio Test Root'))" 'True'
    if ($Online) {
      Run @(, @('sign with timestamp', 'signing.ms', "$signDir FILE=sign6.exe MODE=timestamp", 0, $text, $own.Thumbprint))
      Check 'timestamp' "$([bool](Get-AuthenticodeSignature "$work\sign6.exe").TimeStamperCertificate)" 'True'
    }
    Check 'nothing left in Windows' "$((Get-StoreState) -eq $before) $((Get-KeyFiles) - $keys)" 'True 0'

    $windows = (Get-AuthenticodeSignature $signed).SignerCertificate
    Copy-Item "$work\gh\gh.exe" "$work\plain.exe"
    Run @(
      @('verify', 'signing\verify.ms', "FILE=$signed", 0, { "$($r.results.NAME) $($r.results.THUMBPRINT) $($r.results.TIMESTAMP)" }, "Microsoft Windows $($windows.Thumbprint) True"),
      @('verify name', 'signing\verify.ms', "FILE=$signed `"SIGNER=microsoft windows`"", 0, { $r.results.NAME }, 'Microsoft Windows'),
      @('verify part of name', 'signing\verify.ms', "FILE=$signed SIGNER=Microsoft", 1, $message, '*expected was "Microsoft"'),
      @('verify untrusted', 'signing\verify.ms', "`"FILE=$work\sign5.exe`"", 1, $message, 'The signature is not valid*'),
      @('verify not signed', 'signing\verify.ms', "`"FILE=$work\plain.exe`"", 1, $message, 'The file is not signed*')
    )
  }

}
finally {
  $env:PATH = $path
  $env:GH_TOKEN = $token
  foreach ($name in $secrets.Keys) { Remove-Item "Env:$name" }
  if ($server) { Get-CimInstance Win32_Process -Filter "ParentProcessId=$($server.Id)" | ForEach-Object { Stop-Process -Id $_.ProcessId -Force }; if (-not $server.HasExited) { $server.Kill() } }
  foreach ($c in $certificates) { Remove-Item "Cert:\CurrentUser\My\$($c.Thumbprint)" -DeleteKey }
  Get-ChildItem Cert:\CurrentUser\CA | Where-Object Subject -Like 'CN=MakeStudio Test*' | Remove-Item
  Remove-Item $work -Recurse -Force
}
"$failed failed"
exit [int]($failed -gt 0)
