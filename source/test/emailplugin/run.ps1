# Tests of the e-mail plugin with a mail server on this computer
#   .\run.ps1 [-Ms <path of ms.exe>]   (email_plugin.jpl must be in the same folder)
# The plugin has one setting per user, so the tests do not run if it is in use.
param([string]$Ms = "$PSScriptRoot\..\..\..\bin\ms.exe")

$Ms = (Resolve-Path $Ms).Path
$key = 'HKCU:\Software\optimeas\makestudio\plugins\email'
if (-not (Test-Path (Join-Path (Split-Path $Ms) 'email_plugin.jpl'))) { throw 'email_plugin.jpl is missing' }
if ((Test-Path $key) -or ((& $Ms /secret list) -contains 'email-plugin')) { throw 'The e-mail plugin is in use on this computer' }

$listener = [Net.Sockets.TcpListener]::new([Net.IPAddress]::Loopback, 0)
$listener.Start()
$port = $listener.LocalEndpoint.Port
# Answers one connection at a time, returns the lines it received
$server = {
  param($listener)
  while ($true) {
    $client = $listener.AcceptTcpClient()
    $reader = [IO.StreamReader]::new($client.GetStream())
    $writer = [IO.StreamWriter]::new($client.GetStream()); $writer.NewLine = "`r`n"; $writer.AutoFlush = $true
    $lines = @(); $data = $false; $login = 0
    $writer.WriteLine('220 test')
    while ($null -ne ($line = $reader.ReadLine())) {
      if ($data) { $lines += "DATA $line"; if ($line -eq '.') { $data = $false; $writer.WriteLine('250 ok') }; continue }
      if ($login) {
        $lines += 'LOGIN ' + [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String($line))
        $login--
        $writer.WriteLine($(if ($login) { '334 UGFzc3dvcmQ6' } else { '235 ok' }))
        continue
      }
      $lines += $line
      switch -regex ($line) {
        '^EHLO' { $writer.WriteLine('250-test'); $writer.WriteLine('250 AUTH LOGIN') }
        '^AUTH LOGIN$' { $login = 2; $writer.WriteLine('334 VXNlcm5hbWU6') }
        '^AUTH LOGIN .' { $login = 1; $lines += 'LOGIN ' + [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String($line.Substring(11))); $writer.WriteLine('334 UGFzc3dvcmQ6') }
        '^DATA' { $data = $true; $writer.WriteLine('354 go on') }
        '^QUIT' { $writer.WriteLine('221 bye') }
        default { $writer.WriteLine('250 ok') }
      }
    }
    $client.Close()
    , $lines
  }
}
$job = Start-ThreadJob $server -ArgumentList $listener

$script:failed = 0
function Check($name, $actual, $expected) {
  if ("$actual" -ceq "$expected") { "ok      $name" }
  else { $script:failed++; "FAILED  $name`: $actual`n          expected $expected" }
}
# Sets $out, $code and $mail
function Send {
  $script:out = (& $Ms "$PSScriptRoot\mail.ms" 2>&1) -join "`n"
  $script:code = $LASTEXITCODE
  Start-Sleep -Milliseconds 300
  $script:mail = @(Receive-Job $job | ForEach-Object { $_ })
}
function Logins { ($mail -like 'LOGIN *') -join '|' }

$password = 'mail%TEMP%-secret'
$parent = Split-Path $key
$hadParent = Test-Path $parent
try {
  $null = New-Item $key -Force
  Set-ItemProperty $key mailserver '127.0.0.1'
  Set-ItemProperty $key username 'tester'
  Set-ItemProperty $key sender 'test'
  Set-ItemProperty $key senderaddress 'test@example.com'
  Set-ItemProperty $key port $port -Type DWord
  Set-ItemProperty $key ssltype 0 -Type DWord

  Send
  Check 'not stored' "$code $($out -like '*The password of the mail server is not stored*') $($mail.Count)" '1 True 0'

  # the reason is shown, not only "Catastrophic failure"
  Set-ItemProperty $key username ''
  Set-ItemProperty $key port 1 -Type DWord
  Send
  Check 'no server' "$code $($out -match 'Socket Error')" '1 True'
  Set-ItemProperty $key username 'tester'
  Set-ItemProperty $key port $port -Type DWord

  # settings of an older version
  Set-ItemProperty $key password $password
  Send
  Check 'moved: sent' "$code $(Logins) $($mail -contains 'DATA Subject: Test 5')" "0 LOGIN tester|LOGIN $password True"
  Check 'moved: registry' ((Get-Item $key).Property -contains 'password') $false
  Check 'moved: other settings' "$((Get-ItemProperty $key).username) $((Get-ItemProperty $key).port)" "tester $port"
  Check 'moved: stored' ((& $Ms /secret list) -contains 'email-plugin') $true
  Check 'not in the output' ($out.Contains('mail%TEMP%') -or $out.Contains('-secret')) $false

  Send
  Check 'stored' "$code $(Logins)" "0 LOGIN tester|LOGIN $password"

  # an older version was used again
  Set-ItemProperty $key password 'newer'
  Send
  Check 'moved again' "$code $(Logins) $((Get-Item $key).Property -contains 'password')" '0 LOGIN tester|LOGIN newer False'

  $env:MAKESTUDIO_SECRET_EMAIL_PLUGIN = 'from-environment'
  Send
  Check 'environment' "$code $(Logins)" '0 LOGIN tester|LOGIN from-environment'
  Remove-Item Env:MAKESTUDIO_SECRET_EMAIL_PLUGIN

  # the example for errors of scheduled scripts
  $example = Join-Path $PSScriptRoot '..\..\examples\schedule\mail.ms'
  $out = (& $Ms $example 'TO=a@example.com, b@example.com' "MESSAGE=Gr$([char]246)$([char]223)e fehlt" 2>&1) -join "`n"
  $code = $LASTEXITCODE
  Start-Sleep -Milliseconds 300
  $mail = @(Receive-Job $job | ForEach-Object { $_ })
  $to = ($mail -match '^RCPT TO') -join '|'
  Check 'example' "$code $to $($mail -contains 'DATA Subject: Make Studio: test.ms failed')" '0 RCPT TO:<a@example.com>|RCPT TO:<b@example.com> True'
  Check 'accents' (($mail -join "`n") -match "Gr$([char]246)$([char]223)e fehlt") $true
  Check 'sender' (($mail -match '^DATA From:') -join '|') 'DATA From: "test" <test@example.com>'

  Set-ItemProperty $key username ''
  Send
  Check 'without user' "$code <$(Logins)> $($mail -contains 'DATA Subject: Test 5')" '0 <> True'
}
finally {
  Remove-Item Env:MAKESTUDIO_SECRET_EMAIL_PLUGIN -ErrorAction SilentlyContinue
  Remove-Item $key -Recurse -ErrorAction SilentlyContinue
  if (-not $hadParent) { Remove-Item $parent -Recurse -ErrorAction SilentlyContinue }
  $null = & $Ms /secret delete email-plugin 2>&1
  $listener.Stop()
  # the server ends with the listener
  $job | Stop-Job -PassThru | Remove-Job -Force
}
"$failed failed"
exit [int]($failed -gt 0)
