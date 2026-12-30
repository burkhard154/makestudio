# Signs MS_FILE with signtool. The password is never part of a command line

function Find-SignTool {
  $kits = Join-Path ${env:ProgramFiles(x86)} 'Windows Kits\10\bin'
  $found = @(Get-ChildItem $kits -Directory -ErrorAction SilentlyContinue |
    Where-Object { $_.Name -match '^\d+(\.\d+)+$' } |
    Sort-Object { [version]$_.Name } -Descending |
    ForEach-Object { Join-Path $_.FullName 'x64\signtool.exe' } |
    Where-Object { Test-Path -LiteralPath $_ })
  if ($found) { return $found[0] }
  $command = Get-Command signtool.exe -CommandType Application -ErrorAction SilentlyContinue |
    Select-Object -First 1
  if ($command) { return $command.Source }
  throw 'signtool.exe was not found. It is part of the Windows SDK, component "Windows SDK Signing Tools"'
}

# Windows PowerShell does not protect quotes in arguments
function Protect-Argument([string]$text) {
  $text = $text -replace '(\\*)"', '$1$1\"'
  if ($text -match '\s') { $text = $text -replace '(\\+)$', '$1$1' }
  $text
}

function Get-StoreCertificate([string]$name) {
  $thumbprint = ($name -replace '[^0-9A-Fa-f]', '').ToUpper()
  if ($name -notmatch '^[\s0-9A-Fa-f:]+$' -or $thumbprint.Length -ne 40) { $thumbprint = '' }

  $all = @('CurrentUser', 'LocalMachine' | ForEach-Object {
      Get-ChildItem "Cert:\$_\My" -CodeSigningCert -ErrorAction SilentlyContinue
    } | Where-Object { $_.HasPrivateKey })
  if ($thumbprint) { $all = @($all | Where-Object { $_.Thumbprint -eq $thumbprint }) }
  elseif ($name) {
    $all = @($all | Where-Object {
        $_.Subject.IndexOf($name, [StringComparison]::OrdinalIgnoreCase) -ge 0 })
  }
  $valid = @($all | Where-Object { $_.NotAfter -gt (Get-Date) -and $_.NotBefore -le (Get-Date) })

  $wanted = if ($name) { " `"$name`"" }
  if (-not $all) {
    throw "Windows has no certificate$wanted for code signing. If it is on a token or in a cloud, connect it first"
  }
  if (-not $valid) { throw "The certificate$wanted is expired or not valid yet" }
  # several versions of the same certificate are normal, different ones are not
  if (@($valid | Group-Object Subject).Count -gt 1) {
    $list = ($valid | Sort-Object Subject | ForEach-Object { "$($_.Subject) ($($_.Thumbprint))" }) -join '; '
    throw "Several certificates are possible, name one of them: $list"
  }
  $valid | Sort-Object NotAfter -Descending | Select-Object -First 1
}

function Read-Pfx([string]$keys) {
  $all = New-Object Security.Cryptography.X509Certificates.X509Certificate2Collection
  try { $all.Import($env:MS_PFX, $env:MS_PASSWORD, $keys) }
  catch {
    $reason = $_.Exception
    while ($reason.InnerException) { $reason = $reason.InnerException }
    throw "The certificate file cannot be opened: $($reason.Message.Trim())"
  }
  $all
}

$file = $env:MS_FILE
if (-not (Test-Path -LiteralPath $file -PathType Leaf)) { throw "The file does not exist: $file" }
if ($env:MS_CERTIFICATE -and $env:MS_PFX) { throw 'Use either "certificate" or "pfx", not both' }
$signTool = Find-SignTool

$added = @()
$loaded = @()
try {
  if ($env:MS_PFX) {
    if (-not (Test-Path -LiteralPath $env:MS_PFX -PathType Leaf)) {
      throw "The certificate file does not exist: $env:MS_PFX"
    }
    # signtool would need the password in its command line, where other programs
    # can see it. So the certificate is in the store of the user for a moment
    $certificate = Read-Pfx 'EphemeralKeySet' | Where-Object { $_.HasPrivateKey } |
      Select-Object -First 1
    if (-not $certificate) { throw 'The certificate file does not contain a private key' }
    # If the user has it already, it stays untouched
    $installed = Get-ChildItem Cert:\CurrentUser\My |
      Where-Object { $_.Thumbprint -eq $certificate.Thumbprint -and $_.HasPrivateKey }
    if ($installed) { $certificate = $installed }
    else {
      $loaded = @(Read-Pfx 'UserKeySet')
      $certificate = $loaded | Where-Object { $_.Thumbprint -eq $certificate.Thumbprint }
    }
    foreach ($item in $loaded) {
      # the certificates between the own one and the root are part of the signature
      if ($item -eq $certificate) { $name = 'My' }
      elseif ($item.Subject -ne $item.Issuer) { $name = 'CA' }
      else { continue }
      $store = New-Object Security.Cryptography.X509Certificates.X509Store $name, 'CurrentUser'
      $store.Open('ReadWrite')
      if (-not $store.Certificates.Find('FindByThumbprint', $item.Thumbprint, $false).Count) {
        $store.Add($item)
        $added += [pscustomobject]@{ Store = $store; Certificate = $item }
      }
    }
    $isMachine = $false
  }
  else {
    $certificate = Get-StoreCertificate $env:MS_CERTIFICATE
    $isMachine = $certificate.PSParentPath -like '*LocalMachine*'
  }
  $thumbprint = $certificate.Thumbprint # is empty after the end of the block
  Write-Output "Certificate: $($certificate.Subject), $thumbprint"

  $arguments = @('sign', '/fd', 'SHA256', '/s', 'My', '/sha1', $thumbprint)
  if ($isMachine) { $arguments += '/sm' }
  if ($env:MS_DESCRIPTION) { $arguments += '/d', (Protect-Argument $env:MS_DESCRIPTION) }
  & $signTool $arguments $file
  if ($LASTEXITCODE) { throw "signtool could not sign the file (exit code $LASTEXITCODE)" }
}
finally {
  foreach ($item in $added) { $item.Store.Remove($item.Certificate) }
  # also deletes the private key
  foreach ($item in $loaded) { $item.Reset() }
}

# Its own step, because the servers are sometimes busy. Signing itself is not
# repeated: a wrong PIN could lock a token
if ($env:MS_TIMESTAMP_URL) {
  for ($try = 1; $true; $try++) {
    & $signTool timestamp /tr $env:MS_TIMESTAMP_URL /td SHA256 $file
    if (-not $LASTEXITCODE) { break }
    if ($try -ge 3) {
      throw "The file is signed, but without a timestamp: no valid answer from $env:MS_TIMESTAMP_URL"
    }
    Start-Sleep -Seconds (5 * $try)
  }
}

@{ THUMBPRINT = $thumbprint } | ConvertTo-Json | Set-Content $env:MS_RESULTS
