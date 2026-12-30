# Checks the signature of MS_FILE. Needs no Windows SDK

$file = $env:MS_FILE
if (-not (Test-Path -LiteralPath $file -PathType Leaf)) { throw "The file does not exist: $file" }

$signature = Get-AuthenticodeSignature -LiteralPath $file
if ($signature.Status -eq 'NotSigned') { throw "The file is not signed: $file" }
if ($signature.Status -ne 'Valid') {
  throw "The signature is not valid ($($signature.Status)): $($signature.StatusMessage)"
}

$certificate = $signature.SignerCertificate
$name = $certificate.GetNameInfo('SimpleName', $false)
$expected = ([string]$env:MS_SIGNER).Trim()
if ($expected -and $expected -ne $name -and
  ($expected -replace '[\s:]', '') -ne $certificate.Thumbprint) {
  throw "The file is signed by `"$name`" ($($certificate.Thumbprint)), expected was `"$expected`""
}
Write-Output "Signed by $name, $($certificate.Thumbprint)"

@{
  NAME       = $name
  THUMBPRINT = $certificate.Thumbprint
  TIMESTAMP  = [bool]$signature.TimeStamperCertificate
} | ConvertTo-Json | Set-Content $env:MS_RESULTS -Encoding UTF8
