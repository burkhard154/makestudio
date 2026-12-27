# One request with the values of get.ms, post.ms or download.ms
Add-Type -AssemblyName System.Net.Http
[Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor
  [Net.SecurityProtocolType]::Tls12

$timeout = 1000 * [int]$env:MS_TIMEOUT
if ($timeout -le 0) { throw 'The timeout must be greater than 0' }

$address = $null
if (-not [Uri]::TryCreate(([string]$env:MS_URL).Trim(), 'Absolute', [ref]$address) -or
  $address.Scheme -notin 'http', 'https') {
  throw "This is not an address with http:// or https://: $env:MS_URL"
}

$headers = @(foreach ($line in ($env:MS_HEADERS -split '\r?\n')) {
    if (-not $line.Trim()) { continue }
    $name, $value = $line -split ':', 2
    if ($null -eq $value -or -not $name.Trim()) { throw "A header needs the form Name: value" }
    , @($name.Trim(), $value.Trim())
  })
if ($env:MS_TOKEN) {
  $value = $env:MS_TOKEN
  if ($env:MS_TOKEN_HEADER -eq 'Authorization') {
    if ($env:MS_ACCOUNT) {
      $bytes = [Text.Encoding]::UTF8.GetBytes("$($env:MS_ACCOUNT):$value")
      $value = 'Basic ' + [Convert]::ToBase64String($bytes)
    }
    else { $value = "Bearer $value" }
  }
  $headers += , @($env:MS_TOKEN_HEADER, $value)
}

if ($env:MS_BODY -and $env:MS_FILE) { throw 'Use either "body" or "file", not both' }
if ($env:MS_FILE -and -not (Test-Path -LiteralPath $env:MS_FILE -PathType Leaf)) {
  throw "The file does not exist: $env:MS_FILE"
}
if ($env:MS_TARGET) {
  $folder = Split-Path $env:MS_TARGET
  if (-not (Test-Path -LiteralPath $folder -PathType Container)) {
    throw "The folder does not exist: $folder"
  }
}

function Get-Reason($exception) {
  while ($exception.InnerException) { $exception = $exception.InnerException }
  $exception.Message
}

# .NET waits without an end if a server stops in the middle of an answer
function Wait-Task($task, [string]$text) {
  try { $isDone = $task.Wait($timeout) }
  catch { throw "$text`: $(Get-Reason $_.Exception)" }
  if (-not $isDone) { throw "$text`: no answer for $env:MS_TIMEOUT seconds" }
  $task.Result
}

function New-Request($method, $address, [bool]$hasContent, [bool]$isTrusted) {
  $request = New-Object Net.Http.HttpRequestMessage $method, $address
  $null = $request.Headers.TryAddWithoutValidation('User-Agent', 'MakeStudio')
  if ($hasContent) {
    if ($env:MS_FILE) {
      $request.Content = New-Object Net.Http.StreamContent ([IO.File]::OpenRead($env:MS_FILE))
    }
    else {
      $request.Content = New-Object Net.Http.ByteArrayContent (, [Text.Encoding]::UTF8.GetBytes($env:MS_BODY))
    }
    $null = $request.Content.Headers.TryAddWithoutValidation('Content-Type', $env:MS_CONTENT_TYPE)
  }
  if ($isTrusted) {
    foreach ($header in $headers) {
      $null = $request.Headers.Remove($header[0])
      if ($request.Headers.TryAddWithoutValidation($header[0], $header[1])) { continue }
      if (-not $request.Content) { continue } # it describes a content
      $null = $request.Content.Headers.Remove($header[0])
      $null = $request.Content.Headers.TryAddWithoutValidation($header[0], $header[1])
    }
  }
  $request
}

$handler = New-Object Net.Http.HttpClientHandler
$handler.AllowAutoRedirect = $false
$handler.AutomaticDecompression = 'GZip, Deflate'
$client = New-Object Net.Http.HttpClient $handler
$client.Timeout = [Threading.Timeout]::InfiniteTimeSpan

$first = $address
$method = $env:MS_METHOD.ToUpper()
$hasContent = $env:MS_BODY -or $env:MS_FILE
$request = $response = $stream = $output = $null
$part = ''
try {
  for ($step = 0; $true; $step++) {
    # headers and the token are only for the server which the user named
    $isTrusted = $address.Scheme -eq $first.Scheme -and $address.Authority -eq $first.Authority
    $request = New-Request $method $address $hasContent $isTrusted
    $response = Wait-Task ($client.SendAsync($request, 'ResponseHeadersRead')) "$method $($address.GetLeftPart('Path'))"
    $status = [int]$response.StatusCode
    if ($status -notin 301, 302, 303, 307, 308 -or -not $response.Headers.Location) { break }
    if ($step -ge 10) { throw 'The server redirects in a circle' }
    $next = New-Object Uri $address, $response.Headers.Location
    if ($next.Scheme -notin 'http', 'https' -or
      ($address.Scheme -eq 'https' -and $next.Scheme -eq 'http')) {
      throw "The server redirects to an address which is not safe: $($next.GetLeftPart('Path'))"
    }
    if ($status -eq 303 -or ($status -in 301, 302 -and $method -eq 'POST')) {
      $method = 'GET'
      $hasContent = $false
    }
    $request.Dispose()
    $response.Dispose()
    $address = $next
  }
  Write-Output "$method $($address.GetLeftPart('Path')): $status"

  $isError = $status -ge 400 -or $status -lt 200 -or $status -in 300..399
  $isFile = $env:MS_TARGET -and -not $isError
  $stream = Wait-Task $response.Content.ReadAsStreamAsync() 'Answer'
  if ($isFile) {
    $part = "$env:MS_TARGET.$PID.part"
    $output = [IO.File]::Create($part)
  }
  else { $output = New-Object IO.MemoryStream }
  $buffer = New-Object byte[] 262144
  while ($count = Wait-Task $stream.ReadAsync($buffer, 0, $buffer.Length) 'Answer') {
    $output.Write($buffer, 0, $count)
  }
  # .NET does not notice every connection which ends too early
  $expected = $response.Content.Headers.ContentLength
  if ($null -ne $expected -and $output.Length -ne $expected) {
    throw "The answer is not complete: $($output.Length) of $expected bytes"
  }

  if ($isFile) {
    $size = $output.Length
    $output.Close()
    $checksum = (Get-FileHash -LiteralPath $part -Algorithm SHA256).Hash.ToLower()
    $wanted = ([string]$env:MS_SHA256).Trim()
    if ($wanted -and $wanted -ne $checksum) {
      throw "The checksum is $checksum, expected was $wanted. The file was not saved"
    }
    Move-Item -LiteralPath $part $env:MS_TARGET -Force
    $part = ''
    $results = @{ CHECKSUM = $checksum; SIZE = $size }
  }
  else {
    $encoding = New-Object Text.UTF8Encoding $false
    $type = $response.Content.Headers.ContentType
    if ($type -and $type.CharSet) {
      try { $encoding = [Text.Encoding]::GetEncoding($type.CharSet.Trim('"', "'")) } catch { }
    }
    $output.Position = 0
    $text = (New-Object IO.StreamReader $output, $encoding, $true).ReadToEnd()
    if ($isError -and $env:MS_ALLOW_ERRORS -ne 'True') {
      $detail = ($text -replace '\s+', ' ').Trim()
      if ($detail.Length -gt 300) { $detail = $detail.Substring(0, 300) + '...' }
      throw "The server answered $status $($response.ReasonPhrase): $detail".TrimEnd(' :')
    }
    $results = @{ BODY = $text; STATUS = $status }
  }
}
finally {
  foreach ($item in $output, $stream, $response, $request, $client) { if ($item) { $item.Dispose() } }
  if ($part) { Remove-Item -LiteralPath $part -ErrorAction SilentlyContinue }
}
$results | ConvertTo-Json | Set-Content $env:MS_RESULTS -Encoding UTF8
