makestudio 5

description "Saves the content of a web address in a file"
input URL
  description: "Address, http:// or https://"
input FILE
  description: "File to write. An existing one is only replaced if the download is complete"
  type: file
input SHA256 = ""
  description: "Expected checksum. A different one is an error"
input HEADERS = ""
  description: "Additional headers, one per line: Name: value"
  type: lines
input TOKEN_HEADER = "Authorization"
  description: "Header for the token, for example X-API-Key"
input TIMEOUT = 60
  description: "Seconds without an answer until it is an error"
secret TOKEN
  user: ACCOUNT
  description: "Token, or password together with a user name. Only used if a name is given here"
  optional: true
result CHECKSUM
  description: "SHA-256 of the file"
result SIZE
  description: "Bytes"

powershell-file "_request.ps1"
  inputs: [
    "METHOD" -> "GET"
    "URL" -> "%URL%"
    "TARGET" -> "%FILE%"
    "SHA256" -> "%SHA256%"
    "HEADERS" -> "%HEADERS%"
    "TOKEN" -> "%TOKEN%"
    "ACCOUNT" -> "%ACCOUNT%"
    "TOKEN_HEADER" -> "%TOKEN_HEADER%"
    "TIMEOUT" -> "%TIMEOUT%"
  ]
  results: ["CHECKSUM" -> "CHECKSUM" "SIZE" -> "SIZE"]
