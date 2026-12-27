makestudio 5

description "Reads the answer of a web address as text, for example JSON"
input URL
  description: "Address, http:// or https://"
input HEADERS = ""
  description: "Additional headers, one per line: Name: value"
  type: lines
input TOKEN_HEADER = "Authorization"
  description: "Header for the token, for example X-API-Key"
input TIMEOUT = 60
  description: "Seconds without an answer until it is an error"
input ALLOW_ERRORS = false
  description: "An answer like 404 is not an error, STATUS contains the number"
secret TOKEN
  user: ACCOUNT
  description: "Token, or password together with a user name. Only used if a name is given here"
  optional: true
result BODY
  description: "Text of the answer"
result STATUS
  description: "Number of the answer, for example 200"

powershell-file "_request.ps1"
  inputs: [
    "METHOD" -> "GET"
    "URL" -> "%URL%"
    "HEADERS" -> "%HEADERS%"
    "TOKEN" -> "%TOKEN%"
    "ACCOUNT" -> "%ACCOUNT%"
    "TOKEN_HEADER" -> "%TOKEN_HEADER%"
    "TIMEOUT" -> "%TIMEOUT%"
    "ALLOW_ERRORS" -> "%ALLOW_ERRORS%"
  ]
  results: ["BODY" -> "BODY" "STATUS" -> "STATUS"]
