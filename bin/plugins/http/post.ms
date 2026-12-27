makestudio 5

description "Sends a text or a file to a web address"
input URL
  description: "Address, http:// or https://"
input BODY = ""
  description: "Text to send"
  type: lines
input FILE = ""
  description: "Or a file to send"
  type: file
input CONTENT_TYPE = "application/json"
  description: "Type of the text or the file"
input METHOD = "POST"
  description: "Kind of the request"
  values: ["POST" "PUT" "PATCH" "DELETE"]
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
result RESPONSE
  description: "Text of the answer"
result STATUS
  description: "Number of the answer, for example 201"

powershell-file "_request.ps1"
  inputs: [
    "METHOD" -> "%METHOD%"
    "URL" -> "%URL%"
    "BODY" -> "%BODY%"
    "FILE" -> "%FILE%"
    "CONTENT_TYPE" -> "%CONTENT_TYPE%"
    "HEADERS" -> "%HEADERS%"
    "TOKEN" -> "%TOKEN%"
    "ACCOUNT" -> "%ACCOUNT%"
    "TOKEN_HEADER" -> "%TOKEN_HEADER%"
    "TIMEOUT" -> "%TIMEOUT%"
    "ALLOW_ERRORS" -> "%ALLOW_ERRORS%"
  ]
  results: ["BODY" -> "RESPONSE" "STATUS" -> "STATUS"]
