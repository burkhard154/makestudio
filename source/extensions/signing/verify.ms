makestudio 5

description "Checks the signature of a file. A missing or invalid one is an error"
input FILE
  description: "Signed file"
  type: file
input SIGNER = ""
  description: "Expected certificate: its complete name or its thumbprint. Empty: every trusted one"
result NAME
  description: "Name of the certificate"
result THUMBPRINT
  description: "Thumbprint of the certificate"
result TIMESTAMP
  description: "True if the signature has a timestamp"

powershell-file "verify.ps1"
  inputs: [
    "FILE" -> "%FILE%"
    "SIGNER" -> "%SIGNER%"
  ]
  results: [
    "NAME" -> "NAME"
    "THUMBPRINT" -> "THUMBPRINT"
    "TIMESTAMP" -> "TIMESTAMP"
  ]
