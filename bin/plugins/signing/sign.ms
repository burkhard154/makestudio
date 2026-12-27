makestudio 5

description "Signs a file with a certificate, for example a setup"
input FILE
  description: "File to sign"
  type: file
input CERTIFICATE = ""
  description: "Certificate of Windows: name or thumbprint. Empty: the only one for code signing"
input PFX = ""
  description: "Or a certificate file (*.pfx), its password is the one below"
  type: file
input DESCRIPTION = ""
  description: "Name of the program, Windows shows it before an installation"
input TIMESTAMP_URL = "http://timestamp.digicert.com"
  description: "Timestamp server. Empty: no timestamp, the signature ends with the certificate"
secret PASSWORD from "signing"
  description: "Password of the certificate file"
  optional: true
result THUMBPRINT
  description: "Thumbprint of the used certificate"

powershell-file "sign.ps1"
  inputs: [
    "FILE" -> "%FILE%"
    "CERTIFICATE" -> "%CERTIFICATE%"
    "PFX" -> "%PFX%"
    "DESCRIPTION" -> "%DESCRIPTION%"
    "TIMESTAMP_URL" -> "%TIMESTAMP_URL%"
    "PASSWORD" -> "%PASSWORD%"
  ]
  results: ["THUMBPRINT" -> "THUMBPRINT"]
