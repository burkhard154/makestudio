makestudio 5

use "..\..\..\bin\extensions\signing"
input DIR
  type: folder
input FILE
input MODE
input THUMBPRINT = ""
result TEXT

if MODE = "pfx"
  signing.sign "%DIR%\%FILE%"
    pfx: "%DIR%\test.pfx"
    description: "A ""quoted"" name"
    timestamp-url: ""
    password: "makestudio-test"
    result: TEXT
end
if MODE = "wrong password"
  signing.sign "%DIR%\%FILE%"
    pfx: "%DIR%\test.pfx"
    timestamp-url: ""
    password: "makestudio-test-user"
end
if MODE = "store"
  signing.sign "%DIR%\%FILE%"
    certificate: "%THUMBPRINT%"
    timestamp-url: ""
    result: TEXT
end
if MODE = "timestamp"
  signing.sign "%DIR%\%FILE%"
    pfx: "%DIR%\test.pfx"
    password: "makestudio-test"
    result: TEXT
end
if MODE = "both"
  signing.sign "%DIR%\%FILE%"
    certificate: "x"
    pfx: "%DIR%\test.pfx"
end
