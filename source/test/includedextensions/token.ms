makestudio 5

use "..\..\..\bin\extensions\http"
input URL
input MODE = "bearer"
result TEXT

if MODE = "bearer"
  http.get "%URL%"
    headers: """
      X-One: 1
      Accept: text/x: y
      """
    token: "makestudio-test"
    result: TEXT
end
if MODE = "basic"
  http.get "%URL%"
    token: "makestudio-test-user"
    result: TEXT
end
if MODE = "header"
  http.post "%URL%"
    body: "a ""quoted"" text"
    token: "makestudio-test"
    token-header: "X-API-Key"
    result: TEXT
end
if MODE = "none"
  http.get "%URL%"
    result: TEXT
end
