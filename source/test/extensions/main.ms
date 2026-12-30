makestudio 5

description "Uses the commands of extensions"
use "demo"
input MODE = "all"
result TEXT

set TEXT = ""
set OUTER = "hidden"
set NAME = "a b"
if MODE = "all"
  demo.show "sub\%NAME%.txt"
    count: 5
    do-it: true
    mode: "SLOW"
    results: [
      "NUMBER" -> "N"
      "TEXT" -> "T"
    ]
  set TEXT = "%T%|%N%|%OUTER%|%NUMBER%"
end
if MODE = "defaults"
  demo.show "x.txt"
    result: TEXT
end
if MODE = "password"
  demo.show "x.txt"
    password: "makestudio-test-env"
    result: TEXT
end
if MODE = "json"
  demo.table
    result: ROWS
  for each ROW in ROWS
    set TEXT += "%ROW.name%=%ROW.max%;"
  end
end
if MODE = "installed"
  tool.hello
    result: TEXT
end
if MODE = "parameter"
  tool.hello "you"
    full-name: "%NAME%"
    result: TEXT
end
if MODE = "error"
  demo.show "fail.txt"
end
if MODE = "handled"
  try
    demo.show "fail.txt"
  except
    set TEXT = "%ErrorMessage%|%ErrorCode%"
  end
end
if MODE = "value"
  demo.show "x.txt"
    count: "%NAME%"
end
