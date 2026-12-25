makestudio 5

input MODE = ""
result TEXT
result TOTAL

set CALLER = "caller"
set NAME = "outer"
set TEXT = ""
set TOTAL = 0

if MODE = ""
  run "_called.ms"
    inputs: ["NAME" -> "<%CALLER%>" "path" -> "sub\a.txt"]
    results: ["RESULT" -> "TEXT" "COUNT" -> "TOTAL" "SEEN" -> "NEW"]
  set TEXT += "|%CALLER%|%NAME%|%LOCAL%|%NUMBER%|%COUNT%|%NEW%"
end
if MODE = "missing"
  run "_called.ms"
end
if MODE = "unknown"
  run "_called.ms"
    inputs: ["NAME" -> "a" "NAM" -> "b"]
end
if MODE = "twice"
  run "_called.ms"
    inputs: ["NAME" -> "a" "name" -> "b"]
end
if MODE = "value"
  run "_called.ms"
    inputs: ["NAME" -> "a" "NUMBER" -> "b"]
end
if MODE = "result"
  run "_called.ms"
    inputs: ["NAME" -> "a"]
    results: ["LOCAL" -> "TEXT"]
end
if MODE = "file"
  run "nothing.ms"
end
if MODE = "error"
  run "_called.ms"
    inputs: ["NAME" -> "a" "BAD" -> "2"]
end
if MODE = "default"
  run "_calledbad.ms"
end
if MODE = "handled"
  try
    raise "first"
  except
    try
      run "_called.ms"
        inputs: ["NAME" -> "a" "BAD" -> "2"]
        results: ["RESULT" -> "TEXT"]
    except
      set TEXT = "%ErrorMessage%|%ErrorLine%|%CALLER%|%NAME%|%LOCAL%"
    end
    run "_called.ms"
      inputs: ["NAME" -> "a"]
      results: ["SEEN" -> "SEEN"]
    set TEXT += "|%ErrorMessage%|%SEEN%"
  end
end
if MODE = "system"
  set EXPECTED = "%TempdataFolder%|%WindowsFolder%|%PersonalFolder%|"
  run "_system.ms"
    results: ["SEEN" -> "SEEN"]
  set TEXT = "%EXPECTED%%SEEN%|%WindowsFolder%"
end
if MODE = "old"
  run "plain.jmk"
end
if MODE = "self"
  run "run.ms"
    inputs: ["MODE" -> "self"]
end
