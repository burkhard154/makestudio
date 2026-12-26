makestudio 5

# The password is stored by run.ps1
input MODE = ""
result TEXT
secret PW from "makestudio-test"
  user: ACCOUNT

set TEXT = "%ACCOUNT%"
if MODE = ""
  # the last line prints the batch file itself
  batch """
    @echo off
    >"%SECRETTEST%\password.txt" echo %PW%
    echo %PW% %ACCOUNT%
    findstr /c:"\password.txt" "%~f0"
    """
end
if MODE = "echo"
  batch """
    rem %PW%
    """
end
if MODE = "derived"
  set OTHER = "<%PW%>"
  batch """
    @echo off
    echo "%OTHER%">"%SECRETTEST%\derived.txt"
    findstr /c:"\derived.txt" "%~f0"
    """
end
if MODE = "once"
  batch "echo %PW%"
  batch """
    @echo off
    if defined PW (echo yes) else echo no
    """
    result: TEXT
end
if MODE = "error"
  raise "bad %PW%"
end
if MODE = "handled"
  try
    raise "bad %PW%"
  except
    set TEXT = "%ErrorMessage%"
  end
end
if MODE = "result"
  set TEXT = "x%PW%"
end
if MODE = "output"
  batch "echo %PW%"
    result: OUTPUT
end
if MODE = "run"
  set PW2 = "caller"
  run "_secret.ms"
    results: ["TEXT" -> "TEXT"]
  if PW2 = "caller"
    batch "echo kept"
  end
end
if MODE = "run missing"
  run "secretmissing.ms"
end
