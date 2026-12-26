makestudio 5

input MODE = ""
result TEXT
secret PW from "makestudio-test-lines"

set TEXT = ""
if MODE = ""
  set TEXT = "%PW%"
end
if MODE = "batch"
  batch """
    @echo off
    rem lines %PW%
    findstr /c:"rem lines" "%~f0"
    echo abc
    """
end
