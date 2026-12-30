makestudio 5

input DIR
version.increase "%DIR%\test.rc"
version.increase "%DIR%\test.res"
set NUMBER = "8.9.10"
version.set "%DIR%\other.res" version: "7.%NUMBER%"
set NUMBER = "8"
try
  version.set "%DIR%\other.res" version: "7.%NUMBER%"
  raise "a wrong number was accepted"
except
  if ErrorMessage not-contains "7.8"
    raise
  end
end
