makestudio 5

input NAME
input NUMBER = 1
input PATH = "own.txt"
  type: file
input TARGET = "x"
  type: file
input BAD = "1"
  type: number
result RESULT
result COUNT
result SEEN

if BAD = "2"
  raise "from called"
end
set SEEN = "%CALLER% %ErrorMessage% %SCRIPTDIR%"
set LOCAL = "local"
set CALLER = "changed"
set COUNT = 5
increment COUNT
set RESULT = "%NAME%|%NUMBER%|%PATH%|%TARGET%"
