makestudio 5

result TEXT

set TEXT = ""
include "_included.ms"
set NAME = "caller"
include "_included.ms"
set NUMBER = "x"
try
  include "_included.ms"
except
  set TEXT += "%ErrorMessage%"
end
