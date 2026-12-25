makestudio 5

input MODE

if MODE = "missing"
  include "_required.ms"
end
if MODE = "value"
  set NUMBER = "x"
  include "_included.ms"
end
if MODE = "position"
  include "position.ms"
end
