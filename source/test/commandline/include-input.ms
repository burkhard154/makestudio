makestudio 5

input MODE

if MODE = "missing"
  include "_required.ms"
end
if MODE = "value"
  set NUMBER = "x"
  include "_included.ms"
end
if MODE = "quote"
  include "quote.ms"
end
if MODE = "encoding"
  include "_encoding.ms"
end
if MODE = "handled"
  try
    include "quote.ms"
  except
    raise "%ErrorLine% %ErrorFile% %ErrorMessage%"
  end
end
if MODE = "position"
  include "position.ms"
end
