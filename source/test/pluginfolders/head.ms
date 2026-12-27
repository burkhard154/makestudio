makestudio 5

use "demo"
use "plugin"
result TEXT

demo.head "b"
  result: B
demo.number
  result: N
plugin.x "c"
  result: C
set TEXT = "%B%|%C%|text"
if N > 9
  set TEXT = "%B%|%C%|number"
end
