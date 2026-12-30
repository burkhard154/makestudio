makestudio 5

use "demo"
use "extension"
result TEXT

demo.head "b"
  result: B
demo.number
  result: N
extension.x "c"
  result: C
set TEXT = "%B%|%C%|text"
if N > 9
  set TEXT = "%B%|%C%|number"
end
