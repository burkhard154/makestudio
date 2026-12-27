makestudio 5

use "demo"
input MODE = "without"
result TEXT

if MODE = "without"
  demo.optional
    result: TEXT
else
  demo.optional
    token: "makestudio-test-env"
    result: TEXT
end
