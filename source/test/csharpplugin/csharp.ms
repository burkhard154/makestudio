makestudio 5

result LENGTH
result OUTPUT
result REASON

set WHO = "world"
csharp.count
  Text: "hello %WHO%"
  result: LENGTH
batch "echo length %LENGTH%"
  result: OUTPUT
csharp.count
  Text: " a"
try
  csharp.count
    Text: ""
except
  set REASON = "%ErrorMessage%"
end
