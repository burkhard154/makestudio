makestudio 5

result LENGTH
result OUTPUT
result REASON

set WHO = "world"
cpp.count
  Text: "hello %WHO%"
  result: LENGTH
batch "echo length %LENGTH%"
  result: OUTPUT
try
  cpp.count
    Text: ""
except
  set REASON = "%ErrorMessage%"
end
