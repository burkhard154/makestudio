makestudio 5

result D
result C
result DERROR
result CERROR
result DCAPTION
result CCAPTION

set B = "b"
dfull.Count
  TestEntry: "a %B%"
  result: D
cfull.Count
  TestEntry: "a %B%"
  result: C
dsmall.Count
csmall.Count
try
  dfull.Count
    TestEntry: ""
except
  set DERROR = "%ErrorMessage%"
end
try
  cfull.Count
    TestEntry: ""
except
  set CERROR = "%ErrorMessage%"
end
try
  dsmall.Count
    caption: "My caption"
    result: X
except
  set DCAPTION = "%ErrorMessage%"
end
try
  csmall.Count
    caption: "My caption"
    result: X
except
  set CCAPTION = "%ErrorMessage%"
end
