makestudio 5

secret TOKEN
  user: ACCOUNT
  optional: true
result TEXT

if TOKEN = ""
  set TEXT = "none"
else
  set TEXT = "%ACCOUNT%"
end
