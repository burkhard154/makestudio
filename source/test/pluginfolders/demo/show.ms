makestudio 5

# Shows everything a command gets
description "Shows its values"
input FILE
  type: file
input COUNT = 3
input DO_IT = false
input MODE = "fast"
  values: ["fast" "slow"]
input TARGET = "%MODE%\out"
  type: folder
secret PASSWORD from "makestudio-test"
  user: ACCOUNT
result TEXT
  description: "All values"
result NUMBER

if FILE contains "fail"
  raise "from show"
    code: 7
end
set TEXT = "%FILE%|%COUNT%|%DO_IT%|%MODE%|%TARGET%|%OUTER%|%ACCOUNT%"
set NUMBER = 42
