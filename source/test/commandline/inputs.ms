makestudio 5

# Called by run.ps1
input VERSION
  description: "Version number"
input CONFIG = "Release"
  values: ["Debug" "Release"]
input COUNT = 3
input SIGN = true
input SOURCE = "src\app.txt"
  type: file
input TARGET = "%CONFIG%\out"
  type: folder
result TEXT
  description: "All inputs"
result TOTAL
result SIGNED

set TEXT = "%VERSION%|%CONFIG%|%COUNT%|%SIGN%|%SOURCE%|%TARGET%"
set TOTAL = 0
for I = 1 to 3
  increment TOTAL
end
set SIGNED = false
if SIGN = true
  set SIGNED = true
end
