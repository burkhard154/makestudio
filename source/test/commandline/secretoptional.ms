makestudio 5

secret A from "makestudio-test-missing"
  user: A_USER
  optional: true
secret B
  optional: true
secret C from "makestudio-test"
  optional: true
result TEXT

set TEXT = "no"
if C <> ""
  set TEXT = "yes"
end
set TEXT += "<%A%><%A_USER%><%B%>"
