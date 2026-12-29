makestudio 5

description "Copies a text"
input TEXT
  description: "Text to copy"
input COUNT = 1
  type: number
  description: "How often"
secret KEY from "makestudio-test"
  description: "Password"
result COPY
  description: "The copy"
result COPIES
  description: "Number of copies"

set COPY = "%TEXT%"
