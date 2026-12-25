makestudio 5

# EXPECT exit=0 trace=one;two 2;three;two 2;
# the lines of a variable, changing the variable in the loop has no effect
set TRACE = ""
set LIST = """
  one

    two 2
  three
  """
for each A in LIST
  set TRACE += "%A%;"
  set LIST = "changed"
end
set LIST = ""
for each A in LIST
  set TRACE += "never;"
end
if A = "three"
  set TRACE += "two 2;"
end
