makestudio 5

input MODE = "raise"
result DONE

if MODE = "raise"
  # the line number in the file is not the number of the command
  raise "Größe falsch"
    code: 7
end
if MODE = "include"
  include "_broken.ms"
end
if MODE = "handled"
  try
    raise "x"
  except
    set DONE = "yes"
  end
end
