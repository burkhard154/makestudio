makestudio 5

result VALUE

powershell """
  '{ "VALUE": 10.5 }' | Set-Content $env:MS_RESULTS
  """
  results: ["VALUE" -> "VALUE"]
