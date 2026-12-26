makestudio 5

# Commands "program", "python" and "powershell", see run.ps1
input MODE = "values"
input WORK = ""
  type: folder
secret PW from "makestudio-test-external"
result TEXT

set QUOTE = "a"" + 'b' ä€漢 %NOTHING%"
if MODE = "values"
  python """
    import os, json
    values = {
      "TEXT": os.environ["MS_VALUE"] + "|" + os.environ["MS_EMPTY"] + "|" + "%MODE%",
      "whole": 5, "BIG": 5000000000, "FLOAT": 1.50, "YES": True, "NONE": None,
      "LIST": ["ä", "b c"], "NUMBERS": [1, 2],
      "OBJECT": {"name": "ü", "size": 2}}

    with open(os.environ["MS_RESULTS"], "w") as f:
      json.dump(values, f)
    """
    inputs: ["VALUE" -> "%QUOTE%" "EMPTY" -> ""]
    results: [
      "TEXT" -> "A"
      "WHOLE" -> "B"
      "BIG" -> "C"
      "FLOAT" -> "D"
      "YES" -> "E"
      "NONE" -> "F"
      "LIST" -> "G"
      "NUMBERS" -> "H"
      "OBJECT" -> "I"
    ]
  set TEXT = "%A%|%B%|%C%|%D%|%E%|%F%|%G%|%H%|%I%"
end

if MODE = "output"
  python """
    import sys, os
    print("ä€漢")
    print("warning", file=sys.stderr)
    print("progress 1\rprogress 2")
    print(os.getcwd())
    print()
    """
    result: TEXT
end

if MODE = "python error"
  python """
    def f():
      raise ValueError("böse")

    f()
    """
end

if MODE = "exit code"
  try
    python """
      import sys
      print("first", file=sys.stderr)
      print("last", file=sys.stderr)
      print("", file=sys.stderr)
      sys.exit(7)
      """
      result: MODE
  except
    set TEXT = "%ErrorCode%|%ErrorMessage%|%MODE%"
  end
end

if MODE = "exit only"
  powershell "exit 4"
end

if MODE = "no result"
  python """
    import os
    open(os.environ["MS_RESULTS"], "w").write('{"A": 1}')
    """
    results: ["A" -> "TEXT" "B" -> "X"]
end

if MODE = "no file"
  python "pass"
    results: ["A" -> "TEXT"]
end

if MODE = "no json"
  python """
    import os
    open(os.environ["MS_RESULTS"], "w").write("A=1")
    """
    results: ["A" -> "TEXT"]
end

if MODE = "too old"
  python "pass"
    version: "3.999"
end

if MODE = "version"
  python "import sys; print(sys.version_info >= (3, 8))"
    version: "3.8"
    result: TEXT
end

if MODE = "bad version"
  python "pass"
    version: "3.x"
end

if MODE = "python file"
  python-file "sub\file.py"
    inputs: ["A" -> "1"]
    result: TEXT
end

if MODE = "missing file"
  python-file "sub\nothing.py"
end

if MODE = "long"
  python """
    import os, json
    json.dump({"X": "ä" * 1000000}, open(os.environ["MS_RESULTS"], "w"))
    """
    results: ["X" -> "X"]
  python "import os; print(len(os.environ['MS_X']))"
    inputs: ["X" -> "%X%"]
    result: TEXT
end

if MODE = "lines"
  python """
    for i in range(20000):
      print(i)
    """
    result: X
  python "import os; print(len(os.environ['MS_X'].split()))"
    inputs: ["X" -> "%X%"]
    result: TEXT
end

if MODE = "password"
  python """
    import os
    p = os.environ["MS_PASSWORD"]
    print("in", p, "out")
    print("check", len(p), "PW" in os.environ)
    """
    inputs: ["PASSWORD" -> "%PW%"]
end

if MODE = "powershell"
  powershell """
    # Get-FileHash is a module of 5.1, which PowerShell 7 hides
    $hash = (Get-FileHash $PSHOME\powershell.exe).Algorithm
    "$($PSVersionTable.PSVersion.Major) $([IntPtr]::Size) $hash ä€漢 $env:MS_A"
    Write-Warning "x"
    @{ TEXT = "ü €"; LIST = @("a", "b") } | ConvertTo-Json | Set-Content $env:MS_RESULTS
    """
    inputs: ["A" -> "%QUOTE%"]
    results: ["TEXT" -> "A" "LIST" -> "B"]
    result: C
  powershell "@{ A = 'ü' } | ConvertTo-Json | Out-File $env:MS_RESULTS"
    results: ["A" -> "D"]
  set TEXT = "%A%|%B%|%C%|%D%"
end

if MODE = "powershell 7"
  powershell "$PSVersionTable.PSVersion.Major; Write-Warning 'gelb'"
    version: 7
    result: TEXT
end

if MODE = "powershell version"
  powershell "1"
    version: 6
end

if MODE = "cmdlet"
  powershell """
    "before"
    Get-Item C:\nothing\here
    "after"
    """
end

if MODE = "throw"
  powershell """
    function f { throw "bad ü" }
    f
    """
end

if MODE = "syntax"
  powershell """
    "never"
    if (
    """
end

if MODE = "native"
  powershell """
    cmd /c exit 5
    "after"
    """
end

if MODE = "native ok"
  powershell """
    cmd /c "echo note 1>&2 & exit 5"
    "after $LASTEXITCODE"
    exit 0
    """
    result: TEXT
end

if MODE = "powershell file"
  powershell-file "sub\file.ps1"
    results: ["TEXT" -> "TEXT"]
end

if MODE = "powershell file error"
  powershell-file "sub\error.ps1"
end

if MODE = "program"
  python "import sys; print(sys.executable)"
    result: PYTHON
  program "%PYTHON%"
    arguments: [
      "sub\args.py"
      "a b"
      ""
      "c\"
      "d e\"
      "f""g"
      "\""h"
      "%MODE%"
      "ä€"
    ]
    inputs: ["A" -> "x"]
    results: ["ARGS" -> "TEXT"]
end

if MODE = "program name"
  program "cmd"
    arguments: ["/c" "echo" "ü"]
    result: TEXT
end

if MODE = "program missing"
  program "sub\test.bat"
end

if MODE = "reserved"
  program "cmd"
    inputs: ["results" -> "x"]
end

if MODE = "twice"
  program "cmd"
    inputs: ["A" -> "x" "a" -> "x"]
end

if MODE = "background"
  python """
    import os, subprocess, sys
    p = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(40)"])
    print(p.pid)
    """
    result: TEXT
end

if MODE = "noisy background"
  python """
    import subprocess, sys
    code = "import time\nend = time.time() + 20\nwhile time.time() < end: print('x' * 1000)"
    p = subprocess.Popen([sys.executable, "-c", code])
    print(p.pid)
    """
    result: TEXT
end

if MODE = "sleep"
  python """
    import os, time
    open(os.path.join(os.environ["MS_WORK"], "sleep.txt"), "w").write(str(os.getpid()))
    time.sleep(40)
    """
    inputs: ["WORK" -> "%WORK%"]
end

if MODE = "called"
  run "sub\called.ms"
    results: ["TEXT" -> "TEXT"]
end
