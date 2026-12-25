makestudio 5

input MODE = ""
result TEXT

set TEXT = "old"
if MODE = ""
  batch """
    echo one
    echo.
    echo two & echo three 1>&2
    echo.
    """
    result: TEXT
end
if MODE = "quiet"
  batch """
    @echo off
    """
    result: TEXT
end
if MODE = "file"
  batch-file "sub\a b.bat"
    result: TEXT
end
if MODE = "args"
  batch-file "%SCRIPTDIR%\sub\a b.bat first ""second one"""
    result: TEXT
end
if MODE = "each"
  batch """
    echo x
    echo y
    """
    result: LINES
  set TEXT = ""
  for each L in LINES
    set TEXT += "<%L%>"
  end
end
if MODE = "failed"
  batch """
    echo output
    exit /b 3
    """
    on-error: continue
    result: TEXT
  set TEXT += " %ErrorCode%"
end
if MODE = "none"
  jvcsutils.CopyFilesModule
    FileCount: "0"
    result: TEXT
end
if MODE = "off"
  off batch "echo no"
    result: TEXT
end
