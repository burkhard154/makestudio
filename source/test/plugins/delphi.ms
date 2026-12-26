makestudio 5

# Finds Delphi, builds a DLL and registers it
input PLATFORM = "win32"
input DIR
delphi.version 12
if PLATFORM = "win32"
  delphi.platform win32
else
  delphi.platform win64
end
delphi.compile "%DIR%\regtest.dpr" output: "%DIR%" switches: "-B -NSSystem;Winapi" search-path: []
delphi.register-com-dll "%DIR%\regtest.dll"
