# Make Studio 5 has 64 bit

Make Studio 5 is only available as a 64-bit program. Most scripts of version 4 run without a change. This is different:

- **Plugins** of version 4 have 32 bit and cannot be loaded. The log says so. Build them again: Delphi with the platform Win64, C# for `AnyCPU` or `x64`. Every plugin has its own folder below `plugins` in the program folder.
- **JVCS plugin:** it was removed, use Git instead. An old script (`.jmk`) with one of its commands still opens, and stops with a message when it reaches the command. Passive commands do not matter.
- **Batch commands** use the 64-bit programs of Windows. `System32` is the real folder, and `Sysnative` does not exist. Programs with 32 bit are in `SysWOW64`.
- **Environment variables:** `%ProgramFiles%` is `C:\Program Files`. The folder for programs with 32 bit is `%ProgramFiles(x86)%`.
- **Registry:** Pascal Script reads and writes the 64-bit part of `HKEY_LOCAL_MACHINE\Software`. The values of 32-bit programs are in `Software\WOW6432Node`. The Delphi commands look there themselves.
- **COM DLLs** can be registered with 32 and with 64 bit. For 32 bit `regsvr32` is used.
- **Setup:** Version 5 is installed in `C:\Program Files`, version 4 stays in `C:\Program Files (x86)`. If version 4 is removed later, install version 5 again, because the setup of version 4 also removes the link of `.jmk` files.
