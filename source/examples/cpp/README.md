# Plugin in C++

A command with a result and an error message, without ATL, MFC or Qt. Build it in the *x64 Native Tools Command Prompt* of Visual Studio:

```
cl /nologo /EHsc /O2 /MT /LD /I ..\..\framework plugin.cpp /link /DEF:cpp_Plugin.def /OUT:cpp_Plugin.jpl oleaut32.lib user32.lib
```

Copy `cpp_Plugin.jpl` into a folder of its own in `plugins`, below the program folder of Make Studio, and start it again. In a script:

```
cpp.count
  Text: "hello"
  result: LENGTH
```

- The compiler reads the interfaces from `source/framework/makestudio.tlb` (`#import`).
- Every `*.jpl` file in a folder below `plugins` is loaded. It must be built for x64.
- The DLL needs the functions in `cpp_Plugin.def`. Texts are returned in a buffer for 255 characters.
- A method must not throw a C++ exception. `return Fail(L"...")` shows a message and stops the script, or continues with `except`.
- If the plugin uses other DLLs, for example Qt, they must be next to the plugin, in the program folder or in the `PATH`.

`source/test/cppplugin/run.ps1` builds and tests this example.
