# Plugin in C#

A command with a dialog, a result and an error message.

```
dotnet build -c Release
```

Copy `bin\Release\jpl.example.csharp.dll` into a folder of its own in `plugins`, below the program folder of Make Studio, and start it again. In a script:

```
csharp.count
  Text: "hello"
  result: LENGTH
```

For your own plugin copy this folder and change the names:

- The DLL is called `jpl.<name>.<name>.dll`. The namespace of the class `JMPlugin` must be the same.
- The class `JMPlugin` and all classes which are passed to Make Studio are `ComVisible`.
- Empty texts from Make Studio are `null`, use `value ?? ""`.
- `MakeStudio.cs` contains the interfaces and stays unchanged.

Make Studio is a 64-bit program and loads the .NET Framework 4, which is part of Windows 10 and 11. Build the plugin for `AnyCPU` or `x64`, not for `x86`. Plugins which were built for .NET Framework 2.0 to 3.5 are also loaded with it. DLLs for .NET 5 and later are not possible.

`source/test/csharpplugin/run.ps1` builds and tests this example.
