@echo off
rem Copies everything that is not compiled into the program folder, so it becomes
rem a complete image of Make Studio: it can be started there, installed, packed as
rem ZIP or copied to a stick.
rem
rem   assemble.cmd [<folder>]     default: ..\bin
rem
rem The IDE calls it after makestudio.dproj, build.ms calls it too.
setlocal
set "ROOT=%~dp0.."
set "BIN=%~1"
if "%BIN%"=="" set "BIN=%ROOT%\bin"
set FAILED=0

call :file "%ROOT%\res\ai-guide.md" "%BIN%"
call :file "%ROOT%\LICENSE" "%BIN%"
call :file "%ROOT%\THIRD-PARTY.md" "%BIN%"
call :mirror "%ROOT%\res\locale" "%BIN%\locale"
call :mirror "%ROOT%\res\help" "%BIN%\help"
call :mirror "%ROOT%\source\extensions" "%BIN%\extensions"

call :plugin plugindelphi32 delphi32
call :plugin plugindialogs dialogs
call :plugin plugineasybackup easybackup
call :plugin pluginemail email
call :plugin pluginhelpandmanual helpandmanual
call :plugin plugininnosetup innosetup
call :plugin pluginmsbuild msbuild
call :plugin pluginnsis nsis
call :plugin pluginpassolo passolo
call :plugin pluginpscript pscript
call :plugin pluginutils utils
call :plugin pluginversion resources
call :plugin pluginwise wise
call :plugin pluginzip zip
call :plugin wizard codewizard
call :file "%ROOT%\source\plugins\pluginzip\Dll\DelZip192x64.dll" "%BIN%\plugins\zip"

rem for the authors of plugins and scripts
call :file "%ROOT%\source\framework\makestudio_TLB.pas" "%BIN%\source\lib"
call :file "%ROOT%\source\framework\msPluginErrors.pas" "%BIN%\source\lib"
call :file "%ROOT%\source\framework\msPluginMessages.pas" "%BIN%\source\lib"
call :file "%ROOT%\source\framework\msPluginSettings.pas" "%BIN%\source\lib"
call :file "%ROOT%\source\framework\msMessageParser.pas" "%BIN%\source\lib"
call :file "%ROOT%\source\framework\makestudio.tlb" "%BIN%\source\lib"
for %%E in (ai schedule csharp cpp) do call :mirror "%ROOT%\source\examples\%%E" "%BIN%\examples\%%E"

rem the interfaces for plugins in .NET
set TLBIMP=
for /d %%D in ("%ProgramFiles(x86)%\Microsoft SDKs\Windows\v10.0A\bin\NETFX 4*") do if exist "%%D\tlbimp.exe" set "TLBIMP=%%D\tlbimp.exe"
if not defined TLBIMP (
  echo makestudio.dll was not created, tlbimp.exe of the Windows SDK is missing
  set FAILED=1
) else (
  "%TLBIMP%" "%ROOT%\source\framework\makestudio.tlb" /transform:dispret /namespace:makestudio /machine:Agnostic /silent "/out:%BIN%\makestudio.dll"
  if errorlevel 1 set FAILED=1
)
exit /b %FAILED%

rem folder of the source, name in the program
:plugin
for %%F in ("%ROOT%\source\plugins\%1\*.commands") do call :file "%%F" "%BIN%\plugins\%2"
if exist "%ROOT%\source\plugins\%1\help" call :mirror "%ROOT%\source\plugins\%1\help" "%BIN%\plugins\%2\help"
goto :eof

:file
if not exist "%~2" mkdir "%~2"
copy /y "%~1" "%~2" >nul
if errorlevel 1 set FAILED=1
goto :eof

:mirror
robocopy "%~1" "%~2" /mir /xd bin obj __pycache__ /njh /njs /ndl /nfl /np >nul
if errorlevel 8 set FAILED=1
goto :eof
