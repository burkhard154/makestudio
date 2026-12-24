@echo off
rem Compiles all help files. Requires the Microsoft HTML Help Workshop.
rem hhc.exe returns 1 if successful
setlocal
cd /d "%~dp0"
set HHC=%ProgramFiles(x86)%\HTML Help Workshop\hhc.exe
if not exist "%HHC%" (
  echo HTML Help Workshop not found: "%HHC%"
  exit /b 1
)
set RESULT=0
call :compile makestudio\html\makestudiomain.hhp
for /d %%d in (plugins\*) do call :compile %%d\%%~nd.hhp
exit /b %RESULT%

:compile
"%HHC%" %1
if not errorlevel 1 (
  echo ERROR: %1
  set RESULT=1
)
exit /b 0
