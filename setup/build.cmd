@echo off
rem Builds bin, the setup and the ZIP file with build.ms.
rem
rem   build.cmd [DELPHI=13] [VERSION=5.0.1.0]
rem
rem Make Studio builds itself, so a copy of the program folder runs the script.
rem Without a program folder open MakeStudioGroup.groupproj in Delphi and build
rem all projects first, or set MAKESTUDIO to the folder of an installed version 5.
setlocal
if "%MAKESTUDIO%"=="" set "MAKESTUDIO=%~dp0..\bin"
if not exist "%MAKESTUDIO%\ms.exe" (
  echo There is no ms.exe in "%MAKESTUDIO%", see build.cmd
  exit /b 1
)
set "COPY=%TEMP%\makestudio-build"
robocopy "%MAKESTUDIO%" "%COPY%" /mir /njh /njs /ndl /nfl /np >nul
if errorlevel 8 exit /b 1
"%COPY%\ms.exe" "%~dp0build.ms" %*
