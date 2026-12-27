@echo off
rem Compiles the templates of the wizard. They are part of codewizard.jpl
cd /d "%~dp0"
for %%f in (plugintemplate plugintemplate_csharp plugintemplate_delphi) do (
  brcc32 -fo..\%%f.res %%f.rc
  if errorlevel 1 exit /b 1
)
