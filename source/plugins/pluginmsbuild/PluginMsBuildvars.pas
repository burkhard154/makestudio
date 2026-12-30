unit PluginMsBuildvars;

interface

uses
  makestudio_TLB, system.classes, system.SysUtils, msPluginSettings;

var
  MakeStudio: IJApplication;
  FCanceled: Boolean = False;

  gMSBuildExe : string = '';

resourcestring
  struPluginName   = 'MSBuild';
  struPluginAuthor = 'Steffen Hornig (steffen.hornig@optimeas.de)';
  struPluginHint   = 'Compile and build .NET solutions';
  stCategory       = 'Compiler\.NET';
  strErrorCompilerNotFound = 'MSBuild.exe not found!';

procedure LoadSettings;
procedure SaveSettings;

const
  ctOutputPath         = 'Outputpath';
  ctSolutionPath       = 'SolutionPath';
  ctBuildConfigName    = 'BuildConfiguration';
  ctCleanUpBeforeBuild = 'CleanUp';

implementation

const
  Section = 'plugins\msbuild';

procedure LoadSettings;
begin
  gMSBuildExe := ReadPluginSetting(MakeStudio, Section, 'exepath', gMSBuildExe);
end;

procedure SaveSettings;
begin
  WritePluginSetting(MakeStudio, Section, 'exepath', gMSBuildExe);
end;

end.
