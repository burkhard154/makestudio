// Creates plugins with the templates of the wizard, see run.ps1
program wizardtest;

{$APPTYPE CONSOLE}
{$R ..\..\plugins\wizard\plugintemplate_delphi.res}
{$R ..\..\plugins\wizard\plugintemplate_csharp.res}

uses
  System.SysUtils,
  System.Classes,
  makestudio_TLB in '..\..\framework\makestudio_TLB.pas',
  wizard_vars in '..\..\plugins\wizard\wizard_vars.pas',
  wizard_parser in '..\..\plugins\wizard\wizard_parser.pas',
  msPluginWizardCommon in '..\..\plugins\wizard\msPluginWizardCommon.pas',
  wizard_generate in '..\..\plugins\wizard\wizard_generate.pas';

// The same parameters as in msPluginWizardOptions
procedure CreatePlugin(const AFolder, AId: string; AIsFull, AIsCSharp: Boolean);
var
  P: TStringList;

  procedure Add(const AName, AValue: string);
  begin
    P.Add(AName + '=' + AValue);
  end;

begin
  ForceDirectories(AFolder);
  P := TStringList.Create;
  try
    Add('FILESPREFIX', AId);
    Add('PLUGINIDENTIFIER', AId);
    // characters with a meaning in the source code
    Add('PLUGINNAME', 'M'#$00FC'ller''s "' + AId + '" \n');
    Add('PLUGINAUTHOR', '');
    Add('PLUGINHINT', 'Test');
    Add('PLUGINCATEGORY', 'Test');
    Add('BLOCKMENUACTION', BoolToStr(AIsFull));
    Add('MENUACTIONPATH', 'Test\new\');
    Add('TESTACTIONCAPTION', 'It''s a "test"');
    Add('COMMANDNAME', 'It''s "new"');
    Add('COMMANDCOMPONENTNAME', 'Count');
    Add('COMMANDIDENTIFIER', 'Count');
    Add('BLOCKSAMPLEVAR', BoolToStr(AIsFull));
    Add('SAMPLEVARNAME', 'TestEntry');
    Add('SAMPLEVARVALUE', 'TestValue');
    Add('BLOCKSAMPLEPAINTCODE', BoolToStr(AIsFull));
    if AIsCSharp then
      CreateCSharpPlugin(AFolder, P)
    else
      CreateDelphiPlugin(AFolder, P);
  finally
    P.Free;
  end;
end;

begin
  try
    CreatePlugin(ParamStr(1) + '\dfull', 'dfull', True, False);
    CreatePlugin(ParamStr(1) + '\dsmall', 'dsmall', False, False);
    CreatePlugin(ParamStr(1) + '\cfull', 'cfull', True, True);
    CreatePlugin(ParamStr(1) + '\csmall', 'csmall', False, True);
  except
    on E: Exception do
    begin
      Writeln(E.Message);
      ExitCode := 1;
    end;
  end;
end.
