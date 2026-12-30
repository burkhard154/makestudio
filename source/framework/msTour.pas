(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Introduction for new users: a panel next to the program. Its steps are done in the
real program, the panel notices when a step is finished.
-----------------------------------------------------------------------------*)

unit msTour;

interface

uses
  System.SysUtils, System.Classes, System.Types, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Graphics, msLanguage;

type
  TTourAction = (taNone, taNew, taRun, taSave, taExtensions, taOpenTest,
    taOpenCommand, taPasswords, taSchedule, taAiServices, taAiAccess);
  TTourActionEvent = procedure(AAction: TTourAction; const AFilename: string)
    of object;
  TTourCheck = (tcNone, tcEmpty, tcMessage, tcRun, tcChanged, tcVariable,
    tcRunVariable, tcSaved, tcExtensionDialog, tcExtensionList, tcExtensionCreated,
    tcOwnDialog, tcCommandOpen, tcTextChanged, tcTestRun,
    tcInput, tcInputRun, tcResultRun, tcPasswords, tcSchedule, tcAiServices,
    tcAiAccess);
  TTourChapter = (tcFirst, tcBehind, tcSources, tcExtension, tcHelpers);

  TTourStep = record
    Chapter: TTourChapter;
    Title, Text, Task, Code: string;
    Action: TTourAction;
    Check: TTourCheck;
    HasTable: Boolean;
  end;

  TFormTour = class(TLocalizedForm)
    lbHead: TLabel;
    btHide: TButton;
    sbPage: TScrollBox;
    lbTitle: TLabel;
    lbText: TLabel;
    lbCode: TLabel;
    lbTaskHead: TLabel;
    lbTask: TLabel;
    btAction: TButton;
    lbDone: TLabel;
    btBack: TButton;
    btNext: TButton;
    btOverview: TButton;
    Timer: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btHideClick(Sender: TObject);
    procedure btBackClick(Sender: TObject);
    procedure btNextClick(Sender: TObject);
    procedure btOverviewClick(Sender: TObject);
    procedure btActionClick(Sender: TObject);
    procedure TimerTimer(Sender: TObject);
  private
    FSteps: TArray<TTourStep>;
    FIndex: Integer; // -1: overview
    FIsDone: Boolean;
    FText: string; // program at the beginning of the step
    FRuns, FRunsBefore: Integer; // without an error
    FLastRun: string; // file
    FExtensionFolder: string;
    FChapters: array [TTourChapter] of TButton;
    FMarks: array [TTourChapter] of TLabel;
    FCells: TArray<TLabel>;
    FOnAction: TTourActionEvent;
    FOnHide: TNotifyEvent;
    procedure AddSteps;
    procedure CreateOverview;
    procedure ChapterClick(Sender: TObject);
    procedure ShowStep(AIndex: Integer);
    procedure FillTable;
    procedure Arrange;
    procedure UpdateState;
    function CheckStep: Boolean;
    function IsChapterDone(AChapter: TTourChapter): Boolean;
    function ActionFile: string;
  public
    procedure GoToChapter(AChapter: TTourChapter);
    // The main window reports what the panel cannot see
    procedure ProgramFinished(const AFilename: string; AHasError: Boolean);
    procedure ExtensionCreated(const AFolder: string);
    property Steps: TArray<TTourStep> read FSteps;
    property Index: Integer read FIndex write ShowStep;
    property IsDone: Boolean read FIsDone;
    property OnAction: TTourActionEvent read FOnAction write FOnAction;
    property OnHide: TNotifyEvent read FOnHide write FOnHide;
  end;

// False: never started before
function WasTourShown: Boolean;
procedure SetTourShown;

implementation

{$R *.dfm}

uses
  Winapi.Windows, System.StrUtils, System.Win.Registry, msGlobals, msProgram,
  msUtils, msScriptFormat, msAskInputs, msExtensionList, msNewExtension,
  msResources, msInputs, msSecretList, msScheduleList, msAiServiceList,
  msApprovalList;

resourcestring
  stdTourOverviewTitle = 'Welcome to Make Studio';
  stdTourOverviewText =
    'Make Studio does work which has to be repeated: it runs a list of ' +
    'commands, from starting a program to sending an e-mail.'#13#10#13#10 +
    'This introduction shows how it works. You do the steps yourself in the ' +
    'program next to it. Choose a chapter:';
  stdTourOverviewHint =
    'You can close the introduction at any time. It is in the menu Help.';
  stdTourChapterFirst = 'Your first program';
  stdTourChapterBehind = 'Behind the list';
  stdTourChapterSources = 'Where the commands come from';
  stdTourChapterExtension = 'Create your own extension';
  stdTourChapterHelpers = 'Passwords, schedule and AI';
  stdTourStep = 'Step %d of %d';
  stdTourDone = 'Done';
  stdTourOpen = 'Not done yet';
  stdTourNext = '&Next >';
  stdTourFinish = '&Finish';
  stdTourActionNew = 'New program';
  stdTourActionRun = 'Run';
  stdTourActionSave = 'Save...';
  stdTourActionExtensions = 'Open the list of extensions';
  stdTourActionTest = 'Open the test program';
  stdTourActionCommand = 'Open the command';
  stdTourActionPasswords = 'Open the passwords';
  stdTourActionSchedule = 'Open the schedule';
  stdTourActionAiServices = 'Open the AI services';
  stdTourActionAiAccess = 'Open the AI access';
  stdTourTable =
    '|Plugin|Extension' + '~' +
    'Settings|in the code of the DLL|input, secret and result in the .ms file' + '~' +
    'Dialog|drawn by the developer|built by Make Studio' + '~' +
    'Translation|in the DLL|lang\de.json' + '~' +
    'Name in a program|.commands file|folder and file name' + '~' +
    'Explanation for the AI|.commands file|description in the .ms file' + '~' +
    'Developer needs|Delphi, C# or C++|any language, or none';
  stdTourEmptyTitle =
    'An empty program';
  stdTourEmptyText =
    'A program is a list of commands. Make Studio runs them from top ' +
    'to bottom.'#13#10#13#10 +
    'On the left are the commands which are available. In the middle ' +
    'is your program. Next to it you see the same program as text, ' +
    'this is what gets saved. At the bottom is the output.';
  stdTourEmptyTask =
    'Start with an empty program: menu File / New.';
  stdTourMessageTitle =
    'Insert a command';
  stdTourMessageText =
    'Every command has a dialog with its settings. It opens when you ' +
    'insert the command.';
  stdTourMessageTask =
    'Double-click "Messagebox" in the category "Dialogs" on the left. ' +
    'Enter a text, for example "Hello", and press Ok.';
  stdTourRunTitle =
    'Run the program';
  stdTourRunText =
    'The command which is running is marked in the list. The output ' +
    'at the bottom shows what happened, also if there is an error.';
  stdTourRunTask =
    'Press F9 and close the message with OK.';
  stdTourChangeTitle =
    'Change a command';
  stdTourChangeText =
    'The dialog is always available. Watch the text of the program ' +
    'while you do it: it changes together with the list.';
  stdTourChangeTask =
    'Double-click the message in your program and change its text.';
  stdTourVariableTitle =
    'Remember a value';
  stdTourVariableText =
    'A variable is a name for a value which you use in several ' +
    'places, for example a version or a folder.'#13#10#13#10 +
    'New commands are inserted below the selected one. The variable ' +
    'must be set before the message, so it has to move up.';
  stdTourVariableTask =
    'Double-click "Set variable" in the category "System" on the ' +
    'left. Enter NAME as the variable and your name as the new ' +
    'value. Then click the new command in your program and move it ' +
    'above the message with Ctrl+Up.';
  stdTourUseVariableTitle =
    'Use the variable';
  stdTourUseVariableText =
    '%NAME% in a text is replaced by the value when the program runs. ' +
    'This works in almost all settings of all commands.';
  stdTourUseVariableTask =
    'Change the text of the message to "Hello %NAME%" and run the ' +
    'program with F9.';
  stdTourSaveTitle =
    'Save the program';
  stdTourSaveText =
    'Programs are saved as readable text with the extension .ms. You ' +
    'can open such a file in any editor, compare versions and show ' +
    'it to a colleague.'#13#10#13#10 +
    'Files with the extension .jmk are the format of earlier ' +
    'versions. Make Studio still opens them.';
  stdTourSaveTask =
    'Save the program with Ctrl+S in a folder of your choice.';
  stdTourThreeTitle =
    'Three sources';
  stdTourThreeText =
    'The commands on the left come from three places:'#13#10#13#10 +
    '1. Built in: variables, conditions, loops, errors, starting ' +
    'programs, AI. They are always there.'#13#10#13#10 +
    '2. Plugins: messages, ZIP, e-mail, Delphi, Inno Setup and ' +
    'others. A plugin is a DLL. A developer programs it, for example ' +
    'in Delphi, C# or C++. They are in the folder "plugins" of the ' +
    'program.'#13#10#13#10 +
    '3. Extensions: folders with scripts, no DLL. The folder is the ' +
    'category, every script in it is a command. "http" and "github" ' +
    'are extensions.';
  stdTourDialogsTitle =
    'Where the dialogs come from';
  stdTourDialogsText =
    'In a plugin, the developer draws the dialog. The settings are in ' +
    'the code of the DLL.'#13#10#13#10 +
    'In an extension nobody draws a dialog. Make Studio ' +
    'builds it from the lines "input", "secret" and "result" at the ' +
    'beginning of the script: one line, one field.';
  stdTourDialogsTask =
    'Double-click "download" in the category "http" on the left, ' +
    'and compare the dialog with these lines. Close it with Cancel.';
  stdTourCompareTitle =
    'The two kinds compared';
  stdTourCompareText =
    'Both kinds look the same in a program. The difference is where ' +
    'the information about a command is.';
  stdTourCommandsTitle =
    'What is a .commands file?';
  stdTourCommandsText =
    'A command of a plugin has names like "dialogs.msgbox" and ' +
    '"ReturnValue", which only its developer knows. The .commands ' +
    'file next to the DLL gives them short names, so that the text of ' +
    'a program is easy to read. It also contains the explanations ' +
    'which an AI tool reads.'#13#10#13#10 +
    'It has nothing to do with the dialog. Without this file the ' +
    'command works too, but with the original names and without ' +
    '"result:".'#13#10#13#10 +
    'The developer of the plugin writes it. The code wizard in the menu ' +
    'Extra creates one for a new plugin, and "ms /plugin commands" ' +
    'writes a draft for an existing one. An extension does not ' +
    'need it, everything is in the script.';
  stdTourCatalogTitle =
    'The catalog';
  stdTourCatalogText =
    'The catalog is a list of extensions on the internet, ' +
    'together with their files. Make Studio loads it when you open ' +
    'the dialog.'#13#10#13#10 +
    'You select an extension there and install it. Its folder is then ' +
    'copied to your computer, and its commands appear on the left. ' +
    'You can also use a catalog of your company, it is just a folder ' +
    'or a web address.';
  stdTourCatalogTask =
    'Open the list with the menu Extra / Extensions..., look at one ' +
    'and close the list again.';
  stdTourWhatTitle =
    'What you will build';
  stdTourWhatText =
    'In this chapter you create an extension of your own: the ' +
    'command "textfile.count-lines". It counts the lines of a text ' +
    'file.'#13#10#13#10 +
    'The work is done by PowerShell or Python. You do not have to ' +
    'know these languages for this chapter, the example already ' +
    'works.'#13#10#13#10 +
    'The extension consists of these files:';
  stdTourWhatCode =
    'textfile\'#13#10 +
    '  count-lines.ms    the command: its fields'#13#10 +
    '  count-lines.ps1   the work'#13#10 +
    '  help\             explanation for others'#13#10 +
    '  test\'#13#10 +
    '    test.ms         tries the command'#13#10 +
    '    lines.txt       data for the test';
  stdTourCreateTitle =
    'Create the extension';
  stdTourCreateText =
    'It is saved in the folder for your extensions. Every ' +
    'program can use it from there.';
  stdTourCreateTask =
    'Open the menu Extra / Extensions..., press "New extension...", keep ' +
    'the name "textfile" and press "Create".';
  stdTourUseTitle =
    'Use the new command';
  stdTourUseText =
    'Make Studio has opened the test program of the extension. It uses ' +
    'the new command like any other one. The command is also in the ' +
    'list on the left, in the category with the name of your extension.';
  stdTourUseTask =
    'Double-click the command "textfile.count-lines" in the test ' +
    'program. Look at the dialog, nobody has drawn it. Then close it.';
  stdTourLookTitle =
    'Look behind it';
  stdTourLookText =
    'The command itself is a program too. The lines at the beginning ' +
    'describe it: "description", "input" and "result". Below them is ' +
    'what it does: it starts the PowerShell file and passes the ' +
    'values on.';
  stdTourLookTask =
    'Open the command and compare its text with the dialog you have ' +
    'just seen.';
  stdTourEditTitle =
    'Change it';
  stdTourEditText =
    'Now make it your own. Every change to these lines changes the ' +
    'dialog.';
  stdTourEditTask =
    'Double-click the first command "Description" in the list, change ' +
    'the text and save with Ctrl+S.';
  stdTourSeeTitle =
    'See the change';
  stdTourSeeText =
    'You do not have to build or install anything. Make Studio reads ' +
    'the script again.';
  stdTourSeeTask =
    'Open the test program again and double-click ' +
    '"textfile.count-lines". Your text is at the top of the dialog.';
  stdTourTestTitle =
    'Test it';
  stdTourTestText =
    'The test counts the lines of a small file and stops with an ' +
    'error if the number is wrong. Run it after every change.';
  stdTourTestTask =
    'Run the test program with F9. There must not be an error.';
  stdTourNextTitle =
    'How to go on';
  stdTourNextText =
    'For a command of your own, change the lines "input" and "result" ' +
    'and the PowerShell or Python file. A second .ms file in the ' +
    'folder is a second command.'#13#10#13#10 +
    'To pass the extension on, copy its folder. Others put it into their ' +
    'folder for extensions, or next to their program and use it with the ' +
    'command "use". An extension for everybody belongs into the catalog.'#13#10#13#10 +
    '"ms /extension check" finds mistakes in it. The file ' +
    '"extensions.md" in the documentation describes everything, also ' +
    'translations.';
  stdTourViewTitle =
    'The program as text';
  stdTourViewText =
    'Next to the list you see the same program as text. You ' +
    'only read it there: every change in the list or in a ' +
    'dialog appears at once.'#13#10#13#10 +
    'A click on a line selects its command, and a click on a ' +
    'command marks its lines. F11 hides the text and shows it ' +
    'again.'#13#10#13#10 +
    'In this chapter you make a program which asks for a name, ' +
    'so that others can use it too.';
  stdTourViewTask =
    'Start with an empty program: menu File / New.';
  stdTourInputTitle =
    'Ask for a value';
  stdTourInputText =
    'With an "Input" the program says what it needs to know. It' +
    ' is at the beginning, before all other commands.';
  stdTourInputTask =
    'Double-click "Input" in the category "System" on the left.' +
    ' Enter NAME as the variable and "Who is greeted" as the ' +
    'description, and press Ok.';
  stdTourAskRunTitle =
    'Make Studio asks';
  stdTourAskRunText =
    'Before the start, Make Studio shows a dialog with all ' +
    'inputs. It is the same dialog as for a ' +
    'command of an extension, because such a command is also just a ' +
    'program with inputs.'#13#10#13#10 +
    'Next time the dialog suggests your last value.';
  stdTourAskRunTask =
    'Insert a "Messagebox" from the category "Dialogs" with the' +
    ' text "Hello %NAME%". Run the program with F9 and enter a ' +
    'name.';
  stdTourResultTitle =
    'Return a value';
  stdTourResultText =
    'A "Result" is the opposite of an input: a variable which ' +
    'the program hands over at the end, for example the path of' +
    ' a finished setup. If the variable is not set, the run ' +
    'ends with an error.';
  stdTourResultTask =
    'Click the input in your program. Insert "Set variable": ' +
    'variable GREETING, new value "Hello %NAME%". Then insert ' +
    '"Result" and enter GREETING as the variable. Make Studio ' +
    'puts it at the beginning. Run the program with F9.';
  stdTourOthersTitle =
    'Who can use it now';
  stdTourOthersText =
    'Because inputs and results are described in the program, ' +
    'others can use it without knowing how it works:'#13#10#13#10 +
    '- you, with the dialog'#13#10 +
    '- the command line, for example on a build server'#13#10 +
    '- another program, with the command "Run script"'#13#10 +
    '- the schedule of Windows'#13#10 +
    '- an AI tool'#13#10#13#10 +
    'Commands can return something too: "Save result..." in the' +
    ' context menu of a command saves it in a variable.';
  stdTourPasswordsTitle =
    'Passwords';
  stdTourPasswordsText =
    'A password does not belong into a program. The program ' +
    'only contains a name, the password itself is stored in ' +
    'Windows, encrypted for you.'#13#10#13#10 +
    'The command is called "Secret". If the password is missing' +
    ' at the start, the editor asks for it once and stores it. ' +
    'In the output, Make Studio replaces it by ***.';
  stdTourPasswordsTask =
    'Open the list with the menu Extra / Passwords... and close' +
    ' it again. You do not have to enter anything.';
  stdTourScheduleTitle =
    'Start by schedule';
  stdTourScheduleText =
    'Windows can start a program for you, for example every ' +
    'morning at six. Nothing has to be open for this, but you ' +
    'have to be logged on.'#13#10#13#10 +
    'If a run fails, Windows shows a notification. A program of' +
    ' your own can send an e-mail instead.';
  stdTourScheduleTask =
    'Open the list with the menu Extra / Schedule..., look at ' +
    'it and close it again.';
  stdTourServicesTitle =
    'AI in a program';
  stdTourServicesText =
    'The commands "Ask AI" and "Extract with AI" let an AI do ' +
    'one step, for example summarize a log or read the amount ' +
    'of an invoice.'#13#10#13#10 +
    'You need a service for this, for example Claude, with a ' +
    'key of your own. The provider charges for it. A program on' +
    ' your own computer such as Ollama is possible too.'#13#10#13#10 +
    'Without a service nothing is ever sent. With one, only the' +
    ' task and the text or file of the command are sent.'#13#10#13#10 +
    'The answer of an AI can be wrong. Check it before anything' +
    ' important depends on it.';
  stdTourServicesTask =
    'Open the list with the menu Extra / AI services... and ' +
    'close it again.';
  stdTourAccessTitle =
    'An AI uses Make Studio';
  stdTourAccessText =
    'The other direction works too: an AI tool such as Claude ' +
    'Code or Codex can find commands, check programs and run ' +
    'them.'#13#10#13#10 +
    'Before it runs one, Make Studio shows you the program in a' +
    ' window of its own and asks. You allow it once or always. ' +
    'If the program changes, Make Studio asks again.'#13#10#13#10 +
    'The list contains the programs which are always allowed.';
  stdTourAccessTask =
    'Open the list with the menu Extra / AI access... and close' +
    ' it again.';
  stdTourMoreTitle =
    'Where to read more';
  stdTourMoreText =
    'You have seen all parts of Make Studio. The menu Help ' +
    'describes the commands. The documentation describes every ' +
    'topic of this chapter in detail:'#13#10#13#10 +
    '- script-format.md: the text of a program, passwords'#13#10 +
    '- schedule.md: schedule'#13#10 +
    '- ai.md: AI in a program'#13#10 +
    '- mcp-server.md: access for AI tools';

const
  ShownValue = 'TourShown';
  DoneValue = 'TourDone';
  ExtensionValue = 'TourExtension';
  IdMessage = 'dialogs.msgbox';
  IdSetVariable = 'jvcsmak.setvariable';
  ChapterIds: array [TTourChapter] of string = ('first', 'behind',
    'sources', 'extension', 'helpers');
  ColumnCount = 3;

{ Settings }

function ReadSetting(const AName: string): string;
var
  Reg: TRegistry;
begin
  Result := '';
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKeyReadOnly(GetMakeStudioBaseRegistryKey) and
      (Reg.GetDataType(AName) = rdString) then
      Result := Reg.ReadString(AName);
  finally
    Reg.Free;
  end;
end;

procedure WriteSetting(const AName, AValue: string);
var
  Reg: TRegistry;
begin
  Reg := TRegistry.Create;
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKey(GetMakeStudioBaseRegistryKey, True) then
      Reg.WriteString(AName, AValue);
  finally
    Reg.Free;
  end;
end;

function WasTourShown: Boolean;
begin
  Result := ReadSetting(ShownValue) <> '';
end;

procedure SetTourShown;
begin
  WriteSetting(ShownValue, '1');
end;

{ Program }

function FindCommand(const AIdentifier: string): Integer;
begin
  for Result := 0 to Programhandler.Count - 1 do
    if SameText(Programhandler.Items[Result].Identifier, AIdentifier) then
      Exit;
  Result := -1;
end;

function ReadParam(AIndex: Integer; const AName: string): string;
begin
  Result := '';
  if AIndex >= 0 then
    Result := Programhandler.Items[AIndex].GetParam(AName);
end;

function GetProgramText: string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Programhandler.SaveToStrings(Lines);
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

// A variable is set before the first message
function HasVariable: Boolean;
var
  I: Integer;
begin
  I := FindCommand(IdSetVariable);
  Result := (I >= 0) and (I < FindCommand(IdMessage)) and
    (Trim(ReadParam(I, 'Varname')) <> '');
end;

// The first message shows the value of the first input
function UsesInput: Boolean;
var
  Name: string;
begin
  Name := Trim(ReadParam(FindCommand(IDINPUT), 'Varname'));
  Result := (Name <> '') and ContainsText(ReadParam(FindCommand(IdMessage),
    'Text'), '%' + Name + '%');
end;

function UsesVariable: Boolean;
begin
  Result := HasVariable and ContainsText(ReadParam(FindCommand(IdMessage),
    'Text'), '%' + Trim(ReadParam(FindCommand(IdSetVariable), 'Varname'))
    + '%');
end;

{ TFormTour }

procedure TFormTour.FormCreate(Sender: TObject);
begin
  FExtensionFolder := ReadSetting(ExtensionValue);
  AddSteps;
  CreateOverview;
  ShowStep(-1);
end;

procedure TFormTour.AddSteps;

  procedure Add(AChapter: TTourChapter; const ATitle, AText, ATask,
    ACode: string; AAction: TTourAction; ACheck: TTourCheck;
    AHasTable: Boolean = False);
  var
    Step: TTourStep;
  begin
    Step.Chapter := AChapter;
    Step.Title := ATitle;
    Step.Text := AText;
    Step.Task := ATask;
    Step.Code := ACode;
    Step.Action := AAction;
    Step.Check := ACheck;
    Step.HasTable := AHasTable;
    FSteps := FSteps + [Step];
  end;

begin
  Add(tcFirst, stdTourEmptyTitle, stdTourEmptyText, stdTourEmptyTask,
    '',
    taNew, tcEmpty);
  Add(tcFirst, stdTourMessageTitle, stdTourMessageText, stdTourMessageTask,
    '',
    taNone, tcMessage);
  Add(tcFirst, stdTourRunTitle, stdTourRunText, stdTourRunTask,
    '',
    taRun, tcRun);
  Add(tcFirst, stdTourChangeTitle, stdTourChangeText, stdTourChangeTask,
    '',
    taNone, tcChanged);
  Add(tcFirst, stdTourVariableTitle, stdTourVariableText, stdTourVariableTask,
    '',
    taNone, tcVariable);
  Add(tcFirst, stdTourUseVariableTitle, stdTourUseVariableText, stdTourUseVariableTask,
    'set NAME = "Anna"'#13#10 +
    'message "Hello %NAME%"',
    taRun, tcRunVariable);
  Add(tcFirst, stdTourSaveTitle, stdTourSaveText, stdTourSaveTask,
    '',
    taSave, tcSaved);
  Add(tcBehind, stdTourViewTitle, stdTourViewText, stdTourViewTask,
    '',
    taNew, tcEmpty);
  Add(tcBehind, stdTourInputTitle, stdTourInputText, stdTourInputTask,
    '',
    taNone, tcInput);
  Add(tcBehind, stdTourAskRunTitle, stdTourAskRunText, stdTourAskRunTask,
    'input NAME'#13#10 +
    '  description: "Who is greeted"'#13#10#13#10 +
    'message "Hello %NAME%"',
    taRun, tcInputRun);
  Add(tcBehind, stdTourResultTitle, stdTourResultText, stdTourResultTask,
    'input NAME'#13#10 +
    '  description: "Who is greeted"'#13#10 +
    'result GREETING'#13#10#13#10 +
    'set GREETING = "Hello %NAME%"'#13#10 +
    'message "Hello %NAME%"',
    taRun, tcResultRun);
  Add(tcBehind, stdTourOthersTitle, stdTourOthersText, '',
    'ms greeting.ms NAME=Anna /result result.json'#13#10#13#10 +
    'run "greeting.ms"'#13#10 +
    '  inputs: ["NAME" -> "Anna"]'#13#10 +
    '  results: ["GREETING" -> "TEXT"]',
    taNone, tcNone);
  Add(tcSources, stdTourThreeTitle, stdTourThreeText, '',
    '',
    taNone, tcNone);
  Add(tcSources, stdTourDialogsTitle, stdTourDialogsText, stdTourDialogsTask,
    'description "Saves the content of a web address in a file"'#13#10 +
    ''#13#10 +
    'input URL'#13#10 +
    '  description: "Address, http:// or https://"'#13#10 +
    'input TIMEOUT = 60'#13#10 +
    '  description: "Seconds without an answer"'#13#10 +
    'result SIZE'#13#10 +
    '  description: "Bytes"',
    taNone, tcExtensionDialog);
  Add(tcSources, stdTourCompareTitle, stdTourCompareText, '',
    '',
    taNone, tcNone, True);
  Add(tcSources, stdTourCommandsTitle, stdTourCommandsText, '',
    '[message]'#13#10 +
    'type=dialogs.msgbox'#13#10 +
    'main=Text, text'#13#10 +
    'variable=ReturnValue, text'#13#10 +
    'help=Shows a message',
    taNone, tcNone);
  Add(tcSources, stdTourCatalogTitle, stdTourCatalogText, stdTourCatalogTask,
    '',
    taExtensions, tcExtensionList);
  Add(tcExtension, stdTourWhatTitle, stdTourWhatText, '',
    stdTourWhatCode,
    taNone, tcNone);
  Add(tcExtension, stdTourCreateTitle, stdTourCreateText, stdTourCreateTask,
    '',
    taExtensions, tcExtensionCreated);
  Add(tcExtension, stdTourUseTitle, stdTourUseText, stdTourUseTask,
    '',
    taOpenTest, tcOwnDialog);
  Add(tcExtension, stdTourLookTitle, stdTourLookText, stdTourLookTask,
    'description "Counts the lines of a text file"'#13#10 +
    ''#13#10 +
    'input FILE type: file'#13#10 +
    '  description: "Text file"'#13#10 +
    'result LINES'#13#10 +
    '  description: "Number of lines"',
    taOpenCommand, tcCommandOpen);
  Add(tcExtension, stdTourEditTitle, stdTourEditText, stdTourEditTask,
    '',
    taOpenCommand, tcTextChanged);
  Add(tcExtension, stdTourSeeTitle, stdTourSeeText, stdTourSeeTask,
    '',
    taOpenTest, tcOwnDialog);
  Add(tcExtension, stdTourTestTitle, stdTourTestText, stdTourTestTask,
    '',
    taRun, tcTestRun);
  Add(tcExtension, stdTourNextTitle, stdTourNextText, '',
    'ms /extension check textfile',
    taNone, tcNone);
  Add(tcHelpers, stdTourPasswordsTitle, stdTourPasswordsText, stdTourPasswordsTask,
    'secret MAIL_PASSWORD from "mail"',
    taPasswords, tcPasswords);
  Add(tcHelpers, stdTourScheduleTitle, stdTourScheduleText, stdTourScheduleTask,
    'ms /schedule add check.ms every 1d at 06:00',
    taSchedule, tcSchedule);
  Add(tcHelpers, stdTourServicesTitle, stdTourServicesText, stdTourServicesTask,
    'ai.ask "Summarize this log in five sentences"'#13#10 +
    '  file: "build.log"'#13#10 +
    '  result: SUMMARY',
    taAiServices, tcAiServices);
  Add(tcHelpers, stdTourAccessTitle, stdTourAccessText, stdTourAccessTask,
    'claude mcp add makestudio -- "C:\path\to\ms.exe" /mcp',
    taAiAccess, tcAiAccess);
  Add(tcHelpers, stdTourMoreTitle, stdTourMoreText, '',
    '',
    taNone, tcNone);
end;

procedure TFormTour.CreateOverview;
const
  Captions: array [TTourChapter] of PResStringRec = (@stdTourChapterFirst,
    @stdTourChapterBehind, @stdTourChapterSources, @stdTourChapterExtension,
    @stdTourChapterHelpers);
var
  C: TTourChapter;
begin
  for C := Low(C) to High(C) do
  begin
    FChapters[C] := TButton.Create(Self);
    FChapters[C].Parent := sbPage;
    FChapters[C].Caption := Format('&%d  %s', [Ord(C) + 1,
      LoadResString(Captions[C])]);
    FChapters[C].Tag := Ord(C);
    FChapters[C].OnClick := ChapterClick;
    FMarks[C] := TLabel.Create(Self);
    FMarks[C].Parent := sbPage;
    FMarks[C].Font.Color := lbDone.Font.Color;
    FMarks[C].Caption := #$2713;
  end;
end;

procedure TFormTour.ChapterClick(Sender: TObject);
begin
  GoToChapter(TTourChapter(TButton(Sender).Tag));
end;

procedure TFormTour.GoToChapter(AChapter: TTourChapter);
var
  I: Integer;
begin
  for I := 0 to High(FSteps) do
    if FSteps[I].Chapter = AChapter then
    begin
      ShowStep(I);
      Exit;
    end;
end;

function TFormTour.IsChapterDone(AChapter: TTourChapter): Boolean;
begin
  Result := MatchStr(ChapterIds[AChapter], ReadSetting(DoneValue).Split([',']));
end;

procedure TFormTour.ShowStep(AIndex: Integer);
const
  Actions: array [TTourAction] of PResStringRec = (nil, @stdTourActionNew,
    @stdTourActionRun, @stdTourActionSave, @stdTourActionExtensions,
    @stdTourActionTest, @stdTourActionCommand, @stdTourActionPasswords,
    @stdTourActionSchedule, @stdTourActionAiServices, @stdTourActionAiAccess);
var
  Step: TTourStep;
  C: TTourChapter;
  I, First, Last: Integer;
begin
  FIndex := AIndex;
  FIsDone := False;
  FText := GetProgramText;
  FRunsBefore := FRuns;
  for C := Low(C) to High(C) do
  begin
    FChapters[C].Visible := FIndex < 0;
    FMarks[C].Visible := (FIndex < 0) and IsChapterDone(C);
  end;
  btBack.Visible := FIndex >= 0;
  btNext.Visible := FIndex >= 0;
  btOverview.Visible := FIndex >= 0;
  if FIndex < 0 then
  begin
    Step := Default (TTourStep);
    lbHead.Caption := Caption;
    Step.Title := stdTourOverviewTitle;
    Step.Text := stdTourOverviewText;
    Step.Task := stdTourOverviewHint;
  end
  else
  begin
    Step := FSteps[FIndex];
    First := FIndex;
    while (First > 0) and (FSteps[First - 1].Chapter = Step.Chapter) do
      Dec(First);
    Last := FIndex;
    while (Last < High(FSteps)) and (FSteps[Last + 1].Chapter = Step.Chapter) do
      Inc(Last);
    lbHead.Caption := Format(stdTourStep, [FIndex - First + 1,
      Last - First + 1]);
    btBack.Enabled := FIndex > First;
    btNext.Caption := IfThen(FIndex = Last, stdTourFinish, stdTourNext);
  end;
  lbTitle.Caption := Step.Title;
  lbText.Caption := Step.Text;
  lbCode.Caption := Step.Code;
  lbCode.Visible := Step.Code <> '';
  lbTask.Caption := Step.Task;
  lbTask.Visible := Step.Task <> '';
  lbTaskHead.Visible := lbTask.Visible and (FIndex >= 0);
  btAction.Visible := Step.Action <> taNone;
  if btAction.Visible then
    btAction.Caption := LoadResString(Actions[Step.Action]);
  lbDone.Visible := Step.Check <> tcNone;
  for I := 0 to High(FCells) do
    FCells[I].Free;
  FCells := nil;
  if Step.HasTable then
    FillTable;
  sbPage.VertScrollBar.Position := 0;
  UpdateState;
  Arrange;
end;

procedure TFormTour.FillTable;
var
  Row, Text: string;
  Cell: TLabel;
begin
  for Row in string(stdTourTable).Split(['~']) do
    for Text in Row.Split(['|']) do
    begin
      Cell := TLabel.Create(Self);
      Cell.Parent := sbPage;
      Cell.AutoSize := False;
      Cell.WordWrap := True;
      Cell.ShowAccelChar := False;
      Cell.Caption := Text;
      if (Length(FCells) < ColumnCount) or (Length(FCells) mod ColumnCount = 0)
      then
        Cell.Font.Style := [fsBold];
      FCells := FCells + [Cell];
    end;
end;

// The height of every text depends on the language and the width of the panel
procedure TFormTour.Arrange;
var
  Y, Margin, Gap, W, ColumnWidth, RowHeight, I, X: Integer;
  C: TTourChapter;

  procedure Place(ALabel: TLabel; ALeft, AWidth: Integer);
  var
    R: TRect;
    Flags: Cardinal;
  begin
    R := Rect(0, 0, AWidth, 0);
    Canvas.Font := ALabel.Font;
    Flags := DT_CALCRECT or DT_WORDBREAK or DT_NOPREFIX;
    DrawText(Canvas.Handle, PChar(ALabel.Caption), -1, R, Flags);
    ALabel.SetBounds(ALeft, Y, AWidth, R.Bottom);
  end;

begin
  if FSteps = nil then
    Exit;
  Margin := ScaleValue(16);
  Gap := ScaleValue(12);
  // there is always enough space for the scroll bar
  W := sbPage.Width - 2 * Margin - GetSystemMetrics(SM_CXVSCROLL);
  if W < ScaleValue(100) then
    Exit;
  sbPage.DisableAlign;
  try
    Y := ScaleValue(8) - sbPage.VertScrollBar.Position;
    Place(lbTitle, Margin, W);
    Inc(Y, lbTitle.Height + Gap);
    Place(lbText, Margin, W);
    Inc(Y, lbText.Height + Gap);
    if FIndex < 0 then
      for C := Low(C) to High(C) do
      begin
        FChapters[C].SetBounds(Margin, Y, W - ScaleValue(24), ScaleValue(33));
        FMarks[C].SetBounds(Margin + W - ScaleValue(16), Y + ScaleValue(9),
          ScaleValue(16), ScaleValue(16));
        Inc(Y, ScaleValue(33) + ScaleValue(8));
      end;
    if FCells <> nil then
    begin
      ColumnWidth := (W - 2 * ScaleValue(8)) div ColumnCount;
      RowHeight := 0;
      for I := 0 to High(FCells) do
      begin
        X := Margin + (I mod ColumnCount) * (ColumnWidth + ScaleValue(8));
        Place(FCells[I], X, ColumnWidth);
        if FCells[I].Height > RowHeight then
          RowHeight := FCells[I].Height;
        if I mod ColumnCount = ColumnCount - 1 then
        begin
          Inc(Y, RowHeight + ScaleValue(8));
          RowHeight := 0;
        end;
      end;
      Inc(Y, Gap);
    end;
    if lbCode.Visible then
    begin
      Place(lbCode, Margin, W);
      Inc(Y, lbCode.Height + Gap);
    end;
    if lbTaskHead.Visible then
    begin
      Place(lbTaskHead, Margin, W);
      Inc(Y, lbTaskHead.Height + ScaleValue(4));
    end;
    if lbTask.Visible then
    begin
      Place(lbTask, Margin, W);
      Inc(Y, lbTask.Height + Gap);
    end;
    if btAction.Visible then
    begin
      btAction.SetBounds(Margin, Y, ScaleValue(180), ScaleValue(25));
      Inc(Y, btAction.Height + Gap);
    end;
    Place(lbDone, Margin, W);
  finally
    sbPage.EnableAlign;
  end;
end;

procedure TFormTour.FormResize(Sender: TObject);
begin
  Arrange;
end;

function TFormTour.CheckStep: Boolean;
var
  IsRunFinished: Boolean;
begin
  Result := False;
  IsRunFinished := FRuns > FRunsBefore;
  case FSteps[FIndex].Check of
    tcEmpty:
      Result := (Programhandler.Count = 0) and (Programhandler.Filename = '');
    tcMessage:
      Result := ReadParam(FindCommand(IdMessage), 'Text') <> '';
    tcRun:
      Result := IsRunFinished and (FindCommand(IdMessage) >= 0);
    tcChanged:
      Result := (ReadParam(FindCommand(IdMessage), 'Text') <> '') and
        (GetProgramText <> FText);
    tcVariable:
      Result := HasVariable;
    tcRunVariable:
      Result := IsRunFinished and UsesVariable;
    tcSaved:
      Result := IsScriptFilename(Programhandler.Filename) and
        not Programhandler.Modified and FileExists(Programhandler.Filename);
    tcExtensionDialog:
      Result := Screen.ActiveForm is TFormAskInputs;
    tcExtensionList:
      Result := Screen.ActiveForm is TFormExtensionList;
    tcExtensionCreated:
      Result := DirectoryExists(FExtensionFolder);
    tcOwnDialog:
      Result := (Screen.ActiveForm is TFormAskInputs) and
        SameText(Programhandler.Filename, ExtensionTestFile(FExtensionFolder));
    tcCommandOpen:
      Result := SameText(Programhandler.Filename,
        ExtensionCommandFile(FExtensionFolder));
    tcTextChanged:
      Result := (FExtensionFolder <> '') and not HasExampleText(FExtensionFolder);
    tcTestRun:
      Result := IsRunFinished and SameText(FLastRun,
        ExtensionTestFile(FExtensionFolder));
    tcInput:
      Result := Trim(ReadParam(FindCommand(IDINPUT), 'Varname')) <> '';
    tcInputRun:
      Result := IsRunFinished and UsesInput;
    tcResultRun:
      // without the variable there would be an error
      Result := IsRunFinished and (FindCommand(IDINPUT) >= 0) and
        (FindCommand(IDRESULT) >= 0);
    tcPasswords:
      Result := Screen.ActiveForm is TFormSecretList;
    tcSchedule:
      Result := Screen.ActiveForm is TFormScheduleList;
    tcAiServices:
      Result := Screen.ActiveForm is TFormAiServiceList;
    tcAiAccess:
      Result := Screen.ActiveForm is TFormApprovalList;
  end;
end;

procedure TFormTour.UpdateState;
begin
  if FIndex < 0 then
    Exit;
  FIsDone := FIsDone or CheckStep;
  if FIsDone then
    lbDone.Caption := #$2713' ' + stdTourDone
  else
    lbDone.Caption := stdTourOpen;
  if FIsDone then
    lbDone.Font.Color := clGreen
  else
    lbDone.Font.Color := clGrayText;
  btAction.Enabled := not Programhandler.IsRun and
    (not(FSteps[FIndex].Action in [taOpenTest, taOpenCommand]) or
    FileExists(ActionFile));
end;

// Windows and changes of the program are noticed without the main window
procedure TFormTour.TimerTimer(Sender: TObject);
begin
  if Visible then
    UpdateState;
end;

function TFormTour.ActionFile: string;
begin
  Result := '';
  if (FIndex < 0) or (FExtensionFolder = '') then
    Exit;
  case FSteps[FIndex].Action of
    taOpenTest:
      Result := ExtensionTestFile(FExtensionFolder);
    taOpenCommand:
      Result := ExtensionCommandFile(FExtensionFolder);
  end;
end;

procedure TFormTour.btActionClick(Sender: TObject);
begin
  if Assigned(FOnAction) then
    FOnAction(FSteps[FIndex].Action, ActionFile);
end;

procedure TFormTour.btBackClick(Sender: TObject);
begin
  ShowStep(FIndex - 1);
end;

procedure TFormTour.btNextClick(Sender: TObject);
var
  C: TTourChapter;
begin
  C := FSteps[FIndex].Chapter;
  if (FIndex < High(FSteps)) and (FSteps[FIndex + 1].Chapter = C) then
    ShowStep(FIndex + 1)
  else
  begin
    if not IsChapterDone(C) then
      WriteSetting(DoneValue, (ReadSetting(DoneValue) + ',' + ChapterIds[C])
        .TrimLeft([',']));
    ShowStep(-1);
  end;
end;

procedure TFormTour.btOverviewClick(Sender: TObject);
begin
  ShowStep(-1);
end;

procedure TFormTour.btHideClick(Sender: TObject);
begin
  if Assigned(FOnHide) then
    FOnHide(Self);
end;

procedure TFormTour.ProgramFinished(const AFilename: string;
  AHasError: Boolean);
begin
  if AHasError then
    Exit;
  Inc(FRuns);
  FLastRun := AFilename;
  UpdateState;
end;

procedure TFormTour.ExtensionCreated(const AFolder: string);
begin
  FExtensionFolder := AFolder;
  WriteSetting(ExtensionValue, AFolder);
  UpdateState;
end;

end.
