(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Readable script format (*.ms), see doc/ideas/script-format.md.

The unit only translates between the old format (*.jmk), the new format and a
list of commands with parameters. It does not know TProgram or the plugins.
Short names, default values and paths are taken from descriptions: built in
for the internal commands, *.commands files for the plugins.

The writer reads back every command. If the result is different, the command
is written with its original names, so nothing is lost without notice.
-----------------------------------------------------------------------------*)

unit msScriptFormat;

interface

uses
  System.Classes, System.SysUtils, System.Generics.Collections;

const
  ScriptFileExt = '.ms';
  ScriptFormatVersion = 5;

type
  EScriptError = class(Exception)
  private
    FLine: Integer;
    FDetail: string;
  public
    constructor CreateLine(ALine: Integer; const AMessage: string);
    property Detail: string read FDetail; // message without the line
    property Line: Integer read FLine; // starting with 1
  end;

  // A command needs an extension which is not installed
  EMissingExtension = class(EScriptError)
  public
    ExtensionName: string;
  end;

  TScriptParam = record
    Name: string;
    Value: string;
  end;

  // One command with its original names, the same content as in the old format
  TScriptCommand = class
  private
    FParams: TList<TScriptParam>;
  public
    Identifier: string;
    Disabled: Boolean;
    IgnoreError: Boolean;
    WarningsAreErrors: Boolean;
    SaveResult: string; // variable for the result of the command
    HasCaption: Boolean;
    Caption: string;
    Line: Integer; // position in the file, starting with 1
    WrittenShort: Boolean; // result of the last WriteScript
    WrittenLine: Integer; // first line in the last WriteScript
    constructor Create;
    destructor Destroy; override;
    procedure AddParam(const AName, AValue: string);
    function FindParam(const AName: string; out AValue: string): Boolean;
    property Params: TList<TScriptParam> read FParams;
  end;

  TExtensionFolder = class;

  TScriptProgram = class(TObjectList<TScriptCommand>)
  private
    FUsed: TArray<TExtensionFolder>;
    procedure ReadText(const AUsed: TArray<TExtensionFolder>; AHeadOnly: Boolean;
      const AText, ABaseDir: string);
  public
    // Adds the extension of the command "use". Raises an exception if there is none
    procedure UseExtension(const AFolder: string);
    // Only the commands which describe the script, up to the first other one
    procedure ReadHead(const AText, ABaseDir: string);
    // Extensions which are named in the script
    property Used: TArray<TExtensionFolder> read FUsed;
    procedure ReadOld(ALines: TStrings);
    procedure WriteOld(ALines: TStrings);
    // ABaseDir: folder of the script, start of relative paths
    procedure ReadScript(const AText, ABaseDir: string);
    function WriteScript(const ABaseDir: string): string;
  end;

  TParamKind = (pkText, pkPath, pkName, pkInt, pkBool, pkEnum,
    pkLines, pkTexts, pkPaths, pkPathPairs, pkTextPairs, pkSimple,
    pkTextLines); // like pkLines, but one line is written in quotes

  TParamValue = record
    Text: string;
    Items: TArray<string>;
    Targets: TArray<string>; // only pairs
  end;

  TParamDescription = class
  public
    ShortName: string; // empty = main value
    Hidden: Boolean; // no short name, only written if it is not the default
    Original: string; // name of the parameter, or of the counter of a list
    ItemPrefix, TargetPrefix: string; // lists: name without the number
    Kind: TParamKind;
    Default: string;
    HasOld: Boolean;
    Old: string; // value if it is missing in an old script
    Names, Values: TArray<string>; // pkBool: values for false, true / pkEnum
    Help: string;
    function IsList: Boolean;
    function IsPairs: Boolean;
  end;

  TCommandDescription = class
  public
    Name: string;
    Identifier: string;
    ResultText: string; // what the command returns, empty: nothing
    Help: string; // what the command does
    Example: string; // lines of a script
    AutoCaption: Boolean; // the command creates its caption itself
    Captions: TArray<string>; // default caption, followed by former ones
    Fixed: TList<TScriptParam>;
    FixedPosition: Integer; // number of the parameters in front of them
    Params: TObjectList<TParamDescription>;
    constructor Create;
    destructor Destroy; override;
    function MainIndex: Integer;
    function IndexOf(const AShortName: string): Integer;
    function IndexOfOriginal(const AName: string): Integer;
  end;

  TCommandDescriptions = class(TObjectList<TCommandDescription>)
  public
    // AOnlyHelp: explanations of commands which exist already
    procedure LoadFromStrings(ALines: TStrings; const ASource: string;
      AOnlyHelp: Boolean = False);
    procedure LoadFromPlugins;
    function Find(const AName: string): TCommandDescription;
  end;

  // A folder with scripts, each one is a command. See msExtensions
  TExtensionFolder = class
  private
    FCommands: TCommandDescriptions;
    FErrors: TStringList;
  public
    Name: string;
    Folder: string;
    constructor Create;
    destructor Destroy; override;
    property Commands: TCommandDescriptions read FCommands;
    // name of the command=message, for scripts which are not correct
    property Errors: TStringList read FErrors;
  end;

const
  IdUse = 'command.use';
  IdDescription = 'command.description';
  // is followed by the names of the folder and of the script
  ExtensionPrefix = 'extension.';
  // default value of parameters which are left out if they are not given
  NotGiven = #0;

var
  // Are set by msExtensions, this unit does not know the inputs of a script
  OnLoadExtensionFolder: function(const AFolder: string): TExtensionFolder = nil;
  OnGetInstalledExtensions: function: TArray<TExtensionFolder> = nil;

function IsExtensionCommand(const AIdentifier: string): Boolean;
// The extensions of the script (AUsed) have priority over the installed ones.
// AName: with or without the prefix. nil = not found
function FindExtensionFolder(const AUsed: TArray<TExtensionFolder>;
  const AName: string): TExtensionFolder;
function FindExtensionCommand(const AUsed: TArray<TExtensionFolder>;
  const AName: string): TCommandDescription;
// Why the command was not found, empty if it does not look like an extension
function MissingExtensionText(const AUsed: TArray<TExtensionFolder>;
  const AName: string): string;

// Built-in descriptions and the *.commands files of the plugins
function ScriptDescriptions: TCommandDescriptions;
// Only the commands of Make Studio itself
procedure LoadBuiltInDescriptions(AList: TCommandDescriptions);

function IsScriptFilename(const AFilename: string): Boolean;
function IsScriptText(ALines: TStrings): Boolean;
function IsRelativePath(const S: string): Boolean;
function ResolvePath(const S, ABaseDir: string): string;
// Possible name of a variable
function IsName(const S: string): Boolean;
// Name in the readable format, or the identifier if there is none
function ShortCommandName(AProgram: TScriptProgram;
  ACommand: TScriptCommand): string;
// What the command returns. AIsKnown = False: there is no description
function CommandResultText(AProgram: TScriptProgram; ACommand: TScriptCommand;
  out AIsKnown: Boolean): string;

// Loads both formats
// AUsed: only for the new format, as if the script would use them
procedure LoadScriptFile(AProgram: TScriptProgram; const AFilename: string;
  const AUsed: TArray<TExtensionFolder> = nil);
// Only the new format, see TScriptProgram.ReadHead
procedure LoadScriptHead(AProgram: TScriptProgram; const AFilename: string);
procedure SaveScriptText(const AText, AFilename: string);
// A text in the new format which is not saved is used instead of the file
procedure SetUnsavedScript(const AFilename, AText: string);
function ScriptExists(const AFilename: string): Boolean;
procedure LoadScriptLines(ALines: TStrings; const AFilename: string);
// Raises an exception if the lines cannot be saved in the old format
procedure CheckOldFormat(ALines: TStrings);
// The extension of the target decides about the format
procedure ConvertScriptFile(const ASource, ATarget: string);

resourcestring
  stdScriptErrLine = 'Line %d: %s';
  stdScriptErrHeader = 'The first line must be "makestudio %d"';
  stdScriptErrVersion =
    'Format %d is newer than this version of Make Studio supports';
  stdScriptErrEncoding = 'The file "%s" is not valid UTF-8';
  stdScriptErrQuote = 'The closing quote is missing';
  stdScriptErrNeedQuotes = 'Text must be written in double quotes: %s';
  stdScriptErrValue = 'A value is missing';
  stdScriptErrUnexpected = 'Unexpected text: %s';
  stdScriptErrBlockEnd = 'The closing %s of the text is missing';
  stdScriptErrBlockIndent =
    'The line must be indented at least as far as the closing quotes';
  stdScriptErrListEnd = 'The closing "]" of the list is missing';
  stdScriptErrListComment = 'Comments are not possible inside of a list';
  stdScriptErrNoCommand = '"%s:" does not belong to a command';
  stdScriptErrParam = 'Unknown parameter "%s" of the command "%s"';
  stdScriptErrTwice = 'The parameter "%s" is given twice';
  stdScriptErrUsedTwice = 'The extension "%s" is already used';
  stdScriptErrNoMain = 'The command "%s" has no main value';
  stdScriptErrNumber = 'A whole number is expected instead of "%s"';
  stdScriptErrBool = '"true" or "false" is expected instead of "%s"';
  stdScriptErrEnum = '"%s" is not possible here. Possible values: %s';
  stdScriptErrNoList = 'A list is not possible here';
  stdScriptErrList = 'A list in [ ] is expected';
  stdScriptErrForEach =
    'Expected: name of a variable, list in [ ], files("...") or folders("...")';
  stdScriptErrPair = 'Expected: "source" -> "target"';
  stdScriptErrNoResult = 'The command "%s" has no result';
  stdScriptErrOnError = '"on-error:" can only be "continue"';
  stdScriptErrWarnings = '"warnings:" can only be "errors"';
  stdScriptErrName = 'The name of a variable is expected';
  stdScriptErrOperator = 'Unknown operator "%s"';
  stdScriptErrExpected = '"%s" is expected';
  stdScriptErrSecret = 'The password must not be in the script. ' +
    'Write "secret %s from" and the name of the stored password';
  stdScriptErrDecimal = 'Decimal numbers must be written in quotes: %s';
  stdScriptErrOldEnd = '"end" without "begin"';
  stdScriptErrOldOpen = '"end" is missing';
  stdScriptErrWrite = 'The command "%s" cannot be written in this format';
  stdScriptErrLineBreak =
    'The command "%s" contains line breaks, the old format does not support them';
  stdScriptErrDescription = '%s, line %d: %s';
  stdScriptErrExists = 'The file "%s" already exists';
  stdScriptErrNoExtension = 'The plugin or extension "%s" is not installed ' +
    '(command "%s"). Extensions: Extra / Extensions or "ms /extension search"';
  stdScriptErrNoExtensionCommand = 'The extension "%s" has no command "%s"';
  stdScriptErrUseVariable = 'Variables are not possible here: %s';

implementation

uses
  System.StrUtils, System.Math, msCommandHelp, msProgramFolders;

const
  OldVersionLine = '{796D9287-1850-46A8-9C28-24E627FBC446} Version=3';
  Header = 'makestudio';
  // the same as in the editor: the folder of a package (*.dpk), else nothing
  PackageFolder = '@package-folder';

  IdIf = 'block.if';
  IdWhile = 'block.while';
  IdFor = 'block.for';
  IdForEach = 'block.foreach';
  IdSetList = 'command.setlist';
  IdInput = 'command.input';
  IdResult = 'command.result';
  IdSecret = 'command.secret';
  IdTry = 'block.try';
  IdElse = 'block.else';
  IdExcept = 'block.except';
  IdFinally = 'block.finally';
  IdEnd = 'block.end';
  IdComment = 'command.comment';

  CmdForEach = 'for each'; // is found by ReadFor, not by its first word
  CmdSet = 'set';
  CmdSetList = 'set list'; // is found by ReadSet
  CmdCount = 'count';
  CmdNow = 'now';
  CmdFileVersion = 'file-version';
  CmdComment = '#';

  // in the order of TBlockCondition1
  Conditions: array [0 .. 9] of string = ('=', '>', '<', '>=', '<=', '<>',
    'contains', 'not-contains', 'file-exists', 'path-exists');
  FirstExistsCondition = 8;

  // in the order of TForEachSource: variable, list, files, folders
  EachVariable = 0;
  EachList = 1;
  EachFunctions: array [2 .. 3] of string = ('files', 'folders');

  SetValues = 'hidden=DataType, int, default=0'#10 +
    'hidden=Value, text'#10 +
    'hidden=Append, bool(0|1), default=0'#10;
  SetFormats = 'hidden=Versionfilename, text'#10 +
    'hidden=DateTimeFormat, text, default=YYYY-MM-DD HH:MM:SS'#10 +
    'hidden=VersionFormat, text, default=%V1.%V2.%V3.%V4'#10;

  // The commands with a special first line (set, if, ...) are only described
  // as far as their parameters are concerned, see WriteHead and TScriptReader
  BuiltInDescriptions =
    '[#]'#10'type=command.comment'#10'main=Value, text'#10 +
    '[if]'#10'type=block.if'#10'hidden=Condition, int'#10 +
    'hidden=Varname, text'#10'hidden=Value, text'#10 +
    '[while]'#10'type=block.while'#10'hidden=Condition, int'#10 +
    'hidden=Varname, text'#10'hidden=Value, text'#10 +
    '[for]'#10'type=block.for'#10'hidden=Varname, text'#10 +
    'hidden=StartValue, int'#10'hidden=EndValue, int'#10 +
    '[for each]'#10'type=block.foreach'#10'hidden=Varname, text'#10 +
    'hidden=Source, int, default=0'#10'hidden=Value, text'#10 +
    'subfolders=Subfolders, bool(0|1), default=0'#10 +
    'only-new=OnlyNew, path, default='#10 +
    'key=Key, text, default='#10 +
    'forget-missing=ForgetMissing, bool(0|1), default=0'#10 +
    'min-age=MinAge, int, default=0'#10 +
    'keep-going=KeepGoing, bool(0|1), default=0'#10 +
    'hidden=EntryCount/Entry#, texts'#10 +
    '[else]'#10'type=block.else'#10 +
    '[end]'#10'type=block.end'#10 +
    '[try]'#10'type=block.try'#10 +
    '[except]'#10'type=block.except'#10 +
    '[finally]'#10'type=block.finally'#10 +
    '[raise]'#10'type=command.raise'#10'main=Message, text'#10 +
    'code=Code, int, default=1'#10 +
    '[warning]'#10'type=command.warning'#10'main=Message, text'#10 +
    '[description]'#10'type=command.description'#10'main=Value, text'#10 +
    '[use]'#10'type=command.use'#10'main=Filename, path'#10 +
    '[include]'#10'type=block.include'#10'main=Filename, path'#10 +
    '[run]'#10'type=command.run'#10'main=Filename, path'#10 +
    'inputs=InputCount/InputName#/InputValue#, text-pairs'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    '[program]'#10'type=command.program'#10'main=Filename, text'#10 +
    'arguments=ArgumentCount/Argument#, texts'#10 +
    'inputs=InputCount/InputName#/InputValue#, text-pairs'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'find-messages=FindMessages, bool(0|1), default=0'#10 +
    'result=Output of the program'#10 +
    '[python]'#10'type=command.python'#10'main=CodeLineCount/CodeLine#, lines'#10 +
    'version=Version, text, default='#10 +
    'inputs=InputCount/InputName#/InputValue#, text-pairs'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'find-messages=FindMessages, bool(0|1), default=0'#10 +
    'result=Output of the program'#10 +
    '[python-file]'#10'type=command.pythonfile'#10'main=Filename, path'#10 +
    'version=Version, text, default='#10 +
    'inputs=InputCount/InputName#/InputValue#, text-pairs'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'find-messages=FindMessages, bool(0|1), default=0'#10 +
    'result=Output of the program'#10 +
    '[powershell]'#10'type=command.powershell'#10'main=CodeLineCount/CodeLine#, lines'#10 +
    'version=Version, int, default=5'#10 +
    'inputs=InputCount/InputName#/InputValue#, text-pairs'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'find-messages=FindMessages, bool(0|1), default=0'#10 +
    'result=Output of the program'#10 +
    '[powershell-file]'#10'type=command.powershellfile'#10'main=Filename, path'#10 +
    'version=Version, int, default=5'#10 +
    'inputs=InputCount/InputName#/InputValue#, text-pairs'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'find-messages=FindMessages, bool(0|1), default=0'#10 +
    'result=Output of the program'#10 +
    '[ai.ask]'#10'type=command.aiask'#10 +
    'main=TaskLineCount/TaskLine#, text-lines'#10 +
    'text=TextLineCount/TextLine#, text-lines'#10 +
    'file=Filename, path, default='#10 +
    'save-as=SaveAs, path, default='#10 +
    'service=Service, text, default='#10 +
    'model=Model, text, default='#10 +
    'max-size=MaxSize, int, default=200000'#10 +
    'timeout=Timeout, int, default=300'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'result=Answer of the AI'#10 +
    '[ai.extract]'#10'type=command.aiextract'#10 +
    'main=TaskLineCount/TaskLine#, text-lines'#10 +
    'text=TextLineCount/TextLine#, text-lines'#10 +
    'file=Filename, path, default='#10 +
    'fields=FieldLineCount/FieldLine#, text-lines'#10 +
    'list=IsList, bool(0|1), default=0'#10 +
    'service=Service, text, default='#10 +
    'model=Model, text, default='#10 +
    'max-size=MaxSize, int, default=200000'#10 +
    'timeout=Timeout, int, default=300'#10 +
    'results=ResultCount/ResultName#/ResultVariable#, text-pairs'#10 +
    'result=JSON with the fields'#10 +
    '[save-log]'#10'type=jvcsmak.savelog'#10'main=Filename, path'#10 +
    '[set]'#10'type=jvcsmak.setvariable'#10'fixed=Operation=0'#10 +
    'hidden=Varname, text'#10 + SetValues + SetFormats +
    'replace-vars=ReplaceVars, bool(0|1), old=0, default=1'#10 +
    '[set list]'#10'type=command.setlist'#10 +
    'hidden=Append, bool(0|1), default=0'#10'hidden=Varname, text'#10 +
    'hidden=Source, int, default=1'#10'hidden=Value, text'#10 +
    'subfolders=Subfolders, bool(0|1), default=0'#10 +
    'hidden=EntryCount/Entry#, texts'#10 +
    '[now]'#10'type=jvcsmak.setvariable'#10'fixed=Operation=5'#10 +
    'hidden=Varname, text'#10 + SetValues + SetFormats +
    'replace-vars=ReplaceVars, bool(0|1), default=0'#10 +
    '[file-version]'#10'type=jvcsmak.setvariable'#10'fixed=Operation=6'#10 +
    'hidden=Varname, text'#10 + SetValues +
    'hidden=Versionfilename, text'#10 +
    'hidden=DateTimeFormat, text, default=YYYY-MM-DD HH:MM:SS'#10 +
    'format=VersionFormat, text, default=%V1.%V2.%V3.%V4'#10 +
    'replace-vars=ReplaceVars, bool(0|1), default=0'#10 +
    '[input]'#10'type=command.input'#10'hidden=Varname, text'#10 +
    'hidden=HasDefault, bool(0|1), default=0'#10'hidden=Value, text'#10 +
    'type=DataType, enum(text=text|number=number|bool=bool|file=file|' +
    'folder=folder|lines=lines), default=text'#10'description=Description, text'#10 +
    'values=ValueCount/Value#, texts'#10 +
    '[result]'#10'type=command.result'#10'hidden=Varname, text'#10 +
    'description=Description, text'#10 +
    '[secret]'#10'type=command.secret'#10'hidden=Varname, text'#10 +
    'hidden=SecretName, text'#10'user=UserVariable, name'#10 +
    'description=Description, text'#10 +
    'optional=Optional, bool(0|1), default=0'#10 +
    '[increment]'#10'type=jvcsmak.setvariable'#10'fixed=Operation=1'#10 +
    'main=Varname, name'#10 + SetValues + SetFormats +
    'hidden=ReplaceVars, bool(0|1), default=0'#10 +
    '[decrement]'#10'type=jvcsmak.setvariable'#10'fixed=Operation=2'#10 +
    'main=Varname, name'#10 + SetValues + SetFormats +
    'hidden=ReplaceVars, bool(0|1), default=0'#10;

type
  TValueKind = (vkString, vkBlock, vkBare, vkList);

  TScriptValue = record
    Kind: TValueKind;
    Text: string;
    Items: TArray<string>;
    Targets: TArray<string>;
  end;

  TParamValues = TArray<TParamValue>;

  TScriptReader = class
  private
    FProgram: TScriptProgram;
    FBaseDir: string;
    FLines: TArray<string>;
    FLine: Integer; // index of the current line
    FPos: Integer;
    // command which is still open for parameters
    FCurrent: TScriptCommand;
    FDescription: TCommandDescription;
    FValues: TParamValues;
    FIsSet: TArray<Boolean>;
    FHasOnError: Boolean;
    FHasResult: Boolean;
    FImpliedType: string; // type of the default value of "input"
    FHeadOnly: Boolean;
    FIsFinished: Boolean; // the head is complete
    procedure Error(const AMessage: string);
    procedure MissingExtension(const AName: string);
    function Rest: string;
    procedure SkipSpaces;
    function AtEnd: Boolean;
    function PeekChar: Char;
    function ReadQuoted: string;
    function ReadBare: string;
    function ReadWord(out AIsQuoted: Boolean): string;
    function ReadBlock: TScriptValue;
    function ReadList: TScriptValue;
    function ReadValue: TScriptValue;
    function ReadSimple: string;
    function ReadVariableName: string;
    procedure CheckSimple(const AValue: TScriptValue);
    procedure SetText(const AOriginal, AValue: string);
    procedure SetValue(AIndex: Integer; const AValue: TScriptValue;
      AIsOriginal: Boolean);
    procedure SetDescription(ADescription: TCommandDescription);
    procedure StartCommand(ADescription: TCommandDescription);
    procedure FinishCommand;
    procedure ReadCondition;
    procedure ReadFor;
    procedure ReadForEach;
    procedure ReadEntryList;
    procedure ReadEntryPath(AFunction: Integer);
    procedure ReadInput;
    procedure ReadSecret;
    procedure ReadSet;
    procedure ReadComment(ADisabled: Boolean);
    procedure ReadParam(const AName: string; AIsQuoted: Boolean);
    function HasMainValue: Boolean;
    procedure ReadLine;
  public
    constructor Create(AProgram: TScriptProgram; const ABaseDir: string);
    procedure Read(const AText: string);
  end;

var
  FDescriptions: TCommandDescriptions;

function PossibleDescriptions(AProgram: TScriptProgram;
  ACommand: TScriptCommand): TArray<TCommandDescription>; forward;

{ Helper }

function SplitLines(const AText: string): TArray<string>;
begin
  Result := AText.Replace(#13#10, #10).Replace(#13, #10).Split([#10]);
end;

function SameLines(const A, B: string): Boolean;
begin
  Result := A.Replace(#13#10, #10).Replace(#13, #10) =
    B.Replace(#13#10, #10).Replace(#13, #10);
end;

function IsInteger(const S: string): Boolean;
var
  I, First: Integer;
begin
  First := 1;
  if S.StartsWith('-') then
    First := 2;
  Result := Length(S) >= First;
  for I := First to Length(S) do
    if not CharInSet(S[I], ['0' .. '9']) then
      Exit(False);
end;

function IsBoolWord(const S: string): Boolean;
begin
  Result := SameText(S, 'true') or SameText(S, 'false');
end;

function IsNameChar(C: Char): Boolean;
begin
  Result := CharInSet(C, ['A' .. 'Z', 'a' .. 'z', '0' .. '9', '_', '-', '.']) or
    (Ord(C) >= $C0);
end;

function IsName(const S: string): Boolean;
var
  C: Char;
begin
  Result := S <> '';
  for C in S do
    if not IsNameChar(C) then
      Exit(False);
end;

function IsRelativePath(const S: string): Boolean;
begin
  Result := (S <> '') and not CharInSet(S[1], ['%', '\', '/']) and
    not S.StartsWith('$(') and not((Length(S) > 1) and (S[2] = ':')) and
    not S.Contains('://');
end;

function ResolvePath(const S, ABaseDir: string): string;
begin
  if IsRelativePath(S) and (ABaseDir <> '') then
    Result := ExpandFileName(IncludeTrailingPathDelimiter(ABaseDir) + S)
  else
    Result := S;
end;

// Path starting at the script, up to two folders above it. All others stay
// absolute, for example if only the drive is the same
function MakeRelativePath(const S, ABaseDir: string): string;
var
  Dir, Up, Path: string;
  I: Integer;
begin
  Result := S;
  if (ABaseDir = '') or (S = '') or CharInSet(S[1], ['%', '$']) or
    IsRelativePath(S) or (ExpandFileName(S) <> S) then
    Exit;
  Dir := ExcludeTrailingPathDelimiter(ABaseDir);
  Up := '';
  for I := 0 to 2 do
  begin
    Path := '';
    if SameText(S, Dir) then
      Path := IfThen(Up = '', '.', ExcludeTrailingPathDelimiter(Up))
    else if StartsText(Dir + '\', S) and (Length(S) > Length(Dir) + 1) then
      Path := Up + Copy(S, Length(Dir) + 2);
    if Path <> '' then
    begin
      if not IsRelativePath(Path) then
        Path := '.\' + Path; // the name of the folder starts with a variable
      if SameText(ResolvePath(Path, ABaseDir), S) then
        Result := Path;
      Exit;
    end;
    Dir := ExcludeTrailingPathDelimiter(ExtractFileDir(Dir));
    if Length(Dir) <= Length(ExtractFileDrive(Dir)) then
      Exit;
    Up := Up + '..\';
  end;
end;

function Quote(const S: string): string;
begin
  Result := '"' + S.Replace('"', '""') + '"';
end;

function IsOnlyQuotes(const S: string): Boolean;
begin
  Result := (S <> '') and (S.Replace('"', '') = '');
end;

function RenderBlock(const ALines: TArray<string>): string;
var
  Fence, Line: string;
begin
  Fence := '"""';
  for Line in ALines do
    while Line.Contains(Fence) do
      Fence := Fence + '"';
  Result := Fence + #10;
  for Line in ALines do
    if Line = '' then
      Result := Result + #10
    else
      Result := Result + '  ' + Line + #10;
  Result := Result + '  ' + Fence;
end;

function RenderText(const S: string): string;
begin
  // only quotes could be taken for the start of a longer text
  if (S.IndexOfAny([#10, #13]) >= 0) or IsOnlyQuotes(S) then
    Result := RenderBlock(SplitLines(S))
  else
    Result := Quote(S);
end;

// Text, whole number, true or false
function RenderSimple(const S: string): string;
begin
  if IsInteger(S) or IsBoolWord(S) then
    Result := S
  else
    Result := RenderText(S);
end;

// Indent the following lines, empty lines stay empty
function IndentLines(const S: string): string;
begin
  Result := S.Replace(#10, #10'  ').Replace(#10'  '#10, #10#10)
    .Replace(#10'  '#10, #10#10);
end;

{ EScriptError }

constructor EScriptError.CreateLine(ALine: Integer; const AMessage: string);
begin
  CreateFmt(stdScriptErrLine, [ALine, AMessage]);
  FLine := ALine;
  FDetail := AMessage;
end;

{ TScriptCommand }

constructor TScriptCommand.Create;
begin
  inherited Create;
  FParams := TList<TScriptParam>.Create;
end;

destructor TScriptCommand.Destroy;
begin
  FParams.Free;
  inherited;
end;

procedure TScriptCommand.AddParam(const AName, AValue: string);
var
  P: TScriptParam;
begin
  P.Name := AName;
  P.Value := AValue;
  FParams.Add(P);
end;

function TScriptCommand.FindParam(const AName: string;
  out AValue: string): Boolean;
var
  P: TScriptParam;
begin
  // case-sensitive, because many plugins compare the names like this
  for P in FParams do
    if P.Name = AName then
    begin
      AValue := P.Value;
      Exit(True);
    end;
  AValue := '';
  Result := False;
end;

{ TParamDescription }

function TParamDescription.IsList: Boolean;
begin
  Result := Kind in [pkLines, pkTextLines, pkTexts, pkPaths, pkPathPairs,
    pkTextPairs];
end;

function TParamDescription.IsPairs: Boolean;
begin
  Result := Kind in [pkPathPairs, pkTextPairs];
end;

{ TCommandDescription }

constructor TCommandDescription.Create;
begin
  inherited Create;
  AutoCaption := True;
  Fixed := TList<TScriptParam>.Create;
  Params := TObjectList<TParamDescription>.Create;
end;

destructor TCommandDescription.Destroy;
begin
  Fixed.Free;
  Params.Free;
  inherited;
end;

function TCommandDescription.MainIndex: Integer;
var
  I: Integer;
begin
  for I := 0 to Params.Count - 1 do
    if (Params[I].ShortName = '') and not Params[I].Hidden then
      Exit(I);
  Result := -1;
end;

function TCommandDescription.IndexOf(const AShortName: string): Integer;
var
  I: Integer;
begin
  for I := 0 to Params.Count - 1 do
    if (AShortName <> '') and SameText(Params[I].ShortName, AShortName) then
      Exit(I);
  Result := -1;
end;

function TCommandDescription.IndexOfOriginal(const AName: string): Integer;
var
  I: Integer;
begin
  for I := 0 to Params.Count - 1 do
    if SameText(Params[I].Original, AName) then
      Exit(I);
  Result := -1;
end;

{ TCommandDescriptions }

// ; comment
// [short name of the command]
// type=identifier of the command
// result=...                    what the command returns, if it does
// fixed=Name=Value              parameter with a fixed value
// caption=default|former|...    if missing, the command creates it itself
// main=...                      main value behind the name of the command
// hidden=...                    parameter without a short name
// short name=...                all others
//
// The parameters are passed to the plugin in this order. It can be important,
// it should be the same as in the plugin.
//
// A parameter is: Name, kind[, old=value][, default=value]
// The name of lists is: Counter/Item#[/Target#]
//
// Behind the parameters, for people and AI tools:
// help=what the command does
// help.main=main value
// help.name=parameter
// example=line of a script, can be repeated
procedure TCommandDescriptions.LoadFromStrings(ALines: TStrings;
  const ASource: string; AOnlyHelp: Boolean);
var
  I: Integer;
  Command: TCommandDescription;

  procedure Fail(const AMessage: string);
  begin
    raise Exception.CreateFmt(stdScriptErrDescription,
      [ASource, I + 1, AMessage]);
  end;

  // Returns the text in front of the separator and removes both
  function Cut(var S: string; const ASeparator: string): string;
  var
    P: Integer;
  begin
    P := Pos(ASeparator, S);
    if P = 0 then
      P := Length(S) + 1;
    Result := Trim(Copy(S, 1, P - 1));
    S := TrimLeft(Copy(S, P + Length(ASeparator)));
  end;

  procedure AddParam(const AKey: string; AText: string);
  const
    Kinds: array [TParamKind] of string = ('text', 'path', 'name', 'int',
      'bool', 'enum', 'lines', 'texts', 'paths', 'path-pairs',
      'text-pairs', 'simple', 'text-lines');
  var
    P: TParamDescription;
    KindName, Args, Entry, S: string;
    Parts: TArray<string>;
    Index: Integer;
  begin
    P := TParamDescription.Create;
    Command.Params.Add(P);
    P.Hidden := AKey = 'hidden';
    if (AKey <> 'main') and not P.Hidden then
      P.ShortName := AKey;

    Parts := Cut(AText, ',').Split(['/']);
    P.Original := Parts[0];

    Args := '';
    if StartsText('bool(', AText) or StartsText('enum(', AText) then
    begin
      KindName := Cut(AText, '(');
      Args := Cut(AText, ')');
      Cut(AText, ',');
    end
    else
      KindName := Cut(AText, ',');
    Index := IndexStr(KindName, Kinds);
    if Index < 0 then
      Fail(Format(stdScriptErrUnexpected, [KindName]));
    P.Kind := TParamKind(Index);

    if P.IsList then
    begin
      if Length(Parts) <> 2 + Ord(P.IsPairs) then
        Fail(stdScriptErrList);
      P.ItemPrefix := Parts[1].Replace('#', '');
      if P.IsPairs then
        P.TargetPrefix := Parts[2].Replace('#', '');
    end;

    if P.Kind = pkBool then
    begin
      P.Values := Args.Split(['|']);
      if Length(P.Values) <> 2 then
        Fail(Format(stdScriptErrUnexpected, [Args]));
    end
    else if P.Kind = pkEnum then
      for Entry in Args.Split(['|']) do
      begin
        S := Entry;
        P.Names := P.Names + [Cut(S, '=')];
        P.Values := P.Values + [Trim(S)];
      end;

    P.HasOld := AText.StartsWith('old=');
    if P.HasOld then
    begin
      System.Delete(AText, 1, 4);
      P.Old := Cut(AText, ',');
    end;
    if AText.StartsWith('default=') then
      P.Default := Copy(AText, 9)
    else if AText <> '' then
      Fail(Format(stdScriptErrUnexpected, [AText]));
  end;

  procedure AddHelp(AName: string; const AText: string);
  var
    Index: Integer;
  begin
    if AName = 'main' then
      Index := Command.MainIndex
    else
      Index := Command.IndexOf(AName);
    if Index < 0 then
      Fail(Format(stdScriptErrParam, [AName, Command.Name]));
    Command.Params[Index].Help := AText;
  end;

var
  S, Key: string;
  F: TScriptParam;
begin
  Command := nil;
  for I := 0 to ALines.Count - 1 do
  begin
    S := ALines[I];
    if (Trim(S) = '') or S.StartsWith(';') then
      Continue;
    if S.StartsWith('[') then
    begin
      Key := Trim(S).Trim(['[', ']']);
      if AOnlyHelp then
      begin
        Command := Find(Key);
        Continue;
      end;
      if Find(Key) <> nil then
        Fail(Format(stdScriptErrTwice, [Key]));
      Command := TCommandDescription.Create;
      Command.Name := Key;
      Add(Command);
      Continue;
    end;
    if (Command = nil) or (Pos('=', S) = 0) then
      Fail(Format(stdScriptErrUnexpected, [S]));
    if S.StartsWith('example=') then
    begin
      // the indentation is kept
      if Command.Example <> '' then
        Command.Example := Command.Example + #10;
      Command.Example := Command.Example + Copy(S, 9);
      Continue;
    end;
    Key := Cut(S, '=');
    if (Key = 'type') and (Command.Identifier = '') then
      Command.Identifier := Trim(S)
    else if Key = 'caption' then
    begin
      Command.AutoCaption := False;
      Command.Captions := S.Split(['|']);
    end
    else if Key = 'result' then
      Command.ResultText := S
    else if Key = 'help' then
      Command.Help := S
    else if Key.StartsWith('help.') then
      AddHelp(Copy(Key, 6), S)
    else if Key = 'fixed' then
    begin
      F.Name := Cut(S, '=');
      F.Value := S;
      Command.Fixed.Add(F);
      Command.FixedPosition := Command.Params.Count;
    end
    else
      AddParam(Key, S);
  end;
end;

procedure TCommandDescriptions.LoadFromPlugins;
var
  Lines: TStringList;
  Filename: string;
begin
  Lines := TStringList.Create;
  try
    for Filename in FindPluginFiles('*.commands') do
    begin
      Lines.LoadFromFile(Filename, TEncoding.UTF8);
      LoadFromStrings(Lines, ExtractFileName(Filename));
    end;
  finally
    Lines.Free;
  end;
end;

function TCommandDescriptions.Find(const AName: string): TCommandDescription;
var
  Item: TCommandDescription;
begin
  for Item in Self do
    if SameText(Item.Name, AName) then
      Exit(Item);
  Result := nil;
end;

procedure LoadBuiltInDescriptions(AList: TCommandDescriptions);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := BuiltInDescriptions;
    AList.LoadFromStrings(Lines, 'internal');
    Lines.Text := BuiltInHelp;
    AList.LoadFromStrings(Lines, 'internal help', True);
  finally
    Lines.Free;
  end;
end;

function ScriptDescriptions: TCommandDescriptions;
var
  New: TCommandDescriptions;
begin
  if FDescriptions = nil then
  begin
    New := TCommandDescriptions.Create;
    try
      LoadBuiltInDescriptions(New);
      New.LoadFromPlugins;
    except
      New.Free;
      raise;
    end;
    FDescriptions := New;
  end;
  Result := FDescriptions;
end;

{ TExtensionFolder }

constructor TExtensionFolder.Create;
begin
  inherited Create;
  FCommands := TCommandDescriptions.Create;
  FErrors := TStringList.Create;
end;

destructor TExtensionFolder.Destroy;
begin
  FErrors.Free;
  FCommands.Free;
  inherited Destroy;
end;

function IsExtensionCommand(const AIdentifier: string): Boolean;
begin
  // a folder can be called "extension" too, then its commands have one dot
  Result := StartsText(ExtensionPrefix, AIdentifier) and
    (Pos('.', AIdentifier, Length(ExtensionPrefix) + 1) > 0);
end;

// Names of the folder and of the script, False if there is no dot
function SplitExtensionName(const AName: string; out AFolder, ACommand: string)
  : Boolean;
var
  S: string;
  P: Integer;
begin
  S := AName;
  if IsExtensionCommand(S) then
    Delete(S, 1, Length(ExtensionPrefix));
  P := Pos('.', S);
  Result := P > 1;
  AFolder := Copy(S, 1, P - 1);
  ACommand := Copy(S, P + 1);
end;

function FindExtensionFolder(const AUsed: TArray<TExtensionFolder>;
  const AName: string): TExtensionFolder;
var
  Folder, Command: string;
begin
  if not SplitExtensionName(AName, Folder, Command) then
    Exit(nil);
  for Result in AUsed do
    if SameText(Result.Name, Folder) then
      Exit;
  if Assigned(OnGetInstalledExtensions) then
    for Result in OnGetInstalledExtensions do
      if SameText(Result.Name, Folder) then
        Exit;
  Result := nil;
end;

function FindExtensionCommand(const AUsed: TArray<TExtensionFolder>;
  const AName: string): TCommandDescription;
var
  Extension: TExtensionFolder;
  Folder, Command: string;
begin
  Result := nil;
  Extension := FindExtensionFolder(AUsed, AName);
  if (Extension <> nil) and SplitExtensionName(AName, Folder, Command) then
    Result := Extension.Commands.Find(Folder + '.' + Command);
end;

function MissingExtensionText(const AUsed: TArray<TExtensionFolder>;
  const AName: string): string;
var
  Extension: TExtensionFolder;
  Folder, Command: string;
begin
  if not SplitExtensionName(AName, Folder, Command) then
    Exit('');
  Extension := FindExtensionFolder(AUsed, AName);
  if Extension = nil then
    Result := Format(stdScriptErrNoExtension, [Folder, Folder + '.' + Command])
  else if Extension.Errors.IndexOfName(Command) >= 0 then
    Result := Extension.Errors.Values[Command]
  else
    Result := Format(stdScriptErrNoExtensionCommand, [Folder, Command]);
end;

{ Values of a described command }

// Text of the old format -> value, booleans are always stored as 1 or 0
function ValueFromText(P: TParamDescription; const S: string;
  out AValue: TParamValue): Boolean;
begin
  AValue := Default (TParamValue);
  AValue.Text := S;
  Result := True;
  if P.Kind = pkBool then
    if IsInteger(S) then
      AValue.Text := IfThen(StrToIntDef(S, 1) <> 0, '1', '0')
    else
    begin
      Result := IsBoolWord(S);
      AValue.Text := IfThen(SameText(S, 'true'), '1', '0');
    end;
end;

// The main value must be known already, so it is described before the others
function DefaultValue(ADescription: TCommandDescription;
  const AValues: TParamValues; AIndex: Integer; AOld: Boolean): TParamValue;
var
  P: TParamDescription;
  S, Filename: string;
begin
  P := ADescription.Params[AIndex];
  S := P.Default;
  if AOld and (P.HasOld or P.IsList) then
    S := P.Old;
  if not P.IsList then
    ValueFromText(P, S, Result)
  else
  begin
    Result := Default (TParamValue);
    if S = PackageFolder then
    begin
      Filename := AValues[ADescription.MainIndex].Text;
      if SameText(ExtractFileExt(Filename), '.dpk') then
        Result.Items := [ExcludeTrailingPathDelimiter
          (ExtractFilePath(Filename))];
    end;
  end;
end;

function SameValue(P: TParamDescription; const A, B: TParamValue): Boolean;

  function SameEntry(const X, Y: string): Boolean;
  begin
    if P.Kind in [pkPath, pkPaths, pkPathPairs] then
      Result := SameText(X, Y)
    else
      Result := SameLines(X, Y);
  end;

var
  I: Integer;
begin
  Result := SameEntry(A.Text, B.Text) and
    (Length(A.Items) = Length(B.Items)) and
    (Length(A.Targets) = Length(B.Targets));
  if not Result then
    Exit;
  for I := 0 to High(A.Items) do
    if not SameEntry(A.Items[I], B.Items[I]) then
      Exit(False);
  for I := 0 to High(A.Targets) do
    if not SameEntry(A.Targets[I], B.Targets[I]) then
      Exit(False);
end;

// False if the command does not fit to the description
function ExtractValues(ADescription: TCommandDescription;
  ACommand: TScriptCommand; out AValues: TParamValues): Boolean;
var
  Used: TStringList;

  function TakeItems(const APrefix: string; ACount: Integer): TArray<string>;
  var
    N: Integer;
  begin
    SetLength(Result, ACount);
    for N := 0 to ACount - 1 do
    begin
      ACommand.FindParam(APrefix + IntToStr(N + 1), Result[N]);
      Used.Add(APrefix + IntToStr(N + 1));
    end;
  end;

var
  F: TScriptParam;
  P: TParamDescription;
  I, Count: Integer;
  S: string;
begin
  AValues := nil;
  if not SameText(ADescription.Identifier, ACommand.Identifier) then
    Exit(False);

  Used := TStringList.Create;
  try
    Used.CaseSensitive := True;
    for F in ADescription.Fixed do
    begin
      if not ACommand.FindParam(F.Name, S) or (S <> F.Value) then
        Exit(False);
      Used.Add(F.Name);
    end;

    SetLength(AValues, ADescription.Params.Count);
    for I := 0 to High(AValues) do
    begin
      P := ADescription.Params[I];
      if not ACommand.FindParam(P.Original, S) then
        AValues[I] := DefaultValue(ADescription, AValues, I, True)
      else if not P.IsList then
      begin
        if not ValueFromText(P, S, AValues[I]) then
          Exit(False);
      end
      else
      begin
        // every entry has a parameter, so the counter cannot be higher
        if not TryStrToInt(S, Count) or (Count < 0) or
          (Count > ACommand.Params.Count) then
          Exit(False);
        AValues[I].Items := TakeItems(P.ItemPrefix, Count);
        if P.TargetPrefix <> '' then
          AValues[I].Targets := TakeItems(P.TargetPrefix, Count);
      end;
      Used.Add(P.Original);
    end;

    // parameters which are not part of the description
    Used.Sorted := True;
    for F in ACommand.Params do
      if not Used.Find(F.Name, I) then
        Exit(False);
  finally
    Used.Free;
  end;

  // Without "%" in a new value there is nothing to replace, so the option has
  // no effect. Without this rule it had to be written for most of the variables
  if (ADescription.Name = CmdSet) and
    not AValues[ADescription.IndexOfOriginal('Value')].Text.Contains('%') and
    (AValues[ADescription.IndexOfOriginal('Append')].Text = '0') then
    AValues[ADescription.IndexOfOriginal('ReplaceVars')].Text := '1';
  Result := True;
end;

procedure BuildParams(ADescription: TCommandDescription;
  const AValues: TParamValues; ACommand: TScriptCommand);
var
  F: TScriptParam;
  P: TParamDescription;
  I, N: Integer;
begin
  ACommand.Identifier := ADescription.Identifier;
  for I := 0 to Length(AValues) do
  begin
    if I = ADescription.FixedPosition then
      for F in ADescription.Fixed do
        ACommand.AddParam(F.Name, F.Value);
    if I = Length(AValues) then
      Break;
    P := ADescription.Params[I];
    if AValues[I].Text = NotGiven then
      Continue;
    if P.IsList then
    begin
      // the counter must be first, the plugins create the entries with it
      ACommand.AddParam(P.Original, IntToStr(Length(AValues[I].Items)));
      for N := 0 to High(AValues[I].Items) do
        ACommand.AddParam(P.ItemPrefix + IntToStr(N + 1), AValues[I].Items[N]);
      for N := 0 to High(AValues[I].Targets) do
        ACommand.AddParam(P.TargetPrefix + IntToStr(N + 1),
          AValues[I].Targets[N]);
    end
    else if P.Kind = pkBool then
      ACommand.AddParam(P.Original, P.Values[Ord(AValues[I].Text = '1')])
    else
      ACommand.AddParam(P.Original, AValues[I].Text);
  end;
end;

// Captions which are created by the command or by default are not written
function NeedsCaption(ADescription: TCommandDescription;
  ACommand: TScriptCommand): Boolean;
begin
  Result := ACommand.HasCaption;
  if Result and (ADescription <> nil) then
    Result := not ADescription.AutoCaption and
      not MatchStr(ACommand.Caption, ADescription.Captions);
end;

function SameCommand(ADescription: TCommandDescription;
  A, B: TScriptCommand): Boolean;
var
  ValuesA, ValuesB: TParamValues;
  I: Integer;
begin
  Result := SameText(A.Identifier, B.Identifier) and
    (A.Disabled = B.Disabled) and (A.IgnoreError = B.IgnoreError) and
    (A.WarningsAreErrors = B.WarningsAreErrors) and
    (A.SaveResult = B.SaveResult) and
    (NeedsCaption(ADescription, A) = NeedsCaption(ADescription, B));
  if Result and NeedsCaption(ADescription, A) then
    Result := SameLines(A.Caption, B.Caption);
  if not Result then
    Exit;

  if ADescription = nil then
  begin
    if A.Params.Count <> B.Params.Count then
      Exit(False);
    for I := 0 to A.Params.Count - 1 do
      if (A.Params[I].Name <> B.Params[I].Name) or
        not SameLines(A.Params[I].Value, B.Params[I].Value) then
        Exit(False);
  end
  else
  begin
    if not ExtractValues(ADescription, A, ValuesA) or
      not ExtractValues(ADescription, B, ValuesB) then
      Exit(False);
    for I := 0 to High(ValuesA) do
      if not SameValue(ADescription.Params[I], ValuesA[I], ValuesB[I]) then
        Exit(False);
  end;
end;

{ TScriptProgram: extensions }

procedure TScriptProgram.UseExtension(const AFolder: string);
var
  Extension, Other: TExtensionFolder;
begin
  if not Assigned(OnLoadExtensionFolder) then
    Exit;
  if AFolder.Contains('%') then
    raise EScriptError.CreateFmt(stdScriptErrUseVariable, [AFolder]);
  Extension := OnLoadExtensionFolder(AFolder);
  for Other in FUsed do
    if SameText(Other.Name, Extension.Name) then
      raise EScriptError.CreateFmt(stdScriptErrUsedTwice, [Extension.Name]);
  FUsed := FUsed + [Extension];
end;

// Descriptions which can fit to the command
function PossibleDescriptions(AProgram: TScriptProgram;
  ACommand: TScriptCommand): TArray<TCommandDescription>;
var
  Extension: TCommandDescription;
begin
  if not IsExtensionCommand(ACommand.Identifier) then
    Exit(ScriptDescriptions.ToArray);
  Result := nil;
  Extension := FindExtensionCommand(AProgram.Used, ACommand.Identifier);
  if Extension <> nil then
    Result := [Extension];
end;

{ TScriptProgram: old format }

procedure TScriptProgram.ReadOld(ALines: TStrings);
var
  Folder: string;
  I, P: Integer;
  S, Key, Name: string;
  Tokens: TArray<string>;
  Command: TScriptCommand;
  Names: TStringList;
begin
  Clear;
  FUsed := nil;
  Command := nil;
  Names := TStringList.Create;
  try
    for I := 0 to ALines.Count - 1 do
    begin
      S := TrimLeft(ALines[I]);
      Tokens := Trim(S).Split([' ']);
      Key := '';
      if Length(Tokens) > 0 then
        Key := Tokens[0];
      if SameText(Key, 'begin') or SameText(Key, 'object') then
      begin
        if Command <> nil then
          raise EScriptError.CreateLine(I + 1, stdScriptErrOldOpen);
        Command := TScriptCommand.Create;
        Command.Line := I + 1;
        Add(Command);
        if Length(Tokens) > 1 then
          Command.Identifier := Tokens[1];
        Names.Clear;
      end
      else if SameText(Key, 'end') then
      begin
        if Command = nil then
          raise EScriptError.CreateLine(I + 1, stdScriptErrOldEnd);
        Command := nil;
      end
      else if Command <> nil then
      begin
        P := Pos('=', S);
        Name := Copy(S, 1, P - 1);
        // like TStringList.Values: the first one counts
        if (Name = '') or (Names.IndexOf(Name) >= 0) then
          Continue;
        Names.Add(Name);
        S := Copy(S, P + 1);
        if SameText(Name, 'Caption') then
        begin
          Command.HasCaption := True;
          Command.Caption := S;
        end
        else if SameText(Name, 'Ignore') then
          Command.Disabled := StrToBoolDef(S, False)
        else if SameText(Name, 'IgnoreError') then
          Command.IgnoreError := StrToBoolDef(S, False)
        else if SameText(Name, 'WarningsAreErrors') then
          Command.WarningsAreErrors := StrToBoolDef(S, False)
        else if SameText(Name, 'SaveResult') then
          Command.SaveResult := Trim(S)
        else
          Command.AddParam(Name, S);
      end;
    end;
    if Command <> nil then
      raise EScriptError.CreateLine(ALines.Count, stdScriptErrOldOpen);
  finally
    Names.Free;
  end;

  // without the extension its commands keep their original names
  for Command in Self do
    if SameText(Command.Identifier, IdUse) and not Command.Disabled and
      Command.FindParam('Filename', Folder) then
      try
        UseExtension(Folder);
      except
        on Exception do
          ;
      end;
end;

procedure TScriptProgram.WriteOld(ALines: TStrings);
var
  Command: TScriptCommand;
  P: TScriptParam;
begin
  ALines.Clear;
  ALines.Add(OldVersionLine);
  for Command in Self do
  begin
    ALines.Add('begin ' + Command.Identifier);
    if Command.HasCaption then
      ALines.Add('  Caption=' + Command.Caption);
    ALines.Add('  Ignore=' + IfThen(Command.Disabled, '1', '0'));
    if Command.IgnoreError then
      ALines.Add('  IgnoreError=1');
    if Command.WarningsAreErrors then
      ALines.Add('  WarningsAreErrors=1');
    if Command.SaveResult <> '' then
      ALines.Add('  SaveResult=' + Command.SaveResult);
    for P in Command.Params do
      ALines.Add('  ' + P.Name + '=' + P.Value);
    ALines.Add('end');
  end;
end;

{ TScriptProgram: new format }

procedure TScriptProgram.ReadText(const AUsed: TArray<TExtensionFolder>;
  AHeadOnly: Boolean; const AText, ABaseDir: string);
var
  Reader: TScriptReader;
begin
  Clear;
  FUsed := AUsed;
  Reader := TScriptReader.Create(Self, ABaseDir);
  try
    Reader.FHeadOnly := AHeadOnly;
    Reader.Read(AText);
  finally
    Reader.Free;
  end;
end;

procedure TScriptProgram.ReadScript(const AText, ABaseDir: string);
begin
  ReadText(nil, False, AText, ABaseDir);
end;

procedure TScriptProgram.ReadHead(const AText, ABaseDir: string);
begin
  ReadText(nil, True, AText, ABaseDir);
end;

// False if the value cannot be written in the short form
function RenderValue(P: TParamDescription; const AValue: TParamValue;
  const ABaseDir: string; out AText: string): Boolean;

  // empty: the path is relative to something else than the script
  function RenderPath(const S: string): string;
  begin
    if IsRelativePath(S) then
      Result := ''
    else
      Result := RenderText(MakeRelativePath(S, ABaseDir));
  end;

  // empty: longer texts are not possible in pairs
  function RenderShort(const S: string): string;
  begin
    if (S.IndexOfAny([#10, #13]) >= 0) then
      Result := ''
    else
      Result := Quote(S);
  end;

  function RenderList: string;
  var
    I: Integer;
    Entry, Target: string;
  begin
    if Length(AValue.Items) = 0 then
      Exit('[ ]');
    Result := '['#10;
    for I := 0 to High(AValue.Items) do
    begin
      if P.Kind = pkTexts then
        Entry := RenderText(AValue.Items[I])
      else if P.Kind = pkTextPairs then
        Entry := RenderShort(AValue.Items[I])
      else
        Entry := RenderPath(AValue.Items[I]);
      if Entry = '' then
        Exit('');
      Result := Result + '  ' + Entry;
      if P.IsPairs then
      begin
        if P.Kind = pkTextPairs then
          Target := RenderShort(AValue.Targets[I])
        else
          Target := RenderPath(AValue.Targets[I]);
        if Target = '' then
          Exit('');
        Result := Result + ' -> ' + Target;
      end;
      Result := Result + #10;
    end;
    Result := Result + ']';
  end;

var
  I: Integer;
begin
  AText := '';
  case P.Kind of
    pkText:
      AText := RenderText(AValue.Text);
    pkSimple:
      AText := RenderSimple(AValue.Text);
    pkPath:
      AText := RenderPath(AValue.Text);
    pkName:
      if IsName(AValue.Text) then
        AText := AValue.Text;
    pkInt:
      if IsInteger(AValue.Text) then
        AText := AValue.Text;
    pkBool:
      AText := IfThen(AValue.Text = '1', 'true', 'false');
    pkEnum:
      begin
        I := IndexStr(AValue.Text, P.Values);
        if I >= 0 then
          AText := P.Names[I];
      end;
    pkLines:
      AText := RenderBlock(AValue.Items);
    pkTextLines:
      AText := RenderText(string.Join(#10, AValue.Items));
  else
    AText := RenderList;
  end;
  Result := AText <> '';
end;

// Name of the command, or the complete first line of the commands with a
// special syntax. Values which are written here are marked in ADone
function WriteHead(ADescription: TCommandDescription;
  const AValues: TParamValues; const ABaseDir: string;
  var ADone: TArray<Boolean>; out AText: string): Boolean;

  function Take(const AOriginal: string): string;
  var
    I: Integer;
  begin
    I := ADescription.IndexOfOriginal(AOriginal);
    ADone[I] := True;
    Result := AValues[I].Text;
  end;

var
  Name, Value, DataType: string;
  Condition, I, Entries: Integer;
  Append: Boolean;
begin
  Result := True;
  AText := ADescription.Name;

  if ADescription.Name = CmdComment then
  begin
    Value := Take('Value');
    if Value <> '' then
      AText := AText + ' ' + Value;
  end
  else if MatchText(ADescription.Identifier, [IdIf, IdWhile]) then
  begin
    Name := Take('Varname');
    if not IsName(Name) or not TryStrToInt(Take('Condition'), Condition) or
      not InRange(Condition, 0, High(Conditions)) then
      Exit(False);
    if Condition >= FirstExistsCondition then
      AText := AText + ' ' + Conditions[Condition] + ' ' + Name
    else
      AText := AText + ' ' + Name + ' ' + Conditions[Condition] + ' ' +
        RenderSimple(Take('Value'));
  end
  else if SameText(ADescription.Identifier, IdFor) then
    AText := Format('for %s = %s to %s', [Take('Varname'), Take('StartValue'),
      Take('EndValue')])
  else if MatchText(ADescription.Identifier, [IdForEach, IdSetList]) then
  begin
    Name := Take('Varname');
    Value := Take('Value');
    if not IsName(Name) or not TryStrToInt(Take('Source'), I) then
      Exit(False);
    if SameText(ADescription.Identifier, IdForEach) then
      AText := CmdForEach + ' ' + Name + ' in '
    else
    begin
      Append := Take('Append') = '1';
      if Append and (I = EachVariable) then
        Exit(False);
      AText := CmdSet + ' ' + Name + IfThen(Append, ' += ', ' = ');
      if I = EachVariable then
        Value := CmdCount + '(' + Value + ')';
    end;
    Entries := ADescription.IndexOfOriginal('EntryCount');
    ADone[Entries] := True;
    if (I <> EachList) and (AValues[Entries].Items <> nil) then
      Exit(False);
    case I of
      EachVariable:
        begin
          // the reader would take it for a function
          if not IsName(AValues[ADescription.IndexOfOriginal('Value')].Text)
          then
            Exit(False);
          AText := AText + Value;
        end;
      EachList:
        begin
          if (Value <> '') or not RenderValue(ADescription.Params[Entries],
            AValues[Entries], ABaseDir, Value) then
            Exit(False);
          AText := AText + Value;
        end;
      Low(EachFunctions) .. High(EachFunctions):
        begin
          if IsRelativePath(Value) then
            Exit(False);
          AText := AText + EachFunctions[I] + '(' +
            Quote(MakeRelativePath(Value, ABaseDir)) + ')';
        end;
    else
      Exit(False);
    end;
  end
  else if SameText(ADescription.Identifier, IdSecret) then
  begin
    Name := Take('Varname');
    if not IsName(Name) then
      Exit(False);
    AText := AText + ' ' + Name;
    Value := Take('SecretName');
    if Value.IndexOfAny([#10, #13]) >= 0 then
      Exit(False);
    if Value <> '' then
      AText := AText + ' from ' + Quote(Value);
  end
  else if MatchText(ADescription.Identifier, [IdInput, IdResult]) then
  begin
    Name := Take('Varname');
    if not IsName(Name) then
      Exit(False);
    AText := AText + ' ' + Name;
    if SameText(ADescription.Identifier, IdInput) and
      (Take('HasDefault') = '1') then
    begin
      Value := Take('Value');
      I := ADescription.IndexOfOriginal('DataType');
      DataType := AValues[I].Text;
      // the type follows from the value
      if ((DataType = 'number') and IsInteger(Value)) or
        ((DataType = 'bool') and IsBoolWord(Value)) then
        ADone[I] := True
      else
        Value := RenderText(Value);
      AText := AText + ' = ' + Value;
    end;
  end
  else if MatchStr(ADescription.Name, [CmdSet, CmdNow, CmdFileVersion]) then
  begin
    AText := CmdSet + ' ' + Take('Varname') + IfThen(Take('Append') = '1',
      ' += ', ' = ');
    if ADescription.Name = CmdNow then
      AText := AText + CmdNow + '(' + Quote(Take('DateTimeFormat')) + ')'
    else if ADescription.Name = CmdFileVersion then
    begin
      Value := Take('Versionfilename');
      if IsRelativePath(Value) then
        Exit(False);
      AText := AText + CmdFileVersion + '(' +
        Quote(MakeRelativePath(Value, ABaseDir)) + ')';
    end
    else
    begin
      Value := Take('Value');
      DataType := Take('DataType');
      if DataType = '0' then
        AText := AText + RenderText(Value)
      else if ((DataType = '1') and IsBoolWord(Value)) or
        ((DataType = '2') and IsInteger(Value)) then
        AText := AText + Value
      else
        Exit(False);
    end;
  end;
end;

function ShortCommandName(AProgram: TScriptProgram;
  ACommand: TScriptCommand): string;
var
  Description: TCommandDescription;
  Values: TParamValues;
begin
  for Description in PossibleDescriptions(AProgram, ACommand) do
    if ExtractValues(Description, ACommand, Values) then
    begin
      if MatchStr(Description.Name, [CmdSetList, CmdNow, CmdFileVersion]) then
        Exit(CmdSet);
      Exit(Description.Name);
    end;
  Result := ACommand.Identifier;
end;

function CommandResultText(AProgram: TScriptProgram; ACommand: TScriptCommand;
  out AIsKnown: Boolean): string;
var
  Description: TCommandDescription;
  Values: TParamValues;
begin
  AIsKnown := False;
  Result := '';
  for Description in PossibleDescriptions(AProgram, ACommand) do
    if SameText(Description.Identifier, ACommand.Identifier) then
    begin
      AIsKnown := True;
      if ExtractValues(Description, ACommand, Values) then
        Exit(Description.ResultText);
    end;
end;

function WriteSettings(ADescription: TCommandDescription;
  ACommand: TScriptCommand): string;
begin
  Result := '';
  if NeedsCaption(ADescription, ACommand) then
    Result := Result + #10'  caption: ' +
      IndentLines(RenderText(ACommand.Caption));
  if ACommand.IgnoreError then
    Result := Result + #10'  on-error: continue';
  if ACommand.WarningsAreErrors then
    Result := Result + #10'  warnings: errors';
  if ACommand.SaveResult <> '' then
    Result := Result + #10'  result: ' + ACommand.SaveResult;
end;

function WriteShort(ADescription: TCommandDescription;
  ACommand: TScriptCommand; const ABaseDir: string; out AText: string): Boolean;
var
  Values: TParamValues;
  Done: TArray<Boolean>;
  I: Integer;
  P: TParamDescription;
  S, Params: string;
begin
  if not ExtractValues(ADescription, ACommand, Values) then
    Exit(False);
  SetLength(Done, Length(Values));
  if not WriteHead(ADescription, Values, ABaseDir, Done, AText) then
    Exit(False);

  Params := '';
  for I := 0 to High(Values) do
  begin
    P := ADescription.Params[I];
    if Done[I] or SameValue(P, Values[I], DefaultValue(ADescription, Values, I,
      False)) then
      Continue;
    if not P.Hidden and RenderValue(P, Values[I], ABaseDir, S) then
    begin
      if P.ShortName = '' then
        AText := AText + ' ' + S
      else
        Params := Params + #10'  ' + P.ShortName + ': ' + IndentLines(S);
    end
    else if P.IsList then
      Exit(False)
    else
    begin
      // with its original name the value is passed on unchanged
      if P.Kind = pkBool then
        S := IfThen(Values[I].Text = '1', 'true', 'false')
      else
        S := IndentLines(RenderText(Values[I].Text));
      Params := Params + #10'  ' + P.Original + ': ' + S;
    end;
  end;
  AText := AText + Params + WriteSettings(ADescription, ACommand);
  Result := True;
end;

// AExtension: only if the parameters have the names of a script
function WriteOriginal(ACommand: TScriptCommand;
  AExtension: TCommandDescription = nil): string;
const
  Settings: array [0 .. 3] of string = ('caption', 'on-error', 'result',
    'warnings');

  function NameText(const S: string): string;
  begin
    // quoted it is a parameter and not a setting
    if IsName(S) and not MatchText(S, Settings) then
      Result := S
    else
      Result := Quote(S);
  end;

var
  P: TScriptParam;
begin
  Result := NameText(ACommand.Identifier);
  for P in ACommand.Params do
  begin
    Result := Result + #10'  ' + NameText(P.Name) + ': ';
    // without the extension nobody knew that these were no texts
    if (AExtension <> nil) and (AExtension.IndexOf(P.Name) >= 0) and
      (IsName(P.Value) or IsInteger(P.Value)) and
      (AExtension.Params[AExtension.IndexOf(P.Name)].Kind in [pkBool, pkInt, pkName,
      pkSimple]) then
      Result := Result + P.Value
    else
      Result := Result + IndentLines(RenderText(P.Value));
  end;
  Result := Result + WriteSettings(nil, ACommand);
end;

function WriteCommand(AProgram: TScriptProgram; ACommand: TScriptCommand;
  const ABaseDir: string): string;
var
  Prefix, Reason: string;

  // Read the text again and compare the result
  function Check(ADescription: TCommandDescription; const AText: string;
    AOnlyRead: Boolean = False): Boolean;
  var
    Test: TScriptProgram;
  begin
    // reading would only load the folder again
    if SameText(ACommand.Identifier, IdUse) and (ADescription <> nil) then
      Exit(True);
    Test := TScriptProgram.Create;
    try
      try
        Test.ReadText(AProgram.Used, False, Format('%s %d'#10'%s', [Header,
          ScriptFormatVersion, AText]), ABaseDir);
        Result := (Test.Count = 1) and (AOnlyRead or
          SameCommand(ADescription, ACommand, Test[0]));
      except
        on E: EScriptError do
        begin
          Result := False;
          Reason := E.Detail;
        end;
      end;
    finally
      Test.Free;
    end;
  end;

  // The script was read before the extension was installed, so the parameters
  // still have the names of the script
  function ReadLater(out AText: string): Boolean;
  var
    Extension: TCommandDescription;
    P: TScriptParam;
  begin
    // it does not have the prefix either
    Extension := FindExtensionCommand(AProgram.Used, ACommand.Identifier);
    Result := Extension <> nil;
    if Result then
      for P in ACommand.Params do
        Result := Result and (Extension.IndexOfOriginal(P.Name) < 0);
    if Result then
    begin
      AText := Prefix + WriteOriginal(ACommand, Extension);
      Result := Check(nil, AText, True);
      // not correct for the extension, for example a result it does not have
      if not Result then
        raise EScriptError.CreateLine(ACommand.Line, Reason);
    end;
  end;

var
  Description: TCommandDescription;
begin
  Prefix := IfThen(ACommand.Disabled, 'off ', '');
  ACommand.WrittenShort := True;
  for Description in PossibleDescriptions(AProgram, ACommand) do
    if WriteShort(Description, ACommand, ABaseDir, Result) then
    begin
      Result := Prefix + Result;
      if Check(Description, Result) then
        Exit;
    end;

  ACommand.WrittenShort := False;
  Result := Prefix + WriteOriginal(ACommand);
  if not Check(nil, Result) and not ReadLater(Result) then
  begin
    // the extension is not installed or has changed
    if IsExtensionCommand(ACommand.Identifier) and
      (FindExtensionCommand(AProgram.Used, ACommand.Identifier) = nil) then
      raise EScriptError.CreateLine(ACommand.Line,
        MissingExtensionText(AProgram.Used, ACommand.Identifier));
    raise EScriptError.CreateLine(ACommand.Line, Format(stdScriptErrWrite,
      [ACommand.Identifier]));
  end;
end;

function TScriptProgram.WriteScript(const ABaseDir: string): string;
var
  Output: TStringBuilder;
  Command: TScriptCommand;
  Id, Text, Line, Indent, BaseDir: string;
  Level, LineNumber: Integer;
  Closes, Opens, IsComment, AfterLong, AfterComment, AfterOpen: Boolean;
begin
  BaseDir := '';
  if ABaseDir <> '' then
    BaseDir := ExpandFileName(ABaseDir);
  Output := TStringBuilder.Create;
  try
    Output.Append(Header + ' ' + IntToStr(ScriptFormatVersion) +
      sLineBreak + sLineBreak);
    LineNumber := 3;
    Level := 0;
    AfterLong := False;
    AfterComment := False;
    AfterOpen := True;
    for Command in Self do
    begin
      Id := LowerCase(Command.Identifier);
      Text := WriteCommand(Self, Command, BaseDir);
      IsComment := Id = IdComment;
      Closes := MatchStr(Id, [IdElse, IdExcept, IdFinally, IdEnd]);
      Opens := MatchStr(Id, [IdIf, IdFor, IdForEach, IdWhile, IdTry, IdElse, IdExcept,
        IdFinally]);
      if Closes then
        Level := Max(0, Level - 1);

      // empty lines around longer commands and before comments
      if not Closes and (AfterLong or (IsComment and not AfterComment and
        not AfterOpen)) then
      begin
        Output.Append(sLineBreak);
        Inc(LineNumber);
      end;
      Command.WrittenLine := LineNumber;

      Indent := StringOfChar(' ', Level * 2);
      for Line in Text.Split([#10]) do
      begin
        if Line <> '' then
          Output.Append(Indent + Line);
        Output.Append(sLineBreak);
        Inc(LineNumber);
      end;

      if Opens then
        Inc(Level);
      AfterLong := Text.Contains(#10);
      AfterComment := IsComment;
      AfterOpen := Opens;
    end;
    Result := Output.ToString;
  finally
    Output.Free;
  end;
end;

{ TScriptReader }

constructor TScriptReader.Create(AProgram: TScriptProgram;
  const ABaseDir: string);
begin
  inherited Create;
  FProgram := AProgram;
  if ABaseDir <> '' then
    FBaseDir := ExpandFileName(ABaseDir);
end;

procedure TScriptReader.MissingExtension(const AName: string);
var
  E: EMissingExtension;
begin
  if FindExtensionFolder(FProgram.Used, AName) <> nil then
    Error(MissingExtensionText(FProgram.Used, AName));
  E := EMissingExtension.CreateLine(FLine + 1, MissingExtensionText(FProgram.Used,
    AName));
  E.ExtensionName := AName.Split(['.'])[0];
  raise E;
end;

procedure TScriptReader.Error(const AMessage: string);
begin
  raise EScriptError.CreateLine(FLine + 1, AMessage);
end;

function TScriptReader.Rest: string;
begin
  Result := Trim(Copy(FLines[FLine], FPos));
end;

procedure TScriptReader.SkipSpaces;
begin
  while CharInSet(PeekChar, [' ', #9]) do
    Inc(FPos);
end;

function TScriptReader.AtEnd: Boolean;
begin
  SkipSpaces;
  Result := FPos > Length(FLines[FLine]);
end;

function TScriptReader.PeekChar: Char;
begin
  if FPos <= Length(FLines[FLine]) then
    Result := FLines[FLine][FPos]
  else
    Result := #0;
end;

function TScriptReader.ReadQuoted: string;
var
  S: string;
begin
  S := FLines[FLine];
  Result := '';
  Inc(FPos);
  while FPos <= Length(S) do
  begin
    if S[FPos] = '"' then
    begin
      Inc(FPos);
      if PeekChar <> '"' then
        Exit;
    end;
    Result := Result + S[FPos];
    Inc(FPos);
  end;
  Error(stdScriptErrQuote);
end;

function TScriptReader.ReadBare: string;
var
  Start: Integer;
begin
  Start := FPos;
  while IsNameChar(PeekChar) do
    Inc(FPos);
  Result := Copy(FLines[FLine], Start, FPos - Start);
end;

// Name of a command or a parameter
function TScriptReader.ReadWord(out AIsQuoted: Boolean): string;
begin
  SkipSpaces;
  AIsQuoted := PeekChar = '"';
  if AIsQuoted then
    Result := ReadQuoted
  else
    Result := ReadBare;
  if Result = '' then
    Error(Format(stdScriptErrUnexpected, [Rest]));
end;

// Longer text between lines with """ or more quotes
function TScriptReader.ReadBlock: TScriptValue;
var
  Fence, Indent, S: string;
  First, I: Integer;
begin
  Fence := Rest;
  First := FLine + 1;
  repeat
    if FLine = High(FLines) then
    begin
      FLine := First - 1;
      Error(Format(stdScriptErrBlockEnd, [Fence]));
    end;
    Inc(FLine);
  until Trim(FLines[FLine]) = Fence;
  FPos := Length(FLines[FLine]) + 1;

  Result := Default (TScriptValue);
  Result.Kind := vkBlock;
  Indent := Copy(FLines[FLine], 1, Pos('"', FLines[FLine]) - 1);
  SetLength(Result.Items, FLine - First);
  for I := First to FLine - 1 do
  begin
    S := FLines[I];
    if S.StartsWith(Indent) then
      Delete(S, 1, Length(Indent))
    else if Trim(S) = '' then
      S := ''
    else
    begin
      FLine := I;
      Error(stdScriptErrBlockIndent);
    end;
    Result.Items[I - First] := S;
  end;
  Result.Text := string.Join(sLineBreak, Result.Items);
end;

function TScriptReader.ReadList: TScriptValue;
var
  First: Integer;
begin
  Result := Default (TScriptValue);
  Result.Kind := vkList;
  First := FLine;
  Inc(FPos);
  while True do
  begin
    while AtEnd do
    begin
      if FLine = High(FLines) then
      begin
        FLine := First;
        Error(stdScriptErrListEnd);
      end;
      Inc(FLine);
      FPos := 1;
    end;
    case PeekChar of
      ']':
        begin
          Inc(FPos);
          Exit;
        end;
      ',':
        Inc(FPos); // possible, but not required
      '#':
        Error(stdScriptErrListComment);
      '"':
        begin
          Result.Items := Result.Items + [ReadQuoted];
          SkipSpaces;
          if Copy(FLines[FLine], FPos, 2) = '->' then
          begin
            Inc(FPos, 2);
            SkipSpaces;
            if PeekChar <> '"' then
              Error(stdScriptErrPair);
            Result.Targets := Result.Targets + [ReadQuoted];
          end;
          // either all entries have a target or none
          if (Result.Targets <> nil) and
            (Length(Result.Targets) <> Length(Result.Items)) then
            Error(stdScriptErrPair);
        end;
    else
      Error(Format(stdScriptErrNeedQuotes, [Rest]));
    end;
  end;
end;

function TScriptReader.ReadValue: TScriptValue;
var
  S: string;
begin
  Result := Default (TScriptValue);
  if AtEnd then
    Error(stdScriptErrValue);
  S := Rest;
  case PeekChar of
    '"':
      if (Length(S) >= 3) and IsOnlyQuotes(S) then
        Result := ReadBlock
      else
        Result.Text := ReadQuoted;
    '[':
      Result := ReadList;
  else
    Result.Kind := vkBare;
    Result.Text := ReadBare;
    if (Result.Text = '') or not CharInSet(PeekChar, [#0, ' ', #9]) then
      Error(Format(stdScriptErrNeedQuotes, [S]));
  end;
end;

procedure TScriptReader.CheckSimple(const AValue: TScriptValue);
begin
  if AValue.Kind = vkList then
    Error(stdScriptErrNoList);
  if (AValue.Kind = vkBare) and not IsInteger(AValue.Text) and
    not IsBoolWord(AValue.Text) then
    Error(Format(stdScriptErrNeedQuotes, [AValue.Text]));
end;

// Text, whole number, true or false
function TScriptReader.ReadSimple: string;
var
  Value: TScriptValue;
begin
  Value := ReadValue;
  CheckSimple(Value);
  Result := Value.Text;
end;

function TScriptReader.ReadVariableName: string;
begin
  SkipSpaces;
  Result := ReadBare;
  if Result = '' then
    Error(stdScriptErrName);
  SkipSpaces;
end;

procedure TScriptReader.SetText(const AOriginal, AValue: string);
var
  I: Integer;
begin
  I := FDescription.IndexOfOriginal(AOriginal);
  FValues[I].Text := AValue;
  FIsSet[I] := True;
end;

// AIsOriginal: the original name was used, the value is not changed
procedure TScriptReader.SetValue(AIndex: Integer; const AValue: TScriptValue;
  AIsOriginal: Boolean);

  function ResolveAll(const AItems: TArray<string>): TArray<string>;
  var
    N: Integer;
  begin
    Result := Copy(AItems);
    for N := 0 to High(Result) do
      Result[N] := ResolvePath(Result[N], FBaseDir);
  end;

var
  P: TParamDescription;
  V: TParamValue;
  I: Integer;
begin
  P := FDescription.Params[AIndex];
  if FIsSet[AIndex] then
    Error(Format(stdScriptErrTwice, [IfThen(P.ShortName <> '', P.ShortName,
      P.Original)]));
  V := Default (TParamValue);

  case P.Kind of
    pkLines, pkTextLines:
      if AValue.Kind = vkBlock then
        V.Items := AValue.Items
      else
      begin
        CheckSimple(AValue);
        if AValue.Text <> '' then
          V.Items := [AValue.Text];
      end;

    pkTexts, pkPaths, pkPathPairs, pkTextPairs:
      begin
        if AValue.Kind <> vkList then
          Error(stdScriptErrList);
        if (AValue.Items <> nil) and
          ((AValue.Targets <> nil) <> P.IsPairs) then
          Error(IfThen(P.IsPairs, stdScriptErrPair,
            Format(stdScriptErrUnexpected, ['->'])));
        V.Items := AValue.Items;
        V.Targets := AValue.Targets;
        if P.Kind in [pkPaths, pkPathPairs] then
        begin
          V.Items := ResolveAll(V.Items);
          V.Targets := ResolveAll(V.Targets);
        end;
      end;

    pkBool:
      begin
        if (AValue.Kind <> vkBare) or not IsBoolWord(AValue.Text) then
          Error(Format(stdScriptErrBool, [AValue.Text]));
        V.Text := IfThen(SameText(AValue.Text, 'true'), '1', '0');
      end;

    pkText, pkPath:
      begin
        CheckSimple(AValue);
        V.Text := AValue.Text;
        if (P.Kind = pkPath) and not AIsOriginal then
          V.Text := ResolvePath(V.Text, FBaseDir);
      end;
  else
    if AValue.Kind = vkList then
      Error(stdScriptErrNoList);
    V.Text := AValue.Text;
    if not AIsOriginal then
      case P.Kind of
        pkInt:
          if (AValue.Kind <> vkBare) or not IsInteger(V.Text) then
            Error(Format(stdScriptErrNumber, [V.Text]));
        pkName:
          if AValue.Kind <> vkBare then
            Error(stdScriptErrName);
        pkEnum:
          begin
            I := IndexText(V.Text, P.Names);
            if (AValue.Kind <> vkBare) or (I < 0) then
              Error(Format(stdScriptErrEnum, [V.Text,
                string.Join(', ', P.Names)]));
            V.Text := P.Values[I];
          end;
      end;
  end;
  FValues[AIndex] := V;
  FIsSet[AIndex] := True;
end;

procedure TScriptReader.SetDescription(ADescription: TCommandDescription);
begin
  FDescription := ADescription;
  FValues := nil;
  FIsSet := nil;
  if FDescription <> nil then
  begin
    SetLength(FValues, FDescription.Params.Count);
    SetLength(FIsSet, FDescription.Params.Count);
  end;
end;

procedure TScriptReader.StartCommand(ADescription: TCommandDescription);
begin
  FinishCommand;
  FCurrent := TScriptCommand.Create;
  FCurrent.Line := FLine + 1;
  FProgram.Add(FCurrent);
  FHasOnError := False;
  FHasResult := False;
  FImpliedType := 'text';
  SetDescription(ADescription);
end;

procedure TScriptReader.FinishCommand;
var
  I: Integer;
  Folder: string;
begin
  if (FCurrent <> nil) and (FDescription <> nil) then
  begin
    if SameText(FDescription.Identifier, IdInput) and
      not FIsSet[FDescription.IndexOfOriginal('DataType')] then
      SetText('DataType', FImpliedType);
    for I := 0 to High(FValues) do
      if not FIsSet[I] then
        FValues[I] := DefaultValue(FDescription, FValues, I, False);
    BuildParams(FDescription, FValues, FCurrent);
    // the following commands can be part of this extension
    if SameText(FDescription.Identifier, IdUse) and not FHeadOnly and
      not FCurrent.Disabled and FCurrent.FindParam('Filename', Folder) then
      try
        FProgram.UseExtension(Folder);
      except
        on E: Exception do
          raise EScriptError.CreateLine(FCurrent.Line, E.Message);
      end;
  end;
  FCurrent := nil;
end;

// NAME = value / file-exists NAME
procedure TScriptReader.ReadCondition;
var
  Name, Operation: string;
  Start, I: Integer;
begin
  Name := ReadVariableName;
  I := IndexText(Name, Conditions);
  if (I >= FirstExistsCondition) and IsNameChar(PeekChar) then
  begin
    SetText('Condition', IntToStr(I));
    SetText('Varname', ReadBare);
    Exit;
  end;

  Start := FPos;
  while CharInSet(PeekChar, ['<', '>', '=']) do
    Inc(FPos);
  Operation := Copy(FLines[FLine], Start, FPos - Start);
  if Operation = '' then
    Operation := ReadBare;
  I := IndexText(Operation, Conditions);
  if (I < 0) or (I >= FirstExistsCondition) then
    Error(Format(stdScriptErrOperator, [Trim(Copy(FLines[FLine], Start))]));
  SetText('Varname', Name);
  SetText('Condition', IntToStr(I));
  SetText('Value', ReadSimple);
end;

// NAME = 1 to 3
procedure TScriptReader.ReadFor;

  function ReadNumber: string;
  var
    Value: TScriptValue;
  begin
    Value := ReadValue;
    if (Value.Kind <> vkBare) or not IsInteger(Value.Text) then
      Error(Format(stdScriptErrNumber, [Value.Text]));
    Result := Value.Text;
  end;

var
  Name: string;
begin
  Name := ReadVariableName;
  if SameText(Name, 'each') and (PeekChar <> '=') then
  begin
    ReadForEach;
    Exit;
  end;
  if PeekChar <> '=' then
    Error(Format(stdScriptErrExpected, ['=']));
  Inc(FPos);
  SetText('Varname', Name);
  SetText('StartValue', ReadNumber);
  SkipSpaces;
  if not SameText(ReadBare, 'to') then
    Error(Format(stdScriptErrExpected, ['to']));
  SetText('EndValue', ReadNumber);
end;

// [ "a" "b" ]
procedure TScriptReader.ReadEntryList;
begin
  SetText('Source', IntToStr(EachList));
  SetValue(FDescription.IndexOfOriginal('EntryCount'), ReadList, False);
end;

// ("...") behind the name of the function
procedure TScriptReader.ReadEntryPath(AFunction: Integer);
begin
  SetText('Source', IntToStr(Low(EachFunctions) + AFunction));
  Inc(FPos);
  SkipSpaces;
  if PeekChar <> '"' then
    Error(Format(stdScriptErrNeedQuotes, [Rest]));
  SetText('Value', ResolvePath(ReadQuoted, FBaseDir));
  SkipSpaces;
  if PeekChar <> ')' then
    Error(Format(stdScriptErrExpected, [')']));
  Inc(FPos);
end;

// each NAME in VARIABLE / in [ "a" "b" ] / in files("...") / folders("...")
procedure TScriptReader.ReadForEach;
var
  Name, Source: string;
  I: Integer;
begin
  SetDescription(ScriptDescriptions.Find(CmdForEach));
  Name := ReadVariableName;
  if not SameText(ReadBare, 'in') then
    Error(Format(stdScriptErrExpected, ['in']));
  SetText('Varname', Name);
  if AtEnd then
    Error(stdScriptErrForEach);

  if PeekChar = '[' then
  begin
    ReadEntryList;
    Exit;
  end;

  Source := ReadBare;
  if Source = '' then
    Error(stdScriptErrForEach);
  if PeekChar <> '(' then
  begin
    SetText('Source', IntToStr(EachVariable));
    SetText('Value', Source);
    Exit;
  end;

  I := IndexText(Source, EachFunctions);
  if I < 0 then
    Error(stdScriptErrForEach);
  ReadEntryPath(I);
end;

// NAME / NAME = value
procedure TScriptReader.ReadInput;
var
  Value: TScriptValue;
begin
  SetText('Varname', ReadVariableName);
  if (PeekChar <> '=') or SameText(FDescription.Identifier, IdResult) then
    Exit;
  Inc(FPos);
  Value := ReadValue;
  CheckSimple(Value);
  if Value.Kind = vkBare then
    FImpliedType := IfThen(IsInteger(Value.Text), 'number', 'bool');
  SetText('HasDefault', '1');
  SetText('Value', Value.Text);
end;

// NAME / NAME from "name of the password"
procedure TScriptReader.ReadSecret;
var
  Name: string;
  Start: Integer;
begin
  Name := ReadVariableName;
  SetText('Varname', Name);
  if PeekChar = '=' then
    Error(Format(stdScriptErrSecret, [Name]));
  Start := FPos;
  if not SameText(ReadBare, 'from') or (PeekChar = ':') then
  begin
    FPos := Start; // a parameter in the same line
    Exit;
  end;
  SkipSpaces;
  if PeekChar <> '"' then
    Error(Format(stdScriptErrNeedQuotes, [Rest]));
  SetText('SecretName', ReadQuoted);
end;

// NAME = value / NAME += value / NAME = now("...") / file-version("...")
// Lists: NAME = [ "a" "b" ] / files("...") / folders("...") / count(NAME)
procedure TScriptReader.ReadSet;
var
  Name, Func, S: string;
  Append: Boolean;
  Value: TScriptValue;
  Start: Integer;
begin
  Name := ReadVariableName;
  Append := PeekChar = '+';
  if Append then
    Inc(FPos);
  if PeekChar <> '=' then
    Error(Format(stdScriptErrExpected, ['=']));
  Inc(FPos);
  SkipSpaces;

  Start := FPos;
  Func := ReadBare;
  if (Func = '') and (PeekChar = '[') then
  begin
    SetDescription(ScriptDescriptions.Find(CmdSetList));
    ReadEntryList;
  end
  else if (PeekChar = '(') and (IndexText(Func, EachFunctions) >= 0) then
  begin
    SetDescription(ScriptDescriptions.Find(CmdSetList));
    ReadEntryPath(IndexText(Func, EachFunctions));
  end
  else if (PeekChar = '(') and SameText(Func, CmdCount) then
  begin
    if Append then
      Error(Format(stdScriptErrUnexpected, [Copy(FLines[FLine], Start)]));
    SetDescription(ScriptDescriptions.Find(CmdSetList));
    Inc(FPos);
    SetText('Source', IntToStr(EachVariable));
    SetText('Value', ReadVariableName);
    if PeekChar <> ')' then
      Error(Format(stdScriptErrExpected, [')']));
    Inc(FPos);
  end
  else if (Func <> '') and (PeekChar = '(') then
  begin
    if not MatchText(Func, [CmdNow, CmdFileVersion]) then
      Error(Format(stdScriptErrUnexpected, [Copy(FLines[FLine], Start)]));
    SetDescription(ScriptDescriptions.Find(Func));
    Inc(FPos);
    SkipSpaces;
    if PeekChar <> '"' then
      Error(Format(stdScriptErrNeedQuotes, [Rest]));
    S := ReadQuoted;
    if FDescription.Name = CmdNow then
      SetText('DateTimeFormat', S)
    else
      SetText('Versionfilename', ResolvePath(S, FBaseDir));
    SkipSpaces;
    if PeekChar <> ')' then
      Error(Format(stdScriptErrExpected, [')']));
    Inc(FPos);
  end
  else
  begin
    FPos := Start;
    Value := ReadValue;
    if (Value.Kind = vkBare) and Value.Text.Contains('.') and
      IsInteger(Value.Text.Replace('.', '')) then
      Error(Format(stdScriptErrDecimal, [Value.Text]));
    CheckSimple(Value);
    if Value.Kind = vkBare then
    begin
      if Append then // only possible with text
        Error(Format(stdScriptErrNeedQuotes, [Value.Text]));
      SetText('DataType', IfThen(IsInteger(Value.Text), '2', '1'));
    end;
    SetText('Value', Value.Text);
  end;
  SetText('Varname', Name);
  SetText('Append', IfThen(Append, '1', '0'));
end;

// Does not close the current command, more parameters may follow
procedure TScriptReader.ReadComment(ADisabled: Boolean);
var
  S: string;
  Comment: TScriptCommand;
begin
  S := Copy(FLines[FLine], FPos + 1);
  if S.StartsWith(' ') then
    Delete(S, 1, 1);
  Comment := TScriptCommand.Create;
  FProgram.Add(Comment);
  Comment.Identifier := IdComment;
  Comment.Line := FLine + 1;
  Comment.Disabled := ADisabled;
  Comment.AddParam('Value', S);
end;

procedure TScriptReader.ReadParam(const AName: string; AIsQuoted: Boolean);
var
  Value: TScriptValue;
  I: Integer;
  P: TScriptParam;
begin
  if FCurrent = nil then
    Error(Format(stdScriptErrNoCommand, [AName]));

  // settings which are possible for every command
  if not AIsQuoted and SameText(AName, 'result') then
  begin
    if FHasResult then
      Error(Format(stdScriptErrTwice, [AName]));
    FHasResult := True;
    // a command without a description could have a result
    if (FDescription <> nil) and (FDescription.ResultText = '') then
      Error(Format(stdScriptErrNoResult, [FDescription.Name]));
    Value := ReadValue;
    FCurrent.SaveResult := Value.Text;
    if (Value.Kind <> vkBare) or not IsName(Value.Text) then
      Error(stdScriptErrName);
  end
  else if not AIsQuoted and SameText(AName, 'on-error') then
  begin
    if FHasOnError then
      Error(Format(stdScriptErrTwice, [AName]));
    FHasOnError := True;
    if not SameText(ReadValue.Text, 'continue') then
      Error(stdScriptErrOnError);
    FCurrent.IgnoreError := True;
  end
  else if not AIsQuoted and SameText(AName, 'warnings') then
  begin
    if FCurrent.WarningsAreErrors then
      Error(Format(stdScriptErrTwice, [AName]));
    if not SameText(ReadValue.Text, 'errors') then
      Error(stdScriptErrWarnings);
    FCurrent.WarningsAreErrors := True;
  end
  else if not AIsQuoted and SameText(AName, 'caption') then
  begin
    if FCurrent.HasCaption then
      Error(Format(stdScriptErrTwice, [AName]));
    FCurrent.Caption := ReadSimple;
    FCurrent.HasCaption := True;
  end
  else if FDescription = nil then
  begin
    for P in FCurrent.Params do
      if SameText(P.Name, AName) then
        Error(Format(stdScriptErrTwice, [AName]));
    FCurrent.AddParam(AName, ReadSimple);
  end
  else
  begin
    I := FDescription.IndexOf(AName);
    if I < 0 then
    begin
      I := FDescription.IndexOfOriginal(AName);
      if (I < 0) or FDescription.Params[I].IsList then
        Error(Format(stdScriptErrParam, [AName, FDescription.Name]));
      Value := ReadValue;
      SetValue(I, Value, True);
    end
    else
    begin
      Value := ReadValue;
      SetValue(I, Value, False);
    end;
  end;
end;

// False: the next one is a parameter or the end of the line
function TScriptReader.HasMainValue: Boolean;
var
  Start: Integer;
begin
  if AtEnd then
    Exit(False);
  Start := FPos;
  if PeekChar = '"' then
    ReadQuoted
  else
    ReadBare;
  Result := PeekChar <> ':';
  FPos := Start;
end;

procedure TScriptReader.ReadLine;
var
  Name: string;
  Disabled, IsQuoted: Boolean;
  Description: TCommandDescription;
  Start: Integer;
begin
  FPos := 1;
  if AtEnd then
    Exit;
  if PeekChar = CmdComment then
  begin
    ReadComment(False);
    Exit;
  end;

  Start := FPos;
  Name := ReadWord(IsQuoted);
  if PeekChar = ':' then
    FPos := Start // a parameter of the command above
  else
  begin
    Disabled := not IsQuoted and SameText(Name, 'off');
    if Disabled then
    begin
      SkipSpaces;
      if PeekChar = CmdComment then
      begin
        ReadComment(True);
        Exit;
      end;
      Name := ReadWord(IsQuoted);
    end;

    // "use" is needed to find the commands behind it
    FinishCommand;
    Description := nil;
    if not IsQuoted then
      Description := ScriptDescriptions.Find(Name);
    // disabled commands are skipped, see CollectInputs
    if FHeadOnly and ((Description = nil) or not Disabled and
      not MatchStr(Description.Identifier, [IdInput, IdResult, IdSecret,
      IdDescription, IdUse])) then
    begin
      FIsFinished := True;
      Exit;
    end;
    if not IsQuoted and (Description = nil) then
      Description := FindExtensionCommand(FProgram.Used, Name);
    // these are only values of "set"
    if (Description <> nil) and MatchStr(Description.Name,
      [CmdNow, CmdFileVersion]) then
      Error(Format(stdScriptErrUnexpected, [Name]));

    StartCommand(Description);
    FCurrent.Disabled := Disabled;
    if Description = nil then
    begin
      FCurrent.Identifier := Name;
      // only commands with a description have a main value
      if not IsQuoted and Name.Contains('.') and HasMainValue then
        MissingExtension(Name);
    end
    else if MatchText(Description.Identifier, [IdIf, IdWhile]) then
      ReadCondition
    else if SameText(Description.Identifier, IdFor) then
      ReadFor
    else if MatchText(Description.Identifier, [IdInput, IdResult]) then
      ReadInput
    else if SameText(Description.Identifier, IdSecret) then
      ReadSecret
    else if Description.Name = CmdSet then
      ReadSet
    else if not AtEnd then
    begin
      // "name:" behind the command is already a parameter, C:\ is not
      Start := FPos;
      ReadBare;
      if (PeekChar = ':') and (Copy(FLines[FLine], FPos, 2) <> ':\') then
        FPos := Start
      else
      begin
        FPos := Start;
        if Description.MainIndex < 0 then
          Error(Format(stdScriptErrNoMain, [Name]));
        SetValue(Description.MainIndex, ReadValue, False);
      end;
    end;
  end;

  while not AtEnd do
  begin
    Start := FPos;
    Name := ReadWord(IsQuoted);
    if PeekChar <> ':' then
      Error(Format(stdScriptErrUnexpected, [Copy(FLines[FLine], Start)]));
    Inc(FPos);
    ReadParam(Name, IsQuoted);
  end;
end;

procedure TScriptReader.Read(const AText: string);
var
  Parts: TArray<string>;
  Version: Integer;
begin
  FLines := SplitLines(AText);
  if FLines = nil then
    FLines := [''];
  FLine := 0;
  Parts := Trim(FLines[0]).Split([' '], TStringSplitOptions.ExcludeEmpty);
  if (Length(Parts) <> 2) or not SameText(Parts[0], Header) or
    not TryStrToInt(Parts[1], Version) or (Version < ScriptFormatVersion) then
    Error(Format(stdScriptErrHeader, [ScriptFormatVersion]));
  if Version > ScriptFormatVersion then
    Error(Format(stdScriptErrVersion, [Version]));

  Inc(FLine);
  while (FLine <= High(FLines)) and not FIsFinished do
  begin
    ReadLine;
    Inc(FLine);
  end;
  FinishCommand;
end;

{ Files }

function IsScriptFilename(const AFilename: string): Boolean;
begin
  Result := SameText(ExtractFileExt(AFilename), ScriptFileExt);
end;

function IsScriptText(ALines: TStrings): Boolean;
begin
  Result := (ALines.Count > 0) and StartsText(Header + ' ', ALines[0]);
end;

var
  UnsavedFilename, UnsavedText: string;

procedure SetUnsavedScript(const AFilename, AText: string);
begin
  UnsavedFilename := ExpandFileName(AFilename);
  UnsavedText := AText;
end;

function IsUnsaved(const AFilename: string): Boolean;
begin
  Result := (UnsavedFilename <> '') and
    SameText(ExpandFileName(AFilename), UnsavedFilename);
end;

function ScriptExists(const AFilename: string): Boolean;
begin
  Result := IsUnsaved(AFilename) or FileExists(AFilename);
end;

procedure LoadScriptLines(ALines: TStrings; const AFilename: string);
begin
  if IsUnsaved(AFilename) then
    ALines.Text := UnsavedText
  else
    ALines.LoadFromFile(AFilename);
end;

function LoadUTF8(const AFilename: string): string;
var
  Bytes: TBytes;
  Stream: TFileStream;
  Encoding: TEncoding;
  First: Integer;
begin
  if IsUnsaved(AFilename) then
    Exit(UnsavedText);
  Stream := TFileStream.Create(AFilename, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Bytes, Stream.Size);
    Stream.ReadBuffer(Bytes, Length(Bytes));
  finally
    Stream.Free;
  end;
  First := 0;
  if (Length(Bytes) >= 3) and (Bytes[0] = $EF) and (Bytes[1] = $BB) and
    (Bytes[2] = $BF) then
    First := 3;
  // 8 = MB_ERR_INVALID_CHARS, otherwise invalid characters would be replaced
  Encoding := TMBCSEncoding.Create(CP_UTF8, 8, 0);
  try
    try
      Result := Encoding.GetString(Bytes, First, Length(Bytes) - First);
    except
      on EEncodingError do
        raise EScriptError.CreateFmt(stdScriptErrEncoding, [AFilename]);
    end;
  finally
    Encoding.Free;
  end;
end;

procedure LoadScriptFile(AProgram: TScriptProgram; const AFilename: string;
  const AUsed: TArray<TExtensionFolder>);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    LoadScriptLines(Lines, AFilename);
    if IsScriptFilename(AFilename) or IsScriptText(Lines) then
      AProgram.ReadText(AUsed, False, LoadUTF8(AFilename),
        ExtractFileDir(ExpandFileName(AFilename)))
    else
      AProgram.ReadOld(Lines);
  finally
    Lines.Free;
  end;
end;

procedure LoadScriptHead(AProgram: TScriptProgram; const AFilename: string);
begin
  AProgram.ReadHead(LoadUTF8(AFilename),
    ExtractFileDir(ExpandFileName(AFilename)));
end;

procedure SaveScriptText(const AText, AFilename: string);
var
  Bytes: TBytes;
  Stream: TFileStream;
begin
  Bytes := TEncoding.UTF8.GetBytes(AText);
  Stream := TFileStream.Create(AFilename, fmCreate);
  try
    Stream.WriteBuffer(Bytes, Length(Bytes));
  finally
    Stream.Free;
  end;
end;

procedure CheckOldFormat(ALines: TStrings);
var
  Line, Command: string;
begin
  // captions and values with line breaks are in one item of the list
  for Line in ALines do
  begin
    if StartsText('begin ', TrimLeft(Line)) then
      Command := Copy(TrimLeft(Line), 7);
    if Line.IndexOfAny([#10, #13]) >= 0 then
      raise EScriptError.CreateFmt(stdScriptErrLineBreak, [Command]);
  end;
end;

procedure SaveOldFile(AProgram: TScriptProgram; const AFilename: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    AProgram.WriteOld(Lines);
    CheckOldFormat(Lines);
    // like the editor, UTF-8 only if it is necessary
    if TEncoding.ANSI.GetString(TEncoding.ANSI.GetBytes(Lines.Text)) = Lines.Text
    then
      Lines.SaveToFile(AFilename)
    else
      Lines.SaveToFile(AFilename, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

procedure ConvertScriptFile(const ASource, ATarget: string);
var
  Prog: TScriptProgram;
begin
  if FileExists(ATarget) then
    raise Exception.CreateFmt(stdScriptErrExists, [ATarget]);
  Prog := TScriptProgram.Create;
  try
    LoadScriptFile(Prog, ASource);
    if IsScriptFilename(ATarget) then
      SaveScriptText(Prog.WriteScript(ExtractFileDir(ExpandFileName(ATarget))),
        ATarget)
    else
      SaveOldFile(Prog, ATarget);
  finally
    Prog.Free;
  end;
end;

initialization

finalization

FDescriptions.Free;

end.
