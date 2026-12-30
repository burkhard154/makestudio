(*
 ***************************************************************************
 MakeStudio
 written by Burkhard Schranz
 Copyright (c) 2003-2026 Burkhard Schranz

 The contents of this file are subject to the Mozilla Public License
 Version 1.1 (the "License"); you may not use this file except in compliance
 with the License. You may obtain a copy of the License at
 http://www.mozilla.org/MPL/MPL-1.1.html

 Software distributed under the License is distributed on an "AS IS" basis,
 WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
 the specific language governing rights and limitations under the License.

 Contains contributions by Uwe Schuster (see history).
 SPDX-License-Identifier: MPL-1.1


  Unit history:                                                                                    }

  2005/01/02  BSchranz  - Migration to MakeStudio with external plugins
  2005/02/04  USchuster - preparations for check in
  2005/02/19  USchuster - changes for commandline version
  2005/03/05  USchuster - changed some interface typecasts from I..() to .. as I..
  because the hard I..() typecasts don't work for assemblies
  2005/08/12  BSchranz  - Command "SaveLog" added, command line version "jmak.exe" added
  2005/08/27  BSchranz  - Get rid of all cross references like Menus, Treeview, etc
  2005/08/28  BSchranz  - Callback Interface for Program events implemented
  2005/09/02  BSchranz  - Added ICommand2
  2005/09/02  BSchranz  - Fixed error in "FOR"
  2005/09/04  BSchranz  - Translated to englisch
  2005/09/12  USchuster - D5 fix and minor style cleaning
  2006/02/05  BSchranz  - Include Support Added
  2013/12/28  BSchranz  - Comment added
  2013/12/28  BSchranz  - Activate/Deactivate Command support

  ----------------------------------------------------------------------------- *)
// collects all external (compiler)Commands from plugins
unit msProgram;

{$I jedi.inc}

interface

uses
  ActiveX, Classes, ComObj, Contnrs, makestudio_TLB,
{$IFDEF DELPHI6_UP}
  Variants, Types,
{$ENDIF DELPHI6_UP}
  Graphics, Clipbrd,Forms, Dialogs, Controls,
  SysUtils, Windows, msvarhandler, msCommandResult, msErrorHandling, msMessages, msForEach,
  msInputs, msRun, msAiCommands, msSecrets, msScriptFormat, msExtensions,
  msExtensionCommand, msJson,
  msResources;

{
  ***************
  Used Interfaces

  ICommand = interface(IDispatch)
  function MeasureItem(Handle: Integer; BriefView: WordBool): Integer; safecall;
  function EditItem: WordBool; safecall;
  function ExecuteItem: WordBool; safecall;
  function DrawItem(Handle: Integer; Left: Integer; Top: Integer; Right: Integer;
  Bottom: Integer; Selected: WordBool; BriefView: WordBool; BkColor: OLE_COLOR): WordBool; safecall;
  procedure SetFilename(const Filename: WideString); safecall;
  function Get_Caption: WideString; safecall;
  procedure Set_Caption(const Value: WideString); safecall;
  function Get_ParamValues(const ParamName: WideString): WideString; safecall;
  procedure Set_ParamValues(const ParamName: WideString; const Value: WideString); safecall;
  function Get_ParamNames(Index: Integer): WideString; safecall;
  function Get_ParamCount: Integer; safecall;
  property Caption: WideString read Get_Caption write Set_Caption;
  property ParamValues[const ParamName: WideString]: WideString read Get_ParamValues write Set_ParamValues;
  property ParamNames[Index: Integer]: WideString read Get_ParamNames;
  property ParamCount: Integer read Get_ParamCount;
  end;

  ICommand2 = interface(ICommand)
  function Get_OwnerDraw: WordBool; safecall;
  function Get_PreviewText: WideString; safecall;
  function Notify(const Notification: WideString; Parameter: OleVariant): OleVariant; safecall;
  property OwnerDraw: WordBool read Get_OwnerDraw;
  property PreviewText: WideString read Get_PreviewText;
  end;

  ICommandCallback = interface(IDispatch)
  function CreateCommand: IDispatch; safecall;
  procedure SetCanceled(aCanceled: WordBool); safecall;
  function GetIdentifier: WideString; safecall;
  end;
}

{ ***************System Commands*********************************************** }
type
  // Block Condition Types
  TBlockCondition1 = (bcEqual, bcGreater, bcLess, bcGreaterEqual, bcLessEqual,
    bcNotEqual, bcContains, bcNotContains, bcFileExists, bcPathExists);

  TIFBlock = class(TComponent, ICommand2)
  private
    FCaption: string;
    FCondition: TBlockCondition1;
    FVarname: string;
    FValue: OleVariant;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;

    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    // keeps the message of an exception
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
      : HResult; override;
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    property Condition: TBlockCondition1 read FCondition write FCondition;
    property Varname: string read FVarname write FVarname;
    property VarValue: OleVariant read FValue write FValue;
  end;

  TELSEBlock = class(TComponent, ICommand2)
  private
    FCaption: string;
    FCondition: string;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;

    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

  TENDBlock = class(TComponent, ICommand2)
  private
    FCaption: string;
    FCondition: string;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;

    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

  TFORBlock = class(TComponent, ICommand2)
  private
    FCaption: string;
    FStartValue: Integer;
    FEndValue: Integer;
    FVarname: string;
    // FCounter: Integer;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;

    property Properties: IDispatch read Get_Properties;
    property OwnerDraw: WordBool read Get_OwnerDraw;
    property PreviewText: WideString read Get_PreviewText;
    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;


    ///	<summary>
    ///	  Zähler der FOR Schleife zurücksetzen
    ///	</summary>
    procedure ResetCounter;

    property StartValue: Integer read FStartValue write FStartValue;
    property EndValue: Integer read FEndValue write FEndValue;
    property Varname: string read FVarname write FVarname;
  end;

  TWHILEBlock = class(TComponent, ICommand)
  private
    FCaption: string;
    FCondition: TBlockCondition1;
    FVarname: string;
    FValue: OleVariant;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    // keeps the message of an exception
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
      : HResult; override;
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    property Condition: TBlockCondition1 read FCondition write FCondition;
    property Varname: string read FVarname write FVarname;
    property VarValue: OleVariant read FValue write FValue;
  end;

  TINCLUDEBlock = class(TComponent, ICommand2)
  private
    // FCaption: string;
    FFilename: string;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;

    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;

    property OwnerDraw: WordBool read Get_OwnerDraw;
    property PreviewText: WideString read Get_PreviewText;
    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    // keeps the message of an exception
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
      : HResult; override;
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    property Filename: string read FFilename write FFilename;
  end;

  TCOMMENTBlock = class(TComponent, ICommand2)
  private
    FComment: string;
    procedure SetComment(const Value: String);
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;

    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;

    property OwnerDraw: WordBool read Get_OwnerDraw;
    property PreviewText: WideString read Get_PreviewText;
    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString
      read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
  public
    constructor Create(AOwner: TComponent); override;
    property Comment: String read FComment write SetComment;
  end;

  // Callback to create an instance of the ICommand
  TIFBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  TELSEBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  TENDBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  TFORBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  TWHILEBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  TINCLUDEBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  TCOMMENTBlockCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

  { ***********End System Commands*********************************************** }

  { ***************Program Class Structure*************************************** }

type

  TProgram = class;

  // stores the information given by "registerCommand"
  TCommandTypeItem = class(TCollectionItem)
  private
    FName: string;
    FHint: string;
    FCategory: string;
    FBitmap: Graphics.TBitmap;
    FCompatibilityIndex: Integer;
    // for compatibility with older file format versions
    FFileExtensions: string;
    FCallback: ICommandCallback;
    FIsVisible: Boolean;

    function GetIdentifier: string;
  public
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;

    property Bitmap: Graphics.TBitmap read FBitmap write FBitmap;
    property Name: string read FName write FName;
    property Identifier: string read GetIdentifier;
    property Hint: string read FHint write FHint;
    property Category: string read FCategory write FCategory;
    property CompatibilityIndex: Integer read FCompatibilityIndex
      write FCompatibilityIndex;
    property FileExtensions: string read FFileExtensions write FFileExtensions;
    property Callback: ICommandCallback read FCallback write FCallback;
    // False: command of an extension which is not used by the current program
    property IsVisible: Boolean read FIsVisible write FIsVisible;
  end;

  TCommandTypeItemList = class(TList)
  private
    function GetItem(Index: NativeInt): TCommandTypeItem;
    procedure SetItem(Index: NativeInt; const Value: TCommandTypeItem);
  public
    property Items[Index: NativeInt]: TCommandTypeItem read GetItem
      write SetItem; default;
  end;

  // collection of all registered plugin-Commands
  TCommandTypes = class(TCollection)
  private
    FIFBlockCallback: TIFBlockCallback;
    FELSEBlockCallback: TELSEBlockCallback;
    FENDBlockCallback: TENDBlockCallback;
    FFORBlockCallback: TFORBlockCallback;
    FFOREACHBlockCallback: TErrorBlockCallback;
    FRUNCallback: TErrorBlockCallback;
    FWHILEBlockCallback: TWHILEBlockCallback;
    FINCLUDEBlockCallback: TINCLUDEBlockCallback;
    FCOMMENTBlockCallback: TCOMMENTBlockCallback;
    FTRYBlockCallback: TErrorBlockCallback;
    FEXCEPTBlockCallback: TErrorBlockCallback;
    FFINALLYBlockCallback: TErrorBlockCallback;
    FRAISECallback: TErrorBlockCallback;
    FWARNINGCallback: TErrorBlockCallback;
    FExtensionCallbacks: TObjectList;
    FImageHeight: Integer;
    FImageWidth: Integer;

    function GetCommandTypeItem(Value: NativeInt): TCommandTypeItem;
    procedure AddSystemCommands;
    function AddExtensionCommand(const AIdentifier: string): TCommandTypeItem;
  public
    constructor Create; reintroduce; virtual;
    destructor Destroy; override;
    procedure Add(const CommandName: WideString; const CommandHint: WideString;
      const CommandCategory: WideString; const ModuleBitmap: Graphics.TBitmap;
      const DragDropFileExtensions: WideString; CompatibilityIndex: Integer;
      const Callback: IDispatch); reintroduce; overload;
    function Add: TCommandTypeItem; reintroduce; overload;
    // Commands of extension folders always exist, their script is only searched
    // when it is needed
    function GetItemByID(ID: string): TCommandTypeItem;
    // Shows the installed extensions and AUsed. True: something has changed
    function ShowExtensions(const AUsed: TArray<TExtensionFolder>): Boolean;
    function GetItemByExtension(AFileExtension: string): TCommandTypeItem;
    function GetItemCountByExtension(AFileExtension: string): Integer;
    function GetItemsByExtension(AFileExtension: string): TCommandTypeItemList;
    function GetItemByCompatibilityIndex(AIndex: Integer): TCommandTypeItem;
    property Items[Index: NativeInt]: TCommandTypeItem
      read GetCommandTypeItem; default;
    property ImageWidth: Integer read FImageWidth write FImageWidth;
    property ImageHeight: Integer read FImageHeight write FImageHeight;
  end;

  // generic Command
  TCustomCommand = class(TPersistent)
  private
    FIsIgnored: Boolean;
    FIgnoreExecutionError: Boolean;
    FWarningsAreErrors: Boolean;
    FResultVariable: string;
    procedure SetBreakpoint(const Value: Boolean);
    procedure SetIgnoreExecutionError(const Value: Boolean);
    procedure SetWarningsAreErrors(const Value: Boolean);
    procedure SetIsIgnored(const Value: Boolean);
  protected
    FIdentifier: string;
    FCaption: string;
    FProgram: TProgram;
    FProgramLevel: Integer; // Level in Loops or if etc
    FIndent: Integer;
    FBreakpoint: Boolean;
    FSelected: Boolean;

    procedure SetIdentifier(Value: string); virtual;
    function GetIdentifier: string; virtual;
    function GetCaption: string; virtual;
    procedure SetCaption(Value: string); virtual;
    function GetIndent: Integer;
    function GetID: Integer;
    procedure SetSelected(const Value: Boolean);
  public
    constructor Create(AProgram: TProgram); reintroduce; virtual;
    destructor Destroy; override;
    procedure GetFromStringList(sl: TStringList); virtual;
    procedure WriteToStringList(sl: TStringList); virtual;
    function Edit: Boolean; virtual;
    function Run: Boolean; virtual;
    function GetDrawHeight(Canvas: TCanvas): Integer; virtual;
    // Height for drawing the Bitmap
    procedure Draw(Canvas: TCanvas; Rect: TRect; State: TOwnerDrawState;
      ABreakPoint: Integer); virtual;

    property Identifier: string read GetIdentifier write SetIdentifier;
    property Caption: string read GetCaption write SetCaption;
    property OwnerProgram: TProgram read FProgram write FProgram;
    property Indent: Integer read GetIndent;
    property ProgramLevel: Integer read FProgramLevel write FProgramLevel;
    property ID: Integer read GetID;
    property Breakpoint: Boolean read FBreakpoint write SetBreakpoint;
    property Selected: Boolean read FSelected write SetSelected;
    property IsIgnored: Boolean read FIsIgnored write SetIsIgnored;
    property IgnoreExecutionError: Boolean read FIgnoreExecutionError
      write SetIgnoreExecutionError;
    // the command fails if it reports a warning
    property WarningsAreErrors: Boolean read FWarningsAreErrors
      write SetWarningsAreErrors;
    // the result of the command is saved in this variable
    property ResultVariable: string read FResultVariable write FResultVariable;
  end;

  // instance of a Command registered by a plugin
  TCommand = class(TCustomCommand)
  private
    function GetOwnerDraw: Boolean;
    function GetPreviewText: string;
    function GetSupportsCommand2: Boolean;
  protected
    FCommand: ICommand;
    FCommand2: ICommand2;
    FCommandItem: TCommandTypeItem;
    // Commands of missing extensions, they are saved again without a change
    FUnknownIdentifier: string;
    FUnknownLines: TStringList;

    procedure SetIdentifier(Value: string); override;
    function GetIdentifier: string; override;
    function GetCaption: string; override;
    procedure SetCaption(Value: string); override;
    function MakeIndent: string;
  public
    constructor Create(ACommandType: TCommandTypeItem; AProgram: TProgram);
      reintroduce; virtual;
    constructor CreateUnknown(const AIdentifier: string; AProgram: TProgram);
    destructor Destroy; override;
    procedure SetFilename(AFilename: string);
    procedure GetFromStringList(sl: TStringList); override;
    procedure WriteToStringList(sl: TStringList); override;
    function Edit: Boolean; override;
    function Run: Boolean; override;
    function RunInclude(aCommand: ICommand2): Boolean; virtual;
    function RunScript: Boolean;
    function RunExtension: Boolean;
    // nil: another command
    function GetExtensionCommand: TExtensionCommand;
    // Executes a script with its own variables. Returns the results
    function CallScript(const AFilename: string; const AInputs, ASecrets,
      AResults: TNamePairs; out AValues: TArray<TJsonItem>): Boolean;
    function ExecuteFile(const IncludeFilename: string;
      const ABeforeExecute: TProc<TProgram> = nil): Boolean;
    function GetDrawHeight(Canvas: TCanvas): Integer; override;
    // Height for drawing the Bitmap
    procedure Draw(Canvas: TCanvas; Rect: TRect; State: TOwnerDrawState;
      ABreakPoint: Integer); override;
    function Notifiy(Notification: WideString; Parameter: OleVariant)
      : OleVariant;
    property OwnerDraw: Boolean read GetOwnerDraw;
    property SupportsCommand2: Boolean read GetSupportsCommand2;
    property PreviewText: string read GetPreviewText;

    // property Command: ICommand read FCommand;
    property CommandItem: TCommandTypeItem read FCommandItem;
    // The settings, whichever interface the command has
    function GetParamNames: TArray<string>;
    function GetParam(const AName: string): string;
    procedure SetParam(const AName, AValue: string);

    property Identifier;
  end;

  IProgramNotification = interface(IDispatch)
    ['{C8A857BE-4566-418C-B532-006333B0D5B4}']

    // Start/Stop/Debug
    procedure OnBeforeStartProgram; stdcall;
    procedure OnAfterStopProgram; stdcall;
    procedure OnProgramPaused; stdcall;
    procedure OnSetProgramPosition(const ItemIndex: Integer); stdcall;
    procedure OnSetProgress(const ACaption: string;
      const ProgressMin, ProgressMax, ProgressPosition: Integer); stdcall;

    // List Notifications
    procedure OnClearItems; stdcall;
    procedure OnRefresh; stdcall;
    procedure OnAddItem(const ItemIndex: Integer); stdcall;
    procedure OnInsertItem(const InsertAt: Integer); stdcall;
    procedure OnDeleteItem(const ItemIndex: Integer); stdcall;
    procedure OnItemChanged(const ItemIndex: Integer); stdcall;
    procedure OnExchangeItem(const Index1, Index2: Integer); stdcall;
    procedure OnSelectionChanged(const ItemIndex: Integer); stdcall;

    // for future purpose - not used yet
    procedure OnNotify(const Notification: Integer;
      const Param: OleVariant); stdcall;
  end;

  TProgramNotificationItem = class(TCollectionItem)
  private
    FNotification: IProgramNotification;
  public
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;
    property Notification: IProgramNotification read FNotification
      write FNotification;
  end;

  // collection of all used Commands (MakeStudio-program)
  TProgram = class(TObjectList)
  private
    FNotificationList: TCollection;
    FFilename: string;
    FModified: Boolean;
    FCanceled: Boolean; // Cancel of Run process
    FBriefView: Boolean;
    FShowLines: Boolean;
    // FShowBreakpoints: Boolean;
    FBreakpointBmp: Graphics.TBitmap;
    FPositionBmp: Graphics.TBitmap;
    FCommentBmp: Graphics.TBitmap;
    FIsRun: Boolean;
    FIsPaused: Boolean;
    FInitialized: Boolean;
    FHaltOnNextCommand: Boolean;
    FSelected: TCommand;
    FIncludeLevel: Integer;
    FClearLogbookOnStart: Boolean;
    FActiveProgram: TProgram;
    FRootProgram: TProgram;
    FIsInclude: Boolean; // to get the stack of INCLUDE Calls
    FIsCalled: Boolean;

    FLoadError: string;
    FMissingExtension: string;
    FLastError: TProgramError;
    FInputValues: TStringList;
    FSecretNames: TStringList;
    FInputDir: string;
    FReplaceInputVars: Boolean;
    procedure PrepareInputs(AStartIndex: Integer);
    procedure CheckExtensionSecrets(AStartIndex: Integer);
    procedure CheckAiServices(AStartIndex: Integer);
    function CheckExtensions: Boolean;

    procedure SetCanceled(Value: Boolean);
    procedure TranslateScript(const AFilename: string; sl: TStrings);
    procedure SyntaxError(const AMessage: string; AIndex: Integer = -1);
    procedure FindTrySections(TryIndex: Integer;
      out ExceptIndex, FinallyIndex, EndIndex: Integer);

    function GetItem(Index: NativeInt): TCommand;
    procedure SetItem(Index: NativeInt; Value: TCommand);
    function GetSelectedCount: Integer;
    procedure SetBriefView(const Value: Boolean);
    procedure SetShowLines(const Value: Boolean);
    function GetSelected: TCommand;
    procedure SetSelected(const Value: TCommand);
  protected
    procedure DoBeforeStartProgram;
    procedure DoAfterStopProgram;
    procedure DoProgramPaused;
    procedure DoSetProgramPosition(const ItemIndex: Integer);
    procedure DoSetProgress(const ACaption: string;
      const ProgressMin, ProgressMax, ProgressPosition: Integer);
    procedure DoClearItems;
    procedure DoRefresh;
    procedure DoAddItem(const ItemIndex: Integer);
    procedure DoInsertItem(const InsertAt: Integer);
    procedure DoDeleteItem(const ItemIndex: Integer);
    procedure DoItemChanged(const ItemIndex: Integer);
    procedure DoExchangeItem(const Index1, Index2: Integer);
    procedure DoSelectionChanged(const ItemIndex: Integer);
    procedure DoFullRefresh;

    procedure Notify(Ptr: Pointer; Action: TListNotification); override;

    property IncludeLevel: Integer read FIncludeLevel write FIncludeLevel;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    // Program
    function GetCommandTypeFromStringList(sl: TStrings): string;
    function CreateCommandFromStringList(sl: TStrings; CommandType: string)
      : TCustomCommand;
    function LoadFromFile(AFilename: string): Boolean;
    function SaveToFile(AFilename: string): Boolean;
    // Text in the new format, as it would be saved in AFilename.
    // ALines: first line of every command
    function GetResultText(ACommand: TCustomCommand; out AIsKnown: Boolean)
      : string;
    function GetScriptText(const AFilename: string;
      out ALines: TArray<Integer>): string;

    // if Insert=true - InsertAt means the position - if InsertAt=-1 then Append
    function LoadFromStrings(sl: TStrings; Insert: Boolean; InsertAt: Integer)
      : Boolean; overload;
    function LoadFromStrings(sl: TStrings): Boolean; overload;
    // After an extension was installed: creates the commands which were unknown
    procedure CreateUnknownCommands;
    function SaveToStrings(sl: TStrings; OnlySelected: Boolean)
      : Boolean; overload;
    function SaveToStrings(sl: TStrings): Boolean; overload;
    procedure New;
    function Execute: Boolean; overload;
    function Execute(StartIndex: Integer): Boolean; overload;
    function CheckSyntax: Boolean;
    procedure Refresh;
    function IsSystemCommand(aCommand: TCommand): Boolean;

    // Clipboard
    procedure SelectAll;
    procedure ClearSelection;
    procedure DeleteSelectedItems;
    procedure CopySelectionToClipboard;
    procedure CutSelectionToClipboard;
    function CanPaste: Boolean;
    function CanCopy: Boolean;
    procedure PasteFromClipboard;

    // Notifications
    procedure AddNotification(Notification: IProgramNotification);
    procedure RemoveNotification(Notification: IProgramNotification);
    procedure ClearNotifications;

    // inherited from objectlist
    procedure Clear; override;
    procedure Delete(Index: Integer);
    function Add(AObject: TObject): Integer;
    function Remove(AObject: TObject): Integer;
    procedure Insert(Index: Integer; AObject: TObject);
    procedure Exchange(Index1, Index2: Integer);

    property Filename: string read FFilename write FFilename;
    property LoadError: string read FLoadError; // of the last LoadFromFile
    // Name of the extension if this is the reason
    property MissingExtension: string read FMissingExtension;
    // why LoadFromFile, CheckSyntax or Execute returned False
    property LastError: TProgramError read FLastError;
    // checked inputs and results
    function GetInputs: TArray<TInputDescription>;
    // Extensions of the commands "use". Missing ones are left out
    function GetUsedExtensions: TArray<TExtensionFolder>;
    // Raises an exception if the extension is not installed
    function GetExtension(const AIdentifier: string): TExtensionDescription;
    function EditExtension(ACommand: TExtensionCommand): Boolean;
    // Name of a password in the program=stored password that is used instead
    property SecretNames: TStringList read FSecretNames;
    // Name=value for the next start, relative paths begin at InputDir
    property InputValues: TStringList read FInputValues;
    property InputDir: string read FInputDir write FInputDir;
    // Replaces variables in InputValues, as in default values
    property ReplaceInputVars: Boolean read FReplaceInputVars
      write FReplaceInputVars;
    property Modified: Boolean read FModified write FModified;
    property Canceled: Boolean read FCanceled write SetCanceled;
    property BriefView: Boolean read FBriefView write SetBriefView;
    property ShowLines: Boolean read FShowLines write SetShowLines;
    property BreakpointBmp: Graphics.TBitmap read FBreakpointBmp;
    property CommentBmp: Graphics.TBitmap read FCommentBmp;
    property IsRun: Boolean read FIsRun write FIsRun;
    property Selected: TCommand read GetSelected write SetSelected;
    property SelectedCount: Integer read GetSelectedCount;
    // For commands which the user adds. Inputs, results, passwords and other
    // commands of the head are placed there, all others below the selected
    // command, but never above the head. The new command is selected
    function CreateCommand(ACommandType: TCommandTypeItem): TCommand;
    procedure AddNew(ACommand: TCommand);
    property IsPaused: Boolean read FIsPaused write FIsPaused;
    property HaltOnNextCommand: Boolean read FHaltOnNextCommand
      write FHaltOnNextCommand;
    property ClearLogbookOnStart: Boolean read FClearLogbookOnStart
      write FClearLogbookOnStart;
    property RootProgram: TProgram read FRootProgram write FRootProgram;
    property ActiveProgram: TProgram read FActiveProgram write FActiveProgram;
    property IsInclude: Boolean read FIsInclude write FIsInclude;
    // Is executed by "run": an include with its own variables
    property IsCalled: Boolean read FIsCalled write FIsCalled;

    property Items[Index: NativeInt]: TCommand read GetItem
      write SetItem; default;
  end;

const
  stdcCondition = 'Condition';
  stdcVarname = 'Varname';
  stdcFilename = 'Filename';
  stdcValue = 'Value';
  stdcDataType = 'DataType';
  stdcStartValue = 'StartValue';
  stdcEndValue = 'EndValue';

  dmmtNone = 'abstract.command';
  stcBegin = 'begin';
  stcObject = 'object';
  stcEnd = 'end';
  stdcCaption = 'Caption';
  stdcIgnore = 'Ignore';
  stdcIgnoreError = 'IgnoreError';
  stdcWarningsAreErrors = 'WarningsAreErrors';
  stdcSaveResult = 'SaveResult';
  stdcCommandType = 'ModuleType';
  stdcVersion = '{796D9287-1850-46A8-9C28-24E627FBC446} Version';
  iProgramVersion = 3;

  DEFAULTINDENT = 32;

  // all reserved commands which have a begin and end
  // must start with block. in the identifier
  IDBlock = 'block.';
  IDIFBlock = IDBlock + 'if';
  IDELSEBlock = IDBlock + 'else';
  IDENDBlock = IDBlock + 'end';
  IDFORBlock = IDBlock + 'for';
  IDWHILEBlock = IDBlock + 'while';
  IDINCLUDEBlock = IDBlock + 'include';
  IDCOMMENT = 'command.comment';

  //Variables
  stdcActiveScriptFile = 'ActiveScriptFile';
  stdcActiveScriptDir = 'ActiveScriptDir';
  stdcScriptDir = 'SCRIPTDIR'; // only set by scripts in the new format

type
  TSecretMissing = reference to function(const ADescription: TInputDescription;
    const AFilename: string): Boolean;

var
  // The editor can store a missing password. nil: it is an error
  OnSecretMissing: TSecretMissing;
  ProgramAddLog: procedure(S: string) = nil;
  ProgramClearLog: procedure = nil;
  ProgramDefaultExt: String = '.jmk';

  ProgramGutterWidth: Integer = 50;

  VarhandlerRef: TxVarhandler = nil;

  // Pixel value for 96 dpi scaled to the current screen resolution
function ScalePixel(Value: Integer): Integer;
// Draws a (transparent) glyph scaled to the current screen resolution
procedure DrawGlyph(Canvas: TCanvas; X, Y: Integer; Glyph: Graphics.TBitmap);

// :Global - just fill once
function CommandTypes: TCommandTypes;
procedure SetVarhandlerReference(aVarhandler: TxVarhandler);

// keywords of the scripts are not translated
const
  stdIFCaption = 'if';
  stdELSECaption = 'else';
  stdENDCaption = 'end';
  stdFORCaption = 'for';
  stdWHILECaption = 'while';

resourcestring
  stdINCLUDECaption = 'Include';
  stdCOMMENTCaption = 'Comment';
  stbcEqual = '=';
  stbcGreater = '>';
  stbcLess = '<';
  stbcGreaterEqual = '>=';
  stbcLessEqual = '<=';
  obcNotEqual = '<>';
  stbcContains = 'contains text';
  stbcNotContains = 'does not contain text';
  stbcFileExists = 'as file exists';
  stbcPathExists = 'as directory exists';
  stProgramControlCategory = 'Program control';
  stDefaultCategory = 'Default';
  stAbstracTCustomCommand = 'Abstract command';
  stdErrNoEditBaseCommand = 'Cannot edit base object';
  stdReady = '<<<<<< Ready! >>>>>>';
  stdCanceled = '<<<<<< Execution canceled! >>>>>>';
  stdError = '<<<<<< ERROR - Execution canceled! >>>>>>';
  stdBreak =
    '********************************************************************';
  stdErrNoRunBaseCommand = 'Cannot execute base object';
  stdErrCommandNotFound = 'Command not registered: ';
  stdErrTooManyEndingBlocks =
    'Insufficient number of End-instructions in the sequence!';
  stdErrTooFewEndingBlocks = 'Too many End-Instructions in the sequence!';
  stdErrNoIFBlockToElse = 'No belonging IF-instruction for "else"!';
  stdErrTooManyElseBlocks = 'Too many ELSE-instructions!';
  stdErrNoTryBlock = 'No belonging TRY-instruction for "%s"!';
  stdErrTryIncomplete = 'TRY-instruction without "except" or "finally"!';
  stdErrInLine = 'Line %d: %s';
  stdErrSyntax = 'The program has syntax errors';
  stdErrorsIgnored = 'errors are ignored';
  stdWarningsAreErrors = 'warnings are errors';
  stdErrWarnings = '%s: %d warning(s), they are errors for this command';
  stdResultVariable = 'result: %s';
  stdResultSaved = 'Result saved in %s';
  stdErrNoResult = 'Command "%s" did not return a result';
  stdErrorIgnored = 'The error is ignored';
  stdErrorHandled = 'Continue with "%s" in line %d';
  stdSearchExtension = 'Do you want to search for it in the catalog?';
  stdSyntaxOK = 'Syntax check successful';
  stdErrIncludeStackOverflow =
    'Too many recursive INCLUDE calls - program aborted!';
  stdErrIncludeFileNotFoud = 'Include file "%s" not found!';
  stdDoInclude = 'Include "%s"...';
  stdIncludeStarted = 'Include file "%s" started...';

implementation

{$R program.res}

uses
  {$IFDEF DELPHI5}
  FileCtrl,
{$ENDIF DELPHI5}
  msApproval, msEditIf, msEditFor, msEditWhile, msEditInclude,
  msEditComment, msProcess, msAskInputs,
  System.UITypes, System.StrUtils, msUnattended, msLanguage;

resourcestring
  StrErrorSettingParam = 'Error in "%s":Property=%s - %s';

var
  _CommandTypes: TCommandTypes = nil;

function ScalePixel(Value: Integer): Integer;
begin
  Result := MulDiv(Value, Screen.PixelsPerInch, 96);
end;

procedure DrawGlyph(Canvas: TCanvas; X, Y: Integer; Glyph: Graphics.TBitmap);
begin
  Canvas.StretchDraw(Types.Rect(X, Y, X + ScalePixel(Glyph.Width),
    Y + ScalePixel(Glyph.Height)), Glyph);
end;

procedure SetVarhandlerReference(aVarhandler: TxVarhandler);
begin
  VarhandlerRef := aVarhandler;
end;

function FillSpaces(aCount: Integer): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to aCount do
    Result := Result + ' ';
end;

procedure DoLogbookMessage(const Value: string);
begin
  if Assigned(ProgramAddLog) then
    ProgramAddLog(Value);
end;

procedure DoClearLogbook;
begin
  if Assigned(ProgramClearLog) then
    ProgramClearLog;
end;

function CommandTypes: TCommandTypes;
begin
  if _CommandTypes = nil then
    _CommandTypes := TCommandTypes.Create;
  Result := _CommandTypes;
end;

// Helper
procedure TrimStringListLeft(sl: TStrings);
var
  I: Integer;
begin
  for I := 0 to sl.Count - 1 do
    sl[I] := TrimLeft(sl[I]);
end;

// Helper
function GetTokenList(Input: string; Tokens: TStrings;
  Separator: string): Integer;
var
  S: string;
  L: Integer;
begin
  Tokens.Clear;
  S := Trim(Input);
  L := Pos(Separator, S);
  while L > 0 do
  begin
    Tokens.Add(SYSTEM.Copy(S, 1, L - 1));
    SYSTEM.Delete(S, 1, L);
    L := Pos(Separator, S);
  end;
  Tokens.Add(S);
  Result := Tokens.Count;
end;

// Helper
function GetToken(Input: string; Token: Integer; Separator: string): string;
var
  sl: TStringList;
begin
  Result := '';
  sl := TStringList.Create;
  try
    if Token < GetTokenList(Input, sl, Separator) then
      Result := sl[Token];
  finally
    sl.Free;
  end;
end;

function GetCondition1Text(ACondition: TBlockCondition1): string;
begin
  Result := '???';
  case ACondition of
    bcEqual:
      Result := stbcEqual;
    bcGreater:
      Result := stbcGreater;
    bcLess:
      Result := stbcLess;
    bcGreaterEqual:
      Result := stbcGreaterEqual;
    bcLessEqual:
      Result := stbcLessEqual;
    bcNotEqual:
      Result := obcNotEqual;
    bcContains:
      Result := stbcContains;
    bcNotContains:
      Result := stbcNotContains;
    bcFileExists:
      Result := stbcFileExists;
    bcPathExists:
      Result := stbcPathExists;
  end;
end;

{$IFNDEF D5TODO}
{$IFDEF DELPHI5}

type
  TVariantRelationship = (vrEqual, vrLessThan, vrGreaterThan, vrNotEqual);

function VarCompareValue(const A, B: Variant): TVariantRelationship;
begin
  Result := vrEqual;
end;

function BoolToStr(ABoolean: Boolean; UseBoolStrs: Boolean = False): string;
begin
  if not UseBoolStrs then
  begin
    if ABoolean then
      Result := '1'
    else
      Result := '0';
  end
  else
  begin
    if ABoolean then
      Result := 'True'
    else
      Result := 'False';
  end;
end;
{$ENDIF DELPHI5}
{$ENDIF ~D5TODO}

{ TMakeStudioPluginCommandItem }
constructor TCommandTypeItem.Create(Collection: TCollection);
begin
  inherited Create(Collection);
  FName := '';
  FHint := '';
  FCategory := '';
  FCompatibilityIndex := -1;
  FFileExtensions := '';

  FCallback := nil;
  FBitmap := nil;
  FIsVisible := True;
end;

destructor TCommandTypeItem.Destroy;
begin
  FCallback := nil;
  FBitmap.Free;
  inherited Destroy;
end;

function TCommandTypeItem.GetIdentifier: string;
begin
  if FCallback <> nil then
    Result := FCallback.GetIdentifier
  else
    Result := dmmtNone;
end;

{ TMakeStudioPluginCommandHandler }
constructor TCommandTypes.Create;
begin
  inherited Create(TCommandTypeItem);
  FIFBlockCallback := TIFBlockCallback.Create(nil);
  FELSEBlockCallback := TELSEBlockCallback.Create(nil);
  FENDBlockCallback := TENDBlockCallback.Create(nil);
  FFORBlockCallback := TFORBlockCallback.Create(nil);
  FFOREACHBlockCallback := TErrorBlockCallback.CreateFor(TForEachBlock,
    IDFOREACHBlock, stdFOREACHCaption);
  FRUNCallback := TErrorBlockCallback.CreateFor(TRunCommand, IDRUN,
    stdRUNCaption);
  FWHILEBlockCallback := TWHILEBlockCallback.Create(nil);
  FINCLUDEBlockCallback := TINCLUDEBlockCallback.Create(nil);
  FCOMMENTBlockCallback := TCOMMENTBlockCallback.Create(nil);

  FImageWidth := 16;
  FImageHeight := 16;
  FTRYBlockCallback := TErrorBlockCallback.CreateFor(TErrorBlock, IDTRYBlock,
    stdTRYCaption);
  FEXCEPTBlockCallback := TErrorBlockCallback.CreateFor(TErrorBlock,
    IDEXCEPTBlock, stdEXCEPTCaption);
  FFINALLYBlockCallback := TErrorBlockCallback.CreateFor(TErrorBlock,
    IDFINALLYBlock, stdFINALLYCaption);
  FRAISECallback := TErrorBlockCallback.CreateFor(TRaiseCommand, IDRAISE,
    stdRAISECaption);
  FWARNINGCallback := TErrorBlockCallback.CreateFor(TWarningCommand,
    IDWARNING, stdWARNINGCaption);
  FExtensionCallbacks := TObjectList.Create;
  AddSystemCommands;
end;

destructor TCommandTypes.Destroy;
begin
  FIFBlockCallback.Free;
  FELSEBlockCallback.Free;
  FENDBlockCallback.Free;
  FFORBlockCallback.Free;
  FFOREACHBlockCallback.Free;
  FRUNCallback.Free;
  FWHILEBlockCallback.Free;
  FINCLUDEBlockCallback.Free;
  FTRYBlockCallback.Free;
  FEXCEPTBlockCallback.Free;
  FFINALLYBlockCallback.Free;
  FRAISECallback.Free;
  FWARNINGCallback.Free;
  FExtensionCallbacks.Free;
  inherited;
end;

procedure TCommandTypes.AddSystemCommands;
var
  bmp: Graphics.TBitmap;
begin
  bmp := Graphics.TBitmap.Create;
  try
    bmp.LoadFromResourceName(HInstance, UpperCase(IDIFBlock));
    Add(stdIFCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FIFBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDELSEBlock));
    Add(stdELSECaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FELSEBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDENDBlock));
    Add(stdENDCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FENDBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDFORBlock));
    Add(stdFORCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FFORBlockCallback));
    Add(stdFOREACHCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FFOREACHBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDWHILEBlock));
    Add(stdWHILECaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FWHILEBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDTRYBlock));
    Add(stdTRYCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FTRYBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDEXCEPTBlock));
    Add(stdEXCEPTCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FEXCEPTBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDFINALLYBlock));
    Add(stdFINALLYCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FFINALLYBlockCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDRAISE));
    Add(stdRAISECaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FRAISECallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDEXCEPTBlock)); // triangle
    Add(stdWARNINGCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FWARNINGCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDINCLUDEBlock));
    Add(stdINCLUDECaption, '', stProgramControlCategory, bmp,
      ProgramDefaultExt + ';' + ScriptFileExt,
      -1, ICommandCallback(FINCLUDEBlockCallback));
    Add(stdRUNCaption, '', stProgramControlCategory, bmp, '', -1,
      ICommandCallback(FRUNCallback));
    bmp.LoadFromResourceName(HInstance, UpperCase(IDCOMMENT));
    Add(stdCOMMENTCaption, '', stSystemCategory, bmp, ProgramDefaultExt, -1,
      ICommandCallback(FCOMMENTBlockCallback));
  finally
    bmp.Free;
  end;
end;

procedure TCommandTypes.Add(const CommandName: WideString;
  const CommandHint: WideString; const CommandCategory: WideString;
  const ModuleBitmap: Graphics.TBitmap; const DragDropFileExtensions: WideString;
  CompatibilityIndex: Integer; const Callback: IDispatch);
var
  M: TCommandTypeItem;
begin
  M := Add;
  // plugins register the English texts
  M.Name := TranslateText(CommandName);
  M.Hint := TranslateText(CommandHint);
  M.Category := TranslateText(CommandCategory);
  if M.Category = '' then
    M.Category := stDefaultCategory;
  M.FileExtensions := DragDropFileExtensions;
  M.CompatibilityIndex := CompatibilityIndex;
  M.Callback := Callback as ICommandCallback;

  // Add the bitmap. Without one an empty bitmap is used, it is transparent
  M.Bitmap := Graphics.TBitmap.Create;
  if ModuleBitmap <> nil then
    M.Bitmap.Assign(ModuleBitmap)
  else
    M.Bitmap.SetSize(ImageWidth, ImageHeight);
  M.Bitmap.PixelFormat := pf8bit;
end;

function TCommandTypes.GetCommandTypeItem(Value: NativeInt): TCommandTypeItem;
begin
  Result := TCommandTypeItem(inherited Items[Value]);
end;

function TCommandTypes.Add: TCommandTypeItem;
begin
  Result := TCommandTypeItem(inherited Add);
end;

function TCommandTypes.GetItemByID(ID: string): TCommandTypeItem;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
  begin
    if SameText(ID, Items[I].Identifier) then
    begin
      Result := Items[I];
      Break;
    end
  end;
  if (Result = nil) and IsExtensionCommand(ID) then
    Result := AddExtensionCommand(ID);
end;

function TCommandTypes.AddExtensionCommand(const AIdentifier: string)
  : TCommandTypeItem;
var
  Callback: TErrorBlockCallback;
  bmp: Graphics.TBitmap;
  Name: string;
begin
  Name := Copy(AIdentifier, Length(ExtensionPrefix) + 1);
  Callback := TErrorBlockCallback.CreateFor(TExtensionCommand, AIdentifier, Name);
  FExtensionCallbacks.Add(Callback);
  bmp := Graphics.TBitmap.Create;
  try
    bmp.LoadFromResourceName(HInstance, UpperCase(IDINCLUDEBlock));
    Add(Copy(Name, Pos('.', Name) + 1), '', Copy(Name, 1, Pos('.', Name) - 1),
      bmp, '', -1, ICommandCallback(Callback));
  finally
    bmp.Free;
  end;
  Result := Items[Count - 1];
  Result.IsVisible := False;
end;

function TCommandTypes.ShowExtensions(const AUsed: TArray<TExtensionFolder>)
  : Boolean;
var
  Extension: TExtensionFolder;
  Command, Description: TCommandDescription;
  I: Integer;
begin
  Result := False;
  // items for the commands which are not used yet
  for Extension in AUsed + GetInstalledExtensions do
    for Command in Extension.Commands do
      GetItemByID(Command.Identifier);
  for I := 0 to Count - 1 do
    if IsExtensionCommand(Items[I].Identifier) then
    begin
      Description := FindExtensionCommand(AUsed, Items[I].Identifier);
      Result := Result or (Items[I].IsVisible <> (Description <> nil));
      Items[I].IsVisible := Description <> nil;
      if Description <> nil then
        Items[I].Hint := TExtensionDescription(Description).LocalText;
    end;
end;

function TCommandTypes.GetItemByExtension(AFileExtension: string)
  : TCommandTypeItem;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
  begin
    if Pos(UpperCase(AFileExtension), UpperCase(Items[I].FFileExtensions)) > 0
    then
    begin
      // return only the first found item
      Result := Items[I];
      Break;
    end
  end;
end;

function TCommandTypes.GetItemsByExtension(AFileExtension: string)
  : TCommandTypeItemList;
var
  I: Integer;
begin
  Result := TCommandTypeItemList.Create;
  for I := 0 to Count - 1 do
  begin
    if Pos(UpperCase(AFileExtension), UpperCase(Items[I].FFileExtensions)) > 0
    then
    begin
      Result.Add(Items[I]);
    end
  end;
end;

function TCommandTypes.GetItemCountByExtension(AFileExtension: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Count - 1 do
    if Pos(UpperCase(AFileExtension), UpperCase(Items[I].FFileExtensions)) > 0
    then
      Inc(Result);
end;

function TCommandTypes.GetItemByCompatibilityIndex(AIndex: Integer)
  : TCommandTypeItem;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
  begin
    if AIndex = Items[I].CompatibilityIndex then
    begin
      Result := Items[I];
      Break;
    end
  end;
end;

{ TCustomCommand }
constructor TCustomCommand.Create(AProgram: TProgram);
begin
  inherited Create;
  FIdentifier := dmmtNone;
  FCaption := stAbstracTCustomCommand;
  FProgram := AProgram;
  FIndent := 0;
  FProgramLevel := 0;
  FBreakpoint := False;
end;

procedure TCustomCommand.SetIdentifier(Value: string);
begin
  FIdentifier := Value;
end;

procedure TCustomCommand.SetIgnoreExecutionError(const Value: Boolean);
begin
  if Value <> FIgnoreExecutionError then
  begin
    FIgnoreExecutionError := Value;
    OwnerProgram.DoItemChanged(OwnerProgram.IndexOf(Self));
  end;
end;

procedure TCustomCommand.SetWarningsAreErrors(const Value: Boolean);
begin
  if Value <> FWarningsAreErrors then
  begin
    FWarningsAreErrors := Value;
    OwnerProgram.DoItemChanged(OwnerProgram.IndexOf(Self));
  end;
end;

procedure TCustomCommand.SetIsIgnored(const Value: Boolean);
begin
  if Value <> FIsIgnored then
  begin
    FIsIgnored := Value;
    OwnerProgram.DoItemChanged(OwnerProgram.IndexOf(Self));
  end;
end;

function TCustomCommand.GetIdentifier: string;
begin
  Result := FIdentifier;
end;

destructor TCustomCommand.Destroy;
begin
  inherited Destroy;
end;

function TCustomCommand.GetCaption: string;
begin
  Result := FCaption;
end;

procedure TCustomCommand.SetCaption(Value: string);
begin
  FCaption := Value;
end;

function TCustomCommand.GetIndent: Integer;
begin
  Result := ProgramLevel * ScalePixel(DEFAULTINDENT);
  if Result < 0 then
    Result := 0;
end;

function TCustomCommand.GetID: Integer;
begin
  Result := FProgram.IndexOf(Self);
end;

procedure TCustomCommand.GetFromStringList(sl: TStringList);
begin
  // FIdentifier := Owner.GetCommandTypeFromStringList(sl);
  // without a caption the command keeps its own one
  if sl.IndexOfName(stdcCaption) >= 0 then
    Caption := sl.Values[stdcCaption];
  IsIgnored := StrToBoolDef(sl.Values[stdcIgnore], False);
  IgnoreExecutionError := StrToBoolDef(sl.Values[stdcIgnoreError], False);
  WarningsAreErrors := StrToBoolDef(sl.Values[stdcWarningsAreErrors], False);
  ResultVariable := Trim(sl.Values[stdcSaveResult]);
end;

procedure TCustomCommand.WriteToStringList(sl: TStringList);
begin
  sl.Clear;
  BeginEnglish;
  try
    sl.Add(FillSpaces(ProgramLevel * 2 + 2) + stdcCaption + '=' + Caption);
  finally
    EndEnglish;
  end;
  sl.Add(FillSpaces(ProgramLevel * 2 + 2) + stdcIgnore + '=' +
    BoolToStr(IsIgnored));
  // only written if it is set, so other scripts stay unchanged
  if IgnoreExecutionError then
    sl.Add(FillSpaces(ProgramLevel * 2 + 2) + stdcIgnoreError + '=' +
      BoolToStr(IgnoreExecutionError));
  if WarningsAreErrors then
    sl.Add(FillSpaces(ProgramLevel * 2 + 2) + stdcWarningsAreErrors + '=' +
      BoolToStr(WarningsAreErrors));
  if ResultVariable <> '' then
    sl.Add(FillSpaces(ProgramLevel * 2 + 2) + stdcSaveResult + '=' +
      ResultVariable);
  // sl.Add('  ' + stdcCommandType + '=' + Identifier);
end;

function TCustomCommand.Edit: Boolean;
begin
  MessageDlg(stdErrNoEditBaseCommand, mtInformation, [mbOK], 0);
  Result := True;
end;

function TCustomCommand.Run: Boolean;
begin
  DoLogbookMessage(stdBreak);
  DoLogbookMessage(stdErrNoRunBaseCommand);
  DoLogbookMessage(stdBreak);
  Result := True;
end;

function TCustomCommand.GetDrawHeight(Canvas: TCanvas): Integer;
begin
  Result := 2;
  Canvas.Font.Style := [fsBold];
  Result := Result + Canvas.TextHeight('X' + Caption) + 2;
  Canvas.Font.Style := [];
  Result := Result + Canvas.TextHeight('X' + Caption) + 2;
end;

procedure TCustomCommand.Draw(Canvas: TCanvas; Rect: TRect;
  State: TOwnerDrawState; ABreakPoint: Integer);
var
  Offset: Integer;
begin
  if odSelected in State then
  begin
    Canvas.Brush.Color := clHighlight;
    Canvas.FillRect(Rect);
  end
  else
  begin
    Canvas.Brush.Color := clWindow;
    Canvas.FillRect(Rect);
  end;
  Offset := 2;
  Canvas.Font.Style := [fsBold];
  Canvas.TextOut(2, Rect.Top + Offset, stdErrCommandNotFound +
    Trim(Identifier + ' ' + Caption));
  // Offset := Canvas.TextHeight(Caption) + 2;
  Canvas.Font.Style := [];
  Canvas.Font.Color := clBlue;
  // Canvas.TextOut(10, Rect.Top + Offset, stNoEdit);
end;

procedure TCustomCommand.SetSelected(const Value: Boolean);
begin
  if Value <> FSelected then
  begin
    FSelected := Value;
    OwnerProgram.DoSelectionChanged(OwnerProgram.IndexOf(Self));
  end;
end;

procedure TCustomCommand.SetBreakpoint(const Value: Boolean);
begin
  if Value <> FBreakpoint then
  begin
    FBreakpoint := Value;
    OwnerProgram.DoItemChanged(OwnerProgram.IndexOf(Self));
  end;
end;

{ TCommand }
constructor TCommand.Create(ACommandType: TCommandTypeItem; AProgram: TProgram);
var
  V: IDispatch;
  DummyIntf: IUnknown;
begin
  inherited Create(AProgram);
  FCommand := nil;
  FCommand2 := nil;
  FCommandItem := ACommandType;

  if FCommandItem <> nil then
  begin
    V := FCommandItem.Callback.CreateCommand;
    if Supports(V, IID_ICommand2, DummyIntf) then
    begin
      FCommand2 := V as ICommand2;
    end
    else if Supports(V, IID_ICommand, DummyIntf) then
      FCommand := V as ICommand;
  end;

  if (FCommand = nil) and (FCommand2 = nil) then
    FCommandItem := nil;
end;

function TCommand.GetParamNames: TArray<string>;
var
  I: Integer;
begin
  Result := nil;
  if FCommand2 <> nil then
    for I := 0 to FCommand2.ParamCount - 1 do
      Result := Result + [string(FCommand2.ParamNames[I])]
  else if FCommand <> nil then
    for I := 0 to FCommand.ParamCount - 1 do
      Result := Result + [string(FCommand.ParamNames[I])];
end;

function TCommand.GetParam(const AName: string): string;
begin
  Result := '';
  if FCommand2 <> nil then
    Result := FCommand2.ParamValues[AName]
  else if FCommand <> nil then
    Result := FCommand.ParamValues[AName];
end;

procedure TCommand.SetParam(const AName, AValue: string);
begin
  if FCommand2 <> nil then
    FCommand2.ParamValues[AName] := AValue
  else if FCommand <> nil then
    FCommand.ParamValues[AName] := AValue;
end;

constructor TCommand.CreateUnknown(const AIdentifier: string;
  AProgram: TProgram);
begin
  Create(nil, AProgram);
  FUnknownIdentifier := AIdentifier;
  FUnknownLines := TStringList.Create;
end;

destructor TCommand.Destroy;
begin
  FUnknownLines.Free;
  FCommand := nil;
  FCommand2 := nil;
  inherited Destroy;
end;

procedure TCommand.SetIdentifier(Value: string);
begin
  // FIdentifier := Value;
end;

function TCommand.GetIdentifier: string;
begin
  Result := FUnknownIdentifier;
  if FCommand <> nil then
  begin
    Result := FCommandItem.Identifier;
  end;
  if FCommand2 <> nil then
  begin
    Result := FCommandItem.Identifier;
  end;
end;

function TCommand.GetCaption: string;
begin
  Result := FCaption;
  if FCommand <> nil then
    Result := FCommand.Get_Caption;
  if FCommand2 <> nil then
    Result := FCommand2.Get_Caption;
end;

procedure TCommand.SetCaption(Value: string);
begin
  if FCommand <> nil then
    FCommand.Set_Caption(Value)
  else if FCommand2 <> nil then
    FCommand2.Set_Caption(Value)
  else
    FCaption := Value;
end;

procedure TCommand.SetFilename(AFilename: string);
begin
  if FCommand <> nil then
    FCommand.SetFilename(AFilename);
  if FCommand2 <> nil then
    FCommand2.SetFilename(AFilename);
end;

function TCommand.MakeIndent: string;
begin
  Result := FillSpaces(ProgramLevel * 2 + 2);
end;

procedure TCommand.GetFromStringList(sl: TStringList);
var
  I: Integer;
  S: String;
begin
  inherited GetFromStringList(sl);
  TrimStringListLeft(sl);
  if FUnknownLines <> nil then
  begin
    FUnknownLines.Assign(sl);
    Exit;
  end;
  try
    for I := 0 to sl.Count - 1 do
    begin
      if SameText(sl.Names[I], stdcSaveResult) then
        Continue; // not a parameter of the command
      S := sl.Values[sl.Names[I]]; // for error handling
      if FCommand <> nil then
        FCommand.ParamValues[sl.Names[I]] := sl.Values[sl.Names[I]];
      if FCommand2 <> nil then
        FCommand2.ParamValues[sl.Names[I]] := sl.Values[sl.Names[I]];
    end;
  except
    On E: Exception do
    begin
      S := Format(StrErrorSettingParam, [Caption, S, E.Message]);
      // with a wrong value it would do something else
      if FCommand2 <> nil then
        raise Exception.Create(S);
      DoLogbookMessage(S);
    end;
  end;
end;

procedure TCommand.WriteToStringList(sl: TStringList);
var
  sl1: TStringList;
  I: Integer;
begin
  inherited WriteToStringList(sl);
  if FUnknownLines <> nil then
  begin
    // the caption is written only if there was one
    if FUnknownLines.IndexOfName(stdcCaption) < 0 then
      sl.Delete(0);
    for I := 0 to FUnknownLines.Count - 1 do
      if not SameText(FUnknownLines.Names[I], stdcCaption) and
        not SameText(FUnknownLines.Names[I], stdcIgnore) and
        not SameText(FUnknownLines.Names[I], stdcIgnoreError) and
        not SameText(FUnknownLines.Names[I], stdcWarningsAreErrors) and
        not SameText(FUnknownLines.Names[I], stdcSaveResult) then
        sl.Add(MakeIndent + FUnknownLines[I]);
  end
  else
  begin
    sl1 := TStringList.Create;
    try
      if FCommand <> nil then
        for I := 0 to FCommand.ParamCount - 1 do
          sl.Add(MakeIndent + FCommand.ParamNames[I] + '=' +
            FCommand.ParamValues[FCommand.ParamNames[I]]);

      if FCommand2 <> nil then
        for I := 0 to FCommand2.ParamCount - 1 do
          sl.Add(MakeIndent + FCommand2.ParamNames[I] + '=' +
            FCommand2.ParamValues[FCommand2.ParamNames[I]]);

      sl.AddStrings(sl1);
    finally
      sl1.Free;
    end;
  end;
end;

function TCommand.Edit: Boolean;
begin
  Result := False;
  if FCommand <> nil then
    Result := FCommand.EditItem;
  if GetExtensionCommand <> nil then
    Result := OwnerProgram.EditExtension(GetExtensionCommand)
  else if FCommand2 <> nil then
    Result := FCommand2.EditItem;
  if Result then
  begin
    OwnerProgram.DoItemChanged(OwnerProgram.IndexOf(Self));
    OwnerProgram.Modified := True;
  end;
end;

function TCommand.Run: Boolean;
var
  S: string;
begin
  Result := False;
  // only in old files, scripts are checked before they start
  if FUnknownLines <> nil then
  begin
    if FUnknownIdentifier.Contains('.') then
      S := MissingExtensionText(nil, FUnknownIdentifier)
    else
      S := stdErrCommandNotFound + FUnknownIdentifier;
    SetCommandError(0, S);
    DoLogbookMessage(S);
    Exit;
  end;
  if FCommand <> nil then
    Result := FCommand.ExecuteItem;
  if FCommand2 <> nil then
  begin

    // the only commands which are handeled escpecially are INCLUDE and RUN
    // because a new instance of TProgram is required and the Level of INCLUDES has
    // to be counted to provide a stack overflow
    if CommandItem.Identifier = IDINCLUDEBlock then
    begin
      Result := RunInclude(FCommand2);
    end
    else if CommandItem.Identifier = IDRUN then
      Result := RunScript
    else if GetExtensionCommand <> nil then
      Result := RunExtension

    // else - every other command
    else
      Result := FCommand2.ExecuteItem;
  end;
end;

function TCommand.GetDrawHeight(Canvas: TCanvas): Integer;
var
  I: Integer;
  sl: TStringList;
begin
  Result := 20;
  if FCommand <> nil then
    Result := FCommand.MeasureItem(Canvas.Handle, OwnerProgram.BriefView);
  if FCommand2 <> nil then
  begin
    if FCommand2.OwnerDraw then
      Result := FCommand2.MeasureItem(Canvas.Handle, OwnerProgram.BriefView)
    else
      Result := -1;
  end;

  // nur Titel darstellen
  if IsIgnored then
    Result := -1;

  if Result < 0 then // auto
  begin
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(Caption) + 2;
    if (not FProgram.BriefView) and (not IsIgnored) then
    begin
      Canvas.Font.Style := [];

      if FCommand <> nil then
        for I := 0 to FCommand.ParamCount - 1 do
          Result := Result + Canvas.TextHeight(FCommand.ParamNames[I]) + 2;

      if FCommand2 <> nil then
      begin
        sl := TStringList.Create;
        try
          sl.Text := FCommand2.PreviewText;
          for I := 0 to sl.Count - 1 do
            Result := Result + Canvas.TextHeight(sl[I]) + 2;
        finally
          sl.Free;
        end;
      end;

    end;
  end;

  if Result < 20 then
  begin
    Result := 20;
  end;

  if CommandItem <> nil then
  begin
    if Result < ScalePixel(CommandItem.Bitmap.Height) + 4 then
    begin
      Result := ScalePixel(CommandItem.Bitmap.Height) + 4;
    end;
  end;
end;

procedure TCommand.Draw(Canvas: TCanvas; Rect: TRect; State: TOwnerDrawState;
  ABreakPoint: Integer);
var
  Note: string;
  TextRect: TRect;
  CommandBitmapRect: TRect;
  GutterRect: TRect;
  sl: TStringList;

  Offset, I: Integer;
  InternalPaint: Boolean;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if odSelected in State then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Canvas.Font.Name := 'Tahoma';

  if ((FCommand = nil) and (FCommand2 = nil)) or (FCommandItem = nil) then
  begin
    inherited;
    Exit;
  end;

  GutterRect := Rect;
  CommandBitmapRect := Rect;
  TextRect := Rect;
  if OwnerProgram.ShowLines then
    GutterRect.Right := GutterRect.Left + ScalePixel(ProgramGutterWidth);

  if OwnerProgram.ShowLines then
    CommandBitmapRect.Left := GutterRect.Right + 1 + Indent;
  CommandBitmapRect.Right := CommandBitmapRect.Left +
    ScalePixel(CommandItem.Bitmap.Width) + 4;

  TextRect.Left := CommandBitmapRect.Right + 1;

  if odSelected in State then
    Canvas.Brush.Color := clHighlight
  else
    Canvas.Brush.Color := clWindow;
  Canvas.FillRect(TextRect);

  if IsIgnored then
    InternalPaint := True
  else
  begin
    InternalPaint := False;
    if FCommand <> nil then
      InternalPaint := FCommand.DrawItem(Canvas.Handle, TextRect.Left,
        TextRect.Top, TextRect.Right, TextRect.Bottom, odSelected in State,
        OwnerProgram.BriefView, Canvas.Brush.Color);
    if FCommand2 <> nil then
    begin
      InternalPaint := not FCommand2.OwnerDraw;
      if FCommand2.OwnerDraw then
        InternalPaint := FCommand2.DrawItem(Canvas.Handle, TextRect.Left,
          TextRect.Top, TextRect.Right, TextRect.Bottom, odSelected in State,
          OwnerProgram.BriefView, Canvas.Brush.Color);
    end;
  end;

  if InternalPaint then
  begin

    Offset := 2;

    if IsIgnored then
    begin
      SetCanvasTextColor(clGrayText);
      Canvas.Font.Style := [fsItalic];
    end
    else
    begin
      SetCanvasTextColor(clMenuText);
      Canvas.Font.Style := [fsBold];
    end;

    Canvas.TextOut(TextRect.Left + 2, TextRect.Top + Offset,
      TranslateCaption(Caption));
    if (not FProgram.BriefView) and (not IsIgnored) then
    begin
      Offset := Canvas.TextHeight(Caption) + 2;

      if IsIgnored then
      begin
        Canvas.Font.Style := [fsItalic];
        SetCanvasTextColor(clGrayText);
      end
      else
      begin
        Canvas.Font.Style := [];
        SetCanvasTextColor(clBlue);
      end;

      if FCommand <> nil then
        for I := 0 to FCommand.ParamCount - 1 do
        begin
          Canvas.TextOut(TextRect.Left + 10, TextRect.Top + Offset,
            FCommand.ParamNames[I] + '=' + FCommand.ParamValues
            [FCommand.ParamNames[I]]);
          Offset := Offset + Canvas.TextHeight(FCommand.ParamNames[I] + '=' +
            FCommand.ParamValues[FCommand.ParamNames[I]]) + 2;
        end;
      if FCommand2 <> nil then
      begin
        sl := TStringList.Create;
        try
          sl.Text := FCommand2.PreviewText;
          for I := 0 to sl.Count - 1 do
          begin
            Canvas.TextOut(TextRect.Left + 10, TextRect.Top + Offset, sl[I]);
            Offset := Offset + Canvas.TextHeight(sl[I]) + 2;
          end;
        finally
          sl.Free;
        end;
      end;
    end;
  end;

  Note := '';
  if ResultVariable <> '' then
    Note := Format(stdResultVariable, [ResultVariable]);
  if IgnoreExecutionError then
    Note := Note + IfThen(Note <> '', ', ') + stdErrorsIgnored;
  if WarningsAreErrors then
    Note := Note + IfThen(Note <> '', ', ') + stdWarningsAreErrors;
  if (Note <> '') and not IsIgnored then
  begin
    SetCanvasTextColor(clGrayText);
    Canvas.Font.Style := [fsItalic];
    Canvas.TextOut(TextRect.Right - Canvas.TextWidth(Note) -
      ScalePixel(8), TextRect.Top + 2, Note);
  end;

  // paint bitmap
  if CommandItem.Bitmap <> nil then
  begin
    if CommandItem.Bitmap.Width > 0 then
    begin
      CommandItem.Bitmap.TransparentMode := tmAuto;
      CommandItem.Bitmap.Transparent := True;
      DrawGlyph(Canvas, CommandBitmapRect.Left + 2,
        CommandBitmapRect.Top + 2, CommandItem.Bitmap)
    end
  end;

  // Fill space between line number and indent
  { if ProgramLevel > 0 then
    begin
    bRect := Rect;
    if FProgram.ShowLines then
    bRect.Left := DEFAULTLINEINDENT;
    bRect.Right := Indent;
    Canvas.Brush.Color := clWindow;
    Canvas.FillRect(bRect);
    Canvas.Pen.Color := clBtnShadow;
    Canvas.Pen.Style := psDot;
    Canvas.MoveTo(bRect.Right - 8, bRect.Top);
    Canvas.LineTo(bRect.Right - 8, bRect.Bottom);
    end; }

  if Breakpoint then
    FProgram.ShowLines := True;

  // paint line number
  if FProgram.ShowLines then
  begin
    Canvas.Brush.Color := $00F4F4F4;
    Canvas.FillRect(GutterRect);
    Canvas.Font.Name := 'Courier New';
    Canvas.Font.Color := $00CC9999;
    // Canvas.Font.Style := [fsBold];
    Canvas.TextOut(GutterRect.Left + 2, GutterRect.Top + 2, IntToStr(ID + 1));
  end;

  // paint Breakpoint
  if Breakpoint then
  begin
    FProgram.BreakpointBmp.TransparentMode := tmAuto;
    FProgram.BreakpointBmp.Transparent := True;
    DrawGlyph(Canvas, GutterRect.Left + 2, GutterRect.Top + 2,
      FProgram.BreakpointBmp);
  end;

  // paint ignored line glyph
  if IsIgnored then
  begin
    FProgram.CommentBmp.TransparentMode := tmAuto;
    FProgram.CommentBmp.Transparent := True;
    DrawGlyph(Canvas, GutterRect.Left + ScalePixel(20), GutterRect.Top + 2,
      FProgram.CommentBmp);
  end;
end;

function TCommand.GetOwnerDraw: Boolean;
begin
  if SupportsCommand2 then
    Result := FCommand2.OwnerDraw
  else
    Result := True;
end;

function TCommand.GetPreviewText: string;
begin
  if SupportsCommand2 then
    Result := FCommand2.PreviewText
  else
    Result := '';
end;

function TCommand.Notifiy(Notification: WideString; Parameter: OleVariant)
  : OleVariant;
begin
  if SupportsCommand2 then
    Result := FCommand2.Notify(Notification, Parameter)
  else
    Result := varEmpty;
end;

function TCommand.GetSupportsCommand2: Boolean;
begin
  Result := FCommand2 <> nil;
end;

function TCommand.RunInclude(aCommand: ICommand2): Boolean;
var
  IncludeFilename: String;
begin
  Result := False;
  IncludeFilename := VarhandlerRef.ReplaceVarsInString
    (FCommand2.ParamValues[stdcFilename]);
  if FileExists(IncludeFilename) then
    Result := ExecuteFile(IncludeFilename)
  else
  begin
    SetCommandError(0, Format(stdErrIncludeFileNotFoud, [IncludeFilename]));
    DoLogbookMessage(Format(stdErrIncludeFileNotFoud, [IncludeFilename]));
  end;
end;

// Exceptions are errors of this command, for example a missing input
function TCommand.CallScript(const AFilename: string; const AInputs, ASecrets,
  AResults: TNamePairs; out AValues: TArray<TJsonItem>): Boolean;
var
  Inputs: TNamePairs;
  Scope: TVariableScope;
  I: Integer;
begin
  AValues := nil;
  // the script does not know the variables in the values
  Inputs := Copy(AInputs);
  for I := 0 to High(Inputs) do
    Inputs[I].Value := VarhandlerRef.ReplaceVarsInString(Inputs[I].Value);

  Scope := TVariableScope.Create(VarhandlerRef);
  try
    try
      SetErrorVariables(VarhandlerRef, Default (TProgramError));
      Result := ExecuteFile(AFilename,
        procedure(AProgram: TProgram)
        var
          Descriptions: TArray<TInputDescription>;
          Pair: TNamePair;
        begin
          AProgram.IsCalled := True;
          try
            Descriptions := AProgram.GetInputs;
          except
            on EInputError do
              Exit; // Execute reports it with the position in the script
          end;
          CheckRunNames(AFilename, Descriptions, Inputs, AResults);
          for Pair in Inputs do
            AProgram.InputValues.Add(Pair.Key + '=' + Pair.Value);
          for Pair in ASecrets do
            AProgram.SecretNames.Add(Pair.Key + '=' + Pair.Value);
          if FProgram.Filename <> '' then
            AProgram.InputDir := ExtractFileDir(FProgram.Filename);
        end);
      if Result then
        for I := 0 to High(AResults) do
          AValues := AValues + [VarhandlerRef.GetItem(AResults[I].Key)];
    finally
      Scope.Restore;
    end;
  finally
    Scope.Free;
  end;
  if Result then
    DoLogbookMessage(Format(stdRunFinished, [AFilename]));
end;

procedure SaveRunResults(const AResults: TNamePairs;
  const AValues: TArray<TJsonItem>);
var
  I: Integer;
begin
  for I := 0 to High(AResults) do
  begin
    VarhandlerRef.SetItem(AResults[I].Value, AValues[I]);
    DoLogbookMessage(Format(stdRunResult, [AResults[I].Key, AResults[I].Value,
      VarToStr(AValues[I].Value)]));
  end;
end;

function TCommand.RunScript: Boolean;
var
  Filename: string;
  Results: TNamePairs;
  Values: TArray<TJsonItem>;
  GetParam: TFunc<string, string>;
begin
  GetParam := function(AName: string): string
    begin
      Result := FCommand2.ParamValues[AName];
    end;
  Filename := VarhandlerRef.ReplaceVarsInString
    (FCommand2.ParamValues[stdcFilename]);
  if not FileExists(Filename) then
    raise Exception.CreateFmt(stdErrRunFileNotFound, [Filename]);
  Results := ReadRunPairs(GetParam, False);
  Result := CallScript(ExpandFileName(Filename), ReadRunPairs(GetParam, True),
    nil, Results, Values);
  if Result then
    SaveRunResults(Results, Values);
end;

function TCommand.GetExtensionCommand: TExtensionCommand;
begin
  Result := nil;
  if (FCommand2 <> nil) and IsExtensionCommand(FCommandItem.Identifier) then
    Result := FCommand2 as TExtensionCommand;
end;

function TCommand.RunExtension: Boolean;
var
  Command: TExtensionCommand;
  Extension: TExtensionDescription;
  Results: TNamePairs;
  Values: TArray<TJsonItem>;
begin
  Command := GetExtensionCommand;
  Extension := FProgram.GetExtension(Identifier);
  Command.Check(Extension);
  Results := Command.Results;
  // the last one is the value for "result"
  if (ResultVariable <> '') and (Extension.FirstResult <> '') then
    Results := Results + [TNamePair.Create(Extension.FirstResult,
      ResultVariable)];
  Result := CallScript(Extension.Filename, Command.GetValues(InputPrefix),
    Command.GetValues(PasswordPrefix), Results, Values);
  if not Result then
    Exit;
  SaveRunResults(Command.Results, Values);
  if (ResultVariable <> '') and (Extension.FirstResult <> '') then
    SetCommandResult(Values[High(Values)]);
end;

// Loads and executes another program within this one
function TCommand.ExecuteFile(const IncludeFilename: string;
  const ABeforeExecute: TProc<TProgram>): Boolean;
var
  IncludeProgram: TProgram;
  I: Integer;
  OldFilename:String;
  OldScriptDir: OleVariant;
begin
  Result := False;
  IncludeProgram := TProgram.Create;
  OldFilename := FProgram.Filename; //save actual filename
  OldScriptDir := VarhandlerRef.GetVar(stdcScriptDir);
  try
    IncludeProgram.IncludeLevel := FProgram.IncludeLevel + 1;

    if IncludeProgram.IncludeLevel < 20 then
    begin

      // assign Active Program property
      if FProgram.RootProgram <> nil then
      begin
        FProgram.RootProgram.ActiveProgram := IncludeProgram;

        try
          // Set Root for include program
          IncludeProgram.RootProgram := FProgram.RootProgram;
          IncludeProgram.IsInclude := True;

          // assign all Notifications
          for I := 0 to FProgram.FNotificationList.Count - 1 do
            IncludeProgram.AddNotification
              (TProgramNotificationItem(FProgram.FNotificationList.Items[I])
              .Notification);

          // Load Program
          if not IncludeProgram.LoadFromFile(IncludeFilename) then
          begin
            // otherwise an empty program would be successful
            SetIncludeError(IncludeProgram.LastError);
            Exit;
          end;

          // Debugging and Logbook
          IncludeProgram.HaltOnNextCommand := FProgram.HaltOnNextCommand;
          IncludeProgram.ClearLogbookOnStart := False;

          // Run Program
          if Assigned(ABeforeExecute) then
          begin
            DoLogbookMessage(Format(stdRunStarted, [IncludeFilename]));
            ABeforeExecute(IncludeProgram);
          end
          else
            DoLogbookMessage(Format(stdIncludeStarted, [IncludeFilename]));
          Result := IncludeProgram.Execute;

        finally
          // assign active program to caller
          FProgram.RootProgram.ActiveProgram := FProgram;

          // prevent error on refreshing the active program - clear include
          // notification list
          IncludeProgram.FNotificationList.Clear;

          // Refresh previous program
          FProgram.DoFullRefresh;

          // Debugging
          FProgram.HaltOnNextCommand := IncludeProgram.HaltOnNextCommand;
        end;
      end;

    end
    else
    begin // Stack Overflow
      SetCommandError(0, stdErrIncludeStackOverflow);
      FProgram.SyntaxError(stdErrIncludeStackOverflow);
    end;

  finally
    IncludeProgram.Free;
    //restore actual filename
    VarhandlerRef.SetVar( stdcActiveScriptFile, OldFilename);
    VarhandlerRef.SetVar( stdcActiveScriptDir, ExcludeTrailingPathDelimiter( ExtractFilePath( OldFilename)));
    if not VarIsEmpty(OldScriptDir) then
      VarhandlerRef.SetVar(stdcScriptDir, OldScriptDir);
  end;
end;

{ TProgram }
constructor TProgram.Create;
begin
  inherited Create;
  FNotificationList := TCollection.Create(TProgramNotificationItem);
  FInputValues := TStringList.Create;
  FSecretNames := TStringList.Create;
  FFilename := '';
  FModified := False;
  FCanceled := False;
  FBriefView := False;
  FShowLines := True;
  FBreakpointBmp := Graphics.TBitmap.Create;
  FBreakpointBmp.LoadFromResourceName(HInstance, 'BULLETRED');
  FCommentBmp := Graphics.TBitmap.Create;
  FCommentBmp.LoadFromResourceName(HInstance, 'COMMENT');
  FPositionBmp := Graphics.TBitmap.Create;
  FPositionBmp.LoadFromResourceName(HInstance, 'ARROWGREEN');
  FClearLogbookOnStart := True;
  FRootProgram := nil;
  FActiveProgram := Self;
  IsInclude := False;

  FInitialized := False;
  FSelected := nil;
end;

destructor TProgram.Destroy;
begin
  // first: the plugins are already closed, the editor must not fill its menus
  ClearNotifications;
  Clear;

  FNotificationList.Free;
  FInputValues.Free;
  FSecretNames.Free;

  FBreakpointBmp.Free;
  FCommentBmp.Free;
  FPositionBmp.Free;
  inherited Destroy;
end;

procedure TProgram.Notify(Ptr: Pointer; Action: TListNotification);
begin
  Refresh;

  inherited Notify(Ptr, Action);
end;

function TProgram.GetCommandTypeFromStringList(sl: TStrings): string;
begin
  Result := dmmtNone;
  TrimStringListLeft(sl);
  try
    if sl.Values[stdcCommandType] = '' then
    begin
      Result := dmmtNone;
      if CommandTypes.GetItemByCompatibilityIndex(1) <> nil then
      begin
        Result := CommandTypes.GetItemByCompatibilityIndex(1).Identifier
      end;
    end
    else if Length(sl.Values[stdcCommandType]) < 3 then
    begin
      if CommandTypes.GetItemByCompatibilityIndex
        (StrToInt(sl.Values[stdcCommandType])) <> nil then
      begin
        Result := CommandTypes.GetItemByCompatibilityIndex
          (StrToInt(sl.Values[stdcCommandType])).Identifier
      end;
    end
    else
    begin
      Result := sl.Values[stdcCommandType];
    end;
  except
    Result := dmmtNone;
  end;
end;

function TProgram.CreateCommandFromStringList(sl: TStrings; CommandType: string)
  : TCustomCommand;
var
  LCommandType: string;
begin

  if CommandType <> '' then
    LCommandType := CommandType
  else
    LCommandType := GetCommandTypeFromStringList(sl);

  if SameText(LCommandType, dmmtNone) then
    Result := TCustomCommand.Create(Self)
  else
  begin
    if CommandTypes.GetItemByID(LCommandType) <> nil then
      Result := TCommand.Create(CommandTypes.GetItemByID(LCommandType), Self)
    else
    begin
      Result := TCommand.CreateUnknown(LCommandType, Self);
      // Result.Caption := Format(stdErrCommandNotFound, [aCommandType]);
    end;
  end;

  if Result = nil then
    Result := TCustomCommand.Create(Self);
end;

// Translates a script in the new format into the lines of the old one
procedure TProgram.TranslateScript(const AFilename: string; sl: TStrings);
var
  Script: TScriptProgram;
  Command: TScriptCommand;
begin
  Script := TScriptProgram.Create;
  try
    LoadScriptFile(Script, AFilename);
    for Command in Script do
      if CommandTypes.GetItemByID(Command.Identifier) = nil then
        DoLogbookMessage(Format(stdErrInLine, [Command.Line,
          stdErrCommandNotFound + Command.Identifier]))
      else if IsExtensionCommand(Command.Identifier) and
        (FindExtensionCommand(Script.Used, Command.Identifier) = nil) then
        DoLogbookMessage(Format(stdErrInLine, [Command.Line,
          MissingExtensionText(Script.Used, Command.Identifier)]));
    Script.WriteOld(sl);
  finally
    Script.Free;
  end;
end;

function TProgram.LoadFromFile(AFilename: string): Boolean;
var
  sl: TStringList;
  IsScript: Boolean;
begin
  Result := False;
  FLoadError := '';
  FMissingExtension := '';
  FLastError.Clear;
  Clear;
  // if loading fails, saving must not overwrite the file opened before
  FFilename := '';
  Modified := False;
  sl := TStringList.Create;
  try
    try
      CheckApprovedFile(AFilename);
      LoadScriptLines(sl, AFilename);
      IsScript := IsScriptFilename(AFilename) or IsScriptText(sl);
      if IsScript then
        TranslateScript(AFilename, sl);
      // commands can change the current folder
      FFilename := ExpandFileName(AFilename);
      Modified := False;
      LoadFromStrings(sl);
      Result := True;
      VarhandlerRef.SetVar( stdcActiveScriptFile, FFilename);
      VarhandlerRef.SetVar( stdcActiveScriptDir, ExcludeTrailingPathDelimiter( ExtractFilePath( FFilename)));
      if IsScript then
        VarhandlerRef.SetVar(stdcScriptDir, ExcludeTrailingPathDelimiter
          (ExtractFilePath(ExpandFileName(FFilename))));
    except
      On E: Exception do
      begin
        FLoadError := E.Message;
        if E is EMissingExtension then
          FMissingExtension := EMissingExtension(E).ExtensionName;
        FLastError.Code := DefaultErrorCode;
        FLastError.Message := E.Message;
        FLastError.Filename := ExpandFileName(AFilename);
        if (E is EScriptError) and (EScriptError(E).Line > 0) then
        begin
          // there are no commands, so this is the only position
          FLastError.Line := EScriptError(E).Line;
          FLastError.FileLine := FLastError.Line;
          FLastError.Message := EScriptError(E).Detail;
        end;
        Clear; // no half of a program
        FFilename := '';
        Modified := False;
        DoLogbookMessage(E.Message);
        DoRefresh;
      end;
    end;
  finally
    sl.Free;
  end;
end;

// Description of the result of a command. AIsKnown = False: the plugin has no
// description, so nobody knows if there is a result
function TProgram.GetResultText(ACommand: TCustomCommand;
  out AIsKnown: Boolean): string;
var
  sl: TStringList;
  Script: TScriptProgram;
  Extension: TCommandDescription;
begin
  if IsExtensionCommand(ACommand.Identifier) then
  begin
    Extension := FindExtensionCommand(GetUsedExtensions, ACommand.Identifier);
    AIsKnown := Extension <> nil;
    Result := '';
    if AIsKnown then
      Result := TExtensionDescription(Extension).LocalResultText;
    Exit;
  end;
  sl := TStringList.Create;
  Script := TScriptProgram.Create;
  try
    ACommand.WriteToStringList(sl);
    sl.Insert(0, 'begin ' + ACommand.Identifier);
    sl.Add('end');
    Script.ReadOld(sl);
    Result := CommandResultText(Script, Script[0], AIsKnown);
  finally
    Script.Free;
    sl.Free;
  end;
end;

function TProgram.GetScriptText(const AFilename: string;
  out ALines: TArray<Integer>): string;
var
  sl: TStringList;
  Script: TScriptProgram;
  Dir: string;
  I: Integer;
begin
  Dir := '';
  if AFilename <> '' then
    Dir := ExtractFileDir(ExpandFileName(AFilename));
  sl := TStringList.Create;
  Script := TScriptProgram.Create;
  try
    SaveToStrings(sl);
    Script.ReadOld(sl);
    Result := Script.WriteScript(Dir);
    SetLength(ALines, Script.Count);
    for I := 0 to Script.Count - 1 do
      ALines[I] := Script[I].WrittenLine;
  finally
    Script.Free;
    sl.Free;
  end;
end;

// The extension decides about the format
function TProgram.SaveToFile(AFilename: string): Boolean;
var
  sl: TStringList;
  ScriptText: string;
  Lines: TArray<Integer>;
begin
  Result := False;
  sl := TStringList.Create;
  try
    SaveToStrings(sl);
    // an error must not leave a damaged file behind
    if IsScriptFilename(AFilename) then
      ScriptText := GetScriptText(AFilename, Lines)
    else if IsScriptFilename(FFilename) then
      CheckOldFormat(sl); // the new format allows more than the old one
    FFilename := AFilename;
    Modified := False;
    if IsScriptFilename(AFilename) then
      SaveScriptText(ScriptText, AFilename)
    else
      sl.SaveToFile(AFilename);
    DoRefresh;
    Result := True;
  finally
    sl.Free;
  end;
end;

procedure TProgram.CreateUnknownCommands;
var
  sl: TStringList;
  Script: TScriptProgram;
  Lines: TArray<Integer>;
  Text: string;
  I, Index: Integer;
  IsFound, WasModified: Boolean;
  Used: TArray<TExtensionFolder>;
begin
  IsFound := False;
  Used := GetUsedExtensions;
  for I := 0 to Count - 1 do
    IsFound := IsFound or (Items[I] is TCommand) and
      (TCommand(Items[I]).FUnknownLines <> nil) and
      (FindExtensionCommand(Used, Items[I].Identifier) <> nil);
  if not IsFound then
    Exit;

  sl := TStringList.Create;
  Script := TScriptProgram.Create;
  try
    // the names of the parameters are only known with the extension
    if IsScriptFilename(FFilename) then
      try
        Text := GetScriptText(FFilename, Lines);
        Script.ReadScript(Text, ExtractFileDir(FFilename));
        Script.WriteOld(sl);
      except
        on E: EScriptError do
        begin
          // the program stays as it is
          DoLogbookMessage(E.Message);
          Exit;
        end;
      end
    else
      SaveToStrings(sl);

    WasModified := Modified;
    Index := 0;
    if Selected <> nil then
      Index := IndexOf(Selected);
    LoadFromStrings(sl);
    if (Index >= 0) and (Index < Count) then
      Selected := Items[Index];
    Modified := WasModified;
    DoRefresh;
  finally
    Script.Free;
    sl.Free;
  end;
end;

function TProgram.GetUsedExtensions: TArray<TExtensionFolder>;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
    if not Items[I].IsIgnored and SameText(Items[I].Identifier, IdUse) then
      try
        Result := Result + [LoadExtensionFolder(Items[I].FCommand2.ParamValues
          [stdcFilename])];
      except
        on Exception do
          ; // CheckSyntax reports it
      end;
end;

function TProgram.GetExtension(const AIdentifier: string): TExtensionDescription;
var
  Used: TArray<TExtensionFolder>;
begin
  Used := GetUsedExtensions;
  Result := TExtensionDescription(FindExtensionCommand(Used, AIdentifier));
  if Result = nil then
    raise Exception.Create(MissingExtensionText(Used, AIdentifier));
end;

function TProgram.EditExtension(ACommand: TExtensionCommand): Boolean;
var
  Dir: string;
begin
  Dir := '';
  if FFilename <> '' then
    Dir := ExtractFileDir(FFilename);
  try
    Result := EditExtensionCommand(ACommand, GetExtension(ExtensionPrefix +
      ACommand.Name), Dir);
  except
    on E: Exception do
    begin
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      Result := False;
    end;
  end;
end;

function TProgram.GetInputs: TArray<TInputDescription>;

  function GetItem(ACommand: TCommand): TProgramItem;
  begin
    Result.Identifier := ACommand.Identifier;
    Result.Disabled := ACommand.IsIgnored;
    Result.GetParam := function(AName: string): string
      begin
        Result := '';
        if ACommand.FCommand2 <> nil then
          Result := ACommand.FCommand2.ParamValues[AName];
      end;
  end;

var
  I: Integer;
  ProgramItems: TArray<TProgramItem>;
begin
  SetLength(ProgramItems, Count);
  for I := 0 to Count - 1 do
    ProgramItems[I] := GetItem(Items[I]);
  Result := CollectInputs(ProgramItems);
end;

// Reads the password. False: it is not stored
function ReadProgramSecret(const ADescription: TInputDescription;
  const AFilename: string; AAsk: Boolean; out ASecret: TSecret): Boolean;
begin
  if ADescription.StoredName = '' then
    Exit(False);
  Result := ReadSecret(ADescription.StoredName, ASecret);
  if not Result and AAsk and not ADescription.Optional and Assigned(OnSecretMissing) and
    OnSecretMissing(ADescription, AFilename) then
    Result := ReadSecret(ADescription.StoredName, ASecret);
end;

// Variables with passwords of the running program and of its include files
var
  SecretVariables: TArray<string>;

// False: the password is not stored
function PrepareSecret(const ADescription: TInputDescription;
  const AFilename: string; AAsk: Boolean): Boolean;
var
  Secret: TSecret;
  Error: EInputError;
begin
  try
    Result := ReadProgramSecret(ADescription, AFilename, AAsk, Secret);
  except
    on E: Exception do
    begin
      Error := EInputError.CreateIndex(ADescription.Index, E.Message);
      Error.IsDefault := True;
      raise Error;
    end;
  end;
  if not Result and ADescription.Optional then
  begin
    // no value of the last run
    VarhandlerRef.SetVarEx(ADescription.Name, '');
    if ADescription.UserVariable <> '' then
      VarhandlerRef.SetVarEx(ADescription.UserVariable, '');
    DoLogbookMessage(Format(stdSecretOptional, [ADescription.Name]));
    Exit(True);
  end;
  if not Result then
    Exit;
  SecretVariables := SecretVariables + [ADescription.Name];
  VarhandlerRef.SetVarEx(ADescription.Name, Secret.Password);
  if ADescription.UserVariable <> '' then
    VarhandlerRef.SetVarEx(ADescription.UserVariable, Secret.User);
  if Secret.IsFromEnvironment then
    DoLogbookMessage(Format(stdSecretEnvironment, [ADescription.Name,
      ADescription.StoredName, GetSecretEnvironmentName(SecretEnvironment,
      ADescription.StoredName)]))
  else
    DoLogbookMessage(Format(stdSecretValue, [ADescription.Name,
      ADescription.StoredName]));
  if Length(Secret.Password) < MinSecretLength then
    DoLogbookMessage(Format(stdSecretShort, [ADescription.StoredName]));
end;

// The next program in the editor must not find the passwords of this one. A
// variable of the same name without a password is kept
procedure DeleteSecretVariables;
var
  Name: string;
begin
  for Name in SecretVariables do
    if VarhandlerRef.VarExists(Name) and
      ContainsSecret(xVarToString(VarhandlerRef.GetVar(Name))) then
      VarhandlerRef.DeleteVar(Name);
  SecretVariables := nil;
end;

// Passwords of extensions are missed before the start too. Commands in blocks are
// left out, perhaps they are not executed
procedure TProgram.CheckExtensionSecrets(AStartIndex: Integer);
var
  I: Integer;
  D: TInputDescription;
  Secret: TSecret;
  Command: TExtensionCommand;
  Error: EInputError;
begin
  for I := AStartIndex to Count - 1 do
  begin
    Command := Items[I].GetExtensionCommand;
    if (Command = nil) or Items[I].IsIgnored or (Items[I].ProgramLevel <> 0)
    then
      Continue;
    for D in Command.GetSecrets(GetExtension(Items[I].Identifier)) do
      if not ReadProgramSecret(D, FFilename, True, Secret) and not D.Optional then
      begin
        Error := EInputError.CreateIndex(I, Format(stdErrSecretMissing,
          [D.StoredName]));
        Error.IsDefault := True;
        raise Error;
      end;
  end;
end;

// Also in blocks: a script which demands a certain AI service must not start
// without it
procedure TProgram.CheckAiServices(AStartIndex: Integer);
var
  I: Integer;
  Error: EInputError;
begin
  for I := AStartIndex to Count - 1 do
    if IsAiCommand(Items[I].Identifier) and not Items[I].IsIgnored and
      (TObject(Items[I].FCommand2) is TAiCommand) then
      try
        TAiCommand(TObject(Items[I].FCommand2)).CheckService;
      except
        on E: Exception do
        begin
          // the caller of this program cannot do anything about it
          Error := EInputError.CreateIndex(I, E.Message);
          Error.IsDefault := True;
          raise Error;
        end;
      end;
end;

// Sets the variables of the inputs. A program which is included uses the
// variables of its caller if they exist
procedure TProgram.PrepareInputs(AStartIndex: Integer);
var
  Inputs: TArray<TInputDescription>;
  D: TInputDescription;
  I, FirstMissing, FirstMissingSecret: Integer;
  Names, Missing, MissingSecrets, Dir, S: string;
  Error: EInputError;
  IsKnown: Boolean;
  Value: Variant;
begin
  Inputs := GetInputs;
  for I := 0 to High(Inputs) do
    if Inputs[I].IsSecret and (FSecretNames.IndexOfName(Inputs[I].Name) >= 0)
    then
    begin
      Inputs[I].SecretName := FSecretNames.Values[Inputs[I].Name];
      Inputs[I].Optional := False;
    end;

  Names := '';
  for D in Inputs do
    if D.IsInput then
      Names := Names + IfThen(Names <> '', ', ') + D.Name;
  for I := 0 to FInputValues.Count - 1 do
  begin
    IsKnown := False;
    for D in Inputs do
      IsKnown := IsKnown or
        (D.IsInput and SameText(D.Name, FInputValues.Names[I]));
    if not IsKnown then
      if Names = '' then
        raise EInputError.CreateIndex(-1, Format(stdErrInputUnknownNone,
          [FInputValues.Names[I]]))
      else
        raise EInputError.CreateIndex(-1, Format(stdErrInputUnknown,
          [FInputValues.Names[I], Names]));
  end;

  Dir := '';
  if FFilename <> '' then
    Dir := ExtractFileDir(ExpandFileName(FFilename));
  Missing := '';
  FirstMissing := -1;
  MissingSecrets := '';
  FirstMissingSecret := -1;
  for D in Inputs do
  begin
    if D.IsResult then
    begin
      // a value of the last run must not be taken for the result
      if (IsCalled or not IsInclude) and (AStartIndex = 0) then
        VarhandlerRef.DeleteVar(D.Name);
      Continue;
    end;

    if D.IsSecret then
    begin
      // after "Cancel" the other passwords are not needed
      if not PrepareSecret(D, FFilename, FirstMissingSecret < 0) then
      begin
        if FirstMissingSecret < 0 then
          FirstMissingSecret := D.Index;
        MissingSecrets := MissingSecrets + IfThen(MissingSecrets <> '', ', ') +
          D.StoredName;
      end;
      Continue;
    end;

    I := FInputValues.IndexOfName(D.Name);
    if I >= 0 then
    begin
      S := FInputValues.ValueFromIndex[I];
      if FReplaceInputVars then
        S := VarhandlerRef.ReplaceVarsInString(S);
      Value := ConvertInput(D, S, FInputDir);
    end
    else if IsInclude and not IsCalled and VarhandlerRef.VarExists(D.Name) then
      Value := ConvertInput(D, xVarToString(VarhandlerRef.GetVar(D.Name)), '')
    else if D.HasDefault then
      try
        Value := ConvertInput(D, VarhandlerRef.ReplaceVarsInString(D.Default),
          Dir);
      except
        on E: EInputError do
        begin
          E.IsDefault := True;
          raise;
        end;
      end
    else
    begin
      if FirstMissing < 0 then
        FirstMissing := D.Index;
      Missing := Missing + IfThen(Missing <> '', ', ') + D.Name;
      Continue;
    end;
    VarhandlerRef.SetVarEx(D.Name, Value);
    DoLogbookMessage(Format(stdInputValue, [D.Name, VarToStr(Value)]));
  end;
  if Missing <> '' then
    raise EInputError.CreateIndex(FirstMissing, Format(stdErrInputMissing,
      [Missing]));
  CheckExtensionSecrets(AStartIndex);
  CheckAiServices(AStartIndex);
  if MissingSecrets <> '' then
  begin
    // the caller of this program cannot do anything about it
    Error := EInputError.CreateIndex(FirstMissingSecret,
      Format(stdErrSecretMissing, [MissingSecrets]));
    Error.IsDefault := True;
    raise Error;
  end;
end;

function TProgram.Execute: Boolean;
begin
  Result := Execute(0);
end;

procedure TProgram.SyntaxError(const AMessage: string; AIndex: Integer = -1);
var
  S: string;
begin
  FLastError.Clear;
  FLastError.Message := AMessage;
  FLastError.Code := DefaultErrorCode;
  FLastError.Line := AIndex + 1;
  if (AIndex >= 0) and (AIndex < Count) then
    FLastError.Command := Items[AIndex].Caption;
  FLastError.Filename := FFilename;

  S := MaskSecrets(AMessage);
  if AIndex >= 0 then
    S := Format(stdErrInLine, [AIndex + 1, S]);

  // nobody can close a dialog if the command line version runs unattended
  if IsConsole then
    DoLogbookMessage(S)
  else
    MessageDlg(S, mtError, [mbOK], 0);
end;

procedure TProgram.FindTrySections(TryIndex: Integer;
  out ExceptIndex, FinallyIndex, EndIndex: Integer);
var
  I: Integer;
begin
  ExceptIndex := -1;
  FinallyIndex := -1;
  EndIndex := -1;
  for I := TryIndex + 1 to Count - 1 do
    if (Items[I].ProgramLevel = Items[TryIndex].ProgramLevel) and
      not Items[I].IsIgnored then
    begin
      if SameText(Items[I].Identifier, IDEXCEPTBlock) then
        ExceptIndex := I
      else if SameText(Items[I].Identifier, IDFINALLYBlock) then
        FinallyIndex := I
      else
      begin
        EndIndex := I;
        Exit;
      end;
    end;
end;

// Is only called after a change: an older script can use the same names
procedure SetMessageVariables;
begin
  VarhandlerRef.SetVar(stdcErrorCount, RunMessageTotal(rmError));
  VarhandlerRef.SetVar(stdcWarningCount, RunMessageTotal(rmWarning));
end;

function TProgram.Execute(StartIndex: Integer): Boolean;
type
  TTryState = (tsTry, tsExcept, tsFinally);

  TTryFrame = record
    TryIndex: Integer;
    ExceptIndex, FinallyIndex, EndIndex: Integer;
    State: TTryState;
    Error: TProgramError; // the error handled by except or finally
    RaiseAgain: Boolean; // finally: pass the error on at the end of the block
  end;

var
  HadError: Boolean;
  D: TInputDescription;
  S: string;
  Frames: TArray<TTryFrame>; // active try blocks, the innermost at the end
  ResultError: TProgramError;

  procedure PushFrame(TryIndex: Integer);
  var
    F: TTryFrame;
  begin
    F := Default (TTryFrame);
    F.TryIndex := TryIndex;
    FindTrySections(TryIndex, F.ExceptIndex, F.FinallyIndex, F.EndIndex);
    Frames := Frames + [F];
  end;

  // after an error is handled, the variables describe the error of the
  // surrounding except section again
  procedure PopFrame;
  var
    I: Integer;
    WasHandled: Boolean;
  begin
    WasHandled := not Frames[High(Frames)].Error.IsEmpty;
    SetLength(Frames, Length(Frames) - 1);
    if WasHandled then
      for I := High(Frames) downto 0 do
        if not Frames[I].Error.IsEmpty then
        begin
          SetErrorVariables(VarhandlerRef, Frames[I].Error);
          Break;
        end;
  end;

  // Execution starts within the program: enter the surrounding try blocks
  procedure EnterFrames(AStartIndex: Integer);
  var
    I: Integer;
    X, F, E: Integer;
  begin
    Frames := nil;
    for I := 0 to AStartIndex - 1 do
      if SameText(Items[I].Identifier, IDTRYBlock) and not Items[I].IsIgnored
      then
      begin
        FindTrySections(I, X, F, E);
        if E >= AStartIndex then
        begin
          PushFrame(I);
          if (F >= 0) and (AStartIndex > F) then
            Frames[High(Frames)].State := tsFinally
          else if (X >= 0) and (AStartIndex > X) then
            Frames[High(Frames)].State := tsExcept;
        end;
      end;
  end;

  function GetBlockEnd(AIndex: Integer): Integer;
  begin
    Result := AIndex + 1;
    while (Result < Count) and (Items[Result].IsIgnored or
      (Items[Result].ProgramLevel <> Items[AIndex].ProgramLevel)) do
      Inc(Result);
  end;

  // Loop around APosition which continues with the next entry after an error,
  // -1 if there is none within the current try block
  function FindKeepGoing(APosition: Integer; const AError: TProgramError)
    : Integer;
  var
    First: Integer;
  begin
    First := 0;
    if Length(Frames) > 0 then
      First := Frames[High(Frames)].TryIndex;
    for Result := APosition - 1 downto First do
      if SameText(Items[Result].Identifier, IDFOREACHBlock) and
        not Items[Result].IsIgnored and (GetBlockEnd(Result) >= APosition) and
        (TObject(Items[Result].FCommand2) is TForEachBlock) and
        TForEachBlock(TObject(Items[Result].FCommand2))
        .HandleEntryError(AError.Message) then
        Exit;
    Result := -1;
  end;

  // An error leaves the loops which do not contain AIndex
  procedure ResetLoops(AIndex: Integer);
  var
    I: Integer;
  begin
    for I := 0 to Count - 1 do
      if SameText(Items[I].Identifier, IDFOREACHBlock) and
        ((AIndex < I) or (GetBlockEnd(I) < AIndex)) then
        Items[I].Notifiy('Reset', 0);
  end;

  // Returns the line which handles the error or -1
  function FindHandler(const AError: TProgramError; APosition: Integer)
    : Integer;
  begin
    SetErrorVariables(VarhandlerRef, AError);
    SetErrorHandled(AError, False);
    while True do
    begin
      Result := FindKeepGoing(APosition, AError);
      if Result >= 0 then
      begin
        SetErrorHandled(AError, True);
        Exit;
      end;
      if Length(Frames) = 0 then
        Break;
      with Frames[High(Frames)] do
      begin
        if (State = tsTry) and (ExceptIndex >= 0) then
        begin
          State := tsExcept;
          Error := AError;
          SetErrorHandled(AError, True);
          DoLogbookMessage(Format(stdErrorHandled, [stdEXCEPTCaption,
            ExceptIndex + 1]));
          Exit(ExceptIndex + 1);
        end;
        if (State <> tsFinally) and (FinallyIndex >= 0) then
        begin
          State := tsFinally;
          Error := AError;
          RaiseAgain := True;
          DoLogbookMessage(Format(stdErrorHandled, [stdFINALLYCaption,
            FinallyIndex + 1]));
          Exit(FinallyIndex + 1);
        end;
      end;
      SetLength(Frames, Length(Frames) - 1);
    end;
    FLastError := AError;
    // for the program which includes this one
    SetIncludeError(AError);
    Result := -1;
  end;

  // APosition: index of the command which failed
  function HandleError(const AError: TProgramError; APosition: Integer)
    : Integer;
  begin
    Result := FindHandler(AError, APosition);
    ResetLoops(Result);
  end;

  // end of the try or except section
  function LeaveSection: Integer;
  begin
    with Frames[High(Frames)] do
      if FinallyIndex >= 0 then
      begin
        State := tsFinally;
        Result := FinallyIndex + 1;
      end
      else
        Result := EndIndex;
  end;

  // end of the whole block
  function LeaveTry: Integer;
  var
    F: TTryFrame;
  begin
    F := Frames[High(Frames)];
    if F.RaiseAgain then
    begin
      SetLength(Frames, Length(Frames) - 1);
      Result := HandleError(F.Error, F.EndIndex);
    end
    else
    begin
      PopFrame;
      Result := F.EndIndex + 1;
    end;
  end;

  // Error of the command "raise error"
  function GetRaiseError(Index: Integer): TProgramError;
  var
    I: Integer;
    S: string;
  begin
    S := '';
    if Items[Index].FCommand2 <> nil then
      S := VarhandlerRef.ReplaceVarsInString
        (Items[Index].FCommand2.ParamValues[stdcRaiseMessage]);
    if S = '' then
      for I := High(Frames) downto 0 do
        if (Frames[I].State = tsExcept) and not Frames[I].Error.IsEmpty then
          Exit(Frames[I].Error);

    ResetCommandError;
    if S = '' then
      SetCommandError(0, stdErrRaiseWithoutError)
    else
      SetCommandError
        (StrToIntDef(Items[Index].FCommand2.ParamValues[stdcRaiseCode], 0), S);
    Result := GetCommandError(stdRAISECaption, Filename, Index + 1);
    DoLogbookMessage(Result.Message);
  end;

  // Saves the result of a successful command in the variable of "result"
  function SaveResult(AItem: TCustomCommand): Boolean;
  var
    Value: TJsonItem;
  begin
    Result := True;
    if AItem.ResultVariable = '' then
      Exit;
    Result := GetCommandResult(Value);
    if Result then
    begin
      VarhandlerRef.SetItem(AItem.ResultVariable, Value);
      DoLogbookMessage(Format(stdResultSaved, [AItem.ResultVariable]));
    end
    else
    begin
      SetCommandError(0, Format(stdErrNoResult, [AItem.Caption]));
      DoLogbookMessage(Format(stdErrNoResult, [AItem.Caption]));
    end;
  end;

  // Failed: exception, and for commands which control the flow only exceptions
  function RunItem(Index: Integer; out Failed: Boolean): Boolean;
  var
    S: string;
    Context: TMessageContext;
    Warnings, Errors: Integer;
  begin
    // while the plugins were loaded or a value was read
    S := TakeWindowError;
    if S <> '' then
      DoLogbookMessage(S);
    ResetCommandError;
    ResetCommandResult(Items[Index].ResultVariable <> '');
    ClearProgramSecrets;
    Failed := False;
    Context := MessageContext;
    MessageContext.Command := Items[Index].Caption;
    MessageContext.Script := Filename;
    MessageContext.Line := Index + 1;
    MessageContext.First := NextRunMessage;
    if not IsInclude then
      MessageContext.MainLine := Index + 1;
    Warnings := RunMessageTotal(rmWarning);
    Errors := RunMessageTotal(rmError);
    try
      Result := Items[Index].Run;
      S := TakeWindowError;
      if S <> '' then
        raise Exception.Create(S);
    except
      on E: Exception do
      begin
        DoLogbookMessage(E.Message);
        if not HasCommandError then
          SetCommandError(0, E.Message);
        Failed := True;
        Result := False;
      end;
    end;
    MessageContext := Context;
    Warnings := RunMessageTotal(rmWarning) - Warnings;
    if Result and Items[Index].WarningsAreErrors and (Warnings > 0) and
      not Canceled then
    begin
      SetCommandError(0, Format(stdErrWarnings, [Items[Index].Caption,
        Warnings]));
      DoLogbookMessage(Format(stdErrWarnings, [Items[Index].Caption,
        Warnings]));
      Failed := True;
      Result := False;
    end;
    if (Warnings > 0) or (Errors <> RunMessageTotal(rmError)) then
      SetMessageVariables;
  end;

  function GetBlockForward(idx: Integer; Ident: string): Integer;
  var
    I: Integer;
  begin
    Result := -1;
    for I := idx + 1 to Count - 1 do
      if Items[I].ProgramLevel = Items[idx].ProgramLevel then
      begin
        if Items[I].Identifier = Ident then
          Result := I;
        Break;
      end;
  end;

  function GetBlockBackward(idx: Integer; Ident: string): Integer;
  var
    I: Integer;
  begin
    Result := -1;
    for I := idx - 1 downto 0 do
      if Items[I].ProgramLevel = Items[idx].ProgramLevel then
      begin
        if Items[I].Identifier = Ident then
          Result := I;
        Break;
      end;
  end;

  // Before the error is handled. The position is needed for scripts which are
  // called: the messages know the command of the main program too
  procedure AddError(var AError: TProgramError; AFirst, AIndex: Integer);
  var
    Line: Integer;
  begin
    Line := MessageContext.MainLine;
    if not IsInclude then
      MessageContext.MainLine := AIndex + 1;
    AddErrorMessage(AError, AFirst);
    MessageContext.MainLine := Line;
    SetMessageVariables;
  end;

  procedure DoRun(_StartIndex: Integer);
  var
    I, J, I1, li, FirstMessage: Integer;
    Ok, Failed: Boolean;
    Ident: string;
    Error: TProgramError;
  begin
    I := _StartIndex;
    I1 := I;
    li := -1;
    EnterFrames(I);
    // the last run could have been stopped within a loop
    for J := 0 to Count - 1 do
      if Items[J].Identifier = IDFOREACHBlock then
        Items[J].Notifiy('Reset', 0);
    while I < Count do
    begin
      DoSetProgress(Items[I].Caption, 0, Count, I);
      DoSetProgramPosition(I);

      if not Items[I].IsIgnored then
      begin

        DoLogbookMessage('Line: '+IntToStr(I+1));

        if (Items[I].Breakpoint) or HaltOnNextCommand then
        begin
          IsPaused := True;
          HaltOnNextCommand := False;
          while IsPaused and not Canceled do
          begin
            DoProgramPaused;
            Application.ProcessMessages;
          end;
        end;

        if Canceled then
          Exit;

        I1 := I;
        FirstMessage := NextRunMessage;
        Failed := False;
        Ident := Items[I].Identifier;
        if IsSystemCommand(Items[I]) then
        begin
          if Ident = IDIFBlock then
          begin
            Ok := RunItem(I, Failed);
            if Failed then
              // see below
            else if Ok then
              Inc(I)
            else
            begin
              if GetBlockForward(I, IDELSEBlock) > 0 then
                I := GetBlockForward(I, IDELSEBlock) + 1
              else if GetBlockForward(I, IDENDBlock) > 0 then
                I := GetBlockForward(I, IDENDBlock) + 1;
            end;
          end
          else if Ident = IDELSEBlock then
          begin
            I := GetBlockForward(I, IDENDBlock);
          end
          else if (Ident = IDFORBlock) or (Ident = IDFOREACHBlock) or
            (Ident = IDWHILEBlock) then
          begin
            if (Ident <> IDWHILEBlock) and (li < I) then
              Items[I].Notifiy('Reset', 0);
            Ok := RunItem(I, Failed);
            if Failed then
              // see below
            else if Ok then
              Inc(I)
            else
              I := GetBlockForward(I, IDENDBlock) + 1;
          end
          else if Ident = IDTRYBlock then
          begin
            PushFrame(I);
            Inc(I);
          end
          else if (Ident = IDEXCEPTBlock) or (Ident = IDFINALLYBlock) then
          begin
            I := LeaveSection;
          end
          else if Ident = IDENDBlock then
          begin
            if (Length(Frames) > 0) and (Frames[High(Frames)].EndIndex = I) then
            begin
              I := LeaveTry;
              if I < 0 then
              begin
                HadError := True;
                Break;
              end;
            end
            else if GetBlockBackward(I, IDFORBlock) > -1 then
              I := GetBlockBackward(I, IDFORBlock)
            else if GetBlockBackward(I, IDFOREACHBlock) > -1 then
              I := GetBlockBackward(I, IDFOREACHBlock)
            else if GetBlockBackward(I, IDWHILEBlock) > -1 then
              I := GetBlockBackward(I, IDWHILEBlock)
            else // If or Else
              Inc(I);
          end
        end // If IsSystemCommand
        else if Ident = IDRAISE then
          Failed := True
        else
        begin
          Failed := not RunItem(I, Failed);
          if not Failed and not Canceled then
            Failed := not SaveResult(Items[I]);
        end;

        if Canceled then
          Break;

        if Failed then
        begin
          DoLogbookMessage('ERROR in Line: '+IntToStr(I+1));
          if Ident = IDRAISE then
            Error := GetRaiseError(I)
          else
            Error := GetCommandError(Items[I].Caption, Filename, I + 1);
          AddError(Error, FirstMessage, I);

          if Items[I].IgnoreExecutionError then
          begin
            SetErrorVariables(VarhandlerRef, Error);
            SetErrorHandled(Error, True);
            DoLogbookMessage(stdErrorIgnored);
            // A loop which cannot begin is skipped. Otherwise "end" would
            // return to the same error again and again
            if (Ident = IDFORBlock) or (Ident = IDFOREACHBlock) or
              (Ident = IDWHILEBlock) then
              I := GetBlockForward(I, IDENDBlock) + 1
            else
              Inc(I);
          end
          else
          begin
            I := HandleError(Error, I);
            if I < 0 then
            begin
              HadError := True;
              Break;
            end;
          end;
        end
        else if not IsSystemCommand(Items[I1]) then
        begin
          DoSetProgress(Items[I].Caption, 0, Count, I + 1);
          Inc(I);
        end;

      end // If not IsIgnored
      else
        Inc(I);

      li := I1;
    end;
  end;

begin
  Result := False;
  FLastError.Clear;
  if not IsInclude then
  begin
    ClearRunMessages;
    SetMessageVariables;
  end
  else if RunMessageTotal(rmError) + RunMessageTotal(rmWarning) > 0 then
    SetMessageVariables; // the script can have variables of its own
  if not CheckSyntax then
  begin
    SetCommandError(0, stdErrSyntax);
    if not IsInclude then
      AddErrorMessage(FLastError, NextRunMessage);
    // the program which includes this one gets the original position
    if IsInclude then
      SetIncludeError(FLastError);
    Exit;
  end;

  if ClearLogbookOnStart then
    DoClearLogbook;

  Canceled := False;
  HadError := False;
  if not IsInclude then
  begin
    ResetAiRequests;
    ResetCommandError;
    SetErrorVariables(VarhandlerRef, Default (TProgramError));
  end;

  try
    PrepareInputs(StartIndex);
  except
    on E: EInputError do
    begin
      if IsCalled and not E.IsDefault then
      begin
        // wrong value: the position is the command "run" of the caller
        SetCommandError(0, E.Message);
        DoLogbookMessage(E.Message);
        Exit;
      end;
      SyntaxError(E.Message, E.Index);
      SetCommandError(0, E.Message);
      if IsInclude then
        SetIncludeError(FLastError)
      else
      begin
        AddErrorMessage(FLastError, NextRunMessage);
        DeleteSecretVariables;
      end;
      Exit;
    end;
  end;

  try
    DoSetProgress('', StartIndex, Count, 1);
    IsPaused := False;
    IsRun := True;
    DoBeforeStartProgram;

    try
      DoRun(StartIndex);
      if (StartIndex = 0) and not Canceled and not HadError then
        for D in GetInputs do
        begin
          if not D.IsResult then
            Continue;
          S := '';
          if not VarhandlerRef.VarExists(D.Name) then
            S := Format(stdErrResultMissing, [D.Name])
          else if ContainsSecret(xVarToString(VarhandlerRef.GetVar(D.Name)))
          then
            S := Format(stdErrResultSecret, [D.Name]);
          if S <> '' then
          begin
            ResetCommandError;
            SetCommandError(0, S);
            DoLogbookMessage(S);
            ResultError := GetCommandError(Items[D.Index].Caption, Filename,
              D.Index + 1);
            AddError(ResultError, NextRunMessage, D.Index);
            HandleError(ResultError, D.Index);
            HadError := True;
            Break;
          end;
        end;
    except
      on E: Exception do
      begin
        FLastError.Message := E.Message;
        FLastError.Filename := Filename;
        DoLogbookMessage(E.Message);
        HadError := True;
      end;
    end;
    ResetLoops(-1); // canceled or stopped within a loop

    IsRun := False;
    if not IsInclude then
    begin
      DoLogbookMessage('');
      DoLogbookMessage(stdBreak);
    end;

    if Canceled then
    begin
      DoLogbookMessage(stdCanceled);
    end
    else if HadError then
    begin
      if not IsInclude then
        DoLogbookMessage(stdError);
    end
    else
    begin
      if not IsInclude then
        DoLogbookMessage(stdReady);
    end;
    Result := True;
  finally
  end;

  if Canceled or HadError then
    Result := False
  else
    Result := True;

  if not IsInclude then
  begin
    // an error outside of the commands
    if HadError and not HasOpenError then
      AddErrorMessage(FLastError, NextRunMessage);
    DeleteSecretVariables;
    DoAfterStopProgram;
  end;
end;

procedure TProgram.New;
begin
  Clear;
  FFilename := '';
  Modified := False;
  DoRefresh;
end;

function TProgram.LoadFromStrings(sl: TStrings; Insert: Boolean;
  InsertAt: Integer): Boolean;
var
  M: TCustomCommand;
  slm: TStringList;
  AddToCommandList: Boolean;
  ctype: string;

  procedure LoadFromStringsV0;
  var
    I: Integer;
  begin
    for I := 0 to sl.Count - 1 do
    begin
      if (CompareText(GetToken(sl[I], 0, ' '), stcBegin) = 0) or
        (CompareText(GetToken(sl[I], 0, ' '), stcObject) = 0) then
      begin
        slm.Clear;
        ctype := GetToken(sl[I], 1, ' ');
        AddToCommandList := True;
      end
      else if CompareText(GetToken(sl[I], 0, ' '), stcEnd) = 0 then
      begin
        M := CreateCommandFromStringList(slm, ctype);
        M.GetFromStringList(slm);

        if not(Insert) or (InsertAt < 0) or (InsertAt > Count) then
          Add(M)
        else
        begin
          Self.Insert(InsertAt, M);
          Inc(InsertAt);
        end;
        AddToCommandList := False;
      end
      else if AddToCommandList then
      begin
        slm.Add(sl[I]);
      end;
    end;
  end;

begin
  Result := False;
  if not Insert then
    Clear;
  ctype := '';
  slm := TStringList.Create;
  try
    AddToCommandList := False;
    TrimStringListLeft(sl);
    if Pos(stdcVersion, sl[0]) <> 0 then
    begin
      LoadFromStringsV0;
    end
    else
      LoadFromStringsV0;
  finally
    slm.Free;
  end;
  Refresh;
  Result := True;
end;

function TProgram.LoadFromStrings(sl: TStrings): Boolean;
begin
  Result := LoadFromStrings(sl, False, 0);
end;

function TProgram.SaveToStrings(sl: TStrings): Boolean;
begin
  Result := SaveToStrings(sl, False);
end;

function TProgram.SaveToStrings(sl: TStrings; OnlySelected: Boolean): Boolean;
var
  slm: TStringList;
  I: Integer;
begin
  Result := False;
  slm := TStringList.Create;
  try
    sl.Add(stdcVersion + '=' + IntToStr(iProgramVersion));
    for I := 0 to Count - 1 do
    begin
      if (OnlySelected and TCustomCommand(Items[I]).Selected) or
        (not OnlySelected) then
      begin
        sl.Add(FillSpaces(Items[I].ProgramLevel * 2) + stcBegin + ' ' +
          TCustomCommand(Items[I]).Identifier);
        TCustomCommand(Items[I]).WriteToStringList(slm);
        sl.AddStrings(slm);
        sl.Add(FillSpaces(Items[I].ProgramLevel * 2) + stcEnd);
      end;
    end;
  finally
    slm.Free;
  end;
  Result := True;
end;

procedure TProgram.DoSetProgress(const ACaption: string;
  const ProgressMin, ProgressMax, ProgressPosition: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnSetProgress(ACaption, ProgressMin, ProgressMax,
      ProgressPosition);
end;

procedure TProgram.SetCanceled(Value: Boolean);
var
  I: Integer;
begin
  FCanceled := Value;
  SetProcessCanceled(Value);

  // Set all Commandtypes for Canceled = Value;
  for I := 0 to CommandTypes.Count - 1 do
  begin
    if CommandTypes[I].Callback <> nil then
    begin
      CommandTypes[I].Callback.SetCanceled(FCanceled)
    end
  end;
end;

// Missing extensions, inputs and wrong values, also in old files
function TProgram.CheckExtensions: Boolean;
var
  I: Integer;
begin
  Result := True;
  for I := 0 to Count - 1 do
  begin
    if Items[I].IsIgnored then
      Continue;
    try
      if SameText(Items[I].Identifier, IdUse) then
        LoadExtensionFolder(Items[I].FCommand2.ParamValues[stdcFilename])
      else if Items[I].GetExtensionCommand <> nil then
        Items[I].GetExtensionCommand.Check(GetExtension(Items[I].Identifier));
    except
      on E: Exception do
      begin
        SyntaxError(E.Message, I);
        Exit(False);
      end;
    end;
  end;
end;

function TProgram.CheckSyntax: Boolean;
type
  TBlock = record
    Ident: string;
    Line: Integer;
    HasExcept, HasFinally: Boolean;
  end;
var
  Blocks: TArray<TBlock>; // open blocks, the innermost at the end
  B: TBlock;
  I, J: Integer;
  Ident: string;
  HasIf: Boolean;
begin
  Refresh;

  if Count = 0 then
  begin
    Result := True;
    Exit;
  end;

  // Nothing may be executed if a name is wrong or an extension is missing. Old
  // files are not checked, there it was always possible to skip such commands
  if IsScriptFilename(FFilename) then
    for I := 0 to Count - 1 do
      if not Items[I].IsIgnored and
        (CommandTypes.GetItemByID(Items[I].Identifier) = nil) then
      begin
        if Items[I].Identifier.Contains('.') then
          SyntaxError(MissingExtensionText(nil, Items[I].Identifier), I)
        else
          SyntaxError(stdErrCommandNotFound + Items[I].Identifier, I);
        Exit(False);
      end;

  try
    GetInputs;
  except
    on E: EInputError do
    begin
      SyntaxError(E.Message, E.Index);
      Exit(False);
    end;
  end;
  if not CheckExtensions then
    Exit(False);

  Result := Items[Count - 1].ProgramLevel = 0;

  if not Result then
  begin
    if Items[Count - 1].ProgramLevel > 0 then
      SyntaxError(stdErrTooManyEndingBlocks)
    else
      SyntaxError(stdErrTooFewEndingBlocks);
    Exit;
  end;

  // check if else, except and finally belong to the correct block
  Blocks := nil;
  for I := 0 to Count - 1 do
  begin
    if Items[I].IsIgnored or not IsSystemCommand(Items[I]) then
      Continue;

    Ident := Items[I].Identifier;
    B := Default (TBlock);
    if Length(Blocks) > 0 then
      B := Blocks[High(Blocks)];

    if SameText(Ident, IDELSEBlock) then
    begin
      if not SameText(B.Ident, IDIFBlock) then
      begin
        HasIf := False;
        for J := 0 to High(Blocks) do
          HasIf := HasIf or SameText(Blocks[J].Ident, IDIFBlock);
        if HasIf then
          SyntaxError(stdErrNoIFBlockToElse, I)
        else
          SyntaxError(stdErrTooManyElseBlocks, I);
        Exit(False);
      end;
    end
    else if SameText(Ident, IDEXCEPTBlock) then
    begin
      if not SameText(B.Ident, IDTRYBlock) or B.HasExcept or B.HasFinally then
      begin
        SyntaxError(Format(stdErrNoTryBlock, [stdEXCEPTCaption]), I);
        Exit(False);
      end;
      Blocks[High(Blocks)].HasExcept := True;
    end
    else if SameText(Ident, IDFINALLYBlock) then
    begin
      if not SameText(B.Ident, IDTRYBlock) or B.HasFinally then
      begin
        SyntaxError(Format(stdErrNoTryBlock, [stdFINALLYCaption]), I);
        Exit(False);
      end;
      Blocks[High(Blocks)].HasFinally := True;
    end
    else if SameText(Ident, IDENDBlock) then
    begin
      if Length(Blocks) = 0 then
      begin
        SyntaxError(stdErrTooFewEndingBlocks, I);
        Exit(False);
      end;
      if SameText(B.Ident, IDTRYBlock) and not(B.HasExcept or B.HasFinally) then
      begin
        SyntaxError(stdErrTryIncomplete, B.Line);
        Exit(False);
      end;
      SetLength(Blocks, Length(Blocks) - 1);
    end
    else
    begin
      B := Default (TBlock);
      B.Ident := Ident;
      B.Line := I;
      Blocks := Blocks + [B];
    end;
  end;

  // the level of the last command does not show a missing end if the program
  // ends with the block command itself, for example with "finally"
  if Length(Blocks) > 0 then
  begin
    SyntaxError(stdErrTooManyEndingBlocks, Blocks[High(Blocks)].Line);
    Result := False;
  end;
end;

procedure TProgram.Refresh;
var
  I: Integer;
  Level: Integer;
begin
  Level := 0;

  for I := 0 to Count - 1 do
  begin
    if (Pos(IDBlock, Items[I].Identifier) <> 0) and
      not(SameText(Items[I].Identifier, IDINCLUDEBlock)) then
    begin
      if SameText(Items[I].Identifier, IDIFBlock) or
        SameText(Items[I].Identifier, IDFORBlock) or
        SameText(Items[I].Identifier, IDFOREACHBlock) or
        SameText(Items[I].Identifier, IDWHILEBlock) or
        SameText(Items[I].Identifier, IDTRYBlock) then
      begin
        Items[I].ProgramLevel := Level;
        if not Items[I].IsIgnored then
          Inc(Level);
      end
      else if SameText(Items[I].Identifier, IDELSEBlock) then
      begin
        if not Items[I].IsIgnored then
          Items[I].ProgramLevel := Level - 1;
      end
      else if SameText(Items[I].Identifier, IDEXCEPTBlock) or
        SameText(Items[I].Identifier, IDFINALLYBlock) then
      begin
        Items[I].ProgramLevel := Level;
        if not Items[I].IsIgnored then
          Items[I].ProgramLevel := Level - 1;
      end
      else
      begin
        if not Items[I].IsIgnored then
          Dec(Level);
        Items[I].ProgramLevel := Level;
      end;
    end
    else
      Items[I].ProgramLevel := Level;
  end;

  DoRefresh;
end;

function TProgram.IsSystemCommand(aCommand: TCommand): Boolean;
begin
  Result := (Pos(IDBlock, aCommand.Identifier) <> 0) and
    not(SameText(aCommand.Identifier, IDINCLUDEBlock));
end;

function TProgram.GetItem(Index: NativeInt): TCommand;
begin
  Result := TCommand(inherited Items[Index]);
end;

procedure TProgram.SetItem(Index: NativeInt; Value: TCommand);
begin
  inherited Items[Index] := Value;
end;

procedure TProgram.RemoveNotification(Notification: IProgramNotification);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    if TProgramNotificationItem(FNotificationList.Items[I]).Notification = Notification
    then
    begin
      FNotificationList.Delete(I);
      Break;
    end;
end;

procedure TProgram.AddNotification(Notification: IProgramNotification);
begin
  TProgramNotificationItem(FNotificationList.Add).Notification := Notification;
end;

procedure TProgram.ClearNotifications;
begin
  FNotificationList.Clear;
end;

procedure TProgram.CopySelectionToClipboard;
var
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    SaveToStrings(sl, True);
    Clipboard.AsText := sl.Text;
  finally
    sl.Free;
  end;
end;

procedure TProgram.CutSelectionToClipboard;
var
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    SaveToStrings(sl, True);
    Clipboard.AsText := sl.Text;
    DeleteSelectedItems;
  finally
    sl.Free;
  end;
end;

procedure TProgram.ClearSelection;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    TCommand(Items[I]).Selected := False;
end;

function TProgram.CanCopy: Boolean;
begin
  Result := SelectedCount > 0;
end;

procedure TProgram.SelectAll;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    TCommand(Items[I]).Selected := True;
end;

procedure TProgram.PasteFromClipboard;
var
  sl: TStringList;
begin
  if CanPaste then
  begin
    sl := TStringList.Create;
    try
      sl.Text := Clipboard.AsText;
      LoadFromStrings(sl, True, IndexOf(Selected));
    finally
      sl.Free;
    end;
  end;
end;

function TProgram.CanPaste: Boolean;
var
  S: string;
begin
  // is called after every change of the selection and must not fail while
  // another program uses the clipboard
  try
    S := Clipboard.AsText;
  except
    on EClipboardException do
      S := '';
  end;
  Result := (S <> '') and ((Pos(stcBegin, S) <> 0) or (Pos(stcObject, S) <> 0));
end;

function TProgram.Add(AObject: TObject): Integer;
begin
  Result := inherited Add(AObject);
  DoAddItem(IndexOf(AObject));

  if IsSystemCommand(AObject as TCommand) then
    Refresh;
end;

function TProgram.CreateCommand(ACommandType: TCommandTypeItem): TCommand;
begin
  Result := TCommand.Create(ACommandType, Self);
  // Existing programs without this setting do not replace variables
  if SameText(Result.Identifier, 'jvcsmak.setvariable') then
    Result.SetParam('ReplaceVars', '1');
end;

procedure TProgram.AddNew(ACommand: TCommand);

  function IsHead(AItem: TCommand): Boolean;
  begin
    Result := MatchText(AItem.Identifier, [IDINPUT, IDRESULT, IDSECRET,
      IdDescription, IdUse]);
  end;

var
  I, HeadEnd, Index: Integer;
begin
  HeadEnd := 0;
  for I := 0 to Count - 1 do
    if IsHead(Items[I]) then
      HeadEnd := I + 1
    else if not SameText(Items[I].Identifier, IDCOMMENT) and
      not Items[I].IsIgnored then
      Break;
  // the comment at the top describes the program
  if HeadEnd = 0 then
    while (HeadEnd < Count) and
      SameText(Items[HeadEnd].Identifier, IDCOMMENT) do
      Inc(HeadEnd);

  Index := Count;
  if SelectedCount > 0 then
    Index := IndexOf(Selected) + 1;
  if IsHead(ACommand) then
  begin
    if (SelectedCount = 0) or (Index = 0) or (Index > HeadEnd) then
      Index := HeadEnd;
  end
  else if (Index = 0) or ((Index < HeadEnd) and
    not SameText(ACommand.Identifier, IDCOMMENT)) then
    Index := HeadEnd;

  if Index >= Count then
    Add(ACommand)
  else
    Insert(Index, ACommand);
  ClearSelection;
  Selected := ACommand;
  ACommand.Selected := True;
  Modified := True;
  if IsSystemCommand(ACommand) then
    Refresh;
end;

procedure TProgram.Exchange(Index1, Index2: Integer);
begin
  inherited Exchange(Index1, Index2);
  Modified := True;
  DoExchangeItem(Index1, Index2);
end;

procedure TProgram.DoFullRefresh;
var
  I: Integer;
  K: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
  begin
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnClearItems;
    for K := 0 to Count - 1 do
      TProgramNotificationItem(FNotificationList.Items[I])
        .Notification.OnAddItem(K);
  end;
end;

function TProgram.Remove(AObject: TObject): Integer;
begin
  DoDeleteItem(IndexOf(AObject));
  Result := inherited Remove(AObject);
end;

procedure TProgram.Delete(Index: Integer);
begin
  DoDeleteItem(Index);
  inherited Delete(Index);
end;

procedure TProgram.Clear;
begin
  DoClearItems;
  inherited Clear;
end;

procedure TProgram.Insert(Index: Integer; AObject: TObject);
begin
  inherited Insert(Index, AObject);
  DoInsertItem(Index);
end;

procedure TProgram.DoItemChanged(const ItemIndex: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnItemChanged(ItemIndex);
end;

procedure TProgram.DoAfterStopProgram;
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnAfterStopProgram;
end;

procedure TProgram.DoInsertItem(const InsertAt: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnInsertItem(InsertAt);
end;

procedure TProgram.DoAddItem(const ItemIndex: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I]).Notification.OnAddItem
      (ItemIndex);
end;

procedure TProgram.DoProgramPaused;
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnProgramPaused;
end;

procedure TProgram.DoExchangeItem(const Index1, Index2: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnExchangeItem(Index1, Index2);
end;

procedure TProgram.DoBeforeStartProgram;
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnBeforeStartProgram;
end;

procedure TProgram.DoSelectionChanged(const ItemIndex: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnSelectionChanged(ItemIndex);
end;

procedure TProgram.DoClearItems;
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnClearItems;
end;

procedure TProgram.DoSetProgramPosition(const ItemIndex: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnSetProgramPosition(ItemIndex);
end;

procedure TProgram.DoDeleteItem(const ItemIndex: Integer);
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I])
      .Notification.OnDeleteItem(ItemIndex);
end;

procedure TProgram.DoRefresh;
var
  I: Integer;
begin
  for I := 0 to FNotificationList.Count - 1 do
    TProgramNotificationItem(FNotificationList.Items[I]).Notification.OnRefresh;
end;

procedure TProgram.DeleteSelectedItems;
var
  I: Integer;
begin
  if SelectedCount > 0 then
    Modified := True;
  while SelectedCount > 0 do
  begin
    for I := 0 to Count do
      if Items[I].Selected then
      begin
        Delete(I);
        Break;
      end;
  end;
end;

function TProgram.GetSelectedCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Count - 1 do
    if Items[I].Selected then
      Inc(Result);
end;

procedure TProgram.SetBriefView(const Value: Boolean);
begin
  if Value <> FBriefView then
  begin
    FBriefView := Value;
    Refresh;
  end;
end;

procedure TProgram.SetShowLines(const Value: Boolean);
begin
  if Value <> FShowLines then
  begin
    FShowLines := Value;
    Refresh;
  end;
end;

function TProgram.GetSelected: TCommand;
begin
  Result := nil;
  if IndexOf(FSelected) > -1 then
    Result := FSelected;
end;

procedure TProgram.SetSelected(const Value: TCommand);
begin
  if Value <> FSelected then
  begin
    FSelected := Value;
  end;
end;

{ TProgramNotificationItem }

constructor TProgramNotificationItem.Create(Collection: TCollection);
begin
  inherited;
  FNotification := nil;
end;

destructor TProgramNotificationItem.Destroy;
begin
  FNotification := nil;
  inherited;
end;

{ IF BLOCK ******************************************************** }
function TIFBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TIFBlock.Create(nil));
end;

procedure TIFBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  // Canceled := ACanceled;
end;

function TIFBlock.SafeCallException(ExceptObject: TObject;
  ExceptAddr: Pointer): HResult;
begin
  Result := HandleSafeCallException(ExceptObject, ExceptAddr, ICommand, '', '');
end;

function TWHILEBlock.SafeCallException(ExceptObject: TObject;
  ExceptAddr: Pointer): HResult;
begin
  Result := HandleSafeCallException(ExceptObject, ExceptAddr, ICommand, '', '');
end;

function TINCLUDEBlock.SafeCallException(ExceptObject: TObject;
  ExceptAddr: Pointer): HResult;
begin
  Result := HandleSafeCallException(ExceptObject, ExceptAddr, ICommand, '', '');
end;

// AValue is the text in the script
function CheckCondition(const AItem: TJsonItem; ACondition: TBlockCondition1;
  const AValue: Variant): Boolean;
var
  Relation: TVariantRelationship;
  A, B: Double;
  I, J: Int64;
begin
  Result := False;
  case ACondition of
    bcContains:
      Exit(Pos(VarToStr(AValue), VarToStr(AItem.Value)) > 0);
    bcNotContains:
      Exit(Pos(VarToStr(AValue), VarToStr(AItem.Value)) = 0);
    bcFileExists:
      Exit(FileExists(VarToStr(AItem.Value)));
    bcPathExists:
      Exit(DirectoryExists(VarToStr(AItem.Value)));
  end;

  // the text "10.5" would be less than "9"
  if AItem.IsNumber and TryJsonNumber(VarToStr(AItem.Value), A) and
    TryJsonNumber(Trim(VarToStr(AValue)), B) then
  begin
    // Double is not exact for large numbers
    if TryStrToInt64(VarToStr(AItem.Value), I) and
      TryStrToInt64(Trim(VarToStr(AValue)), J) then
    begin
      A := Ord(I > J) - Ord(I < J);
      B := 0;
    end;
    if A = B then
      Relation := vrEqual
    else if A < B then
      Relation := vrLessThan
    else
      Relation := vrGreaterThan;
  end
  else
    Relation := VarCompareValue(AItem.Value, AValue);

  case ACondition of
    bcEqual:
      Result := Relation = vrEqual;
    bcGreater:
      Result := Relation = vrGreaterThan;
    bcLess:
      Result := Relation = vrLessThan;
    bcGreaterEqual:
      Result := Relation in [vrEqual, vrGreaterThan];
    bcLessEqual:
      Result := Relation in [vrEqual, vrLessThan];
    bcNotEqual:
      // vrLessThan or vrGreaterThan, vrNotEqual only if there is no order
      Result := Relation <> vrEqual;
  end;
end;

constructor TIFBlock.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCaption := stdIFCaption;
  FCondition := bcEqual;
  FVarname := '';
  FValue := '';
end;

destructor TIFBlock.Destroy;
begin
  inherited Destroy;
end;

function TIFBlock.EditItem: WordBool;
begin
  Result := DlgEditIf(Self);
end;

function TIFBlock.ExecuteItem: WordBool;
var
  Item: TJsonItem;
begin
  Result := False;

  // outside of "try", a wrong name in JSON is an error
  if not VarhandlerRef.FindItem(Varname, Item) then
    VarhandlerRef.SetVarEx(Varname, '');

  try
    Result := CheckCondition(Item, Condition, VarValue);

    DoLogbookMessage(FCaption + ' ' + Varname + ' ' +
      GetCondition1Text(Condition) + ' ' + VarValue);
    DoLogbookMessage('->' + BoolToStr(Result, True));
  except
    on E: Exception do
    begin
      DoLogbookMessage('ERROR on IF...');
      DoLogbookMessage(E.Message);
      Result := False;
    end;
  end;
end;

function TIFBlock.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TIFBlock.Notify(const Notification: WideString; Parameter: OleVariant)
  : OleVariant;
begin
  Result := varEmpty;
end;

function TIFBlock.DrawItem(Handle: Integer; Left: Integer; Top: Integer;
  Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
  BkColor: OLE_COLOR): WordBool;
var
  Offset: Integer;
  Canvas: TCanvas;
  aRect: TRect;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if Selected then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Result := False;
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    aRect := Rect(Left, Top, Right, Bottom);

    if Selected then
    begin
      Canvas.Brush.Color := clHighlight;
      Canvas.FillRect(aRect);
    end
    else
    begin
      Canvas.Brush.Color := clWindow;
      Canvas.FillRect(aRect);
    end;

    Offset := 2;

    Canvas.Font.Style := [fsBold];
    SetCanvasTextColor(clWindowText);
    Canvas.TextOut(aRect.Left + 2, aRect.Top + Offset, Caption);
    // Offset := Offset + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

procedure TIFBlock.SetFilename(const Filename: WideString);
begin
end;

function TIFBlock.Get_Caption: WideString;
begin
  Result := FCaption + ' ' + Varname + ' ' + GetCondition1Text(Condition) + ' '
    + VarValue;
end;

function TIFBlock.Get_OwnerDraw: WordBool;
begin
  Result := True;
end;

procedure TIFBlock.Set_Caption(const Value: WideString);
begin
  //Wird immer automatisch generiert
end;

function TIFBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  if ParamName = stdcCondition then
    Result := IntToStr(Ord(FCondition))
  else if ParamName = stdcVarname then
    Result := FVarname
  else if ParamName = stdcValue then
    Result := FValue;
end;

function TIFBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TIFBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

procedure TIFBlock.Set_ParamValues(const ParamName: WideString;
  const Value: WideString);
begin
  if ParamName = stdcCondition then
    FCondition := TBlockCondition1(StrToInt(Value))
  else if ParamName = stdcVarname then
    FVarname := Value
  else if ParamName = stdcValue then
    FValue := Value;
end;

function TIFBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcCondition;
    1:
      Result := stdcVarname;
    2:
      Result := stdcValue;
  end;
end;

function TIFBlock.Get_ParamCount: Integer;
begin
  Result := 3;
end;

function TIFBlockCallback.GetIdentifier: WideString;
begin
  Result := IDIFBlock;
end;

{ ELSE BLOCK ******************************************************** }
function TELSEBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TELSEBlock.Create(nil));
end;

procedure TELSEBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  // Canceled := ACanceled;
end;

constructor TELSEBlock.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCaption := stdELSECaption;
  FCondition := '';
end;

destructor TELSEBlock.Destroy;
begin
  inherited Destroy;
end;

function TELSEBlock.EditItem: WordBool;
begin
  Result := True;
end;

function TELSEBlock.ExecuteItem: WordBool;
begin
  Result := True;
  DoLogbookMessage('ELSE -> ');
end;

function TELSEBlock.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TELSEBlock.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := varEmpty;
end;

function TELSEBlock.DrawItem(Handle: Integer; Left: Integer; Top: Integer;
  Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
  BkColor: OLE_COLOR): WordBool;
var
  Offset: Integer;
  Canvas: TCanvas;
  aRect: TRect;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if Selected then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Result := False;
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    aRect := Rect(Left, Top, Right, Bottom);

    if Selected then
    begin
      Canvas.Brush.Color := clHighlight;
      Canvas.FillRect(aRect);
    end
    else
    begin
      Canvas.Brush.Color := clWindow;
      Canvas.FillRect(aRect);
    end;

    Offset := 2;

    Canvas.Font.Style := [fsBold];
    SetCanvasTextColor(clWindowText);
    Canvas.TextOut(aRect.Left + 2, aRect.Top + Offset, FCaption);
    // Offset := Offset + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

procedure TELSEBlock.SetFilename(const Filename: WideString);
begin
end;

function TELSEBlock.Get_Caption: WideString;
begin
  Result := FCaption;
end;

function TELSEBlock.Get_OwnerDraw: WordBool;
begin
  Result := True;
end;

procedure TELSEBlock.Set_Caption(const Value: WideString);
begin
  FCaption := Value;
end;

function TELSEBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := '';
end;

function TELSEBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TELSEBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

procedure TELSEBlock.Set_ParamValues(const ParamName: WideString;
  const Value: WideString);
begin

end;

function TELSEBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
end;

function TELSEBlock.Get_ParamCount: Integer;
begin
  Result := 0;
end;

function TELSEBlockCallback.GetIdentifier: WideString;
begin
  Result := IDELSEBlock;
end;

{ END BLOCK ******************************************************** }
function TENDBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TENDBlock.Create(nil));
end;

procedure TENDBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  // Canceled := ACanceled;
end;

constructor TENDBlock.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCaption := stdENDCaption;
  FCondition := '';
end;

destructor TENDBlock.Destroy;
begin
  inherited Destroy;
end;

function TENDBlock.EditItem: WordBool;
begin
  Result := True;
end;

function TENDBlock.ExecuteItem: WordBool;
begin
  Result := True;
end;

function TENDBlock.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TENDBlock.Notify(const Notification: WideString; Parameter: OleVariant)
  : OleVariant;
begin
  Result := varEmpty;
end;

function TENDBlock.DrawItem(Handle: Integer; Left: Integer; Top: Integer;
  Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
  BkColor: OLE_COLOR): WordBool;
var
  Offset: Integer;
  Canvas: TCanvas;
  aRect: TRect;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if Selected then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Result := False;
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    aRect := Rect(Left, Top, Right, Bottom);

    if Selected then
    begin
      Canvas.Brush.Color := clHighlight;
      Canvas.FillRect(aRect);
    end
    else
    begin
      Canvas.Brush.Color := clWindow;
      Canvas.FillRect(aRect);
    end;

    Offset := 2;

    Canvas.Font.Style := [fsBold];
    SetCanvasTextColor(clWindowText);
    Canvas.TextOut(aRect.Left + 2, aRect.Top + Offset, FCaption);
    // Offset := Offset + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

procedure TENDBlock.SetFilename(const Filename: WideString);
begin
end;

function TENDBlock.Get_Caption: WideString;
begin
  Result := FCaption;
end;

function TENDBlock.Get_OwnerDraw: WordBool;
begin
  Result := False;
end;

procedure TENDBlock.Set_Caption(const Value: WideString);
begin
  FCaption := Value;
end;

function TENDBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := '';
end;

function TENDBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TENDBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

procedure TENDBlock.Set_ParamValues(const ParamName: WideString;
  const Value: WideString);
begin

end;

function TENDBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
end;

function TENDBlock.Get_ParamCount: Integer;
begin
  Result := 0;
end;

function TENDBlockCallback.GetIdentifier: WideString;
begin
  Result := IDENDBlock;
end;

{ FOR BLOCK ******************************************************** }
function TFORBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TFORBlock.Create(nil));
end;

procedure TFORBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  // Canceled := ACanceled;
end;

constructor TFORBlock.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCaption := stdFORCaption;
  FStartValue := 0;
  FEndValue := 1;
  FVarname := 'i';
end;

destructor TFORBlock.Destroy;
begin
  inherited Destroy;
end;

procedure TFORBlock.ResetCounter;
begin
  VarhandlerRef.SetVarEx(Varname, FStartValue - 1);
end;

function TFORBlock.EditItem: WordBool;
begin
  Result := DlgEditFor(Self);
end;

function TFORBlock.ExecuteItem: WordBool;
var
  I: Integer;
begin
  I := VarhandlerRef.GetVar(Varname);
  Inc(I);
  Result := I <= EndValue;
  VarhandlerRef.SetVar(Varname, I);
end;

function TFORBlock.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TFORBlock.DrawItem(Handle: Integer; Left: Integer; Top: Integer;
  Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
  BkColor: OLE_COLOR): WordBool;
var
  Offset: Integer;
  Canvas: TCanvas;
  aRect: TRect;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if Selected then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Result := False;
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    aRect := Rect(Left, Top, Right, Bottom);

    if Selected then
    begin
      Canvas.Brush.Color := clHighlight;
      Canvas.FillRect(aRect);
    end
    else
    begin
      Canvas.Brush.Color := clWindow;
      Canvas.FillRect(aRect);
    end;

    Offset := 2;

    Canvas.Font.Style := [fsBold];
    SetCanvasTextColor(clWindowText);
    Canvas.TextOut(aRect.Left + 2, aRect.Top + Offset, FCaption + ' ' + Varname
      + '=' + IntToStr(StartValue) + ' to ' + IntToStr(EndValue));
    // Offset := Offset + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

procedure TFORBlock.SetFilename(const Filename: WideString);
begin
end;

function TFORBlock.Get_Caption: WideString;
begin
  Result := FCaption;
end;

procedure TFORBlock.Set_Caption(const Value: WideString);
begin
  FCaption := Value;
end;

function TFORBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  if ParamName = stdcVarname then
    Result := Varname
  else if ParamName = stdcStartValue then
    Result := IntToStr(StartValue)
  else if ParamName = stdcEndValue then
    Result := IntToStr(EndValue);
end;

procedure TFORBlock.Set_ParamValues(const ParamName: WideString;
  const Value: WideString);
begin
  if ParamName = stdcVarname then
    Varname := Value
  else if ParamName = stdcStartValue then
    StartValue := StrToInt(Value)
  else if ParamName = stdcEndValue then
    EndValue := StrToInt(Value);
end;

function TFORBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcVarname;
    1:
      Result := stdcStartValue;
    2:
      Result := stdcEndValue;
  end;
end;

function TFORBlock.Get_ParamCount: Integer;
begin
  Result := 3;
end;

function TFORBlockCallback.GetIdentifier: WideString;
begin
  Result := IDFORBlock;
end;

function TFORBlock.Notify(const Notification: WideString; Parameter: OleVariant)
  : OleVariant;
begin
  Result := False;
  if SameText('Reset', Notification) then
    ResetCounter;
end;

function TFORBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TFORBlock.Get_OwnerDraw: WordBool;
begin
  Result := True;
end;

{ WHILE BLOCK ******************************************************** }
function TWHILEBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand(TWHILEBlock.Create(nil));
end;

procedure TWHILEBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  // Canceled := ACanceled;
end;

constructor TWHILEBlock.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCaption := stdWHILECaption;
  FCondition := bcEqual;
  FVarname := '';
  FValue := '';
end;

destructor TWHILEBlock.Destroy;
begin
  inherited Destroy;
end;

function TWHILEBlock.EditItem: WordBool;
begin
  Result := True;
  Result := DlgEditWhile(Self);
end;

function TWHILEBlock.ExecuteItem: WordBool;
var
  Item: TJsonItem;
begin
  Result := False;

  // outside of "try", a wrong name in JSON is an error
  if not VarhandlerRef.FindItem(Varname, Item) then
    VarhandlerRef.SetVarEx(Varname, '');

  try
    Result := CheckCondition(Item, Condition, VarValue);

    DoLogbookMessage(FCaption + ' ' + Varname + ' ' +
      GetCondition1Text(Condition) + ' ' + VarValue);
    DoLogbookMessage('->' + BoolToStr(Result, True));
  except
    on E: Exception do
    begin
      DoLogbookMessage('ERROR on WHILE...');
      DoLogbookMessage(E.Message);
      Result := False;
    end;
  end;
end;

function TWHILEBlock.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TWHILEBlock.DrawItem(Handle: Integer; Left: Integer; Top: Integer;
  Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
  BkColor: OLE_COLOR): WordBool;
var
  Offset: Integer;
  Canvas: TCanvas;
  aRect: TRect;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if Selected then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Result := False;
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    aRect := Rect(Left, Top, Right, Bottom);

    if Selected then
    begin
      Canvas.Brush.Color := clHighlight;
      Canvas.FillRect(aRect);
    end
    else
    begin
      Canvas.Brush.Color := clWindow;
      Canvas.FillRect(aRect);
    end;

    Offset := 2;

    Canvas.Font.Style := [fsBold];
    SetCanvasTextColor(clWindowText);
    Canvas.TextOut(aRect.Left + 2, aRect.Top + Offset, FCaption + ' ' + Varname
      + ' ' + GetCondition1Text(Condition) + ' ' + VarValue);
    // Offset := Offset + Canvas.TextHeight(FCaption) + 2;
  finally
    Canvas.Free;
  end;
end;

procedure TWHILEBlock.SetFilename(const Filename: WideString);
begin
end;

function TWHILEBlock.Get_Caption: WideString;
begin
  Result := FCaption;
end;

procedure TWHILEBlock.Set_Caption(const Value: WideString);
begin
  FCaption := Value;
end;

function TWHILEBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  if ParamName = stdcCondition then
    Result := IntToStr(Ord(FCondition))
  else if ParamName = stdcVarname then
    Result := FVarname
  else if ParamName = stdcValue then
    Result := FValue;
end;

procedure TWHILEBlock.Set_ParamValues(const ParamName: WideString;
  const Value: WideString);
begin
  if ParamName = stdcCondition then
    FCondition := TBlockCondition1(StrToInt(Value))
  else if ParamName = stdcVarname then
    FVarname := Value
  else if ParamName = stdcValue then
    FValue := Value;
end;

function TWHILEBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcCondition;
    1:
      Result := stdcVarname;
    2:
      Result := stdcValue;
  end;
end;

function TWHILEBlock.Get_ParamCount: Integer;
begin
  Result := 3;
end;

function TWHILEBlockCallback.GetIdentifier: WideString;
begin
  Result := IDWHILEBlock;
end;

function TFORBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

{ ************** INCLUDE ************************************************** }

{ TIncludeCallback }

function TINCLUDEBlockCallback.GetIdentifier: WideString;
begin
  Result := IDINCLUDEBlock;
end;

procedure TINCLUDEBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  //
end;

function TINCLUDEBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TINCLUDEBlock.Create(nil));
end;

{ TInclude }

constructor TINCLUDEBlock.Create(AOwner: TComponent);
begin
  inherited;
  FFilename := '';
end;

function TINCLUDEBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  if ParamName = stdcFilename then
    Result := Filename
  else
    Result := '';
end;

procedure TINCLUDEBlock.SetFilename(const Filename: WideString);
begin
  if SameText(ExtractFileExt(Filename), ProgramDefaultExt) or
    IsScriptFilename(Filename) then
    FFilename := Filename;
end;

procedure TINCLUDEBlock.Set_Caption(const Value: WideString);
begin
end;

function TINCLUDEBlock.MeasureItem(Handle: Integer;
  BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsBold];
    Result := Result + Canvas.TextHeight(Caption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TINCLUDEBlock.EditItem: WordBool;
begin
  Result := DlgEditInclude(Self);
end;

function TINCLUDEBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcFilename;
  end;

end;

procedure TINCLUDEBlock.Set_ParamValues(const ParamName, Value: WideString);
begin
  if ParamName = stdcFilename then
    Filename := Value;

end;

function TINCLUDEBlock.ExecuteItem: WordBool;
var
  f: String;
begin
  f := VarhandlerRef.ReplaceVarsInString(Filename);
  DoLogbookMessage(Format(stdDoInclude, [f]));
  Result := FileExists(f);
end;

function TINCLUDEBlock.Get_Caption: WideString;
begin
  Result := stdINCLUDECaption + ' - <' + Filename + '>';
end;

destructor TINCLUDEBlock.Destroy;
begin

  inherited;
end;

function TINCLUDEBlock.DrawItem(Handle, Left, Top, Right, Bottom: Integer;
  Selected, BriefView: WordBool; BkColor: OLE_COLOR): WordBool;
begin

end;

function TINCLUDEBlock.Get_ParamCount: Integer;
begin
  Result := 1;
end;

function TINCLUDEBlock.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := varNull;
end;

function TINCLUDEBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TINCLUDEBlock.Get_OwnerDraw: WordBool;
begin
  Result := False;
end;

function TINCLUDEBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

{ TCommandTypeItemList }

function TCommandTypeItemList.GetItem(Index: NativeInt): TCommandTypeItem;
begin
  Result := TCommandTypeItem(inherited Items[Index]);
end;

procedure TCommandTypeItemList.SetItem(Index: NativeInt;
  const Value: TCommandTypeItem);
begin
  inherited Items[Index] := Value;
end;

{ TCOMMENTBlock }

constructor TCOMMENTBlock.Create(AOwner: TComponent);
begin
  inherited;
  FComment := '';
end;

function TCOMMENTBlock.DrawItem(Handle, Left, Top, Right, Bottom: Integer;
  Selected, BriefView: WordBool; BkColor: OLE_COLOR): WordBool;
var
  Offset: Integer;
  Canvas: TCanvas;
  aRect: TRect;

  procedure SetCanvasTextColor(Col: TColor);
  begin
    if Selected then
      Canvas.Font.Color := clHighlightText
    else
      Canvas.Font.Color := Col;
  end;

begin
  Result := False;
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    aRect := Rect(Left, Top, Right, Bottom);

    if Selected then
    begin
      Canvas.Brush.Color := clHighlight;
      Canvas.FillRect(aRect);
    end
    else
    begin
      Canvas.Brush.Color := clWindow;
      Canvas.FillRect(aRect);
    end;

    Offset := 2;

    Canvas.Font.Style := [fsItalic];
    SetCanvasTextColor(clGrayText);
    Canvas.TextOut(aRect.Left + 2, aRect.Top + Offset, Caption);
  finally
    Canvas.Free;
  end;
end;

function TCOMMENTBlock.EditItem: WordBool;
begin
  Result := DlgEditComment(Self);
end;

function TCOMMENTBlock.ExecuteItem: WordBool;
begin
  result := true
end;

function TCOMMENTBlock.Get_Caption: WideString;
begin
  Result := FComment;
end;

function TCOMMENTBlock.Get_OwnerDraw: WordBool;
begin
  Result := True;
end;

function TCOMMENTBlock.Get_ParamCount: Integer;
begin
  Result := 1;
end;

function TCOMMENTBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcValue;
  end;
end;

function TCOMMENTBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  if ParamName = stdcValue then
    Result := FComment
  else
    Result := '';
end;

function TCOMMENTBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TCOMMENTBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

function TCOMMENTBlock.MeasureItem(Handle: Integer;
  BriefView: WordBool): Integer;
var
  Canvas: TCanvas;
begin
  Canvas := TCanvas.Create;
  try
    Canvas.Handle := Handle;
    Result := 3;
    Canvas.Font.Style := [fsItalic];
    Result := Result + Canvas.TextHeight(Caption) + 2;
  finally
    Canvas.Free;
  end;
end;

function TCOMMENTBlock.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := varEmpty;
end;

procedure TCOMMENTBlock.SetComment(const Value: String);
begin
  FComment := Value;
end;

procedure TCOMMENTBlock.SetFilename(const Filename: WideString);
begin
  //
end;

procedure TCOMMENTBlock.Set_Caption(const Value: WideString);
begin
  //
end;

procedure TCOMMENTBlock.Set_ParamValues(const ParamName, Value: WideString);
begin
  if ParamName = stdcValue then
    FComment := Value;
end;

{ TCOMMENTBlockCallback }

function TCOMMENTBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TCOMMENTBlock.Create(nil));
end;

function TCOMMENTBlockCallback.GetIdentifier: WideString;
begin
  Result := IDCOMMENT;
end;

procedure TCOMMENTBlockCallback.SetCanceled(ACanceled: WordBool);
begin
  //
end;

initialization

finalization

if _CommandTypes <> nil then
  _CommandTypes.Free;

end.
