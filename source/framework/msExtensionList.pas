(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "Extra / Extensions...": installs, updates and removes extensions without a
DLL. Files are loaded in a thread, everything else is done in the main thread.
-----------------------------------------------------------------------------*)

unit msExtensionList;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Dialogs, msExtensionCatalog, msExtensionInstall, msLanguage;

type
  // One line of the list
  TExtensionRow = record
    Name: string;
    IsInstalled: Boolean;
    Installed: TInstalledExtension;
    IsAvailable: Boolean;
    Entry: TCatalogEntry;
    function CanInstall: Boolean;
    function CanUpdate: Boolean;
    function CanRemove: Boolean;
  end;

  // The dialog can be closed while a file is loaded
  IFormLink = interface
    function IsOpen: Boolean;
    procedure Close;
  end;

  TFormExtensionList = class(TLocalizedForm)
    lbSearch: TLabel;
    edSearch: TEdit;
    lvExtensions: TListView;
    lbName: TLabel;
    lbText: TLabel;
    lbStatus: TLabel;
    btInstall: TButton;
    btRemove: TButton;
    btUpdateAll: TButton;
    btHomepage: TButton;
    btCatalog: TButton;
    btNew: TButton;
    btClose: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure edSearchChange(Sender: TObject);
    procedure edSearchKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure lvExtensionsSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvExtensionsKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure btInstallClick(Sender: TObject);
    procedure btRemoveClick(Sender: TObject);
    procedure btUpdateAllClick(Sender: TObject);
    procedure btHomepageClick(Sender: TObject);
    procedure btCatalogClick(Sender: TObject);
    procedure btNewClick(Sender: TObject);
  private
    FLink: IFormLink;
    FCatalog: TCatalog;
    FCatalogError: string;
    FRows: TArray<TExtensionRow>;
    FIsBusy: Boolean;
    FIsChanged: Boolean;
    FCreated: string;
    FWaiting: TArray<TCatalogEntry>; // to be installed
    procedure LoadList;
    procedure CatalogLoaded(const ACatalog: TCatalog; const AError: string);
    procedure FillRows;
    procedure FillList(const ASelected: string);
    procedure InstallNext;
    procedure PackageLoaded(const AEntry: TCatalogEntry;
      const APackage: TBytes; const AError: string);
    function GetSelected(out ARow: TExtensionRow): Boolean;
    procedure ShowStatus(const AText: string);
    procedure UpdateControls;
  end;

// Returns True if extensions were installed, updated, removed or created.
// ACreated: folder of a new extension
function DlgExtensionList(const ASearch: string; out ACreated: string): Boolean;

implementation

{$R *.dfm}

uses
  System.Math, System.StrUtils, Winapi.Windows, Winapi.ShellAPI,
  msExtensions, msScriptFormat, msEditNewExtension;

resourcestring
  stdExtensionsLoading = 'Loading the catalog...';
  stdExtensionsInstalling = 'Loading "%s"...';
  stdExtensionsInstalled = '"%s" %s was installed. Its commands are in the ' +
    'category "%0:s".';
  stdExtensionsRemoved = '"%s" was removed';
  stdExtensionsNoMatch = 'No extension matches the search';
  stdExtensionsNone = 'The catalog does not contain an extension';
  stdExtensionsUpdates = 'Updates available: %d';
  stdExtensionsTrust = 'An extension can do everything you can do. Only install ' +
    'extensions from sources you trust.';
  stdExtensionsIncluded = 'included';
  stdExtensionsCopied = 'yes';
  stdExtensionsInstall = '&Install';
  stdExtensionsUpdate = '&Update';
  stdExtensionsRemove = 'Remove the extension "%s"? Programs which use it can no ' +
    'longer run.';
  stdExtensionsLoseChanges = 'They will be lost. Continue?';
  stdExtensionsAuthor = 'Author: %s';
  stdExtensionsLicense = 'License: %s';
  stdExtensionsNeeds = 'Needs: %s';
  stdExtensionsLanguages = 'Languages: en, %s';
  stdExtensionsCommands = 'Commands: %s';
  stdExtensionsFolder = 'Folder: %s';
  stdExtensionsAddress = 'Address or folder of the catalog, empty for the ' +
    'public one:';
  stdExtensionsAddressTitle = 'Catalog';
  stdExtensionsAddressFixed = 'The catalog is set by the environment variable ' +
    '%s: %s';

type
  TFormLink = class(TInterfacedObject, IFormLink)
  private
    FIsClosed: Boolean;
    function IsOpen: Boolean;
    procedure Close;
  end;

function DlgExtensionList(const ASearch: string; out ACreated: string): Boolean;
var
  Form: TFormExtensionList;
begin
  Form := TFormExtensionList.Create(nil);
  try
    Form.edSearch.Text := ASearch;
    Form.ShowModal;
    Result := Form.FIsChanged;
    ACreated := Form.FCreated;
  finally
    Form.Free;
  end;
end;

{ TFormLink, only used in the main thread }

procedure TFormLink.Close;
begin
  FIsClosed := True;
end;

function TFormLink.IsOpen: Boolean;
begin
  Result := not FIsClosed;
end;

{ TExtensionRow }

function TExtensionRow.CanInstall: Boolean;
begin
  Result := IsAvailable and not IsInstalled;
end;

function TExtensionRow.CanUpdate: Boolean;
begin
  Result := IsAvailable and IsInstalled and IsUpdate(Installed, Entry);
end;

function TExtensionRow.CanRemove: Boolean;
begin
  Result := IsInstalled and (Installed.Origin = poCatalog);
end;

{ TFormExtensionList }

procedure TFormExtensionList.FormCreate(Sender: TObject);
begin
  FLink := TFormLink.Create;
  FillRows;
  FillList('');
  LoadList;
end;

procedure TFormExtensionList.FormDestroy(Sender: TObject);
begin
  FLink.Close;
end;

procedure TFormExtensionList.LoadList;
var
  Link: IFormLink;
  Address: string;
begin
  Link := FLink;
  Address := GetCatalogAddress;
  FCatalog := Default (TCatalog);
  FCatalogError := '';
  FIsBusy := True;
  ShowStatus(stdExtensionsLoading);
  UpdateControls;
  TThread.CreateAnonymousThread(
    procedure
    var
      Catalog: TCatalog;
      Error: string;
      Finished: TThreadProcedure;
    begin
      Error := '';
      try
        Catalog := LoadCatalog(Address);
      except
        on E: Exception do
          Error := E.Message;
      end;
      Finished := procedure
        begin
          if Link.IsOpen then
            CatalogLoaded(Catalog, Error);
        end;
      TThread.Queue(nil, Finished);
    end).Start;
end;

procedure TFormExtensionList.CatalogLoaded(const ACatalog: TCatalog;
  const AError: string);
var
  Row: TExtensionRow;
  Selected: string;
begin
  FIsBusy := False;
  FCatalogError := AError;
  if AError = '' then
    FCatalog := ACatalog;
  Selected := '';
  if (lvExtensions.ItemIndex > 0) and GetSelected(Row) then
    Selected := Row.Name;
  FillRows;
  ShowStatus('');
  FillList(Selected);
end;

// Installed extensions and the catalog, sorted by name
procedure TFormExtensionList.FillRows;
var
  Names: TStringList;
  Extension: TInstalledExtension;
  Entry: TCatalogEntry;
  Row: TExtensionRow;
  I, Index: Integer;
begin
  FRows := nil;
  Names := TStringList.Create;
  try
    // the first one of two with the same name is used
    for Extension in ListInstalledExtensions do
      if Names.IndexOf(Extension.Name) < 0 then
      begin
        Row := Default (TExtensionRow);
        Row.Name := Extension.Name;
        Row.IsInstalled := True;
        Row.Installed := Extension;
        FRows := FRows + [Row];
        Names.Add(Extension.Name);
      end;
    for Entry in FCatalog.Entries do
    begin
      I := Names.IndexOf(Entry.Name);
      if I < 0 then
      begin
        Row := Default (TExtensionRow);
        Row.Name := Entry.Name;
        Index := Length(FRows);
        for I := High(FRows) downto 0 do
          if CompareText(FRows[I].Name, Entry.Name) > 0 then
            Index := I;
        Insert(Row, FRows, Index);
        Names.Insert(Index, Entry.Name);
        I := Index;
      end;
      FRows[I].IsAvailable := True;
      FRows[I].Entry := Entry;
    end;
  finally
    Names.Free;
  end;
end;

// Also of extensions which are not in the catalog, if they have a translation
function DescriptionOf(const ARow: TExtensionRow): string;
var
  Extension: TExtensionFolder;
begin
  Result := ARow.Entry.LocalDescription;
  if (Result = '') and ARow.IsInstalled then
    for Extension in GetInstalledExtensions do
      if SameText(Extension.Folder, ARow.Installed.Folder) then
        Result := GetExtensionText(Extension);
end;

procedure TFormExtensionList.FillList(const ASelected: string);

  function InstalledText(const ARow: TExtensionRow): string;
  begin
    if not ARow.IsInstalled then
      Exit('');
    case ARow.Installed.Origin of
      poIncluded:
        Result := stdExtensionsIncluded;
      poCopied:
        Result := stdExtensionsCopied;
    else
      Result := ARow.Installed.Version;
    end;
  end;

var
  Item: TListItem;
  I, Selected: Integer;
begin
  Selected := 0;
  lvExtensions.Items.BeginUpdate;
  try
    lvExtensions.Items.Clear;
    for I := 0 to High(FRows) do
      if FRows[I].Entry.Matches(edSearch.Text) or
        ContainsText(FRows[I].Name, Trim(edSearch.Text)) then
      begin
        Item := lvExtensions.Items.Add;
        Item.Caption := FRows[I].Name;
        Item.SubItems.Add(InstalledText(FRows[I]));
        Item.SubItems.Add(FRows[I].Entry.Version);
        Item.SubItems.Add(DescriptionOf(FRows[I]));
        Item.Data := Pointer(NativeInt(I));
        if SameText(FRows[I].Name, ASelected) then
          Selected := Item.Index;
      end;
  finally
    lvExtensions.Items.EndUpdate;
  end;
  if lvExtensions.Items.Count > 0 then
  begin
    lvExtensions.ItemIndex := Selected;
    lvExtensions.Selected.Focused := True;
    lvExtensions.Selected.MakeVisible(False);
  end;
  UpdateControls;
end;

function TFormExtensionList.GetSelected(out ARow: TExtensionRow): Boolean;
begin
  Result := lvExtensions.Selected <> nil;
  if Result then
    ARow := FRows[NativeInt(lvExtensions.Selected.Data)]
  else
    ARow := Default (TExtensionRow);
end;

// Without a text: the state of the catalog
procedure TFormExtensionList.ShowStatus(const AText: string);
var
  Row: TExtensionRow;
  Count: Integer;
begin
  Count := 0;
  for Row in FRows do
    if Row.CanUpdate then
      Inc(Count);
  if AText <> '' then
    lbStatus.Caption := AText
  else if FCatalogError <> '' then
    lbStatus.Caption := FCatalogError
  else if FCatalog.Entries = nil then
    lbStatus.Caption := stdExtensionsNone
  else if Count > 0 then
    lbStatus.Caption := Format(stdExtensionsUpdates, [Count])
  else
    lbStatus.Caption := stdExtensionsTrust;
end;

procedure TFormExtensionList.UpdateControls;

  // also of extensions which are not in the catalog
  function CommandNames(const ARow: TExtensionRow): TArray<string>;
  var
    Extension: TExtensionFolder;
    Command: TCommandDescription;
  begin
    Result := ARow.Entry.Commands;
    if (Result <> nil) or not ARow.IsInstalled then
      Exit;
    for Extension in GetInstalledExtensions do
      if SameText(Extension.Folder, ARow.Installed.Folder) then
        for Command in Extension.Commands do
          Result := Result + [Command.Name];
  end;

  function Details(const ARow: TExtensionRow): string;
  var
    Commands, Parts: TArray<string>;
  begin
    Result := DescriptionOf(ARow);
    Commands := CommandNames(ARow);
    if Commands <> nil then
      Result := Result + sLineBreak + Format(stdExtensionsCommands,
        [string.Join(', ', Commands)]);
    Parts := nil;
    if ARow.Entry.Needs <> '' then
      Parts := Parts + [Format(stdExtensionsNeeds, [ARow.Entry.Needs])];
    if ARow.Entry.Languages <> nil then
      Parts := Parts + [Format(stdExtensionsLanguages,
        [string.Join(', ', ARow.Entry.Languages)])];
    if ARow.Entry.Author <> '' then
      Parts := Parts + [Format(stdExtensionsAuthor, [ARow.Entry.Author])];
    if ARow.Entry.License <> '' then
      Parts := Parts + [Format(stdExtensionsLicense, [ARow.Entry.License])];
    if Parts <> nil then
      Result := Result + sLineBreak + string.Join('.  ', Parts);
    if ARow.IsInstalled then
      Result := Result + sLineBreak + Format(stdExtensionsFolder,
        [ARow.Installed.Folder]);
    Result := Trim(Result);
  end;

var
  Row, Other: TExtensionRow;
  HasUpdates: Boolean;
begin
  if GetSelected(Row) then
  begin
    lbName.Caption := Row.Name;
    lbText.Caption := Details(Row);
  end
  else
  begin
    lbName.Caption := '';
    lbText.Caption := IfThen((FRows <> nil) and not FIsBusy,
      stdExtensionsNoMatch);
  end;
  btInstall.Caption := IfThen(Row.CanUpdate, stdExtensionsUpdate,
    stdExtensionsInstall);
  btInstall.Enabled := not FIsBusy and (Row.CanInstall or Row.CanUpdate);
  btRemove.Enabled := not FIsBusy and Row.CanRemove;
  btHomepage.Enabled := Row.Entry.Homepage <> '';
  btCatalog.Enabled := not FIsBusy;
  btNew.Enabled := not FIsBusy or (FWaiting = nil);
  HasUpdates := False;
  for Other in FRows do
    HasUpdates := HasUpdates or Other.CanUpdate;
  btUpdateAll.Enabled := not FIsBusy and HasUpdates;
end;

procedure TFormExtensionList.edSearchChange(Sender: TObject);
var
  Row: TExtensionRow;
begin
  GetSelected(Row);
  FillList(Row.Name);
end;

// The arrow keys select an extension without leaving the search
procedure TFormExtensionList.edSearchKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Shift = []) and ((Key = vkUp) or (Key = vkDown)) then
  begin
    if lvExtensions.Items.Count > 0 then
    begin
      lvExtensions.ItemIndex := EnsureRange(lvExtensions.ItemIndex +
        IfThen(Key = vkUp, -1, 1), 0, lvExtensions.Items.Count - 1);
      lvExtensions.Selected.Focused := True;
      lvExtensions.Selected.MakeVisible(False);
    end;
    Key := 0;
  end;
end;

procedure TFormExtensionList.lvExtensionsSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  UpdateControls;
end;

procedure TFormExtensionList.lvExtensionsKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = vkDelete) and (Shift = []) then
    btRemoveClick(nil);
end;

{ Install }

procedure TFormExtensionList.btInstallClick(Sender: TObject);
var
  Row: TExtensionRow;
begin
  if FIsBusy or not GetSelected(Row) or not(Row.CanInstall or Row.CanUpdate)
  then
    Exit;
  FWaiting := [Row.Entry];
  InstallNext;
end;

procedure TFormExtensionList.btUpdateAllClick(Sender: TObject);
var
  Row: TExtensionRow;
begin
  FWaiting := nil;
  for Row in FRows do
    if Row.CanUpdate then
      FWaiting := FWaiting + [Row.Entry];
  InstallNext;
end;

procedure TFormExtensionList.InstallNext;
var
  Link: IFormLink;
  Catalog: TCatalog;
  Entry: TCatalogEntry;
begin
  FIsBusy := FWaiting <> nil;
  UpdateControls;
  if not FIsBusy then
    Exit;
  Entry := FWaiting[0];
  Delete(FWaiting, 0, 1);
  Catalog := FCatalog;
  Link := FLink;
  ShowStatus(Format(stdExtensionsInstalling, [Entry.Name]));
  TThread.CreateAnonymousThread(
    procedure
    var
      Package: TBytes;
      Error: string;
      Finished: TThreadProcedure;
    begin
      Error := '';
      try
        Package := LoadPackage(Catalog, Entry);
      except
        on E: Exception do
          Error := E.Message;
      end;
      Finished := procedure
        begin
          if Link.IsOpen then
            PackageLoaded(Entry, Package, Error);
        end;
      TThread.Queue(nil, Finished);
    end).Start;
end;

procedure TFormExtensionList.PackageLoaded(const AEntry: TCatalogEntry;
  const APackage: TBytes; const AError: string);

  procedure Install(AForce: Boolean);
  begin
    InstallExtension(FCatalog, AEntry, APackage, AForce);
    FIsChanged := True;
    ShowStatus(Format(stdExtensionsInstalled, [AEntry.Name, AEntry.Version]));
  end;

begin
  ShowStatus('');
  try
    if AError <> '' then
      raise EExtensionError.Create(AError);
    try
      Install(False);
    except
      on E: EExtensionChanged do
        if MessageDlg(E.Message + sLineBreak + sLineBreak +
          stdExtensionsLoseChanges, mtWarning, [mbYes, mbNo], 0, mbNo) = mrYes
        then
          Install(True);
    end;
  except
    on E: Exception do
      MessageDlg(E.Message, mtError, [mbOK], 0);
  end;
  FillRows;
  FillList(AEntry.Name);
  InstallNext;
end;

procedure TFormExtensionList.btRemoveClick(Sender: TObject);
var
  Row: TExtensionRow;
begin
  if FIsBusy or not GetSelected(Row) or not Row.CanRemove or
    (MessageDlg(Format(stdExtensionsRemove, [Row.Name]), mtConfirmation,
    [mbYes, mbNo], 0, mbNo) <> mrYes) then
    Exit;
  try
    try
      RemoveExtension(Row.Name, False);
    except
      on E: EExtensionChanged do
        if MessageDlg(E.Message + sLineBreak + sLineBreak +
          stdExtensionsLoseChanges, mtWarning, [mbYes, mbNo], 0, mbNo) = mrYes
        then
          RemoveExtension(Row.Name, True)
        else
          Exit;
    end;
    FIsChanged := True;
    ShowStatus(Format(stdExtensionsRemoved, [Row.Name]));
  except
    on E: Exception do
      MessageDlg(E.Message, mtError, [mbOK], 0);
  end;
  FillRows;
  FillList(Row.Name);
  lvExtensions.SetFocus;
end;

procedure TFormExtensionList.btHomepageClick(Sender: TObject);
var
  Row: TExtensionRow;
begin
  // the catalog only contains https addresses, see msExtensionCatalog
  if GetSelected(Row) and (Row.Entry.Homepage <> '') then
    ShellExecute(Handle, 'open', PChar(Row.Entry.Homepage), nil, nil,
      SW_SHOWNORMAL);
end;

// Closes the list, the main window shows the new extension
procedure TFormExtensionList.btNewClick(Sender: TObject);
begin
  FCreated := DlgNewExtension;
  if FCreated = '' then
    Exit;
  FIsChanged := True;
  ModalResult := mrOk;
end;

procedure TFormExtensionList.btCatalogClick(Sender: TObject);
var
  Address: string;
begin
  Address := GetEnvironmentVariable(CatalogVariable);
  if Address <> '' then
  begin
    MessageDlg(Format(stdExtensionsAddressFixed, [CatalogVariable, Address]),
      mtInformation, [mbOK], 0);
    Exit;
  end;
  Address := GetCatalogAddress;
  if Address = DefaultCatalogAddress then
    Address := '';
  while InputQuery(stdExtensionsAddressTitle, stdExtensionsAddress, Address) do
    try
      SetCatalogAddress(Address);
      LoadList;
      Exit;
    except
      on E: Exception do
        MessageDlg(E.Message, mtError, [mbOK], 0);
    end;
end;

end.
