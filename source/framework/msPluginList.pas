(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "Extra / Plugins...": installs, updates and removes plugins without a
DLL. Files are loaded in a thread, everything else is done in the main thread.
-----------------------------------------------------------------------------*)

unit msPluginList;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Dialogs, msPluginCatalog, msPluginInstall, msLanguage;

type
  // One line of the list
  TPluginRow = record
    Name: string;
    IsInstalled: Boolean;
    Installed: TInstalledPlugin;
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

  TFormPluginList = class(TLocalizedForm)
    lbSearch: TLabel;
    edSearch: TEdit;
    lvPlugins: TListView;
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
    procedure lvPluginsSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvPluginsKeyDown(Sender: TObject; var Key: Word;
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
    FRows: TArray<TPluginRow>;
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
    function GetSelected(out ARow: TPluginRow): Boolean;
    procedure ShowStatus(const AText: string);
    procedure UpdateControls;
  end;

// Returns True if plugins were installed, updated, removed or created.
// ACreated: folder of a new plugin
function DlgPluginList(const ASearch: string; out ACreated: string): Boolean;

implementation

{$R *.dfm}

uses
  System.Math, System.StrUtils, Winapi.Windows, Winapi.ShellAPI,
  msPluginFolders, msScriptFormat, msEditNewPlugin;

resourcestring
  stdPluginsLoading = 'Loading the catalog...';
  stdPluginsInstalling = 'Loading "%s"...';
  stdPluginsInstalled = '"%s" %s was installed. Its commands are in the ' +
    'category "%0:s".';
  stdPluginsRemoved = '"%s" was removed';
  stdPluginsNoMatch = 'No plugin matches the search';
  stdPluginsNone = 'The catalog does not contain a plugin';
  stdPluginsUpdates = 'Updates available: %d';
  stdPluginsTrust = 'A plugin can do everything you can do. Only install ' +
    'plugins from sources you trust.';
  stdPluginsIncluded = 'included';
  stdPluginsCopied = 'yes';
  stdPluginsInstall = '&Install';
  stdPluginsUpdate = '&Update';
  stdPluginsRemove = 'Remove the plugin "%s"? Programs which use it can no ' +
    'longer run.';
  stdPluginsLoseChanges = 'They will be lost. Continue?';
  stdPluginsAuthor = 'Author: %s';
  stdPluginsLicense = 'License: %s';
  stdPluginsNeeds = 'Needs: %s';
  stdPluginsLanguages = 'Languages: en, %s';
  stdPluginsCommands = 'Commands: %s';
  stdPluginsFolder = 'Folder: %s';
  stdPluginsAddress = 'Address or folder of the catalog, empty for the ' +
    'public one:';
  stdPluginsAddressTitle = 'Catalog';
  stdPluginsAddressFixed = 'The catalog is set by the environment variable ' +
    '%s: %s';

type
  TFormLink = class(TInterfacedObject, IFormLink)
  private
    FIsClosed: Boolean;
    function IsOpen: Boolean;
    procedure Close;
  end;

function DlgPluginList(const ASearch: string; out ACreated: string): Boolean;
var
  Form: TFormPluginList;
begin
  Form := TFormPluginList.Create(nil);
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

{ TPluginRow }

function TPluginRow.CanInstall: Boolean;
begin
  Result := IsAvailable and not IsInstalled;
end;

function TPluginRow.CanUpdate: Boolean;
begin
  Result := IsAvailable and IsInstalled and IsUpdate(Installed, Entry);
end;

function TPluginRow.CanRemove: Boolean;
begin
  Result := IsInstalled and (Installed.Origin = poCatalog);
end;

{ TFormPluginList }

procedure TFormPluginList.FormCreate(Sender: TObject);
begin
  FLink := TFormLink.Create;
  FillRows;
  FillList('');
  LoadList;
end;

procedure TFormPluginList.FormDestroy(Sender: TObject);
begin
  FLink.Close;
end;

procedure TFormPluginList.LoadList;
var
  Link: IFormLink;
  Address: string;
begin
  Link := FLink;
  Address := GetCatalogAddress;
  FCatalog := Default (TCatalog);
  FCatalogError := '';
  FIsBusy := True;
  ShowStatus(stdPluginsLoading);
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

procedure TFormPluginList.CatalogLoaded(const ACatalog: TCatalog;
  const AError: string);
var
  Row: TPluginRow;
  Selected: string;
begin
  FIsBusy := False;
  FCatalogError := AError;
  if AError = '' then
    FCatalog := ACatalog;
  Selected := '';
  if (lvPlugins.ItemIndex > 0) and GetSelected(Row) then
    Selected := Row.Name;
  FillRows;
  ShowStatus('');
  FillList(Selected);
end;

// Installed plugins and the catalog, sorted by name
procedure TFormPluginList.FillRows;
var
  Names: TStringList;
  Plugin: TInstalledPlugin;
  Entry: TCatalogEntry;
  Row: TPluginRow;
  I, Index: Integer;
begin
  FRows := nil;
  Names := TStringList.Create;
  try
    // the first one of two with the same name is used
    for Plugin in ListInstalledPlugins do
      if Names.IndexOf(Plugin.Name) < 0 then
      begin
        Row := Default (TPluginRow);
        Row.Name := Plugin.Name;
        Row.IsInstalled := True;
        Row.Installed := Plugin;
        FRows := FRows + [Row];
        Names.Add(Plugin.Name);
      end;
    for Entry in FCatalog.Entries do
    begin
      I := Names.IndexOf(Entry.Name);
      if I < 0 then
      begin
        Row := Default (TPluginRow);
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

// Also of plugins which are not in the catalog, if they have a translation
function DescriptionOf(const ARow: TPluginRow): string;
var
  Plugin: TPluginFolder;
begin
  Result := ARow.Entry.LocalDescription;
  if (Result = '') and ARow.IsInstalled then
    for Plugin in GetInstalledPlugins do
      if SameText(Plugin.Folder, ARow.Installed.Folder) then
        Result := GetPluginText(Plugin);
end;

procedure TFormPluginList.FillList(const ASelected: string);

  function InstalledText(const ARow: TPluginRow): string;
  begin
    if not ARow.IsInstalled then
      Exit('');
    case ARow.Installed.Origin of
      poIncluded:
        Result := stdPluginsIncluded;
      poCopied:
        Result := stdPluginsCopied;
    else
      Result := ARow.Installed.Version;
    end;
  end;

var
  Item: TListItem;
  I, Selected: Integer;
begin
  Selected := 0;
  lvPlugins.Items.BeginUpdate;
  try
    lvPlugins.Items.Clear;
    for I := 0 to High(FRows) do
      if FRows[I].Entry.Matches(edSearch.Text) or
        ContainsText(FRows[I].Name, Trim(edSearch.Text)) then
      begin
        Item := lvPlugins.Items.Add;
        Item.Caption := FRows[I].Name;
        Item.SubItems.Add(InstalledText(FRows[I]));
        Item.SubItems.Add(FRows[I].Entry.Version);
        Item.SubItems.Add(DescriptionOf(FRows[I]));
        Item.Data := Pointer(NativeInt(I));
        if SameText(FRows[I].Name, ASelected) then
          Selected := Item.Index;
      end;
  finally
    lvPlugins.Items.EndUpdate;
  end;
  if lvPlugins.Items.Count > 0 then
  begin
    lvPlugins.ItemIndex := Selected;
    lvPlugins.Selected.Focused := True;
    lvPlugins.Selected.MakeVisible(False);
  end;
  UpdateControls;
end;

function TFormPluginList.GetSelected(out ARow: TPluginRow): Boolean;
begin
  Result := lvPlugins.Selected <> nil;
  if Result then
    ARow := FRows[NativeInt(lvPlugins.Selected.Data)]
  else
    ARow := Default (TPluginRow);
end;

// Without a text: the state of the catalog
procedure TFormPluginList.ShowStatus(const AText: string);
var
  Row: TPluginRow;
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
    lbStatus.Caption := stdPluginsNone
  else if Count > 0 then
    lbStatus.Caption := Format(stdPluginsUpdates, [Count])
  else
    lbStatus.Caption := stdPluginsTrust;
end;

procedure TFormPluginList.UpdateControls;

  // also of plugins which are not in the catalog
  function CommandNames(const ARow: TPluginRow): TArray<string>;
  var
    Plugin: TPluginFolder;
    Command: TCommandDescription;
  begin
    Result := ARow.Entry.Commands;
    if (Result <> nil) or not ARow.IsInstalled then
      Exit;
    for Plugin in GetInstalledPlugins do
      if SameText(Plugin.Folder, ARow.Installed.Folder) then
        for Command in Plugin.Commands do
          Result := Result + [Command.Name];
  end;

  function Details(const ARow: TPluginRow): string;
  var
    Commands, Parts: TArray<string>;
  begin
    Result := DescriptionOf(ARow);
    Commands := CommandNames(ARow);
    if Commands <> nil then
      Result := Result + sLineBreak + Format(stdPluginsCommands,
        [string.Join(', ', Commands)]);
    Parts := nil;
    if ARow.Entry.Needs <> '' then
      Parts := Parts + [Format(stdPluginsNeeds, [ARow.Entry.Needs])];
    if ARow.Entry.Languages <> nil then
      Parts := Parts + [Format(stdPluginsLanguages,
        [string.Join(', ', ARow.Entry.Languages)])];
    if ARow.Entry.Author <> '' then
      Parts := Parts + [Format(stdPluginsAuthor, [ARow.Entry.Author])];
    if ARow.Entry.License <> '' then
      Parts := Parts + [Format(stdPluginsLicense, [ARow.Entry.License])];
    if Parts <> nil then
      Result := Result + sLineBreak + string.Join('.  ', Parts);
    if ARow.IsInstalled then
      Result := Result + sLineBreak + Format(stdPluginsFolder,
        [ARow.Installed.Folder]);
    Result := Trim(Result);
  end;

var
  Row, Other: TPluginRow;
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
      stdPluginsNoMatch);
  end;
  btInstall.Caption := IfThen(Row.CanUpdate, stdPluginsUpdate,
    stdPluginsInstall);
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

procedure TFormPluginList.edSearchChange(Sender: TObject);
var
  Row: TPluginRow;
begin
  GetSelected(Row);
  FillList(Row.Name);
end;

// The arrow keys select a plugin without leaving the search
procedure TFormPluginList.edSearchKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Shift = []) and ((Key = vkUp) or (Key = vkDown)) then
  begin
    if lvPlugins.Items.Count > 0 then
    begin
      lvPlugins.ItemIndex := EnsureRange(lvPlugins.ItemIndex +
        IfThen(Key = vkUp, -1, 1), 0, lvPlugins.Items.Count - 1);
      lvPlugins.Selected.Focused := True;
      lvPlugins.Selected.MakeVisible(False);
    end;
    Key := 0;
  end;
end;

procedure TFormPluginList.lvPluginsSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  UpdateControls;
end;

procedure TFormPluginList.lvPluginsKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = vkDelete) and (Shift = []) then
    btRemoveClick(nil);
end;

{ Install }

procedure TFormPluginList.btInstallClick(Sender: TObject);
var
  Row: TPluginRow;
begin
  if FIsBusy or not GetSelected(Row) or not(Row.CanInstall or Row.CanUpdate)
  then
    Exit;
  FWaiting := [Row.Entry];
  InstallNext;
end;

procedure TFormPluginList.btUpdateAllClick(Sender: TObject);
var
  Row: TPluginRow;
begin
  FWaiting := nil;
  for Row in FRows do
    if Row.CanUpdate then
      FWaiting := FWaiting + [Row.Entry];
  InstallNext;
end;

procedure TFormPluginList.InstallNext;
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
  ShowStatus(Format(stdPluginsInstalling, [Entry.Name]));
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

procedure TFormPluginList.PackageLoaded(const AEntry: TCatalogEntry;
  const APackage: TBytes; const AError: string);

  procedure Install(AForce: Boolean);
  begin
    InstallPlugin(FCatalog, AEntry, APackage, AForce);
    FIsChanged := True;
    ShowStatus(Format(stdPluginsInstalled, [AEntry.Name, AEntry.Version]));
  end;

begin
  ShowStatus('');
  try
    if AError <> '' then
      raise EPluginError.Create(AError);
    try
      Install(False);
    except
      on E: EPluginChanged do
        if MessageDlg(E.Message + sLineBreak + sLineBreak +
          stdPluginsLoseChanges, mtWarning, [mbYes, mbNo], 0, mbNo) = mrYes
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

procedure TFormPluginList.btRemoveClick(Sender: TObject);
var
  Row: TPluginRow;
begin
  if FIsBusy or not GetSelected(Row) or not Row.CanRemove or
    (MessageDlg(Format(stdPluginsRemove, [Row.Name]), mtConfirmation,
    [mbYes, mbNo], 0, mbNo) <> mrYes) then
    Exit;
  try
    try
      RemovePlugin(Row.Name, False);
    except
      on E: EPluginChanged do
        if MessageDlg(E.Message + sLineBreak + sLineBreak +
          stdPluginsLoseChanges, mtWarning, [mbYes, mbNo], 0, mbNo) = mrYes
        then
          RemovePlugin(Row.Name, True)
        else
          Exit;
    end;
    FIsChanged := True;
    ShowStatus(Format(stdPluginsRemoved, [Row.Name]));
  except
    on E: Exception do
      MessageDlg(E.Message, mtError, [mbOK], 0);
  end;
  FillRows;
  FillList(Row.Name);
  lvPlugins.SetFocus;
end;

procedure TFormPluginList.btHomepageClick(Sender: TObject);
var
  Row: TPluginRow;
begin
  // the catalog only contains https addresses, see msPluginCatalog
  if GetSelected(Row) and (Row.Entry.Homepage <> '') then
    ShellExecute(Handle, 'open', PChar(Row.Entry.Homepage), nil, nil,
      SW_SHOWNORMAL);
end;

// Closes the list, the main window shows the new plugin
procedure TFormPluginList.btNewClick(Sender: TObject);
begin
  FCreated := DlgNewPlugin;
  if FCreated = '' then
    Exit;
  FIsChanged := True;
  ModalResult := mrOk;
end;

procedure TFormPluginList.btCatalogClick(Sender: TObject);
var
  Address: string;
begin
  Address := GetEnvironmentVariable(CatalogVariable);
  if Address <> '' then
  begin
    MessageDlg(Format(stdPluginsAddressFixed, [CatalogVariable, Address]),
      mtInformation, [mbOK], 0);
    Exit;
  end;
  Address := GetCatalogAddress;
  if Address = DefaultCatalogAddress then
    Address := '';
  while InputQuery(stdPluginsAddressTitle, stdPluginsAddress, Address) do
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
