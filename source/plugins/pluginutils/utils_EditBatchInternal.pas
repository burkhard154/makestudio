(*-----------------------------------------------------------------------------
Copyright (c) 2003-2026 Burkhard Schranz

This file is released under the MIT License. See the file LICENSE in the root
folder of this repository.
SPDX-License-Identifier: MIT

The Original Code is: msEditBatchInternal.pas

The Initial Developer of the original code (JEDI VCS) is:
  Jeremy Dünow (jeremy.duenow@optimeas.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2005/09/11  BSchranz - Internal Batch command launched
                       Uses SynEdit
                       You may retrieve the latest version of this file at
                       the SynEdit home page, located at
                       http://SynEdit.SourceForge.net

-----------------------------------------------------------------------------*)

unit utils_EditBatchInternal;

{$I jedi.inc}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, Mask, JvToolEdit, utils_RunBatch, JvExMask, ExtCtrls,
  SynEditHighlighter, SynEdit, SynHighlighterBat, msLanguage;

type
  TFormEditBatchInternal = class(TLocalizedForm)
    Panel1: TPanel;
    Button1: TButton;
    Button2: TButton;
    Panel2: TPanel;
    btImport: TButton;
    btExport: TButton;
    OpenDialog: TOpenDialog;
    SaveDialog: TSaveDialog;
    Memo: TSynEdit;
    SynBatSyn1: TSynBatSyn;
    cbReplaceVars: TCheckBox;
    cbCheckExitCode: TCheckBox;
    cbFindMessages: TCheckBox;
    SynBatSyn2: TSynBatSyn;
    procedure btExportClick(Sender: TObject);
    procedure btImportClick(Sender: TObject);
  private
    { Private-Deklarationen }
  public
    { Public-Deklarationen }
  end;

function DlgEditBatchInternalCommand(M: TBatchModule): Boolean;

implementation

{$R *.dfm}

function DlgEditBatchInternalCommand(M: TBatchModule): Boolean;
begin
  Result := False;
  with TFormEditBatchInternal.Create(nil) do
  try
    Memo.Lines.Assign( M.BatchStrings);
    cbReplaceVars.Checked := M.ReplaceVars;
    cbCheckExitCode.Checked := M.CheckExitCode;
    cbFindMessages.Checked := M.FindMessages;
    if ShowModal = mrOk then
    begin
      Result := True;
      M.BatchStrings.Assign( Memo.Lines);
      M.ReplaceVars := cbReplaceVars.Checked;
      M.CheckExitCode := cbCheckExitCode.Checked;
      M.FindMessages := cbFindMessages.Checked;
    end;
  finally
    Free;
  end;
end;

procedure TFormEditBatchInternal.btImportClick(Sender: TObject);
begin
  if OpenDialog.Execute then
    Memo.Lines.LoadFromFile( OpenDialog.FileName);
end;

procedure TFormEditBatchInternal.btExportClick(Sender: TObject);
begin
  if SaveDialog.Execute then
    Memo.Lines.LoadFromFile( OpenDialog.FileName);
end;

end.
