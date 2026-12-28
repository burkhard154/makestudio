(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Files for the AI: texts, PDF documents and pictures. The content decides what
it is, not the name of the file.
-----------------------------------------------------------------------------*)

unit msAiFiles;

interface

uses
  System.SysUtils;

const
  // The smallest limit of the services: 10 MB in base64 for a picture (Claude),
  // less than 50 MB for all documents of a request (OpenAI)
  MaxAiPictureSize = 7 * 1024 * 1024;
  MaxAiDocumentSize = 45 * 1024 * 1024;

  AiPdfType = 'application/pdf';

type
  // Document or picture. Empty MediaType = nothing is attached
  TAiFile = record
    MediaType: string;
    Data: TBytes;
    function IsAttached: Boolean;
    function IsPdf: Boolean;
    // For the log, for example "PDF document, 120 KB"
    function Describe: string;
  end;

// Type of a document or picture, empty if it is something else
function GetAiMediaType(const AStart: TBytes): string;
// AMaxSize: characters, only for texts. AText is empty for other files
function ReadAiFile(const AFilename: string; AMaxSize: Integer;
  out AText: string): TAiFile;

resourcestring
  stdErrAiFile = 'File "%s" not found';
  stdErrAiBinary = 'The file "%s" is neither a text file nor a PDF document ' +
    'or a picture (JPEG, PNG, GIF, WebP)';
  stdErrAiFileSize = 'The file "%s" is larger than "max-size:" allows (%d ' +
    'characters)';
  stdErrAiPictureSize = 'The picture "%s" is too large. Possible are %d MB';
  stdErrAiDocumentSize = 'The document "%s" is too large. Possible are %d MB';
  stdAiPdf = 'PDF document, %d KB';
  stdAiPicture = 'picture, %d KB';

implementation

uses
  Winapi.Windows, System.Classes, System.Math, msProcess, msAiServices;

const
  StartSize = 16;

function TAiFile.IsAttached: Boolean;
begin
  Result := MediaType <> '';
end;

function TAiFile.IsPdf: Boolean;
begin
  Result := MediaType = AiPdfType;
end;

function TAiFile.Describe: string;
var
  Size: Integer;
begin
  Size := (Length(Data) + 1023) div 1024;
  if IsPdf then
    Result := Format(stdAiPdf, [Size])
  else
    Result := Format(stdAiPicture, [Size]);
end;

function GetAiMediaType(const AStart: TBytes): string;

  function Has(const AText: RawByteString; AIndex: Integer = 0): Boolean;
  begin
    Result := (Length(AStart) >= AIndex + Length(AText)) and
      CompareMem(@AStart[AIndex], PAnsiChar(AText), Length(AText));
  end;

begin
  if Has('%PDF-') then
    Result := AiPdfType
  else if Has(#$FF#$D8#$FF) then
    Result := 'image/jpeg'
  else if Has(#$89'PNG'#13#10#$1A#10) then
    Result := 'image/png'
  else if Has('GIF87a') or Has('GIF89a') then
    Result := 'image/gif'
  else if Has('RIFF') and Has('WEBP', 8) then
    Result := 'image/webp'
  else
    Result := '';
end;

function DecodeFile(const AFilename: string; const ABytes: TBytes): string;
var
  Encoding: TEncoding;
  Start: Integer;
begin
  Encoding := nil;
  Start := TEncoding.GetBufferEncoding(ABytes, Encoding, nil);
  if Start > 0 then
    Result := Encoding.GetString(ABytes, Start, Length(ABytes) - Start)
  else
    Result := DecodeText(ABytes, CP_ACP);
  if Result.Contains(#0) then
    raise EAiError.CreateFmt(stdErrAiBinary, [AFilename]);
end;

function ReadAiFile(const AFilename: string; AMaxSize: Integer;
  out AText: string): TAiFile;
const
  MB = 1024 * 1024;
var
  Stream: TFileStream;
  Bytes: TBytes;
begin
  Result := Default (TAiFile);
  AText := '';
  if not FileExists(AFilename) then
    raise EAiError.CreateFmt(stdErrAiFile, [AFilename]);
  // can still be written by another program, for example a log
  Stream := TFileStream.Create(AFilename, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Bytes, Min(StartSize, Stream.Size));
    Stream.ReadBuffer(Bytes, Length(Bytes));
    Result.MediaType := GetAiMediaType(Bytes);
    if Result.IsPdf then
    begin
      if Stream.Size > MaxAiDocumentSize then
        raise EAiError.CreateFmt(stdErrAiDocumentSize, [AFilename,
          MaxAiDocumentSize div MB]);
    end
    else if Result.IsAttached then
    begin
      if Stream.Size > MaxAiPictureSize then
        raise EAiError.CreateFmt(stdErrAiPictureSize, [AFilename,
          MaxAiPictureSize div MB]);
    end
    // a character has up to four bytes
    else if Stream.Size > Int64(AMaxSize) * 4 + 4 then
      raise EAiError.CreateFmt(stdErrAiFileSize, [AFilename, AMaxSize]);

    Stream.Position := 0;
    SetLength(Bytes, Stream.Size);
    Stream.ReadBuffer(Bytes, Length(Bytes));
  finally
    Stream.Free;
  end;
  if Result.IsAttached then
    Result.Data := Bytes
  else
    AText := DecodeFile(AFilename, Bytes);
end;

end.
