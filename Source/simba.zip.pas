{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Zip archive
}
unit simba.zip;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  simba.baseclass,
  simba.zip_core;

type
  TZipEntry = record
    Name: String;
    Size: Int64;
    CompressedSize: Int64;
    Modified: TDateTime;
    CRC32: UInt32;
    IsDirectory: Boolean;
  end;
  TZipEntryArray =  array of TZipEntry;

  TSimbaZipProgressEvent = procedure(Sender: Pointer; Name: String; Done, Total: Int64) of object;

  PSimbaZipFile = ^TSimbaZipFile;
  TSimbaZipFile = class(TSimbaBaseClass)
  protected
  type
    TItem = record
      Header: TZipFileHeader;
      Index: Integer; // in FReader.Headers, -1 when not saved
      FileName: String;
      Data: TByteArray;
    end;
    TItemArray = array of TItem;
  protected
    FReader: TZipReader;
    FWriter: TZipWriter;
    FItems: TItemArray;
    FIndex: TStringList; // nil when stale
    FEventSender: Pointer;
    FOnExtractProgress: TSimbaZipProgressEvent;
    FOnCompressProgress: TSimbaZipProgressEvent;

    function IndexOf(EntryName: String): Integer;
    function ItemOf(EntryName: String): TItem;
    procedure CheckSaved(const Item: TItem);
    procedure PutItem(const Item: TItem);
    procedure AddItem(Item: TItem);
    function ReadItem(const Item: TItem): TByteArray;
    procedure CopyItem(const Item: TItem);
    procedure WriteItem(const Item: TItem);
    function GetCount: Integer;
    function GetEntries: TZipEntryArray;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Load(FileName: String);
    procedure Save(FileName: String);

    function ExtractBytes(EntryName: String): TByteArray;
    procedure ExtractFile(EntryName, FileName: String);
    procedure ExtractAll(DestDir: String);

    procedure AddBytes(Data: TByteArray; EntryName: String);
    procedure AddFile(FileName: String; EntryName: String = ''); // EntryName defaults to FileName's name

    function ToString: String; override;

    property Count: Integer read GetCount;
    property Entries: TZipEntryArray read GetEntries;

    property EventSender: Pointer read FEventSender write FEventSender; // what events get as Sender
    property OnExtractProgress: TSimbaZipProgressEvent read FOnExtractProgress write FOnExtractProgress;
    property OnCompressProgress: TSimbaZipProgressEvent read FOnCompressProgress write FOnCompressProgress;
  end;

implementation

uses
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  simba.fs;

// the date is set on the handle, as FileSetDate by name costs ~5 ms on Windows
procedure WriteFile(FileName: String; Data: Pointer; Size: Int64; Modified: TDateTime; Mode: UInt32);
var
  Stream: TFileStream;
  DateSet: Boolean;
begin
  DateSet := False;
  Stream := TFileStream.Create(FileName, fmCreate);
  try
    Stream.WriteBuffer(Data^, Size);
    if (Modified > 0) then
      DateSet := FileSetDate(Stream.Handle, DateTimeToFileDate(Modified)) = 0;
  finally
    Stream.Free();
  end;

  if (Modified > 0) and (not DateSet) then
    FileSetDate(FileName, DateTimeToFileDate(Modified));
  {$IFDEF UNIX}
  if (Mode <> 0) then
    FpChmod(FileName, Mode);
  {$ENDIF}
end;

function ReadSource(FileName: String; out Mode: UInt32): TByteArray;
var
  Stream: TFileStream;
  {$IFDEF UNIX}
  Info: Stat;
  {$ENDIF}
begin
  Mode := 0;
  {$IFDEF UNIX}
  if (FpStat(FileName, Info) = 0) then
    Mode := Info.st_mode;
  {$ENDIF}

  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    if (Stream.Size > ZIP_MAX_DATA) then
      SimbaException('File "%s" is over 2 GiB, which is not supported', [FileName]);
    Result := nil;
    SetLength(Result, Stream.Size);
    Stream.ReadBuffer(Pointer(Result)^, Length(Result));
  finally
    Stream.Free();
  end;
end;

function TSimbaZipFile.IndexOf(EntryName: String): Integer;
var
  I: Integer;
begin
  if (FIndex = nil) then
  begin
    FIndex := TStringList.Create();
    FIndex.CaseSensitive := True;
    for I := 0 to High(FItems) do
      FIndex.AddObject(FItems[I].Header.FileName, TObject(PtrInt(I)));
    FIndex.Sorted := True;
  end;

  I := FIndex.IndexOf(EntryName.Replace('\', '/'));
  if (I = -1) then
    Result := -1
  else
    Result := PtrInt(FIndex.Objects[I]);
end;

function TSimbaZipFile.ItemOf(EntryName: String): TItem;
var
  I: Integer;
begin
  I := IndexOf(EntryName);
  if (I = -1) then
    SimbaException('Zip has no entry "%s"', [EntryName]);
  Result := FItems[I];
end;

procedure TSimbaZipFile.CheckSaved(const Item: TItem);
begin
  if (Item.Index = -1) then
    SimbaException('Zip entry "%s" is not saved yet', [Item.Header.FileName]);
end;

procedure TSimbaZipFile.PutItem(const Item: TItem);
var
  I: Integer;
begin
  I := IndexOf(Item.Header.FileName);
  if (I > -1) then
    FItems[I] := Item
  else
  begin
    FItems += [Item];
    FIndex.AddObject(Item.Header.FileName, TObject(PtrInt(High(FItems))));
  end;
end;

procedure TSimbaZipFile.AddItem(Item: TItem);
var
  EntryName: String;
begin
  EntryName := Item.Header.FileName.Replace('\', '/');
  ZipCheckName(EntryName);
  if EntryName.EndsWith('/') and ((Item.FileName <> '') or (Item.Header.UncompressedSize > 0)) then
    SimbaException('Zip entry "%s" is a directory, which has no data', [EntryName]);

  Item.Header.FileName := EntryName;
  Item.Index := -1;
  PutItem(Item);
end;

function TSimbaZipFile.ReadItem(const Item: TItem): TByteArray;
begin
  CheckSaved(Item);
  FReader.CheckEntry(Item.Index);

  Result := nil;
  SetLength(Result, Item.Header.UncompressedSize);
  FReader.Open();
  try
    FReader.Read(Item.Index, Pointer(Result));
  finally
    FReader.Close();
  end;
end;

procedure TSimbaZipFile.CopyItem(const Item: TItem);
begin
  FWriter.Copy(FReader, Item.Index);
end;

procedure TSimbaZipFile.WriteItem(const Item: TItem);
var
  Header: TZipFileHeader;
  Data: TByteArray;
  Mode: UInt32;
begin
  Mode := 0;
  Data := Item.Data;
  if (Item.FileName <> '') then
    Data := ReadSource(Item.FileName, Mode);

  Header := Item.Header;
  Header.VersionMadeBy := (ZIP_HOST_DOS shl 8) or ZIP_VERSION_DEFAULT;
  {$IFDEF UNIX}
  if (Mode = 0) and Header.IsDirectory then
    Mode := $41ED // drwxr-xr-x
  else if (Mode = 0) then
    Mode := $81A4; // -rw-r--r--
  Header.SetUnixMode(Mode);
  {$ENDIF}
  // MS-DOS directory attribute
  if Header.IsDirectory then
    Header.ExternalAttributes := Header.ExternalAttributes or $10;

  FWriter.Write(Header, Pointer(Data), Length(Data));
end;

function TSimbaZipFile.GetCount: Integer;
begin
  Result := Length(FItems);
end;

function TSimbaZipFile.GetEntries: TZipEntryArray;
var
  I: Integer;
  Header: PZipFileHeader;
begin
  Result := nil;
  SetLength(Result, Length(FItems));
  for I := 0 to High(FItems) do
  begin
    Header := @FItems[I].Header;
    Result[I].Name := Header^.FileName;
    Result[I].Size := Header^.UncompressedSize;
    Result[I].CompressedSize := Header^.CompressedSize;
    Result[I].Modified := Header^.Modified;
    Result[I].CRC32 := Header^.CRC32;
    Result[I].IsDirectory := Header^.IsDirectory;
  end;
end;

constructor TSimbaZipFile.Create;
begin
  inherited Create();

  FReader := TZipReader.Create();
  FWriter := TZipWriter.Create();
  FEventSender := Self;
end;

destructor TSimbaZipFile.Destroy;
begin
  FreeAndNil(FReader);
  FreeAndNil(FWriter);
  FreeAndNil(FIndex);

  inherited Destroy();
end;

procedure TSimbaZipFile.Load(FileName: String);
var
  Item: TItem;
  I: Integer;
begin
  if not FileExists(FileName) then
    SimbaException('Zip "%s" does not exist', [FileName]);
  FItems := nil;
  FreeAndNil(FIndex);

  FReader.Load(ExpandFileName(FileName));
  for I := 0 to High(FReader.Headers) do
  begin
    Item := Default(TItem);
    Item.Header := FReader.Headers[I];
    Item.Index := I;
    PutItem(Item);
  end;
end;

procedure TSimbaZipFile.Save(FileName: String);
var
  Output: TMemoryStream;
  Stream: TFileStream;
  Item: TItem;
  Done, Total: Int64;
begin
  FileName := ExpandFileName(FileName);

  Total := 0;
  for Item in FItems do
    if (Item.Index = -1) then
      Inc(Total, Item.Header.UncompressedSize);

  // in memory, as FileName can be the file entries are copied from
  Output := TMemoryStream.Create();
  try
    FWriter.Start(Output);
    FReader.Open();
    try
      Done := 0;
      for Item in FItems do
        if (Item.Index > -1) then
          CopyItem(Item)
        else
        begin
          WriteItem(Item);

          Inc(Done, Item.Header.UncompressedSize);
          if Assigned(FOnCompressProgress) then
            FOnCompressProgress(FEventSender, Item.Header.FileName, Done, Total);
        end;
      FWriter.Finish();
    finally
      FReader.Close();
    end;

    Stream := TFileStream.Create(FileName, fmCreate);
    try
      Output.SaveToStream(Stream);
    except
      Stream.Free();
      DeleteFile(FileName);
      raise;
    end;
    Stream.Free();
  finally
    Output.Free();
  end;

  Load(FileName);
end;

function TSimbaZipFile.ExtractBytes(EntryName: String): TByteArray;
begin
  Result := ReadItem(ItemOf(EntryName));
end;

procedure TSimbaZipFile.ExtractFile(EntryName, FileName: String);
var
  Item: TItem;
  Data: TByteArray;
begin
  Item := ItemOf(EntryName);
  if Item.Header.IsDirectory then
  begin
    ForceDirectories(ExpandFileName(FileName));
    Exit;
  end;
  Data := ReadItem(Item);

  ForceDirectories(ExtractFileDir(ExpandFileName(FileName)));
  WriteFile(FileName, Pointer(Data), Length(Data), Item.Header.Modified, Item.Header.UnixMode);
end;

procedure TSimbaZipFile.ExtractAll(DestDir: String);
var
  Paths: TStringArray;
  Dir, LastDir: String;
  I: Integer;
  Done, Total: Int64;
  Data: TByteArray;
  Header: PZipFileHeader;
begin
  DestDir := ExpandFileName(DestDir);
  SetLength(Paths, Length(FItems));

  // check everything before writing anything
  for I := 0 to High(FItems) do
  begin
    CheckSaved(FItems[I]);
    FReader.CheckEntry(FItems[I].Index);
    Paths[I] := ExcludeTrailingPathDelimiter(ExpandFileName(IncludeTrailingPathDelimiter(DestDir) + FItems[I].Header.FileName));
    if (Paths[I] <> ExcludeTrailingPathDelimiter(DestDir)) and not Paths[I].StartsWith(IncludeTrailingPathDelimiter(DestDir)) then
      SimbaException('Zip entry "%s" leaves the output directory', [FItems[I].Header.FileName]);

    if (Paths[I] = ExcludeTrailingPathDelimiter(DestDir)) then
      Paths[I] := '';
  end;

  Total := 0;
  LastDir := '';
  for I := 0 to High(FItems) do
  begin
    if (Paths[I] = '') then
      Continue;

    if FItems[I].Header.IsDirectory then
      Dir := Paths[I]
    else
    begin
      Dir := ExtractFileDir(Paths[I]);
      Inc(Total, FItems[I].Header.UncompressedSize);
    end;

    if (Dir <> LastDir) then
    begin
      ForceDirectories(Dir);
      LastDir := Dir;
    end;
  end;

  Done := 0;
  FReader.Open();
  try
    for I := 0 to High(FItems) do
    begin
      if (Paths[I] = '') or FItems[I].Header.IsDirectory then
        Continue;

      Header := @FItems[I].Header;
      if (Length(Data) < Header^.UncompressedSize) then
        SetLength(Data, Header^.UncompressedSize);
      FReader.Read(FItems[I].Index, Pointer(Data));
      WriteFile(Paths[I], Pointer(Data), Header^.UncompressedSize, Header^.Modified, Header^.UnixMode);

      Inc(Done, Header^.UncompressedSize);
      if Assigned(FOnExtractProgress) then
        FOnExtractProgress(FEventSender, Header^.FileName, Done, Total);
    end;
  finally
    FReader.Close();
  end;
end;

procedure TSimbaZipFile.AddBytes(Data: TByteArray; EntryName: String);
var
  Item: TItem;
begin
  Item := Default(TItem);
  Item.Header.FileName := EntryName;
  Item.Header.UncompressedSize := Length(Data);
  Item.Header.SetModified(Now());
  Item.Data := Copy(Data);
  AddItem(Item);
end;

procedure TSimbaZipFile.AddFile(FileName: String; EntryName: String);
var
  Item: TItem;
  Modified: TDateTime;
begin
  if not FileExists(FileName) then
    SimbaException('File "%s" does not exist', [FileName]);
  if not FileAge(FileName, Modified) then
    Modified := Now();
  if (EntryName = '') then
    EntryName := ExtractFileName(FileName);

  Item := Default(TItem);
  Item.Header.FileName := EntryName;
  Item.Header.UncompressedSize := TSimbaFile.FileSize(FileName);
  Item.Header.SetModified(Modified);
  Item.FileName := ExpandFileName(FileName);
  AddItem(Item);
end;

function TSimbaZipFile.ToString: String;
var
  I: Integer;
begin
  Result := 'Count=' + IntToStr(Length(FItems));
  for I := 0 to High(FItems) do
    Result := Result + LineEnding + FItems[I].Header.FileName;
end;

end.
