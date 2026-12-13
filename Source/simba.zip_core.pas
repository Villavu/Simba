{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Zip format (APPNOTE 6.3.10)
}
unit simba.zip_core;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base;

const
  ZIP_MAX_DATA = High(Int32);
  ZIP_MAX_NAME = $FFFF;

  ZIP_METHOD_STORE   = 0;
  ZIP_METHOD_DEFLATE = 8;

  ZIP_VERSION_DEFAULT = 20;
  ZIP_VERSION_ZIP64   = 45;

  ZIP_HOST_DOS    = 0;
  ZIP_HOST_UNIX   = 3;
  ZIP_HOST_DARWIN = 19;

type
  TZipFileHeader = record
    VersionMadeBy: UInt16;
    VersionNeeded: UInt16;
    Flags: UInt16;
    Method: UInt16;
    LastModified: UInt32;
    CRC32: UInt32;
    CompressedSize: Int64;
    UncompressedSize: Int64;
    FileName: String;
    Extra: String;
    Comment: String;
    DiskNumberStart: UInt32;
    InternalAttributes: UInt16;
    ExternalAttributes: UInt32;
    LocalHeaderOffset: Int64;

    function IsDirectory: Boolean;
    function Modified: TDateTime;
    procedure SetModified(Value: TDateTime);
    function UnixMode: UInt32;
    procedure SetUnixMode(Mode: UInt32);
  end;
  PZipFileHeader = ^TZipFileHeader;
  TZipFileHeaderArray = array of TZipFileHeader;

  TZipReader = class
  protected
    FFileName: String;
    FSize: Int64;
    FStream: TFileStream;
    FHeaders: TZipFileHeaderArray;
    FBuffer: TByteArray;

    procedure ReadAt(Offset, Count: Int64; Dest: Pointer);
    procedure ReadCentralDirectory;
    procedure ReadData(Index: Int32; Dest: Pointer);
  public
    destructor Destroy; override;

    procedure Load(FileName: String);
    procedure Open;
    procedure Close;
    procedure CheckEntry(Index: Int32);
    procedure Read(Index: Int32; Dest: Pointer);
    function ReadRaw(Index: Int32): PByte; // valid until the next read

    property FileName: String read FFileName;
    property Headers: TZipFileHeaderArray read FHeaders;
  end;

  TZipWriter = class
  protected
    FStream: TStream;
    FCentral: TMemoryStream;
    FCount: Int64;
    FBuffer: TByteArray;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Start(Stream: TStream);
    procedure Write(const Header: TZipFileHeader; Data: Pointer; Size: Int64);
    procedure WriteRaw(const Header: TZipFileHeader; Payload: PByte);
    procedure Copy(Reader: TZipReader; Index: Int32);
    procedure Finish;
  end;

procedure ZipCheckName(const Name: String);

implementation

uses
  DateUtils,
  simba.crc,
  simba.compress_deflate,
  simba.vartype_string;

const
  SIG_LOCAL      = $04034B50;
  SIG_CENTRAL    = $02014B50;
  SIG_END        = $06054B50;
  SIG_END64      = $06064B50;
  SIG_END64_LOC  = $07064B50;
  SIG_DESCRIPTOR = $08074B50;

  LOCAL_SIZE     = 30;
  CENTRAL_SIZE   = 46;
  END_SIZE       = 22;
  END64_SIZE     = 56;
  END64_LOC_SIZE = 20;

  EXTRA_ZIP64        = $0001;
  EXTRA_UNICODE_PATH = $7075;

  FLAG_ENCRYPTED  = $0001;
  FLAG_DESCRIPTOR = $0008;
  FLAG_UTF8       = $0800;

  MAX16 = $FFFF;
  MAX32 = $FFFFFFFF;

function Get16(P: PByte): UInt16; inline;
begin
  Result := LEtoN(PUInt16(P)^);
end;

function Get32(P: PByte): UInt32; inline;
begin
  Result := LEtoN(PUInt32(P)^);
end;

function Get64(P: PByte): UInt64; inline;
begin
  Result := LEtoN(PUInt64(P)^);
end;

procedure Put16(var P: PByte; Value: UInt16); inline;
begin
  PUInt16(P)^ := NtoLE(Value);
  Inc(P, 2);
end;

procedure Put32(var P: PByte; Value: UInt32); inline;
begin
  PUInt32(P)^ := NtoLE(Value);
  Inc(P, 4);
end;

procedure Put64(var P: PByte; Value: UInt64); inline;
begin
  PUInt64(P)^ := NtoLE(Value);
  Inc(P, 8);
end;

type
  TExtraField = record
    Data: PByte;
    Len: Int32;
  end;

// zip64 and Unicode Path are split out, as a writer writes them again
function SplitExtra(P: PByte; Len: Int32; out Zip64, UnicodePath: TExtraField): String;
var
  PEnd: PByte;
  FieldLen: Int32;
  Field: String;
  Cut: Boolean;
begin
  Result := '';
  Zip64 := Default(TExtraField);
  UnicodePath := Default(TExtraField);
  PEnd := P + Len;
  while (P + 4 <= PEnd) do
  begin
    FieldLen := Get16(P + 2);
    Cut := P + 4 + FieldLen > PEnd;
    if Cut then
      FieldLen := PEnd - P - 4;

    case Get16(P) of
      EXTRA_ZIP64:
        if (Zip64.Data = nil) then
        begin
          Zip64.Data := P + 4;
          Zip64.Len := FieldLen;
        end;
      EXTRA_UNICODE_PATH:
        if (UnicodePath.Data = nil) then
        begin
          UnicodePath.Data := P + 4;
          UnicodePath.Len := FieldLen;
        end;
      else
        if not Cut then
        begin
          SetString(Field, PChar(P), 4 + FieldLen);
          Result := Result + Field;
        end;
    end;

    Inc(P, 4 + FieldLen);
  end;
end;

function DosToDateTime(Value: UInt32): TDateTime;
begin
  if not TryEncodeDateTime((Value shr 25) + 1980, (Value shr 21) and 15, (Value shr 16) and 31,
                           (Value shr 11) and 31, (Value shr 5) and 63, (Value and 31) * 2, 0, Result) then
    Result := 0;
end;

function DateTimeToDos(Value: TDateTime): UInt32;
var
  Year, Month, Day, Hour, Minute, Second, MilliSecond: Word;
begin
  DecodeDateTime(Value, Year, Month, Day, Hour, Minute, Second, MilliSecond);
  if (Year < 1980) then
    Exit((1 shl 21) or (1 shl 16)); // 1980-01-01
  if (Year > 2107) then
    Year := 2107;

  Result := (UInt32(Year - 1980) shl 25) or (UInt32(Month) shl 21) or (UInt32(Day) shl 16) or
            (UInt32(Hour) shl 11) or (UInt32(Minute) shl 5) or (UInt32(Second) shr 1);
end;

function TZipFileHeader.IsDirectory: Boolean;
begin
  Result := FileName.EndsWith('/');
end;

function TZipFileHeader.Modified: TDateTime;
begin
  Result := DosToDateTime(LastModified);
end;

procedure TZipFileHeader.SetModified(Value: TDateTime);
begin
  LastModified := DateTimeToDos(Value);
end;

function TZipFileHeader.UnixMode: UInt32;
const
  S_IFMT  = $F000;
  S_IFLNK = $A000;
var
  Mode: UInt32;
begin
  Mode := ExternalAttributes shr 16;
  if ((VersionMadeBy shr 8) in [ZIP_HOST_UNIX, ZIP_HOST_DARWIN]) and (Mode and S_IFMT <> S_IFLNK) then
    Result := Mode and $1FF
  else
    Result := 0;
end;

procedure TZipFileHeader.SetUnixMode(Mode: UInt32);
begin
  VersionMadeBy := (ZIP_HOST_UNIX shl 8) or ZIP_VERSION_DEFAULT;
  ExternalAttributes := Mode shl 16;
end;

procedure TZipReader.ReadAt(Offset, Count: Int64; Dest: Pointer);
begin
  if (Offset < 0) or (Count < 0) or (Offset > FSize) or (Count > FSize - Offset) then
    SimbaException('Zip is truncated');
  if (Count > ZIP_MAX_DATA) then
    SimbaException('Zip has over 2 GiB to read at once, which is not supported');

  FStream.Position := Offset;
  FStream.ReadBuffer(Dest^, Count);
end;

procedure TZipReader.ReadCentralDirectory;
var
  Tail: TByteArray;
  TailOffset: Int64;

  // a zip comment can hold an end record, so take the one that points at a directory
  function PointsAtDirectory(I: Int32): Boolean;
  var
    Offset, Size: Int64;
    Sig: array[0..3] of Byte;
  begin
    Offset := TailOffset + I;
    Size := Get32(@Tail[I + 12]);
    if (Offset >= END64_LOC_SIZE) then
    begin
      ReadAt(Offset - END64_LOC_SIZE, 4, @Sig[0]);
      if (Get32(@Sig[0]) = SIG_END64_LOC) then
        Exit(True);
    end;
    if (Size = 0) or (Size > Offset - 4) then
      Exit(False);
    ReadAt(Offset - Size, 4, @Sig[0]);
    Result := Get32(@Sig[0]) = SIG_CENTRAL;
  end;

  // writers without zip64 wrap the count at 64K, or stop it at 65535
  function CountMatches(Count, Stated: Int64; Zip64: Boolean): Boolean;
  begin
    Result := (Count = Stated) or
              ((not Zip64) and ((Count mod (MAX16 + 1) = Stated) or ((Stated = MAX16) and (Count > MAX16))));
  end;

var
  EndOffset, Fallback, DirEnd, Stated, EntryCount, Shift, CentralOffset, CentralSize: Int64;
  Rec: array[0..END64_SIZE-1] of Byte;
  Central: TByteArray;
  P, PEnd: PByte;
  I, NameLen, ExtraLen, CommentLen, Left, Num: Integer;
  Field: PByte;
  Zip64Field, UnicodeField: TExtraField;
  Header: TZipFileHeader;
  UnicodeName: String;
  Zip64: Boolean;
  Used: Int64;
begin
  if (FSize < END_SIZE) then
    SimbaException('Not a zip file');

  TailOffset := FSize - Min(FSize, END_SIZE + MAX16);
  SetLength(Tail, FSize - TailOffset);
  ReadAt(TailOffset, Length(Tail), @Tail[0]);

  EndOffset := -1;
  Fallback := -1;
  for I := Length(Tail) - END_SIZE downto 0 do
    if (Get32(@Tail[I]) = SIG_END) and (I + END_SIZE + Get16(@Tail[I + 20]) <= Length(Tail)) then
    begin
      if PointsAtDirectory(I) then
      begin
        EndOffset := TailOffset + I;
        Break;
      end;
      if (Fallback < 0) then
        Fallback := TailOffset + I;
    end;
  if (EndOffset < 0) then
    EndOffset := Fallback;
  if (EndOffset < 0) then
    SimbaException('Not a zip file');

  P := @Tail[EndOffset - TailOffset];
  EntryCount := Get16(P + 10);
  CentralSize := Get32(P + 12);
  CentralOffset := Get32(P + 16);
  DirEnd := EndOffset;

  Zip64 := False;
  if (EndOffset >= END64_LOC_SIZE + END64_SIZE) then
  begin
    ReadAt(EndOffset - END64_LOC_SIZE, END64_LOC_SIZE, @Rec[0]);
    Zip64 := Get32(@Rec[0]) = SIG_END64_LOC;
  end;

  if Zip64 then
  begin
    Stated := Get64(@Rec[8]);
    DirEnd :=EndOffset - END64_LOC_SIZE - END64_SIZE;
    ReadAt(DirEnd, END64_SIZE, @Rec[0]);
    if (Get32(@Rec[0]) <> SIG_END64) then
    begin
      DirEnd := Stated;
      ReadAt(DirEnd, END64_SIZE, @Rec[0]);
      if (Get32(@Rec[0]) <> SIG_END64) then
        SimbaException('Zip64 end record is missing');
    end;

    EntryCount := Get64(@Rec[32]);
    CentralSize := Get64(@Rec[40]);
    CentralOffset := Get64(@Rec[48]);
    Shift := DirEnd - Stated;
  end else
    Shift := EndOffset - (CentralOffset + CentralSize);

  // bytes before the zip (a self extractor) shift every offset
  if (Shift < 0) or (CentralSize < 0) or (CentralOffset < 0) then
    SimbaException('Zip central directory is corrupt');
  Inc(CentralOffset, Shift);

  if (CentralSize > DirEnd) or (CentralOffset > DirEnd - CentralSize) then
    SimbaException('Zip central directory is corrupt');

  SetLength(Central, CentralSize);
  if (CentralSize > 0) then
    ReadAt(CentralOffset, CentralSize, @Central[0]);

  SetLength(FHeaders, Max(0, Min(EntryCount, CentralSize div CENTRAL_SIZE)));
  Num := 0;
  Used := 0;
  P := PByte(Central);
  PEnd := P + CentralSize;
  while (P + CENTRAL_SIZE <= PEnd) and (Get32(P) = SIG_CENTRAL) do
  begin
    NameLen := Get16(P + 28);
    ExtraLen := Get16(P + 30);
    CommentLen := Get16(P + 32);
    if (P + CENTRAL_SIZE + NameLen + ExtraLen + CommentLen > PEnd) then
      SimbaException('Zip central directory is corrupt');

    Header := Default(TZipFileHeader);
    Header.VersionMadeBy := Get16(P + 4);
    Header.VersionNeeded := Get16(P + 6);
    Header.Flags := Get16(P + 8);
    Header.Method := Get16(P + 10);
    Header.LastModified := Get32(P + 12);
    Header.CRC32 := Get32(P + 16);
    Header.CompressedSize := Get32(P + 20);
    Header.UncompressedSize := Get32(P + 24);
    Header.DiskNumberStart := Get16(P + 34);
    Header.InternalAttributes := Get16(P + 36);
    Header.ExternalAttributes := Get32(P + 38);
    Header.LocalHeaderOffset := Get32(P + 42);
    SetString(Header.FileName, PChar(P + CENTRAL_SIZE), NameLen);
    SetString(Header.Comment, PChar(P + CENTRAL_SIZE + NameLen + ExtraLen), CommentLen);

    Header.Extra := SplitExtra(P + CENTRAL_SIZE + NameLen, ExtraLen, Zip64Field, UnicodeField);

    // only the maxed out values, in this order (APPNOTE 4.5.3)
    Field := Zip64Field.Data;
    Left := Zip64Field.Len;
    if (Header.UncompressedSize = MAX32) and (Left >= 8) then
    begin
      Header.UncompressedSize := Get64(Field);
      Inc(Field, 8);
      Dec(Left, 8);
    end;
    if (Header.CompressedSize = MAX32) and (Left >= 8) then
    begin
      Header.CompressedSize := Get64(Field);
      Inc(Field, 8);
      Dec(Left, 8);
    end;
    if (Header.LocalHeaderOffset = MAX32) and (Left >= 8) then
    begin
      Header.LocalHeaderOffset := Get64(Field);
      Inc(Field, 8);
      Dec(Left, 8);
    end;
    if (Header.DiskNumberStart = MAX16) and (Left >= 4) then
      Header.DiskNumberStart := Get32(Field);

    UnicodeName := '';
    Field := UnicodeField.Data;
    if (UnicodeField.Len > 5) and (Field^ = 1) and (Get32(Field + 1) = CRC32(P + CENTRAL_SIZE, NameLen)) then
      SetString(UnicodeName, PChar(Field + 5), UnicodeField.Len - 5);

    if (UnicodeName <> '') then
      Header.FileName := UnicodeName;
    Header.FileName := Header.FileName.Replace('\', '/');
    if (Header.UncompressedSize < 0) or (Header.CompressedSize < 0) or (Header.LocalHeaderOffset < 0) then
      SimbaException('Zip central directory is corrupt');
    Inc(Header.LocalHeaderOffset, Shift);

    // entries that share data ("better zip bomb") add up to more than the zip
    if (Header.CompressedSize > CentralOffset - Shift - Used - LOCAL_SIZE - NameLen) then
      SimbaException('Zip entries take more room than the zip has, so they overlap (a zip bomb?)');
    Inc(Used, LOCAL_SIZE + NameLen + Header.CompressedSize);

    if (Num = Length(FHeaders)) then
      SetLength(FHeaders, Num * 2 + 1);
    FHeaders[Num] := Header;
    Inc(Num);

    Inc(P, CENTRAL_SIZE + NameLen + Get16(P + 30) + CommentLen);
  end;
  if not CountMatches(Num, EntryCount, Zip64) then
    SimbaException('Zip central directory is corrupt or encrypted: %d of its %d entries can be read', [Num, EntryCount]);
  SetLength(FHeaders, Num);
end;

procedure TZipReader.ReadData(Index: Int32; Dest: Pointer);
var
  Header: PZipFileHeader;
  Local: array[0..LOCAL_SIZE-1] of Byte;
begin
  Header := @FHeaders[Index];
  ReadAt(Header^.LocalHeaderOffset, LOCAL_SIZE, @Local[0]);
  if (Get32(@Local[0]) <> SIG_LOCAL) then
    SimbaException('Zip entry "%s" has no local header', [Header^.FileName]);

  ReadAt(Header^.LocalHeaderOffset + LOCAL_SIZE + Get16(@Local[26]) + Get16(@Local[28]), Header^.CompressedSize, Dest);
end;

destructor TZipReader.Destroy;
begin
  Close();

  inherited Destroy();
end;

procedure TZipReader.Load(FileName: String);
var
  OldFileName: String;
  OldSize: Int64;
  OldHeaders: TZipFileHeaderArray;
begin
  Close();
  OldFileName := FFileName;
  OldSize := FSize;
  OldHeaders := FHeaders;

  try
    FFileName := FileName;
    FStream := TFileStream.Create(FFileName, fmOpenRead or fmShareDenyNone);
    FSize := FStream.Size;
    ReadCentralDirectory();
    Close();
  except
    Close();
    FFileName := OldFileName;
    FSize := OldSize;
    FHeaders := OldHeaders;
    raise;
  end;
end;

procedure TZipReader.Open;
begin
  if (FStream <> nil) or (FFileName = '') then
    Exit;

  FStream := TFileStream.Create(FFileName, fmOpenRead or fmShareDenyNone);
  if (FStream.Size <> FSize) then
  begin
    Close();
    SimbaException('Zip "%s" was changed since it was opened', [FFileName]);
  end;
end;

procedure TZipReader.Close;
begin
  FreeAndNil(FStream);
end;

procedure TZipReader.CheckEntry(Index: Int32);
begin
  with FHeaders[Index] do
  begin
    if (Flags and FLAG_ENCRYPTED <> 0) then
      SimbaException('Zip entry "%s" is encrypted, which is not supported', [FileName]);
    if (CompressedSize > FSize) then
      SimbaException('Zip entry "%s" is corrupt', [FileName]);
    if (UncompressedSize > ZIP_MAX_DATA) or (CompressedSize > ZIP_MAX_DATA) then
      SimbaException('Zip entry "%s" is over 2 GiB, which is not supported', [FileName]);

    case Method of
      ZIP_METHOD_STORE:
        if (UncompressedSize <> CompressedSize) then
          SimbaException('Zip entry "%s" is corrupt', [FileName]);
      ZIP_METHOD_DEFLATE:
        // deflate's max ratio is 1032:1
        if (UncompressedSize div 1032 > CompressedSize + 1) then
          SimbaException('Zip entry "%s" is corrupt', [FileName]);
      else
        SimbaException('Zip entry "%s" uses unsupported compression method %d', [FileName, Method]);
    end;
  end;
end;

procedure TZipReader.Read(Index: Int32; Dest: Pointer);
var
  Header: PZipFileHeader;
begin
  CheckEntry(Index);

  Header := @FHeaders[Index];
  if (Header^.UncompressedSize = 0) then
    Exit;

  if (Header^.Method = ZIP_METHOD_STORE) then
    ReadData(Index, Dest)
  else
    InflateTo(ReadRaw(Index), Header^.CompressedSize, Dest, Header^.UncompressedSize);

  if (CRC32(Dest, Header^.UncompressedSize) <> Header^.CRC32) then
    SimbaException('Zip entry "%s" failed its CRC check', [Header^.FileName]);
end;

function TZipReader.ReadRaw(Index: Int32): PByte;
begin
  if (Length(FBuffer) < FHeaders[Index].CompressedSize) then
    SetLength(FBuffer, FHeaders[Index].CompressedSize);
  Result := PByte(FBuffer);
  ReadData(Index, Result);
end;

constructor TZipWriter.Create;
begin
  inherited Create();

  FCentral := TMemoryStream.Create();
end;

destructor TZipWriter.Destroy;
begin
  FreeAndNil(FCentral);

  inherited Destroy();
end;

procedure TZipWriter.Start(Stream: TStream);
begin
  FStream := Stream;
  FCentral.Clear();
  FCount := 0;
end;

procedure TZipWriter.Write(const Header: TZipFileHeader; Data: Pointer; Size: Int64);
var
  Entry: TZipFileHeader;
  Payload: PByte;
begin
  ZipCheckName(Header.FileName);
  if (Size > ZIP_MAX_DATA) then
    SimbaException('Zip entry "%s" is over 2 GiB, which is not supported', [Header.FileName]);
  if Header.IsDirectory and (Size > 0) then
    SimbaException('Zip entry "%s" is a directory, which has no data', [Header.FileName]);

  Entry := Header;
  Entry.Method := ZIP_METHOD_STORE;
  Entry.CRC32 := 0;
  Entry.UncompressedSize := Size;
  Entry.CompressedSize := Size;
  Payload := Data;

  if (Size > 0) then
  begin
    Entry.CRC32 := CRC32(Data, Size);
    if (Length(FBuffer) < DeflateBound(Size)) then
      SetLength(FBuffer, DeflateBound(Size));
    Entry.CompressedSize := Deflate(Data, Size, PByte(FBuffer));
    if (Entry.CompressedSize < Size) then
    begin
      Entry.Method := ZIP_METHOD_DEFLATE;
      Payload := PByte(FBuffer);
    end else
      Entry.CompressedSize := Size;
  end;

  WriteRaw(Entry, Payload);
end;

procedure TZipWriter.WriteRaw(const Header: TZipFileHeader; Payload: PByte);
var
  Rec: array[0..CENTRAL_SIZE-1] of Byte;
  Field: array[0..27] of Byte;
  P: PByte;
  Name: String;
  Offset, Size, PayloadSize: Int64;
  Flags, Version, Zip64Len: UInt16;
  Zip64, BigOffset, Descriptor: Boolean;
begin
  Name := Header.FileName;
  Size := Header.UncompressedSize;
  PayloadSize := Header.CompressedSize;
  Flags := Header.Flags or FLAG_UTF8;
  Descriptor := (Flags and FLAG_ENCRYPTED <> 0) and (Flags and FLAG_DESCRIPTOR <> 0);
  if not Descriptor then
    Flags := Flags and (not FLAG_DESCRIPTOR);
  Offset := FStream.Position;
  if (Length(Name) > ZIP_MAX_NAME) then
    SimbaException('Zip entry name is longer than %d bytes', [ZIP_MAX_NAME]);
  if (Length(Header.Extra) + 28 > MAX16) then
    SimbaException('Zip entry "%s" has too many extra fields', [Name]);

  // both sizes go in zip64 if either is too big (APPNOTE 4.5.3)
  Zip64 := (Size >= MAX32) or (PayloadSize >= MAX32);
  BigOffset := Offset >= MAX32;
  Version := ZIP_VERSION_DEFAULT;
  if Zip64 or BigOffset then
    Version := ZIP_VERSION_ZIP64;
  Version := Max(Version, Header.VersionNeeded);

  P := @Field[0];
  Put16(P, EXTRA_ZIP64);
  Put16(P, 16);
  if Zip64 then
  begin
    Put64(P, Size);
    Put64(P, PayloadSize);
  end;

  P := @Rec[0];
  Put32(P, SIG_LOCAL);
  Put16(P, Version);
  Put16(P, Flags);
  Put16(P, Header.Method);
  Put32(P, Header.LastModified);
  Put32(P, Header.CRC32);
  Put32(P, IfThen(Zip64, MAX32, PayloadSize));
  Put32(P, IfThen(Zip64, MAX32, Size));
  Put16(P, Length(Name));
  Put16(P, IfThen(Zip64, 20, 0));
  FStream.WriteBuffer(Rec[0], LOCAL_SIZE);
  FStream.WriteBuffer(PChar(Name)^, Length(Name));
  if Zip64 then
    FStream.WriteBuffer(Field[0], 20);
  FStream.WriteBuffer(Payload^, PayloadSize);
  if Descriptor then
  begin
    P := @Rec[0];
    Put32(P, SIG_DESCRIPTOR);
    Put32(P, Header.CRC32);
    if Zip64 then
    begin
      Put64(P, PayloadSize);
      Put64(P, Size);
    end else
    begin
      Put32(P, PayloadSize);
      Put32(P, Size);
    end;
    FStream.WriteBuffer(Rec[0], P - PByte(@Rec[0]));
  end;

  P := @Field[IfThen(Zip64, 20, 4)];
  Zip64Len := IfThen(Zip64, 16, 0);
  if BigOffset then
  begin
    Put64(P, Offset);
    Inc(Zip64Len, 8);
  end;
  P := @Field[2];
  Put16(P, Zip64Len);

  P := @Rec[0];
  Put32(P, SIG_CENTRAL);
  Put16(P, Header.VersionMadeBy);
  Put16(P, Version);
  Put16(P, Flags);
  Put16(P, Header.Method);
  Put32(P, Header.LastModified);
  Put32(P, Header.CRC32);
  Put32(P, IfThen(Zip64, MAX32, PayloadSize));
  Put32(P, IfThen(Zip64, MAX32, Size));
  Put16(P, Length(Name));
  Put16(P, IfThen(Zip64Len > 0, Zip64Len + 4, 0) + Length(Header.Extra));
  Put16(P, Length(Header.Comment));
  Put16(P, 0); // disk number start
  Put16(P, Header.InternalAttributes);
  Put32(P, Header.ExternalAttributes);
  Put32(P, IfThen(BigOffset, MAX32, Offset));
  FCentral.WriteBuffer(Rec[0], CENTRAL_SIZE);
  FCentral.WriteBuffer(PChar(Name)^, Length(Name));
  if (Zip64Len > 0) then
    FCentral.WriteBuffer(Field[0], Zip64Len + 4);
  FCentral.WriteBuffer(PChar(Header.Extra)^, Length(Header.Extra));
  FCentral.WriteBuffer(PChar(Header.Comment)^, Length(Header.Comment));

  Inc(FCount);
end;

procedure TZipWriter.Copy(Reader: TZipReader; Index: Int32);
begin
  WriteRaw(Reader.Headers[Index], Reader.ReadRaw(Index));
end;

procedure TZipWriter.Finish;
var
  Rec: array[0..END64_SIZE-1] of Byte;
  P: PByte;
  CentralOffset, End64Offset: Int64;
begin
  CentralOffset := FStream.Position;
  if (FCentral.Size > 0) then
    FStream.WriteBuffer(FCentral.Memory^, FCentral.Size);

  if (FCount >= MAX16) or (CentralOffset >= MAX32) or (FCentral.Size >= MAX32) then
  begin
    End64Offset := FStream.Position;

    P := @Rec[0];
    Put32(P, SIG_END64);
    Put64(P, END64_SIZE - 12);
    Put16(P, ZIP_VERSION_ZIP64);
    Put16(P, ZIP_VERSION_ZIP64);
    Put32(P, 0);
    Put32(P, 0);
    Put64(P, FCount);
    Put64(P, FCount);
    Put64(P, FCentral.Size);
    Put64(P, CentralOffset);
    FStream.WriteBuffer(Rec[0], END64_SIZE);

    P := @Rec[0];
    Put32(P, SIG_END64_LOC);
    Put32(P, 0);
    Put64(P, End64Offset);
    Put32(P, 1);
    FStream.WriteBuffer(Rec[0], END64_LOC_SIZE);
  end;

  P := @Rec[0];
  Put32(P, SIG_END);
  Put16(P, 0);
  Put16(P, 0);
  Put16(P, Min(FCount, MAX16));
  Put16(P, Min(FCount, MAX16));
  Put32(P, Min(FCentral.Size, MAX32));
  Put32(P, Min(CentralOffset, MAX32));
  Put16(P, 0); // comment length
  FStream.WriteBuffer(Rec[0], END_SIZE);
end;

procedure ZipCheckName(const Name: String);
var
  Path, Part: String;
begin
  if (Length(Name) > ZIP_MAX_NAME) then
    SimbaException('Zip entry name is longer than %d bytes', [ZIP_MAX_NAME]);

  Path := Name;
  if Path.EndsWith('/') then
    SetLength(Path, Length(Path) - 1);
  if (Path = '') or (Pos(':', Path) > 0) or (Pos('\', Path) > 0) or (Pos(#0, Path) > 0) then
    SimbaException('"%s" is not a zip entry name', [Name]);
  for Part in Path.Split('/', False) do
    if (Part = '') or (Part = '.') or (Part = '..') then
      SimbaException('"%s" is not a zip entry name', [Name]);
end;

end.
