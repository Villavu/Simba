{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Asks a git server for data like git clients do.
}
unit simba.git;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  simba.httpclient;

type
  EGitHTTPError = class(Exception)
  public
    Status: EHTTPStatus;

    constructor Create(AStatus: EHTTPStatus);
  end;

  TGitRef = record
    Name: String;    // without "refs/tags/" or "refs/heads/"
    SHA: String;     // an annotated tag's is its tag object's, not its commit's
  end;
  TGitRefArray = array of TGitRef;

  TGitRefs = record
    Tags: TGitRefArray;     // newest first by version (git lists by name, so "10" before "9")
    Branches: TGitRefArray; // as git lists them
    Capabilities: String;   // the server's, space separated
  end;

  TGitFile = record
    Path: String; // "/" between directories
    Data: String;
  end;
  TGitFileArray = array of TGitFile;

// Client makes the requests, so its events apply.
function GitGetRefs(Client: TSimbaHTTPClient; URL: String): TGitRefs;
// The files of the tag named Ref as it is now, else the branch, without submodules or symlinks
function GitGetFiles(Client: TSimbaHTTPClient; URL, Ref: String): TGitFileArray;

implementation

uses
  simba.vartype_string,
  simba.hash,
  simba.compress_deflate;

type
  {$SCOPEDENUMS ON}
  // the types in a pack (gitformat-pack(5)), in order so each is its number there
  EPackObject = (NONE, COMMIT, TREE, BLOB, TAG, RESERVED, OFS_DELTA, REF_DELTA);
  {$SCOPEDENUMS OFF}

  TPackObject = record
    Offset: Int64;     // in the pack, for an ofs-delta's base
    Typ: EPackObject;  // COMMIT to TAG; a delta is stored as what it makes
    SHA: String;
    Data: String;
  end;
  TPackObjectArray = array of TPackObject;

const
  OBJECT_NAMES: array[EPackObject] of String = ('', 'commit', 'tree', 'blob', 'tag', '', 'ofs-delta', 'ref-delta');

constructor EGitHTTPError.Create(AStatus: EHTTPStatus);
begin
  inherited Create('Server replied ' + IntToStr(Ord(AStatus)));

  Status := AStatus;
end;

function PktLine(Str: String): String;
begin
  Result := LowerCase(IntToHex(Length(Str) + 4, 4)) + Str;
end;

// A pkt-line at P: 4 hex length digits (counting themselves), then the line. Under 4 is a
// special line with nothing after it, such as "0000", a flush. False at the end, or if broken.
function ReadPktLine(const Data: String; var P: Integer; out Len: Integer; out Line: String): Boolean;
begin
  Line := '';
  Len := -1;
  if (P + 3 > Length(Data)) then
    Exit(False);

  Len := StrToIntDef('$' + Copy(Data, P, 4), -1);
  if (Len < 0) or ((Len >= 4) and (P + Len - 1 > Length(Data))) then
    Exit(False);

  if (Len < 4) then
    Inc(P, 4)
  else
  begin
    Line := Copy(Data, P + 4, Len - 4);
    Inc(P, Len);
  end;
  Result := True;
end;

function FindObject(const Objects: TPackObjectArray; SHA: String): Integer;
var
  I: Integer;
begin
  for I := 0 to High(Objects) do
    if (Objects[I].SHA = SHA) then
      Exit(I);
  Result := -1;
end;

// ParsePack adds them in the order of their offsets
function FindObjectAt(const Objects: TPackObjectArray; Offset: Int64): Integer;
var
  Lo, Hi: Integer;
begin
  Lo := 0;
  Hi := High(Objects);
  while (Lo <= Hi) do
  begin
    Result := (Lo + Hi) div 2;
    if (Objects[Result].Offset = Offset) then
      Exit
    else if (Objects[Result].Offset < Offset) then
      Lo := Result + 1
    else
      Hi := Result - 1;
  end;
  Result := -1;
end;

function ApplyDelta(const Base, Delta: String): String;
var
  P, R: Integer;

  function NextByte: Byte;
  begin
    if (P > Length(Delta)) then
      raise Exception.Create('Broken delta');
    Result := Byte(Delta[P]);
    Inc(P);
  end;

  // 7 bits a byte, least significant first
  function NextSize: Int64;
  var
    B: Byte;
    Shift: Integer;
  begin
    Result := 0;
    Shift := 0;
    repeat
      B := NextByte();
      Result := Result or (Int64(B and $7F) shl Shift);
      Inc(Shift, 7);
    until (B and $80 = 0) or (Shift > 56);
  end;

var
  Op: Byte;
  Bit: Integer;
  Offset, Size: Int64;
begin
  P := 1;
  if (NextSize() <> Length(Base)) then
    raise Exception.Create('Delta is for another base');
  // at most a 64 KB copy for each byte, so a broken size is not allocated
  Size := NextSize();
  if (Size > Int64(Length(Delta)) * $10000) then
    raise Exception.Create('Broken delta');
  SetLength(Result, Size);

  R := 1;
  while (P <= Length(Delta)) do
  begin
    Op := NextByte();
    if (Op and $80 <> 0) then
    begin
      // copy: bits 0-3 say which offset bytes follow, bits 4-6 which size bytes
      Offset := 0;
      for Bit := 0 to 3 do
        if (Op and (1 shl Bit) <> 0) then
          Offset := Offset or (Int64(NextByte()) shl (8 * Bit));
      Size := 0;
      for Bit := 0 to 2 do
        if (Op and (16 shl Bit) <> 0) then
          Size := Size or (Int64(NextByte()) shl (8 * Bit));
      if (Size = 0) then
        Size := $10000;

      if (Offset + Size > Length(Base)) or (R + Size - 1 > Length(Result)) then
        raise Exception.Create('Broken delta');
      Move(Base[Offset + 1], Result[R], Size);
      Inc(R, Size);
    end
    else if (Op > 0) then
    begin
      // insert the next Op bytes
      if (P + Op - 1 > Length(Delta)) or (R + Op - 1 > Length(Result)) then
        raise Exception.Create('Broken delta');
      Move(Delta[P], Result[R], Op);
      Inc(P, Op);
      Inc(R, Op);
    end
    else
      raise Exception.Create('Broken delta');
  end;

  if (R <> Length(Result) + 1) then
    raise Exception.Create('Broken delta');
end;

function ParsePack(const Pack: String): TPackObjectArray;
var
  P: Integer;

  function NextByte: Byte;
  begin
    if (P > Length(Pack)) then
      raise Exception.Create('Pack is cut short');
    Result := Byte(Pack[P]);
    Inc(P);
  end;

var
  Count, I, J, Shift, Base: Integer;
  Typ: EPackObject;
  B: Byte;
  Version: UInt32;
  Size, BaseOffset, OutSize: Int64;
  Buf: PByte;
  Used: PtrUInt;
  Obj: TPackObject;
  BaseSHA, Checksum: String;
begin
  Result := [];
  if (Length(Pack) < 12) or not Pack.StartsWith('PACK') then
    raise Exception.Create('Not a pack');
  Version := BEtoN(PUInt32(@Pack[5])^);
  if (Version <> 2) and (Version <> 3) then
    raise Exception.Create('Unknown pack version');
  Count := BEtoN(PUInt32(@Pack[9])^);

  Buf := nil;
  try
    P := 13;
    for I := 1 to Count do
    begin
      Obj := Default(TPackObject);
      Obj.Offset := P - 1;

      // 3 bits of type, then the size, 4 bits then 7 a byte
      B := NextByte();
      Typ := EPackObject((B shr 4) and 7);
      if (Typ in [EPackObject.NONE, EPackObject.RESERVED]) then
        raise Exception.Create('Unknown pack object type');
      Size := B and 15;
      Shift := 4;
      while (B and $80 <> 0) and (Shift <= 56) do
      begin
        B := NextByte();
        Size := Size or (Int64(B and $7F) shl Shift);
        Inc(Shift, 7);
      end;

      Base := -1;
      case Typ of
        EPackObject.OFS_DELTA:
          begin
            // how far back the base starts: 7 bits a byte, most significant first, plus one per byte after the first
            B := NextByte();
            BaseOffset := B and $7F;
            while (B and $80 <> 0) do
            begin
              B := NextByte();
              BaseOffset := ((BaseOffset + 1) shl 7) or (B and $7F);
            end;
            Base := FindObjectAt(Result, Obj.Offset - BaseOffset);
          end;
        EPackObject.REF_DELTA:
          begin
            BaseSHA := '';
            for J := 1 to 20 do
              BaseSHA += LowerCase(IntToHex(NextByte(), 2));
            Base := FindObject(Result, BaseSHA);
          end;
      end;

      // zlib: a 2 byte header, deflate, then a 4 byte checksum
      if (P + 6 > Length(Pack)) then
        raise Exception.Create('Pack is cut short');
      Inflate(PByte(@Pack[P + 2]), Length(Pack) - P - 1, Buf, 0, OutSize, Used);
      if (OutSize <> Size) then
        raise Exception.Create('Pack object is the wrong size');
      Inc(P, 2 + Used + 4);
      SetString(Obj.Data, PChar(Buf), OutSize);

      if (Typ in [EPackObject.OFS_DELTA, EPackObject.REF_DELTA]) then
      begin
        // its base is in another pack
        if (Base = -1) then
          Continue;
        Obj.Data := ApplyDelta(Result[Base].Data, Obj.Data);
        Typ := Result[Base].Typ;
      end;

      Obj.Typ := Typ;
      Obj.SHA := DigestString(EDigest.SHA1, OBJECT_NAMES[Typ] + ' ' + IntToStr(Length(Obj.Data)) + #0 + Obj.Data);
      Result += [Obj];
    end;
  finally
    FreeMem(Buf);
  end;

  // then the SHA-1 of all before it
  if (P + 19 <> Length(Pack)) then
    raise Exception.Create('Pack is the wrong size');
  Checksum := '';
  for J := P to Length(Pack) do
    Checksum += LowerCase(IntToHex(Byte(Pack[J]), 2));
  if (Checksum <> DigestData(EDigest.SHA1, PByte(@Pack[1]), P - 1)) then
    raise Exception.Create('Pack checksum is wrong');
end;

function ReplyPack(const Reply: String; SideBand: Boolean): String;
var
  P, Start, Len, Size: Integer;
  Line: String;
begin
  Result := '';

  P := 1;
  repeat
    if not ReadPktLine(Reply, P, Len, Line) then
      raise Exception.Create('No pack in the reply');
    if Line.StartsWith('ERR ') then
      raise Exception.Create(Line.After('ERR ').Trim());
  until Line.StartsWith('NAK') or Line.StartsWith('ACK');

  if not SideBand then
    Exit(Copy(Reply, P, Length(Reply)));

  // Band 1 is the pack, 2 progress, 3 an error; a flush ends it. Measured first: plain side-band
  // is 1000 bytes a line, so adding each would copy the pack over and over.
  Start := P;
  Size := 0;
  while ReadPktLine(Reply, P, Len, Line) and (Len >= 4) do
    if (Line <> '') then
      case Line[1] of
        #1: Size += Length(Line) - 1;
        #3: raise Exception.Create(Copy(Line, 2, Length(Line)).Trim());
      end;

  SetLength(Result, Size);
  Size := 0;
  P := Start;
  while ReadPktLine(Reply, P, Len, Line) and (Len >= 4) do
    if (Line <> '') and (Line[1] = #1) and (Length(Line) > 1) then
    begin
      Move(Line[2], Result[Size + 1], Length(Line) - 1);
      Size += Length(Line) - 1;
    end;
end;

function ObjectHeader(const Data, Name: String): String;
var
  Line, Headers: String;
begin
  // up to the blank line, else all of it (no message)
  Headers := Data;
  if (Pos(#10#10, Data) > 0) then
    Headers := Copy(Data, 1, Pos(#10#10, Data));
  for Line in Headers.Split(#10) do
    if Line.StartsWith(Name + ' ') then
      Exit(Copy(Line, Length(Name) + 2, Length(Line)));
  Result := '';
end;

// > 0 if A is newer: "v1.10" > "1.9", "1.0-beta" < "1.0"
function CompareVersions(A, B: String): Integer;

  function Number(S: String; var I: Integer): String;
  begin
    Result := '';
    while (I <= Length(S)) and (S[I] in ['0'..'9']) do
    begin
      if (Result <> '') or (S[I] <> '0') then
        Result += S[I];
      Inc(I);
    end;
  end;

var
  I, J: Integer;
  NumA, NumB: String;
begin
  if (A <> '') and (A[1] in ['v', 'V']) then
    Delete(A, 1, 1);
  if (B <> '') and (B[1] in ['v', 'V']) then
    Delete(B, 1, 1);

  I := 1;
  J := 1;
  while (I <= Length(A)) and (J <= Length(B)) do
  begin
    if (A[I] in ['0'..'9']) and (B[J] in ['0'..'9']) then
    begin
      NumA := Number(A, I);
      NumB := Number(B, J);
      if (Length(NumA) <> Length(NumB)) then
        Exit(Length(NumA) - Length(NumB));
      Result := CompareStr(NumA, NumB);
      if (Result <> 0) then
        Exit;
    end else
    begin
      Result := Ord(LowerCase(A[I])) - Ord(LowerCase(B[J]));
      if (Result <> 0) then
        Exit;
      Inc(I);
      Inc(J);
    end;
  end;

  // equal so far: a trailing "-" is an older prerelease
  if (I <= Length(A)) then
  begin
    if (A[I] = '-') then
      Result := -1
    else
      Result := 1;
  end
  else if (J <= Length(B)) then
  begin
    if (B[J] = '-') then
      Result := 1
    else
      Result := -1;
  end
  else
    Result := 0;
end;

function GitGetRefs(Client: TSimbaHTTPClient; URL: String): TGitRefs;

  procedure SortTags;
  var
    Tmp: TGitRef;
    I, J: Integer;
  begin
    for I := 1 to High(Result.Tags) do
    begin
      Tmp := Result.Tags[I];
      J := I - 1;
      while (J >= 0) and (CompareVersions(Result.Tags[J].Name, Tmp.Name) < 0) do
      begin
        Result.Tags[J + 1] := Result.Tags[J];
        Dec(J);
      end;
      Result.Tags[J + 1] := Tmp;
    end;
  end;

var
  Data, Line, Name: String;
  P, Len: Integer;
  Ref: TGitRef;
begin
  Result := Default(TGitRefs);

  Data := Client.Get(URL + '/info/refs?service=git-upload-pack');
  if (Client.ResponseStatus <> EHTTPStatus.OK) then
    raise EGitHTTPError.Create(Client.ResponseStatus);

  // the newline is optional on every line (Bitbucket leaves it off)
  P := 1;
  if not ReadPktLine(Data, P, Len, Line) or (Line.TrimRight() <> '# service=git-upload-pack') then
    raise Exception.Create('Not a git repository');

  while (P <= Length(Data)) do
  begin
    if not ReadPktLine(Data, P, Len, Line) then
      raise Exception.Create('Not a git repository');
    if (Len < 4) then
      Continue;

    if Line.EndsWith(#10) then
      SetLength(Line, Length(Line) - 1);
    if (#0 in Line) then
    begin
      Result.Capabilities := Line.After(#0);
      Line := Line.Before(#0);
    end;

    Ref := Default(TGitRef);
    Ref.SHA := Line.Before(' ');
    Name := Line.After(' ');
    if Name.EndsWith('^{}') then
      Continue;

    if Name.StartsWith('refs/tags/') then
    begin
      Ref.Name := Name.After('refs/tags/');
      Result.Tags += [Ref];
    end
    else if Name.StartsWith('refs/heads/') then
    begin
      Ref.Name := Name.After('refs/heads/');
      Result.Branches += [Ref];
    end;
  end;

  SortTags();
end;

// The object SHA names and all it holds, without history if the server can leave it out, asking for
// what the server has of the rest of the capabilities this can use.
function UploadPack(Client: TSimbaHTTPClient; URL, SHA, Capabilities: String): TPackObjectArray;
var
  Caps, Asked: TStringArray;
  Request, Reply: String;
  Shallow, SideBand: Boolean;
begin
  Caps := Capabilities.Split(' ');
  Asked := [];
  Shallow := ('shallow' in Caps);
  if Shallow then
    Asked += ['shallow'];
  SideBand := True;
  if ('side-band-64k' in Caps) then
    Asked += ['side-band-64k']
  else if ('side-band' in Caps) then
    Asked += ['side-band']
  else
    SideBand := False;
  if ('ofs-delta' in Caps) then
    Asked += ['ofs-delta'];
  if ('no-progress' in Caps) then
    Asked += ['no-progress'];

  Request := 'want ' + SHA;
  if (Length(Asked) > 0) then
    Request += ' ' + ' '.Join(Asked);
  Request := PktLine(Request + #10);
  if Shallow then
    Request += PktLine('deepen 1'#10);
  Request += '0000' + PktLine('done'#10);

  Client.RequestHeader['Content-Type'] := 'application/x-git-upload-pack-request';
  Client.RequestHeader['Accept'] := 'application/x-git-upload-pack-result';
  Reply := Client.Post(URL + '/git-upload-pack', Request);
  if (Client.ResponseStatus <> EHTTPStatus.OK) then
    raise EGitHTTPError.Create(Client.ResponseStatus);

  Result := ParsePack(ReplyPack(Reply, SideBand));
end;

function GitGetFiles(Client: TSimbaHTTPClient; URL, Ref: String): TGitFileArray;
var
  Objects: TPackObjectArray;
  Index: TStringList; // SHA -> its index in Objects
  Files: TGitFileArray;

  function Find(SHA: String; Typ: EPackObject): Integer;
  begin
    if not Index.Find(SHA, Result) then
      raise Exception.CreateFmt('The server left out %s %s', [OBJECT_NAMES[Typ], SHA]);
    Result := PtrInt(Index.Objects[Result]);
    if (Objects[Result].Typ <> Typ) then
      raise Exception.CreateFmt('%s is not a %s', [SHA, OBJECT_NAMES[Typ]]);
  end;

  // each entry: "{mode} {name}", a nul, then its SHA's 20 bytes
  procedure AddTree(SHA, Prefix: String);
  var
    Data, Mode, Name, EntrySHA: String;
    P, Nul, I: Integer;
    F: TGitFile;
  begin
    Data := Objects[Find(SHA, EPackObject.TREE)].Data;
    P := 1;
    while (P <= Length(Data)) do
    begin
      Nul := Pos(#0, Data, P);
      if (Nul = 0) or (Nul + 20 > Length(Data)) then
        raise Exception.Create('Broken tree ' + SHA);
      Mode := Copy(Data, P, Nul - P).Before(' ');
      Name := Copy(Data, P, Nul - P).After(' ');
      EntrySHA := '';
      for I := Nul + 1 to Nul + 20 do
        EntrySHA += LowerCase(IntToHex(Byte(Data[I]), 2));
      P := Nul + 21;

      // 40000 a directory, 100... a file (100664 from old git too), 120000 a symlink, 160000 a submodule
      if (Mode = '40000') then
        AddTree(EntrySHA, Prefix + Name + '/')
      else if Mode.StartsWith('100') then
      begin
        F.Path := Prefix + Name;
        F.Data := Objects[Find(EntrySHA, EPackObject.BLOB)].Data;
        Files += [F];
      end;
    end;
  end;

var
  Refs: TGitRefs;
  Arr: TGitRefArray;
  SHA: String;
  I: Integer;
begin
  Files := [];

  Refs := GitGetRefs(Client, URL);
  // the first with the name, so a tag before a branch
  Arr := Refs.Tags + Refs.Branches;
  SHA := '';
  for I := High(Arr) downto 0 do
    if (Arr[I].Name = Ref) then
      SHA := Arr[I].SHA;
  if (SHA = '') then
    raise Exception.CreateFmt('"%s" is not on the server', [Ref]);

  Objects := UploadPack(Client, URL, SHA, Refs.Capabilities);

  Index := TStringList.Create();
  try
    Index.CaseSensitive := True; // SHAs are lowercase: an exact compare is faster
    Index.Capacity := Length(Objects);
    for I := 0 to High(Objects) do
      Index.AddObject(Objects[I].SHA, TObject(PtrInt(I)));
    Index.Sorted := True;

    // an annotated tag's object is its tag, which names its commit, or another tag
    while Index.Find(SHA, I) and (Objects[PtrInt(Index.Objects[I])].Typ = EPackObject.TAG) do
      SHA := ObjectHeader(Objects[PtrInt(Index.Objects[I])].Data, 'object');

    AddTree(ObjectHeader(Objects[Find(SHA, EPackObject.COMMIT)].Data, 'tree'), '');
    Result := Files;
  finally
    Index.Free();
  end;
end;

end.
