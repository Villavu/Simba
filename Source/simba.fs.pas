{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.fs;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  simba.hash;

const
  PATH_SEP = DirectorySeparator;
  LINE_SEP = LineEnding;

type
  TSimbaFile = class
  private
    // Count -1 reads to the end. Empty if the file can't be read or Offset is past the end.
    class function DoFileRead(const FileName: String; Offset, Count: Int64): TByteArray;
    class function DoFileWrite(const FileName: String; const Bytes: TByteArray; Append: Boolean): Boolean;
  public
    // Read/Write String
    class function FileRead(FileName: String): String;
    class function FileReadEx(FileName: String; Start, Stop: Integer): String;
    class function FileReadLines(FileName: String): TStringArray;
    class function FileWrite(FileName: String; Text: String): Boolean;
    class function FileAppend(FileName: String; Text: String): Boolean;

    // Read/Write Byte
    class function FileReadBytes(FileName: String): TByteArray;
    class function FileReadBytesEx(FileName: String; Start, Stop: Integer): TByteArray;
    class function FileWriteBytes(FileName: String; Bytes: TByteArray): Boolean;
    class function FileAppendBytes(FileName: String; Bytes: TByteArray): Boolean;

    class function FileCopy(SourceFileName, DestFileName: String; OverwriteIfExists: Boolean = True): Boolean;
    class function FileRename(SourceFileName, DestFileName: String): Boolean;
    class function FileDelete(FileName: String): Boolean;
    class function FileCreate(FileName: String): Boolean;
    class function FileExists(FileName: String): Boolean;
    class function FileCreationTime(FileName: String): TDateTime;
    class function FileLastWriteTime(FileName: String): TDateTime;
    class function FileSize(FileName: String): Int64;
    class function FileSizeInMegaBytes(FileName: String): Single;
    class function FileHash(FileName: String; Algo: EDigest = EDigest.SHA1): String;
    class function FileIsText(FileName: String): Boolean;
  end;

  TSimbaPath = class
  public
    class function PathExists(Path: String): Boolean;
    class function PathNormalize(Path: String): String;
    class function PathIsFile(Path: String): Boolean;
    class function PathIsDirectory(Path: String): Boolean;
    class function PathExtractName(Path: String): String;
    class function PathExtractNameWithoutExt(Path: String): String;
    class function PathExtractExt(Path: String): String;
    class function PathExtractDir(Path: String): String;
    class function PathJoin(Paths: TStringArray): String;
    class function PathSetSeperators(Path: String): String;
    class function PathExcludeTrailingSep(Path: String): String;
    class function PathIncludeTrailingSep(Path: String): String;
    class function PathExcludeLeadingSep(Path: String): String;
    class function PathIncludeLeadingSep(Path: String): String;
    class function PathExtractRelative(BasePath, DestPath: String): String; overload;
    class function PathExtractRelative(DestPath: String): String; overload;
    class function PathChangeExt(Path, NewExt: String): String;
    class function PathIsInDir(Path, Directory: String): Boolean;
    class function PathHasExt(Path: String; Extensions: array of String): Boolean;
  end;

  TSimbaDir = class
  public
    class function DirList(Path: String; Recursive: Boolean = False): TStringArray;
    class function DirListFiles(Path: String; Recursive: Boolean = False): TStringArray;
    class function DirListDirectories(Path: String; Recursive: Boolean = False): TStringArray;
    class function DirSearch(Path: String; Mask: String; Recursive: Boolean = False): TStringArray;
    class function DirDelete(Path: String; OnlyChildren: Boolean): Boolean;
    class function DirCreate(Path: String): Boolean;
    class function DirExists(Path: String): Boolean;
    class function DirParent(Path: String): String;
    class function DirIsEmpty(Path: String): Boolean;
    class function DirSize(Path: String): Int64;
    class function DirSizeInMegaBytes(Path: String): Single;
    class function DirCopy(SourceDir, DestDir: String): Boolean;
  end;

  function INIFileWrite(FileName: String; Section, Key, Value: String): Boolean;
  function INIFileRead(FileName: String; Section, Key, DefaultValue: String): String;
  function INIFileDelete(FileName: String; Section, Key: String): Boolean;
  function INIFileKeys(FileName: String; Section: String): TStringArray;
  function INIFileSections(FileName: String): TStringArray;

implementation

uses
  {$IFDEF WINDOWS}
  Windows,
  {$ENDIF}
  {$IFDEF UNIX}
  BaseUnix, Unix,
  {$ENDIF}
  Math, FileUtil, LazFileUtils, IniFiles,
  simba.containers,
  simba.vartype_string,
  simba.vartype_ordarray;

procedure ListDir(Path: String; Recursive, Files, Dirs: Boolean; var Buffer: TSimbaStringBuffer);
var
  SearchRec: TSearchRec;
  IsDir: Boolean;
begin
  Path := CleanAndExpandDirectory(Path);

  if (FindFirst(Path + AllFilesMask, faDirectory, SearchRec) = 0) then
  try
    repeat
      if (SearchRec.Name = '') or (SearchRec.Name = '.') or (SearchRec.Name = '..') then
        Continue;

      IsDir := (SearchRec.Attr and faDirectory) <> 0;
      if IsDir and Recursive and ((SearchRec.Attr and faSymLink) = 0) then
        ListDir(Path + SearchRec.Name, Recursive, Files, Dirs, Buffer);
      if (IsDir and Dirs) or ((not IsDir) and Files) then
        Buffer.Add(Path + SearchRec.Name);
    until (FindNext(SearchRec) <> 0);
  finally
    SysUtils.FindClose(SearchRec);
  end;
end;

{$IFDEF WINDOWS}
// in the time zone rules of that date, as Unix does
function FileTimeToLocalDateTime(const Time: TFileTime): TDateTime;
var
  UTC, Local: TSystemTime;
begin
  Result := 0;
  if FileTimeToSystemTime(Time, UTC) and SystemTimeToTzSpecificLocalTime(nil, UTC, Local) then
    Result := SystemTimeToDateTime(Local);
end;
{$ENDIF}

class function TSimbaDir.DirList(Path: String; Recursive: Boolean): TStringArray;
var
  Buffer: TSimbaStringBuffer;
begin
  ListDir(Path, Recursive, True, True, Buffer);

  Result := Buffer.ToArray(False);
end;

class function TSimbaDir.DirListFiles(Path: String; Recursive: Boolean): TStringArray;
var
  Buffer: TSimbaStringBuffer;
begin
  ListDir(Path, Recursive, True, False, Buffer);

  Result := Buffer.ToArray(False);
end;

class function TSimbaDir.DirListDirectories(Path: String; Recursive: Boolean): TStringArray;
var
  Buffer: TSimbaStringBuffer;
begin
  ListDir(Path, Recursive, False, True, Buffer);

  Result := Buffer.ToArray(False);
end;

class function TSimbaDir.DirSearch(Path: String; Mask: String; Recursive: Boolean): TStringArray;
begin
  with FindAllFiles(Path, Mask, Recursive) do
  try
    Result := ToStringArray();
  finally
    Free();
  end;
end;

class function TSimbaDir.DirDelete(Path: String; OnlyChildren: Boolean): Boolean;
begin
  Result := DeleteDirectory(Path, OnlyChildren);
end;

class function TSimbaDir.DirCreate(Path: String): Boolean;
begin
  Result := DirectoryExists(Path) or ForceDirectory(Path);
end;

class function TSimbaDir.DirExists(Path: String): Boolean;
begin
  Result := DirectoryExists(Path);
end;

class function TSimbaDir.DirParent(Path: String): String;
begin
  Result := ExpandFileName(IncludeTrailingPathDelimiter(Path) + '..');
end;

class function TSimbaDir.DirIsEmpty(Path: String): Boolean;
var
  SearchRec: TSearchRec;
begin
  Path := CleanAndExpandDirectory(Path);

  if (FindFirst(Path + AllFilesMask, faAnyFile and faDirectory, SearchRec) = 0) then
  try
    repeat
      if (SearchRec.Name <> '') and (SearchRec.Name <> '.') and (SearchRec.Name <> '..') then
        Exit(False);
    until (FindNext(SearchRec) <> 0);
  finally
    SysUtils.FindClose(SearchRec);
  end;

  Result := True;
end;

class function TSimbaDir.DirSize(Path: String): Int64;
var
  FileName: String;
  Size: Int64;
begin
  Result := 0;
  for FileName in DirListFiles(Path, True) do
  begin
    Size := TSimbaFile.FileSize(FileName);
    if (Size > 0) then
      Result := Result + Size;
  end;
end;

class function TSimbaDir.DirSizeInMegaBytes(Path: String): Single;
begin
  Result := DirSize(Path) / (1024 * 1024);
end;

class function TSimbaDir.DirCopy(SourceDir, DestDir: String): Boolean;
begin
  Result := CopyDirTree(SourceDir, DestDir);
end;

class function TSimbaPath.PathExists(Path: String): Boolean;
begin
  Result := FileExists(Path) or DirectoryExists(Path);
end;

class function TSimbaPath.PathNormalize(Path: String): String;
begin
  Result := CleanAndExpandFilename(Path);
end;

class function TSimbaPath.PathIsFile(Path: String): Boolean;
begin
  Result := FileExists(Path) and (not DirectoryExists(Path));
end;

class function TSimbaPath.PathIsDirectory(Path: String): Boolean;
begin
  Result := DirectoryExists(Path);
end;

class function TSimbaPath.PathExtractName(Path: String): String;
begin
  Result := ExtractFileName(Path);
end;

class function TSimbaPath.PathExtractNameWithoutExt(Path: String): String;
begin
  Result := ExtractFileNameOnly(Path);
end;

class function TSimbaPath.PathExtractExt(Path: String): String;
begin
  Result := ExtractFileExt(Path);
end;

class function TSimbaPath.PathExtractDir(Path: String): String;
begin
  Result := ExtractFileDir(ExcludeTrailingPathDelimiter(Path));
end;

class function TSimbaPath.PathJoin(Paths: TStringArray): String;
begin
  Result := ConcatPaths(Paths);
end;

class function TSimbaPath.PathSetSeperators(Path: String): String;
begin
  Result := GetForcedPathDelims(Path);
end;

class function TSimbaPath.PathExcludeTrailingSep(Path: String): String;
begin
  Result := ExcludeTrailingPathDelimiter(Path);
end;

class function TSimbaPath.PathIncludeTrailingSep(Path: String): String;
begin
  Result := IncludeTrailingPathDelimiter(Path);
end;

class function TSimbaPath.PathExcludeLeadingSep(Path: String): String;
begin
  Result := ExcludeLeadingPathDelimiter(Path);
end;

class function TSimbaPath.PathIncludeLeadingSep(Path: String): String;
begin
  Result := IncludeLeadingPathDelimiter(Path);
end;

class function TSimbaPath.PathExtractRelative(BasePath, DestPath: String): String;
begin
  Result := ExtractRelativePath(BasePath, DestPath);
end;

class function TSimbaPath.PathExtractRelative(DestPath: String): String;
begin
  Result := ExtractRelativePath(ProgramDirectory(), DestPath);
end;

class function TSimbaPath.PathChangeExt(Path, NewExt: String): String;
begin
  Result := ChangeFileExt(Path, NewExt);
end;

class function TSimbaPath.PathIsInDir(Path, Directory: String): Boolean;
begin
  Result := PathIsInPath(Path, Directory);
end;

class function TSimbaPath.PathHasExt(Path: String; Extensions: array of String): Boolean;
var
  Ext: String;
  I: Integer;
begin
  Ext := PathExtractExt(Path);
  for I := 0 to High(Extensions) do
    if SameText(Ext, Extensions[I]) then
      Exit(True);

  Result := False;
end;

class function TSimbaFile.DoFileRead(const FileName: String; Offset, Count: Int64): TByteArray;
var
  Stream: TFileStream;
  Done, Chunk: Int64;
begin
  Result := [];
  if (Offset < 0) then
    Exit;

  try
    Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
    try
      if (Count < 0) or (Count > Stream.Size - Offset) then
        Count := Stream.Size - Offset;
      if (Count <= 0) then
        Exit;

      SetLength(Result, Count);
      Stream.Position := Offset;
      Done := 0;
      while (Done < Count) do
      begin
        Chunk := Min(Count - Done, $FFFFFF);
        Stream.ReadBuffer(Result[Done], Chunk);
        Inc(Done, Chunk);
      end;
    finally
      Stream.Free();
    end;
  except
    Result := [];
  end;
end;

class function TSimbaFile.DoFileWrite(const FileName: String; const Bytes: TByteArray; Append: Boolean): Boolean;
var
  Stream: TFileStream;
  Done, Chunk: Int64;
begin
  try
    if FileExists(FileName) then
      Stream := TFileStream.Create(FileName, fmOpenReadWrite or fmShareDenyNone)
    else
      Stream := TFileStream.Create(FileName, fmCreate);
    try
      if Append then
        Stream.Seek(0, soEnd)
      else
        Stream.Size := 0;

      Done := 0;
      while (Done < Length(Bytes)) do
      begin
        Chunk := Min(Length(Bytes) - Done, $FFFFFF);
        Stream.WriteBuffer(Bytes[Done], Chunk);
        Inc(Done, Chunk);
      end;
    finally
      Stream.Free();
    end;
    Result := True;
  except
    Result := False;
  end;
end;

class function TSimbaFile.FileRead(FileName: String): String;
begin
  Result := DoFileRead(FileName, 0, -1).ToString();
end;

class function TSimbaFile.FileReadEx(FileName: String; Start, Stop: Integer): String;
begin
  Result := FileReadBytesEx(FileName, Start, Stop).ToString();
end;

class function TSimbaFile.FileReadLines(FileName: String): TStringArray;
begin
  Result := FileRead(FileName).SplitLines();
end;

class function TSimbaFile.FileWrite(FileName: String; Text: String): Boolean;
begin
  Result := DoFileWrite(FileName, Text.ToBytes(), False);
end;

class function TSimbaFile.FileAppend(FileName: String; Text: String): Boolean;
begin
  Result := DoFileWrite(FileName, Text.ToBytes(), True);
end;

class function TSimbaFile.FileReadBytes(FileName: String): TByteArray;
begin
  Result := DoFileRead(FileName, 0, -1);
end;

class function TSimbaFile.FileReadBytesEx(FileName: String; Start, Stop: Integer): TByteArray;
begin
  if (Stop < Start) then
    Result := []
  else
    Result := DoFileRead(FileName, Start, Int64(Stop) - Start + 1);
end;

class function TSimbaFile.FileWriteBytes(FileName: String; Bytes: TByteArray): Boolean;
begin
  Result := DoFileWrite(FileName, Bytes, False);
end;

class function TSimbaFile.FileAppendBytes(FileName: String; Bytes: TByteArray): Boolean;
begin
  Result := DoFileWrite(FileName, Bytes, True);
end;

class function TSimbaFile.FileCopy(SourceFileName, DestFileName: String; OverwriteIfExists: Boolean): Boolean;
var
  Flags: TCopyFileFlags;
begin
  Flags := [cffCreateDestDirectory];
  if OverwriteIfExists then
    Include(Flags, cffOverwriteFile);

  Result := FileUtil.CopyFile(ExpandFileName(SourceFileName), ExpandFileName(DestFileName), Flags);
end;

class function TSimbaFile.FileRename(SourceFileName, DestFileName: String): Boolean;
begin
  Result := RenameFile(SourceFileName, DestFileName);
end;

class function TSimbaFile.FileDelete(FileName: String): Boolean;
begin
  Result := SysUtils.DeleteFile(FileName);
end;

class function TSimbaFile.FileCreate(FileName: String): Boolean;
begin
  if SysUtils.FileExists(FileName) then
    Exit(True);

  try
    FileClose(SysUtils.FileCreate(FileName));
  except
  end;

  Result := SysUtils.FileExists(FileName);
end;

class function TSimbaFile.FileExists(FileName: String): Boolean;
begin
  Result := SysUtils.FileExists(FileName);
end;

class function TSimbaFile.FileCreationTime(FileName: String): TDateTime;
{$IFDEF UNIX}
var
  Info: stat;
begin
  Result := 0;

  if (fpstat(FileName, Info) = 0) then
    Result := FileDateToDateTime(Info.st_ctime);
end;
{$ENDIF}
{$IFDEF WINDOWS}
var
  Data: TWin32FileAttributeData;
begin
  Result := 0;
  if GetFileAttributesExW(PWideChar(UTF8Decode(FileName)), GetFileExInfoStandard, @Data) then
    Result := FileTimeToLocalDateTime(Data.ftCreationTime);
end;
{$ENDIF}

class function TSimbaFile.FileLastWriteTime(FileName: String): TDateTime;
{$IFDEF UNIX}
var
  Info: stat;
begin
  Result := 0;

  if (fpstat(FileName, Info) = 0) then
    Result := FileDateToDateTime(Info.st_mtime);
end;
{$ENDIF}
{$IFDEF WINDOWS}
var
  Data: TWin32FileAttributeData;
begin
  Result := 0;
  if GetFileAttributesExW(PWideChar(UTF8Decode(FileName)), GetFileExInfoStandard, @Data) then
    Result := FileTimeToLocalDateTime(Data.ftLastWriteTime);
end;
{$ENDIF}

class function TSimbaFile.FileSize(FileName: String): Int64;
begin
  Result := FileUtil.FileSize(FileName);
end;

class function TSimbaFile.FileSizeInMegaBytes(FileName: String): Single;
begin
  Result := FileUtil.FileSize(FileName) / (1024 * 1024);
end;

class function TSimbaFile.FileHash(FileName: String; Algo: EDigest): String;
begin
  Result := DigestFile(Algo, FileName);
end;

class function TSimbaFile.FileIsText(FileName: String): Boolean;
begin
  Result := LazFileUtils.FileIsText(FileName);
end;

function INIFileWrite(FileName: String; Section, Key, Value: String): Boolean;
var
  INI: TIniFile;
begin
  try
    INI := TIniFile.Create(FileName);
    try
      INI.WriteString(Section, Key, Value);
    finally
      INI.Free();
    end;
    Result := True;
  except
    Result := False;
  end;
end;

function INIFileRead(FileName: String; Section, Key, DefaultValue: String): String;
var
  INI: TIniFile;
begin
  try
    INI := TIniFile.Create(FileName);
    try
      Result := INI.ReadString(Section, Key, DefaultValue);
    finally
      INI.Free();
    end;
  except
    Result := DefaultValue;
  end;
end;

// Key '' deletes the whole section
function INIFileDelete(FileName: String; Section, Key: String): Boolean;
var
  INI: TIniFile;
begin
  try
    INI := TIniFile.Create(FileName);
    try
      if (Key = '') then
        INI.EraseSection(Section)
      else
        INI.DeleteKey(Section, Key);
    finally
      INI.Free();
    end;
    Result := True;
  except
    Result := False;
  end;
end;

function INIFileKeys(FileName: String; Section: String): TStringArray;
var
  INI: TIniFile;
  List: TStringList;
begin
  Result := [];

  List := TStringList.Create();
  try
    try
      INI := TIniFile.Create(FileName);
      try
        INI.ReadSection(Section, List);
      finally
        INI.Free();
      end;
      Result := List.ToStringArray();
    except
    end;
  finally
    List.Free();
  end;
end;

function INIFileSections(FileName: String): TStringArray;
var
  INI: TIniFile;
  List: TStringList;
begin
  Result := [];

  List := TStringList.Create();
  try
    try
      INI := TIniFile.Create(FileName);
      try
        INI.ReadSections(List);
      finally
        INI.Free();
      end;
      Result := List.ToStringArray();
    except
    end;
  finally
    List.Free();
  end;
end;

end.

