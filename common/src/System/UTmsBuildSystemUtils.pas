unit UTmsBuildSystemUtils;
{$i ../tmscommon.inc}
interface
uses SysUtils, Classes, Threading,
{$IFDEF POSIX}
    Posix.UniStd, Posix.Stdio,
{$ENDIF}
    Generics.Collections;

const
  TempExtension = '.~tmp'; //make it unique so we don't remove it by mistake. We will search for *.TempExtension and delete files.
  // faSymLink is marked as platform, but it works in all the platforms we support.
  {$WARN SYMBOL_PLATFORM OFF}
  faSymLinkNoPlat     = SysUtils.faSymLink;
  {$WARN SYMBOL_PLATFORM DEFAULT}
procedure TryDeleteFileAndRemoveParentFolderIfEmpty(const LockFolder, FileName: string);
procedure TryToDeleteAllFilesInFolderIgnoringLocked(const Folder: string; const Recursive: boolean = false; const RemoveFolders: boolean = false; const Pattern: string = '*');
procedure DeleteFolderMovingToLocked(const LockFolder, Folder: string; const Recursive: boolean; const KeepRootFolder: boolean = false);
procedure ScanFiles(const FilePath: string; const WildCardIncludeFolders, WildCardExcludeFolders,
    WildCardIncludeFiles, WildCardExcludeFiles: TArray<string>; const  OnFile: TProc<string, string>;
    const Recursive: boolean; const ExcludeDefault: boolean = true; const ExcludeFolder: TFunc<string, boolean> = nil);

function CombinePath(const RootPath, RelPath: string): string;
procedure FindProjects(const FilePath, FileExt: string; const  Files: TList<string>; const AllowMany: boolean; const AlreadyVisited: THashSet<string>);
procedure LaunchFile(const FileName: string);

function IsFileSystemCaseInsensitive: boolean;
function GuidToStringN(const Guid: TGuid): String;
procedure TDirectory_CreateDirectory(const Path: string);
/// <summary>
/// Writes a text file so a crash or an exception while writing never leaves it truncated: the content is written
/// to a temporary file, which then replaces FileName in one step.
/// </summary>
procedure SaveTextFileAtomically(FileName: string; RootFolder, TempFolder: string; const Write: TProc<TStreamWriter>);
procedure DeleteFileOrMoveToLocked(const LockFolder, FileName: string; const DryRun: boolean; const Log: TProc<string>; var NeedsToRestartIDE: boolean); overload;
procedure DeleteFileOrMoveToLocked(const LockFolder, FileName: string); overload;

procedure AddPathsWithWildcards(const Result: TList<string>; const Folder: string; const ErrorInfo: string; const OnAdd: TProc<string, string, string>);

procedure RenameAndCheck(const SourceFile, DestFile: string);
procedure RenameAndCheckFolder(const SourceFolder, DestFolder: string);
procedure AtomicMove(const SourceFile, DestFile, BackupFile: string);

function FolderIsOutside(const Folder: string; const RootFolders: TArray<string>): boolean;
procedure CheckFolderInside(const Folder: string; const RootFolders: TArray<string>);

function CreateUUIDv5(const Namespace: TGUID; const Name: string): TGUID;

function TPath_IsPathRooted(const s: string): boolean;
function TPath_IsPathRootedNoValidation(const Path: string): boolean;
function IsLinkedFolder(const Folder: string): boolean;

{$IFDEF MSWINDOWS}
/// <summary>
/// Checks the result of a WinApi call. If Success is false, raises an EOSError with the message from GetLastError.
/// Call it right after the WinApi function, so nothing else can overwrite the last error.
/// </summary>
procedure CheckWinApi(const Success: boolean; const FunctionName: string);
{$ENDIF}

function GetErrorMessages(const ex: Exception): string;


type
  //Initializes COM for the current thread in Create, and uninitializes it in Destroy only if Create succeeded.
  //If the thread is already in another apartment, CoInitialize fails with RPC_E_CHANGED_MODE, and an unpaired
  //CoUninitialize would tear down COM under the caller's live objects. On non-Windows platforms this does nothing.
  //Free it on the same thread that created it, and after releasing all COM interfaces used while it was alive.
  //If it is freed on another thread, it skips CoUninitialize: leaking one init on the creating thread is harmless,
  //uninitializing the wrong thread is not.
  TComInitializer = class
  private
{$IFDEF MSWINDOWS}
    FInitialized: boolean;
    FThreadId: TThreadID;
{$ENDIF}
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TUTF8NoBOMEncoding = class(TUTF8Encoding)
  private
    class var
      FInstance: TUTF8NoBOMEncoding;
  public
    class constructor Create;
    class destructor Destroy;
    function GetPreamble: TBytes; override;
    class property Instance: TUTF8NoBOMEncoding read FInstance;
  end;

implementation
uses IOUtils, System.Hash, StrUtils, Masks, System.Types,
    {$IFDEF MSWINDOWS}
      Winapi.ShellAPI, Winapi.Windows, ActiveX;
    {$ENDIF MSWINDOWS}
    {$IFDEF POSIX}
      Posix.Stdlib;
    {$ENDIF POSIX}

class constructor TUTF8NoBOMEncoding.Create;
begin
  FInstance := TUTF8NoBOMEncoding.Create;
end;

class destructor TUTF8NoBOMEncoding.Destroy;
begin
  FInstance.Free;
end;

function TUTF8NoBOMEncoding.GetPreamble: TBytes;
begin
  Result := nil;
end;

function RemoveWildcards(const s: string): string;
begin
  Result := s.Replace('*', '_').Replace('?', '_');
end;

function TPath_IsPathRooted(const s: string): boolean;
begin
  //IsPathRooted complains if there are wildcards, also.
  Result := TPath.IsPathRooted(RemoveWildcards(s));
end;

function TPath_IsPathRootedNoValidation(const Path: string): boolean;
begin
  //We don't use TPath.IsPathRooted because it allows paths like \bin
  //Here we accept either C:\... or \\server\... Paths like \bin or C:bin depend on the current drive or folder.
  //This method also won't raise exceptions.
  if Path.StartsWith('\\') then exit(Length(Path) > 2);
  Result := (Length(Path) >= 3) and CharInSet(Path[1], ['A'..'Z', 'a'..'z']) and (Path[2] = ':') and CharInSet(Path[3], ['\', '/']);
end;


function IsLinkedFolder(const Folder: string): boolean;
begin
  Result := TFile.Exists(Folder, false);
end;

{$IFDEF MSWINDOWS}
procedure CheckWinApi(const Success: boolean; const FunctionName: string);
begin
  if Success then exit;
  var LastError := GetLastError;
  var E := EOSError.Create('Error calling ' + FunctionName + ': ' + SysErrorMessage(LastError));
  E.ErrorCode := LastError;
  raise E;
end;
{$ENDIF}

procedure DeleteFolderWithoutFollowingSymlinks(const LockFolder, Folder: string);
begin
  if IsLinkedFolder(Folder) then
  begin
    DeleteFileOrMoveToLocked(LockFolder, Folder);
  end
  else
  begin
    SysUtils.RemoveDir(Folder);
  end;
  if TDirectory.Exists(Folder) then raise Exception.Create('Cannot delete folder "' + Folder + '". ' + SysErrorMessage(GetLastError));

end;

procedure TryDeleteFolderWithoutFollowingSymlinks(Folder: string);
begin
  if IsLinkedFolder(Folder) then
  begin
    SysUtils.DeleteFile(Folder);
  end
  else
  begin
    SysUtils.RemoveDir(Folder);
  end;
end;

procedure TryDeleteFileAndRemoveParentFolderIfEmpty(const LockFolder, FileName: string);
begin
  // This is not atomic, so someone could delete the file
  // after TFile.Exists returns true, but anyway it is a good
  // normal case to avoid exceptions. If DeleteFile fails because
  // the file is locked or some disk error, then things are fishy
  // and we better throw an exception.
  DeleteFileOrMoveToLocked(LockFolder, FileName);

  if TDirectory.Exists(TPath.GetDirectoryName(FileName)) then
  begin
    if TDirectory.IsEmpty(TPath.GetDirectoryName(FileName))
    then TDirectory.Delete(TPath.GetDirectoryName(FileName))
  end;
end;

procedure DeleteFolderMovingToLockedInternal(const LockFolder, Folder: string; const Recursive: boolean; const RootFolder: string);
begin
var
  F: SysUtils.TSearchRec;
begin
  if not IsLinkedFolder(Folder) then
  begin
    if SysUtils.FindFirst(TPath.Combine(Folder, '*'), faAnyFile, F) = 0 then
    begin
      try
        repeat
          var FolderDelete := false;
          if (F.Attr and faDirectory <> 0) then
          begin
            FolderDelete := true;
            if Recursive and (F.Name <> '.') and (F.Name <> '..') then
            begin
              FolderDelete := not IsLinkedFolder(TPath.Combine(Folder, F.Name));
              if FolderDelete then DeleteFolderMovingToLocked(LockFolder, TPath.Combine(Folder, F.Name), Recursive);
            end;
          end;
          if not FolderDelete then
          begin //we don't care about errors here. If the file is locked, we leave it.
            var FileName := TPath.Combine(Folder, F.Name);
            DeleteFileOrMoveToLocked(LockFolder, FileName);
          end;
        until SysUtils.FindNext(F) <> 0;
      finally
        SysUtils.FindClose(F);
      end;
    end;
    end;
  end;

  if Folder <> RootFolder then
  begin
    DeleteFolderWithoutFollowingSymlinks(LockFolder, Folder);
  end;
end;

procedure DeleteFolderMovingToLocked(const LockFolder, Folder: string; const Recursive: boolean; const KeepRootFolder: boolean);
begin
  if KeepRootFolder then DeleteFolderMovingToLockedInternal(LockFolder, Folder, Recursive, Folder)
  else DeleteFolderMovingToLockedInternal(LockFolder, Folder, Recursive, '')
end;


procedure TryToDeleteAllFilesInFolderIgnoringLocked(const Folder: string; const Recursive: boolean = false; const RemoveFolders: boolean = false; const Pattern: string = '*');
var
  F: SysUtils.TSearchRec;
begin
  if not IsLinkedFolder(Folder) then
  begin
    if SysUtils.FindFirst(TPath.Combine(Folder, '*'), faAnyFile, F) = 0 then
    begin
      try
        repeat
          var FolderDelete := false;
          if (F.Attr and faDirectory <> 0) then
          begin
            FolderDelete := true;
            if Recursive and (F.Name <> '.') and (F.Name <> '..') then
            begin
              FolderDelete := not IsLinkedFolder(TPath.Combine(Folder, F.Name));
              if FolderDelete then TryToDeleteAllFilesInFolderIgnoringLocked(TPath.Combine(Folder, F.Name), Recursive, RemoveFolders, Pattern);
            end;
          end;
          if not FolderDelete then
          begin //we don't care about errors here. If the file is locked, we leave it.
            if (Pattern = '*') or (TPath.MatchesPattern(F.Name, Pattern, true)) then
            begin
              var FileName := TPath.Combine(Folder, F.Name);
              try
                if not SysUtils.DeleteFile(FileName) then
                begin
                {$IFDEF MSWINDOWS}
                {$WARN SYMBOL_PLATFORM OFF}
                  TFile.SetAttributes(FileName, [TFileAttribute.faNormal]);
                {$WARN SYMBOL_PLATFORM ON}
                  SysUtils.DeleteFile(FileName);
                {$ENDIF}
                end;
              except
                //ignore it.
              end;
            end;
          end;
        until SysUtils.FindNext(F) <> 0;
      finally
        SysUtils.FindClose(F);
      end;
    end;
  end;

  if (RemoveFolders) then TryDeleteFolderWithoutFollowingSymlinks(Folder);
end;

function CombinePath(const RootPath, RelPath: string): string;
begin
  var FullRootPath := TPath.GetFullPath(RootPath);
  var FullRootPathWithDelim := IncludeTrailingPathDelimiter(FullRootPath);
  var PathFixed := RelPath.Replace('\', PathDelim).Replace('/', PathDelim);

  Result := TPath.GetFullPath(TPath.Combine(FullRootPath, PathFixed));

  //we need some care here to avoid some malicious config file writing anywhere in the disk.
  //we could be passed something like folder/../../../something.pas and rewriting stuff they shouldn't.
  //that's the reason also why we don't try to create folders at all. the folder must exist.

  {$IFDEF MSWINDOWS}
  var IgnoreCase := true;
  var IsRootPath := SameText(Result, FullRootPath);
  {$ELSE}
  var IgnoreCase := false;
  var IsRootPath := Result = FullRootPath;
  {$ENDIF}

  if not (IsRootPath or Result.StartsWith(FullRootPathWithDelim, IgnoreCase)) then
  begin
    raise Exception.Create('The path for the file: "' + Result + '" is not valid. It must point to a file inside the project folder. (' + FullRootPath +')');
  end;

end;

procedure FindProjects(const FilePath, FileExt: string; const  Files: TList<string>; const AllowMany: boolean; const AlreadyVisited: THashSet<string>);
var
  F: SysUtils.TSearchRec;
begin
  // TDirectory.GetFiles(Filepath, FileExt, TSearchOption.soAllDirectories);// would be too slow. It would
  // search in all folders below the one with the yaml, and also in the .tmssetup folder
  var ChildFolders := TList<string>.Create;
  try
    var FilesInFolder := 0;
    if SysUtils.FindFirst(TPath.Combine(FilePath, '*'), faAnyFile, F) = 0 then
    begin
      try
        repeat
          if (F.Attr and faDirectory <> 0) then
          begin
            if StartsStr('.', F.Name) then continue;
            if StartsStr('__', F.Name) then continue;
            if SameText('RELEASE', F.Name) then continue;   //Avoid searching in the binary folders.
            if SameText('DEBUG', F.Name) then continue;
            if SameText('Temp', F.Name) then continue;

            var NextPath := TPath.Combine(FilePath, F.Name);
            if (AlreadyVisited <> nil) then
            begin
              //avoid searching more than once a folder branch when there are many roots that might overlap.
              var FullNextPath := TPath.GetFullPath(NextPath);
              if (AlreadyVisited.Contains(FullNextPath)) then continue;
              AlreadyVisited.Add(FullNextPath);
            end;

            if AllowMany then FindProjects(NextPath, FileExt, Files, AllowMany, AlreadyVisited)
            else ChildFolders.Add(F.Name);
          end else
          begin
            if not EndsText(FileExt, F.Name) then continue;

            Files.Add(TPath.Combine(FilePath, F.Name));
            inc(FilesInFolder);
            if not AllowMany and (FilesInFolder > 1) then raise Exception.Create('The folder "' + FilePath
              + '" contains more than one "' + FileExt
              + '" files. Only one project definition is allowed in a folder.');

          end;
        until SysUtils.FindNext(F) <> 0;
      finally
        SysUtils.FindClose(F);
      end;
    end;

    if (FilesInFolder = 0) then //ChildFolders only has data when AllowMany is false. In that case, we don't keep searching in other folders if we found the file.
    begin
      for var Folder in ChildFolders do FindProjects(TPath.Combine(FilePath, Folder), FileExt, Files, AllowMany, AlreadyVisited);
    end;

  finally
    ChildFolders.Free;
  end;
end;


function CreateMask(const Masks: TArray<string>): TArray<TMask>;
begin
  Result := nil;
  SetLength(Result, Length(Masks));
  for var i := Low(Masks) to High(Masks) do
  begin
    Result[i] := TMask.Create(Masks[i]);
  end;
end;

function MatchesMask(const s: string; const Masks: TArray<TMask>): boolean;
begin
  Result := false;
  for var i := Low(Masks) to High(Masks) do
  begin
    if (Masks[i].Matches(s)) then exit(true);
  end;
end;

procedure FreeMasks(const Masks: TArray<TMask>);
begin
  for var i := Low(Masks) to High(Masks) do
  begin
    Masks[i].Free;
  end;
end;

procedure ScanFilesInternal(const FilePath, RelFilePath: string; const IncludeMaskFolders, ExcludeMaskFolders,
    IncludeMaskFiles, ExcludeMaskFiles: TArray<TMask>; const  OnFile: TProc<string, string>;
    const Recursive: boolean; const ExcludeDefault: boolean; const ExcludeFolder: TFunc<string, boolean>);
var
  F: SysUtils.TSearchRec;
begin
  if SysUtils.FindFirst(TPath.Combine(FilePath, '*'), faAnyFile, F) = 0 then
  begin
    try
      repeat
        if (F.Attr and faDirectory <> 0) then
        begin
          if ExcludeDefault then
          begin
            if StartsStr('.', F.Name) then continue;
            if StartsStr('__', F.Name) then continue;
          end else
          begin
            if (F.Name = '.') or (F.Name = '..') then continue;
          end;
          if MatchesMask(F.Name, ExcludeMaskFolders) then continue;
          if Assigned(ExcludeFolder) and ExcludeFolder(TPath.Combine(FilePath, F.Name)) then continue;

          if (IncludeMaskFolders = nil) or MatchesMask(F.Name, IncludeMaskFolders) then
          begin
            if Recursive then ScanFilesInternal(TPath.Combine(FilePath, F.Name), TPath.Combine(RelFilePath, F.Name), IncludeMaskFolders, ExcludeMaskFolders, IncludeMaskFiles, ExcludeMaskFiles, OnFile, Recursive, ExcludeDefault, ExcludeFolder);
          end;
        end else
        begin
          if ExcludeDefault and (F.Name = '.gitignore') then continue;
          if MatchesMask(F.Name, ExcludeMaskFiles) then continue;
          if (IncludeMaskFiles = nil) or MatchesMask(F.Name, IncludeMaskFiles) then
          begin
            OnFile(TPath.Combine(FilePath, F.Name), TPath.Combine(RelFilePath, F.Name));
          end;
        end;
      until SysUtils.FindNext(F) <> 0;
    finally
      SysUtils.FindClose(F);
    end;
  end;
end;

procedure ScanFiles(const FilePath: string; const WildCardIncludeFolders, WildCardExcludeFolders,
    WildCardIncludeFiles, WildCardExcludeFiles: TArray<string>; const  OnFile: TProc<string, string>;
    const Recursive: boolean; const ExcludeDefault: boolean = true; const ExcludeFolder: TFunc<string, boolean> = nil);
begin
  // TDirectory.GetFiles(Filepath, FileExt, TSearchOption.soAllDirectories, predicate); won't allow to exclude full folders, only files.

  var IncludeMaskFolders := CreateMask(WildCardIncludeFolders);
  try
  var ExcludeMaskFolders := CreateMask(WildcardExcludeFolders);
  try
  var IncludeMaskFiles := CreateMask(WildCardIncludeFiles);
  try
  var ExcludeMaskFiles := CreateMask(WildCardExcludeFiles);
  try
    ScanFilesInternal(FilePath, '', IncludeMaskFolders, ExcludeMaskFolders, IncludeMaskFiles, ExcludeMaskFiles, OnFile, Recursive, ExcludeDefault, ExcludeFolder);
  finally
    FreeMasks(ExcludeMaskFiles);
  end;
  finally
    FreeMasks(IncludeMaskFiles);
  end;
  finally
    FreeMasks(ExcludeMaskFolders);
  end;
  finally
    FreeMasks(IncludeMaskFolders);
  end;
end;



procedure LaunchFile(const FileName: string);
begin
{$IFDEF MSWINDOWS}
  ShellExecute(0, 'open', PChar(FileName), '', '', SW_SHOWNORMAL);
{$ENDIF}
{$IFDEF POSIX}
  _system(PAnsiChar('open ' + UTF8Encode(FileName)));
{$ENDIF POSIX}
end;

{ TComInitializer }

constructor TComInitializer.Create;
begin
  inherited Create;
{$IFDEF MSWINDOWS}
  FThreadId := TThread.CurrentThread.ThreadID;
  FInitialized := Succeeded(CoInitialize(nil));
{$ENDIF}
end;

destructor TComInitializer.Destroy;
begin
{$IFDEF MSWINDOWS}
{$IFDEF DEBUG}
  Assert(FThreadId = TThread.CurrentThread.ThreadID, 'TComInitializer freed on a different thread than the one that created it.');
{$ENDIF}
  if FInitialized and (FThreadId = TThread.CurrentThread.ThreadID) then CoUninitialize;
{$ENDIF}
  inherited;
end;

function GuidToStringN(const Guid: TGuid): String;
begin
  SetLength(Result, 32);
  StrLFmt(PChar(Result), 32,'%.8x%.4x%.4x%.2x%.2x%.2x%.2x%.2x%.2x%.2x%.2x',   // do not localize
    [Guid.D1, Guid.D2, Guid.D3, Guid.D4[0], Guid.D4[1], Guid.D4[2], Guid.D4[3],
    Guid.D4[4], Guid.D4[5], Guid.D4[6], Guid.D4[7]]);
end;

var
  CreateDirLock: TObject;

// TDirectory doesn't raise exceptions in all cases when it fails. See https://quality.embarcadero.com/browse/RSP-42432
// Until that's fixed, we will use a fixed version here.
// Also, ForceDirectories is not thread-safe, let's wrap it around a critical section.
procedure TDirectory_CreateDirectory(const Path: string);
begin
  TMonitor.Enter(CreateDirLock);
  try
    var FullPath := TPath.GetFullPath(Path);
    if not ForceDirectories(FullPath) then
    begin
      raise Exception.Create('Can''t create folder "' + Path + '".' + SysErrorMessage(GetLastError));
    end;
  finally
    TMonitor.Exit(CreateDirLock);
  end;
end;

function IsFileSystemCaseInsensitive: boolean;
begin
{$IFDEF MSWINDOWS}
  //technically, you could set NTFS to be case sensitive... but we won't cover that here.
  Result := true;
{$ELSE}
  Result := false;
{$ENDIF}
end;


procedure SaveTextFileAtomically(FileName: string; RootFolder, TempFolder: string; const Write: TProc<TStreamWriter>);
var
  TempFileName: string;
  BackupFileName: string;
  BaseFileName: string;
begin
  FileName := TPath.GetFullPath(FileName);
  if RootFolder <> '' then RootFolder := TPath.GetFullPath(RootFolder);
  //In general, try to use the folders that will be cleaned by cleanup.
  var UseTempFolder := (TempFolder <> '') and (RootFolder <> '') and IncludeTrailingPathDelimiter(TPath.GetDirectoryName(FileName)).StartsWith(IncludeTrailingPathDelimiter(RootFolder), IsFileSystemCaseInsensitive);
  if UseTempFolder then
  begin
    TDirectory_CreateDirectory(TempFolder);
    BaseFileName :=  TPath.Combine(TempFolder, TPath.GetFileName(FileName) + '.' + GuidToStringN(TGUID.NewGuid));
  end
  else
  begin
    //files are in different paths, we can't be sure we can use our standard folders. This will leave
    //hanging temp files that will never be cleaned if we crash before deleting the temp files.
    BaseFileName := FileName + '.' + GuidToStringN(TGUID.NewGuid);
  end;

  TempFileName := BaseFileName + '.new' + TempExtension;
  BackupFileName := BaseFileName + '.old' + TempExtension;

  try
    var Writer := TStreamWriter.Create(TempFileName, false, TUTF8NoBOMEncoding.Instance);
    try
      Write(Writer);
    finally
      Writer.Free;
    end;
    AtomicMove(TempFileName, FileName, BackupFileName);
  except
    System.SysUtils.DeleteFile(TempFileName);
    raise;
  end;
end;

  procedure DeleteFileOrMoveToLocked(const LockFolder, FileName:      string);
  begin
    var DummyNeedsToRestartIDE := false;
    DeleteFileOrMoveToLocked(LockFolder, FileName, false, nil, DummyNeedsToRestartIDE);

  end;

  procedure RenameAndCheck(const SourceFile, DestFile: string);
  begin
    //do not use TFile.Move. It thinks R:\ <> r:\ and decides are different drives, trying to copy instead, and causing crashes here.
    //FileName and TempFileName should be in the same drive always, so there is never a need to copy.

    TDirectory_CreateDirectory(TPath.GetDirectoryName(DestFile));
    if not SysUtils.RenameFile(SourceFile, DestFile) then
      raise EInOutError.Create('Error trying to move "' + SourceFile + '" to "' + DestFile +'". ' + SysErrorMessage(GetLastError), SourceFile);
  end;

procedure RenameFilesOneByOne(SourceFolder, DestFolder: string);
var
  F: SysUtils.TSearchRec;
begin
  TDirectory_CreateDirectory(DestFolder);

  if SysUtils.FindFirst(TPath.Combine(SourceFolder, '*'), faAnyFile, F) = 0 then
  begin
    try
      repeat
        if (F.Attr and faDirectory <> 0) then
        begin
          if (F.Name <> '.') and (F.Name <> '..') then
          begin
            RenameFilesOneByOne(TPath.Combine(SourceFolder, F.Name), TPath.Combine(DestFolder, F.Name));
          end;
        end else
        begin
          var SourceFileName := TPath.Combine(SourceFolder, F.Name);
          var DestFileName := TPath.Combine(DestFolder, F.Name);
          if not SysUtils.RenameFile(SourceFileName, DestFileName) then
            raise EInOutError.Create('Error trying to move "' + SourceFileName + '" to "' + DestFileName +'". ' + SysErrorMessage(GetLastError), SourceFileName);
        end;
      until SysUtils.FindNext(F) <> 0;
    finally
      SysUtils.FindClose(F);
    end;
  end;
  SysUtils.RemoveDir(SourceFolder);
end;

procedure RenameAndCheckFolder(const SourceFolder, DestFolder: string);
begin
  //SysUtils.RenameFile(file) almost never fails. Doesn't matter if the file is locked and in use, whatever.
  //SysUtils.RenameFile(folder) is a different story. If any of the files inside the folder is locked, it will fail.
  //So we try first to rename all, but if it doesn't work, we rename the files individually.

  TDirectory_CreateDirectory(TPath.GetDirectoryName(DestFolder));
  //First try the simplest way. This will work unless something is locked.
  if SysUtils.RenameFile(SourceFolder, DestFolder) then exit;

  RenameFilesOneByOne(SourceFolder, DestFolder);

end;

procedure AtomicMove(const SourceFile, DestFile, BackupFile: string);
{$IFDEF MSWINDOWS}
  const ERROR_UNABLE_TO_MOVE_REPLACEMENT_2 =  $499;
  const RETRY_ATTEMPTS = 5;
  const RETRY_DELAY_MS = 100;
{$ENDIF}
begin
  //In windows, there is no way to fully move some file Atomically:
  // ReplaceFile can fail with a ERROR_UNABLE_TO_MOVE_REPLACEMENT_2 (see https://issues.chromium.org/issues/478086885
  // https://piunikaweb.com/2026/07/01/microsoft-helps-google-fix-chrome-profile-reset-bug/)
  // MoveFileEx can also fail if it removes the file and it crashes before it moves the new one.
  //But we'll try our best, similar to what chrome/edge do.

{$IFDEF MSWINDOWS}
  // TFile.Replace(SourceFile, DestFile, BackupFile, true); won't return an error code
  if ReplaceFile(PChar(DestFile), PChar(SourceFile),
    PChar(BackupFile), REPLACEFILE_IGNORE_MERGE_ERRORS, nil, nil) then
    begin
      System.SysUtils.DeleteFile(BackupFile);
      exit;
    end;

  var LastError := GetLastError;
  var Context := '';
  case LastError of
    ERROR_FILE_NOT_FOUND:
    begin
      //Destination doesn't exist: not an error, just move the file.
      if MoveFileEx(PChar(SourceFile), PChar(DestFile), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH)
        then exit;
      LastError := GetLastError;
    end;
    ERROR_UNABLE_TO_MOVE_REPLACEMENT_2:
    begin
      //only try forward loop (retry restoring the new file). chrome/edge also tries to recover the old file if the new fails, but we won't try that.
      for var i := 1 to RETRY_ATTEMPTS do
      begin
        if MoveFileExW(PWideChar(SourceFile), PWideChar(DestFile), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
        begin
          System.SysUtils.DeleteFile(BackupFile);
          Exit;
        end;
        LastError := GetLastError;
        Sleep(RETRY_DELAY_MS);
      end;
      Context := ' The original file was moved to "' + BackupFile + '".';
    end;
  end;

  if LastError = ERROR_ACCESS_DENIED then
  begin
    //FileGetAttr returns -1 (all bits set) if it fails, which includes the file not existing.
{$WARN SYMBOL_PLATFORM OFF}
    var Attr := FileGetAttr(DestFile);
{$WARN SYMBOL_PLATFORM ON}
    if (Attr <> -1) and (Attr and faReadOnly <> 0) then
      Context := Context + ' The file is read-only.';
  end;
  raise Exception.Create('Can''t replace "' + DestFile + '" with "' + SourceFile + '". ' + SysErrorMessage(LastError) + Context);
{$ELSE}
   //rename is atomic in posix
   if not RenameFile(SourceFile, DestFile) then raise Exception.Create('Can''t replace "' + DestFile + '" with "' + SourceFile + '". ' + SysErrorMessage(GetLastError));
{$ENDIF}
end;


procedure DeleteFileOrMoveToLocked(const LockFolder, FileName: string; const DryRun: boolean; const Log: TProc<string>; var NeedsToRestartIDE: boolean);
begin
  if FileName.Trim = '' then Exit;
  if TFile.Exists(FileName, false) then
  begin
    if not DryRun then
    begin
      if SysUtils.DeleteFile(FileName) then
      begin
        if (Assigned(Log)) then Log(Format('File "%s" deleted.', [FileName]));
      end
      else
      begin
        if LockFolder = '' then
        begin
          raise Exception.Create(Format('File "%s" seems to be locked but can''t be moved as we don''t have a valid LockFolder.', [FileName]));
        end
        else
        begin
          NeedsToRestartIDE := true;
          var TempFileName := TPath.Combine(LockFolder, TPath.GetFileName(FileName)) + '.' + GuidToStringN(TGUID.NewGuid) + TempExtension;
          RenameAndCheck(FileName, TempFileName);
          if (Assigned(Log)) then Log(Format('File "%s" seems to be locked. Moved to "%s".', [FileName, TempFileName]));
        end;
      end;
    end;

  end;
end;


procedure AddOnePath(const Result: TList<string>; const Folder: string; const ErrorInfo: string; const OnAdd: TProc<string, string, string>);
begin
  Result.Add(Folder);
  OnAdd(Result[0], Folder, ErrorInfo);
end;

procedure SplitPath(const Position: integer; const Folder: string; out Root, Pattern, Rest: string);
begin
  var p1 := Position;
  while (p1 > 0) and (Folder.Chars[p1] <> '/') and (Folder.Chars[p1] <> '\') do dec(p1);
  Root := Folder.Substring(0, p1);
  var p2 := Position;
  while (p2 < Folder.Length) and (Folder.Chars[p2] <> '/') and (Folder.Chars[p2] <> '\') do inc(p2);
  Pattern := Folder.Substring(p1 + 1, p2 - p1 - 1);
  Rest := Folder.Substring(p2 + 1);
end;

procedure AddPathsWithWildcards(const Result: TList<string>; const Folder: string; const ErrorInfo: string; const OnAdd: TProc<string, string, string>);
begin
  var p := Folder.IndexOfAny(['*', '?']); // Only supporting masks with * or ?
  if p < 0 then
  begin
    AddOnePath(Result, Folder, ErrorInfo, OnAdd);
    exit;
  end;

  var Root, Pattern, Rest: string;
  SplitPath(p, Folder, Root, Pattern, Rest);

  var MatchingFolders: TArray<string>;
  try
    MatchingFolders := TDirectory.GetDirectories(Root, Pattern, TSearchOption.soTopDirectoryOnly);
  except on ex: Exception do
    raise Exception.Create('Error finding paths: ' + ex.Message + '. ' + ErrorInfo);
  end;
  for var mf in MatchingFolders do
  begin
    AddPathsWithWildcards(Result, TPath.Combine(mf, Rest), ErrorInfo, OnAdd);
  end;

end;

function FolderIsOutside(const Folder: string; const RootFolders: TArray<string>): boolean;
begin
  Result := true;
  var FullFolder := IncludeTrailingPathDelimiter(TPath.GetFullPath(Folder));
  for var RootFolder in RootFolders do
  begin
    var FullRootFolder := IncludeTrailingPathDelimiter(TPath.GetFullPath(RootFolder));
    if (FullFolder.StartsWith(FullRootFolder, IsFileSystemCaseInsensitive)) then exit(false);
  end;
end;

procedure CheckFolderInside(const Folder: string; const RootFolders: TArray<string>);
begin
  if FolderIsOutside(Folder, RootFolders) then raise Exception.Create('For security, we can''t access files in folder "' + Folder + '". The files must be inside a root folder for smartsetup.');

end;

function CreateUUIDv5(const Namespace: TGUID; const Name: string): TGUID;
begin
  // UTF-8 encode name
  var NameBytes := TEncoding.UTF8.GetBytes(Name);

  // Concatenate and hash using SHA-1
  var LSHA1 := THashSHA1.Create;
  LSHA1.Update(Namespace.ToByteArray(TEndian.Big) + NameBytes);
  var Hash := LSHA1.HashAsBytes;

  // Truncate to 16 bytes
  SetLength(Hash, 16);

  // Set version to 5 (UUIDv5)
  Hash[6] := (Hash[6] and $0F) or $50;

  // Set variant to RFC 4122
  Hash[8] := (Hash[8] and $3F) or $80;

  // Convert hash to TGUID
  Result.D1 := Swap(PCardinal(@Hash[0])^);
  Result.D2 := Swap(PWord(@Hash[4])^);
  Result.D3 := Swap(PWord(@Hash[6])^);
  Move(Hash[8], Result.D4[0], 8);
end;

function GetErrorMessages(const ex: Exception): string;
begin
  Result := ex.Message;

  if ex is EAggregateException then
  begin
    var aggex := ex as EAggregateException;
    for var i := 0 to aggex.Count - 1 do
    begin
      Result := Result + ' \ ' + GetErrorMessages(aggex.InnerExceptions[i]);
    end;
  end;

  if ex.InnerException <> nil then Result := Result + ' | ' + GetErrorMessages(ex.InnerException);
end;

initialization
  CreateDirLock := TObject.Create;

finalization
  CreateDirLock.Free;

end.
