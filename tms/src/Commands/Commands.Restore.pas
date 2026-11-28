unit Commands.Restore;
interface
uses
  Classes, System.Generics.Collections, System.Generics.Defaults, System.SysUtils, UCommandLine;

procedure RegisterRestoreCommand;

implementation
uses
  Commands.CommonOptions, Commands.Logging, Commands.GlobalConfig, Status.Manager, Deget.CoreTypes,
  Deget.Version, Snapshot.Reader, Actions.Fetch, Actions.Build, Commands.Pin, Masks,
  UGenericDecompressor, System.Zip, Downloads.FileNameManager, IOUtils, UMultiLogger,
  Fetching.ParallelDownloader, UTmsBuildSystemUtils, Fetching.FetchExtraction, Snapshot.Backup,
  UProjectDefinition, UProjectLoader;

type
  TBackupSingleFile = record
  public
    Index: integer;
    ProductId: string;
    Version: TLenientVersion;
    Server: string;

    constructor Create(const aIndex: integer; aProductId: string; aVersion: TLenientVersion; const aServer: string);
  end;

  TRestorer = class
  private
    Backup: TBackupData;
    ProductsToFetch: TDictionary<string, string>;
    ProductsToGetFromBackup: TList<TBackupSingleFile>;
    ProductsToPin: THashSet<string>;
    ProductsToUnpin: THashSet<string>;
    ProductsToBuild: TList<string>;
    LatestVersions: boolean;

  private
    function ExtractFileFromBackup(const BackupFile: string;
      const zip: TZipFile; const SingleFile: TBackupSingleFile;
      const AlreadyExtracted: THashSet<string>): boolean;
    procedure ExtractFilesFromBackup(const BackupFile: string;
      const zip: TZipFile; const Products: TArray<TBackupSingleFile>;
      const AlreadyExtracted: THashSet<string>; const Level: integer);
    function GetDependencies(const SingleFile: TBackupSingleFile): TArray<TBackupSingleFile>;
    function GetDependenciesFromProjectDef(const def: TProjectDefinition): TArray<TBackupSingleFile>;
    function GetDisplayInfo(const NoBuild, SkipRegister: boolean): string;
    function Ignore(const ProductId: string; const IncludeMasks,
      ExcludeMasks: TArray<string>): boolean;
    procedure Install;
    procedure RestoreFromBackup(const BackupFile: string);
    function VersionStr(const ProductVersion: TLenientVersion): string;
  public
    constructor Create(const aLatestVersions: boolean);
    destructor Destroy; override;

    procedure RestoreComponents(FileName: string; const NoBuild,
      IncludeLocalProducts: boolean; const IncludeMasks,
      ExcludeMasks: TArray<string>; const SkipRegister: boolean);


  end;

constructor TRestorer.Create(const aLatestVersions: boolean);
begin
  Backup := TBackupData.Create;

  ProductsToFetch := TDictionary<string, string>.Create(TIStringComparer.Ordinal);
  ProductsToGetFromBackup := TList<TBackupSingleFile>.Create;
  ProductsToPin := THashSet<string>.Create(TIStringComparer.Ordinal);
  ProductsToUnpin := THashSet<string>.Create(TIStringComparer.Ordinal);
  ProductsToBuild := TList<string>.Create;
  LatestVersions := aLatestVersions;
end;

destructor TRestorer.Destroy;
begin
  Backup.Free;
  ProductsToFetch.Free;
  ProductsToGetFromBackup.Free;
  ProductsToPin.Free;
  ProductsToUnpin.Free;
  ProductsToBuild.Free;

  inherited;
end;

function TRestorer.GetDependenciesFromProjectDef(const def: TProjectDefinition): TArray<TBackupSingleFile>;
begin
  Result := [];
  for var Dependency in def.Dependencies do
  begin
    if Config.IsExcluded(Dependency.Id) then
    begin
      var Msg := Config.ExcludedMsg(Dependency.Id, '');
      Logger.Info('Skipped restoring dependency "' + Dependency.Id + '"' + Msg);
      continue;
    end;

    var ProductStatus: TProductStatus;
    if not Backup.FindProductInBackupList(Dependency.Id, ProductStatus) then
    begin
      //not found  in the snapshot or the zip itself
      //if it was already added, we will prefer that version.
      //If it is already installed, leave it as is. We only fetch it if it is missing.
      if not TDirectory.Exists(CombinePath(Config.Folders.ProductsFolder, Dependency.Id)) then ProductsToFetch.TryAdd(Dependency.Id, Dependency.Id);
      continue;
    end;

    if not LatestVersions then
    begin
      if ProductStatus.Pinned then ProductsToPin.Add(ProductStatus.Id) else ProductsToUnpin.Add(ProductStatus.Id);
    end;

    var FileIndex: integer;
    if not Backup.ProductInBackupList(ProductStatus.Id, ProductStatus.Version, FileIndex) then
    begin
      //it is in the snapshot, not in the zip.
      ProductsToFetch.AddOrSetValue(ProductStatus.Id, ProductStatus.Id + VersionStr(ProductStatus.Version));
      continue;
    end;

    Result := Result + [TBackupSingleFile.Create(FileIndex, ProductStatus.Id, ProductStatus.Version, ProductStatus.Server)];
  end;
end;


function TRestorer.GetDependencies(const SingleFile: TBackupSingleFile): TArray<TBackupSingleFile>;
begin
  Result := [];
  var Folder := CombinePath(Config.Folders.ProductsFolder, SingleFile.ProductId);
  var YamlFolder := TProjectLoader.GetProjectDefinition(Folder);
  if YamlFolder = '' then Exit;

  try
    var def := TProjectLoader.LoadProjectDefinition(YamlFolder);
    try
      Result := GetDependenciesFromProjectDef(def);
    finally
      def.Free;
    end;
  except on ex: Exception do
    begin
      Logger.Error('Corrupt tmsbuild.yaml definition for product ' + SingleFile.ProductId + ': ' + ex.Message);
      //do not re-raise, we will try to restore the rest anyway.
    end;

  end;

end;

function TRestorer.ExtractFileFromBackup(const BackupFile: string; const zip: TZipFile; const SingleFile: TBackupSingleFile; const AlreadyExtracted: THashSet<string>): boolean;
begin
  Result := false;
  if AlreadyExtracted.Contains(SingleFile.ProductId) then exit;

  if Config.IsExcluded(SingleFile.ProductId) then
  begin
    var Msg := Config.ExcludedMsg(SingleFile.ProductId, '');
    Logger.Info('Skipped restoring "' + zip.FileName[SingleFile.Index] + '" from "' + TPath.GetFileName(BackupFile) + '"' + Msg);
    exit;
  end;
  Logger.Info('Restoring "' + zip.FileName[SingleFile.Index] + '" from "' + TPath.GetFileName(BackupFile) + '"...');
  var TempFileName := TPath.Combine(Config.Folders.ProductsTempFolder, TPath.GetGUIDFileName());
  try
    TDirectory_CreateDirectory(TPath.GetDirectoryName(TempFileName));
    //TZipFile.Extract follows symlinks and ends up being more clumsy to use.
    //zip.Extract(SingleFile.Index, TempFolder, false);
    var LocalHeader: TZipHeader;
    var zStream: TStream := nil;
    try
      zip.Read(SingleFile.Index, zStream, LocalHeader);
      var outStream := TFileStream.Create(TempFileName, fmCreate);
      try
        outStream.CopyFrom(zStream);
      finally
        outStream.Free;
      end;
    finally
      zStream.Free;
    end;


    TParallelDownloader.ExtractFile(Config.Folders, TempFileName, TDownloadFormat.Unknown, SingleFile.ProductId, SingleFile.Version, SingleFile.Server);
    AlreadyExtracted.Add(SingleFile.ProductId);
    Result := true;
  finally
    DeleteFileOrMoveToLocked(Config.Folders.LockedFilesFolder, TempFileName);
  end;
end;

procedure TRestorer.ExtractFilesFromBackup(const BackupFile: string; const zip: TZipFile; const Products: TArray<TBackupSingleFile>; const AlreadyExtracted: THashSet<string>; const Level: integer);
begin
  if Level > 50 then raise Exception.Create('ERROR: Too many dependency levels.');

  for var SingleFile in Products do
  begin
    if not ExtractFileFromBackup(BackupFile, zip, SingleFile, AlreadyExtracted) then continue;
    var Dependencies := GetDependencies(SingleFile);
    ExtractFilesFromBackup(BackupFile, zip, Dependencies, AlreadyExtracted, Level + 1);
  end;
end;

procedure TRestorer.RestoreFromBackup(const BackupFile: string);
begin
  var zip := TZipFile.Create;
  try
    zip.Open(BackupFile, TZipMode.zmRead);

    var AlreadyExtracted := THashSet<string>.Create(TIStringComparer.Ordinal);
    try
      ExtractFilesFromBackup(BackupFile, zip, ProductsToGetFromBackup.ToArray, AlreadyExtracted, 0);
    finally
      AlreadyExtracted.Free;
    end;
  finally
    zip.Free;
  end;
end;

procedure TRestorer.Install;
begin
  if ProductsToGetFromBackup.Count > 0 then
  begin
    RestoreFromBackup(Backup.ZipFile);
  end;

  if ProductsToFetch.Count > 0 then
  begin
    ExecuteFetchAction(ProductsToFetch.Values.ToArray, TFetchMode.DownloadNew, TFetchExtraction.Extract);
  end;

  if ProductsToPin.Count > 0 then
  begin
    DoPin(ProductsToPin.ToArray, true);
  end;

  if ProductsToUnpin.Count > 0 then
  begin
    DoPin(ProductsToUnpin.ToArray, false);
  end;

  if ProductsToBuild.Count > 0 then
  begin
    ExecuteBuildAction(ProductsToBuild.ToArray, False);
  end;
end;

function TRestorer.Ignore(const ProductId: string; const IncludeMasks, ExcludeMasks: TArray<string>): boolean;
begin
  for var Mask in ExcludeMasks do
  begin
    if MatchesMask(ProductId, Mask) then exit(true);
  end;

  if IncludeMasks = nil then exit(false);
  for var Mask in IncludeMasks do
  begin
    if MatchesMask(ProductId, Mask) then exit(false);
  end;
  Result := true;

end;

function TRestorer.GetDisplayInfo(const NoBuild, SkipRegister: boolean): string;
begin
  Result := '';
  if NoBuild then exit(Result + ' Only restoring. Not building or registering.');
  if SkipRegister then exit(Result + ' Only building. Not registering.');
end;

function TRestorer.VersionStr(const ProductVersion: TLenientVersion): string;
begin
  Result := '';
  if not LatestVersions then Result := ':' + String(ProductVersion);
end;


procedure TRestorer.RestoreComponents(FileName: string; const NoBuild, IncludeLocalProducts: boolean; const IncludeMasks, ExcludeMasks: TArray<string>; const SkipRegister: boolean);
begin
  Config.SetCmdExcludedProjects(ExcludeMasks);
  Config.ForceSkipRegistering := SkipRegister;
  Logger.Info('Restoring from "' + TPath.GetFileName(FileName) + '".' + GetDisplayInfo(NoBuild, SkipRegister));

  if (FileName.Trim = '') and (Config.AutoSnapshotFileNames.Count = 1) then FileName := Config.FullAutoSnapshotFileName(0);
  if FileName.Trim = '' then raise Exception.Create('Please specify the filename of the snapshot to restore. You can only call "tms restore" without filename if a single "automatic snapshot filename" is provided.');
  FileName := TPath.GetFullPath(FileName);

  LoadBackup(FileName, Backup);

  for var Product in Backup.Products do
  begin
    //We could use Config.IsIncluded here but we would get no message that the component was excluded because it was in excluded components in the config file
    //If we add everything, we will still not include the excluded components in the file, but get a less confusing message.
    if Ignore(Product.Id, IncludeMasks, ExcludeMasks) then continue;

    var BackupIndex: integer;
    var InBackup := Backup.ProductInBackupList(Product.Id, Product.Version, BackupIndex);
    //Local products can't be downloaded, but if they are in the backup file we can restore them.
    if (Product.Server = '') and (not InBackup) and (not IncludeLocalProducts) then continue;

    if InBackup
      then ProductsToGetFromBackup.Add(TBackupSingleFile.Create(BackupIndex, Product.Id, Product.Version, Product.Server))
      else ProductsToFetch.AddOrSetValue(Product.Id, Product.Id + VersionStr(Product.Version));

    if not LatestVersions then
    begin
      if Product.Pinned then ProductsToPin.Add(Product.Id)
      else ProductsToUnpin.Add(Product.Id);
    end;

    if not NoBuild then ProductsToBuild.Add(Product.Id);

  end;

  Install;
end;


var OptionFileName: string;
var OptionLatestVersions: boolean;
var OptionNoBuild: boolean;
var OptionLocal: boolean;
var OptionSkipRegister: boolean;
var OptionRegister: boolean;
var OptionInclude: TArray<string>;
var OptionExclude: TArray<string>;

procedure RunRestoreCommand;
begin
  InitFolderBasedCommand(true);
  if OptionSkipRegister and OptionRegister then raise Exception.Create('Please specify only one of -auto-register or -skip-register.');
  if not OptionSkipRegister and not OptionRegister then raise Exception.Create('Please specify -auto-register or -skip-register.');

  var Restorer := TRestorer.Create(OptionLatestVersions);
  try
    Restorer.RestoreComponents(OptionFileName, OptionNoBuild, OptionLocal, OptionInclude, OptionExclude, OptionSkipRegister);
  finally
    Restorer.Free;
  end;
end;


procedure RegisterRestoreCommand;
begin
  var cmd := TOptionsRegistry.RegisterCommand('restore', '', 'restore a list of components from a snapshot file.',
    'More information: https://doc.tmssoftware.com/smartsetup/reference/tms-restore.html',
    'restore [filename] <-auto-register/-skip-register> [-latest] [-nobuild] [-include:...] [-exclude:...]');

  cmd.Examples.Add('restore -auto-register');
  cmd.Examples.Add('restore c:\test\tms.snapshot.yaml -skip-register -latest');
  cmd.Examples.Add('restore -skip-register -exclude:tms.biz.* -exclude:example.test.*');

  var option := cmd.RegisterUnnamedOption<string>('File from where to load the snapshot. If not specified and there is a single "auto snapshot filenames" entry in the config file, it will load it.', 'filename',
    procedure(const Value : string)
    begin
      OptionFileName := Value;
    end);
  option.Required := false;

  option := cmd.RegisterOption<boolean>('auto-register', '', 'register the components in the IDE according to the configuration.',
    procedure(const Value : boolean)
    begin
      OptionRegister := true;
    end);
  option.HasValue := False;

  option := cmd.RegisterOption<boolean>('skip-register', '', 'do NOT register the components in the IDE. only build them.',
    procedure(const Value : boolean)
    begin
      OptionSkipRegister := true;
    end);
  option.HasValue := False;

  option := cmd.RegisterOption<boolean>('latest', '', 'if you specify this option, components will be restored to their latest versions, not what it says in the snapshot. Note that if restoring from a zip backup, only products not inside the backup will be restored to the latest. If a product is in the zip, we will restore that version.',
    procedure(const Value : boolean)
    begin
      OptionLatestVersions := true;
    end);
  option.HasValue := False;

  option := cmd.RegisterOption<boolean>('include-local', '', 'if you specify this parameter, restore will try to also install local projects in the snapshot, and probably fail. Local projects that are inside the backup file are always restored, even if you don''t specify this parameter.',
    procedure(const Value : boolean)
    begin
      OptionLocal := true;
    end);
  option.HasValue := False;

  option := cmd.RegisterOption<string>('include', '', 'specify what components to restore from the snapshot. If not specified, all components will be restored.',
    procedure(const Value : string)
    begin
      OptionInclude := OptionInclude + [Value.Trim];
    end);
  option.AllowMultiple := true;

  option := cmd.RegisterOption<string>('exclude', '', 'specify what components to restore from the snapshot. If not specified, all components will be restored.',
    procedure(const Value : string)
    begin
      OptionExclude := OptionExclude + [Value.Trim];
    end);
  option.AllowMultiple := true;

  
  RegisterNoBuildOption(cmd,
    procedure(const Value: Boolean)
    begin
      OptionNoBuild := Value;
    end);



  AddCommand(cmd.Name, CommandGroups.Install, RunRestoreCommand);
end;

{ TBackupSingleFile }

constructor TBackupSingleFile.Create(const aIndex: integer; aProductId: string;
  aVersion: TLenientVersion; const aServer: string);
begin
  Index := aIndex;
  ProductId := aProductId;
  Version := aVersion;
  Server := aServer;
end;

end.

