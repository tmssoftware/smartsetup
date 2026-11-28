unit UConfigDefinition;
{$i ../../tmssetup.inc}

interface
uses Generics.Defaults, Generics.Collections, Masks, UMultiLogger, UConfigKeys,
     UNaming, UNamingList, SysUtils, Deget.CoreTypes, SyncObjs, ULogger,
     UConfigFolders, UOSFileLinks, Megafolders.Definition, BBArrays, UConfigSources;

type
  TSkipRegisteringOptions =  (Packages, StartMenu, Help, WindowsPath, WebCore, Registry, FileLinks);
  TSkipRegisteringSet = set of TSkipRegisteringOptions;

const
  TSkipRegisteringOptionsExt_All = 'all';
  TSkipRegisteringOptionsExt_True = 'true';
  TSkipRegisteringOptionsExt_False = 'false';
  TSkipRegisteringName: array[TSkipRegisteringOptions] of string = (
  'packages', 'startmenu', 'help', 'windowspath', 'webcore', 'registry', 'filelinks'
  );

  TMSUrl = 'https://api.landgraf.dev/tms';
  GitHubUrl = 'https://github.com/tmssoftware/smartsetup-registry/archive/refs/heads/main.zip';

type

  TSkipRegistering = record
  private
    FOptions: TSkipRegisteringSet;
  public
    constructor Create(const AOptions: TSkipRegisteringSet);
    class function FromInteger(const AOptions: Integer): TSkipRegistering; static;
    function Packages: boolean;
    function StartMenu: boolean;
    function Help: boolean;
    function WindowsPath: boolean;
    function WebCore: boolean;
    function FileLinks: boolean;
    function Registry: boolean;

    function ToInteger: integer;
    function ToSkippedString: string;
    function ToIncludedString: string;

    class function All: TSkipRegistering; static;
    class function None: TSkipRegistering; static;
  end;

  TGlobalPrefixedProperties = (ExcludedProducts, IncludedProducts, AdditionalProductsFolders,
                             Servers, DcuMegafolders, AutoSnapshotFilenames);
  TGlobalPrefixedPropertiesArray = Array[TGlobalPrefixedProperties] of TArrayOverrideBehavior;

  TProductPrefixedProperties =(DelphiVersions, Platforms, Defines);
  TProductPrefixedPropertiesArray = Array[TProductPrefixedProperties] of TArrayOverrideBehavior;


  TProductConfigDefinition = class
  private
    FProductId: string;
    StringProperties: TDictionary<string, string>;
    BoolProperties: TDictionary<string, boolean>;
    IntProperties: TDictionary<string, integer>;
    FPlatforms: TPlatformSet;
    FPlatformsModified: Boolean;
    FIdeNames: TIDENameSet;
    FIdeNamesModified: Boolean;
    FCfgDefines: TOrderedDictionary<string, boolean>;
    FCreatedBy: String;
    FPrefixedProperties: TProductPrefixedPropertiesArray;
    function GetPrefixedProperties(
      index: TProductPrefixedProperties): TArrayOverrideBehavior;
    procedure SetPrefixedProperties(index: TProductPrefixedProperties;
      const Value: TArrayOverrideBehavior);

  public
    constructor Create(const aProductId: string);
    destructor Destroy; override;

    procedure SetBool(const v: string; const i: boolean);
    procedure SetInt(const v: string; const i: integer);
    procedure SetString(const v: string; const i: string);

    function GetInt(const v: string; const DefaultValue: integer): integer;
    function GetBool(const v: string; const DefaultValue: boolean): boolean;
    function GetString(const v, DefaultValue: string): string;

    function HasBool(const v: string): boolean;
    function HasInt(const v: string): boolean;
    function HasString(const v: string): boolean;

    procedure RemoveInt(const v: string);
    procedure RemoveBool(const v: string);
    procedure RemoveString(const v: string);


    procedure SetIDEName(const dv: TIDEName; const Include: boolean);
    procedure SetPlatform(const dp: TPlatform; const Include: boolean);
    procedure ClearIDENames;
    procedure ClearPlatforms;
    function GetIDENames: TIDENameSet;
    function GetPlatforms: TPlatformSet;

    procedure AddCfgDefine(const def: string; const LineInfo: string);
    procedure RemoveCfgDefine(const def: string; const LineInfo: string);
    procedure ClearCfgDefines;
    property ProductId: string read FProductId;

    property CfgDefines: TOrderedDictionary<string, boolean> read FCfgDefines;

    function ListDefines: string;
    property CreatedBy: string read FCreatedBy write FCreatedBy;

    property PrefixedProperties[index: TProductPrefixedProperties]: TArrayOverrideBehavior read GetPrefixedProperties write SetPrefixedProperties;
    function IsGlobal: boolean;
  end;

  TGitConfig = record
  public
    GitCommand: string;
    Clone: string;
    Pull: string;
  end;

  TSvnConfig = record
  public
    SvnCommand: string;
    Checkout: string;
    Update: string;
  end;

  TServerType = (Api, ZipFile);

  TServerConfig = record
  public
  const
    BuiltinServers: array[0..1] of string = ('tms', 'community');
  public
    Name: string;
    ServerType: TServerType;
    Url: string;
    Enabled: boolean;
    AllowInsecureConnections: boolean;

    constructor Create(const aName: string; const aServerType: TServerType; const aUrl: string; const aEnabled: boolean; const aAllowInsecureConnections: boolean = false);
    constructor CreateInternalServer(const aName: string);
    function IsReservedName: boolean; overload;
    class function IsReservedName(const aName: string): boolean; overload; static;

    function ServerTypeString: string;
    class function ServerTypeFromString(const value: string; const ExtraInfo: string = ''): TServerType; static;

    /// <summary>
    /// Validates that <c>aUrl</c> uses an acceptable scheme for a server of
    /// type <c>aServerType</c>. https:// is always allowed; file:// is allowed
    /// for ZipFile servers only; http:// is allowed only when
    /// <c>aAllowInsecureConnections</c> is true. Raises an exception otherwise.
    /// </summary>
    class function TryValidateUrlScheme(const aUrl: string; const aServerType: TServerType;
      const aAllowInsecureConnections: boolean; const aServerName: string; out ErrorMessage: string): boolean; static;

    class procedure ValidateUrlScheme(const aUrl: string; const aServerType: TServerType;
      const aAllowInsecureConnections: boolean; const aServerName: string = ''); static;
  end;

  type
    TVarProc<T> = reference to procedure (var Arg1: T);

  TServerConfigList = class
  private
    Servers: TArray<TServerConfig>;
  public
    constructor Create;
    destructor Destroy; override;
    function EnsureServer(const aName: string): integer;
    procedure AddServer(const ServerConfig: TServerConfig);
    procedure ClearServers;
    procedure RemoveServer(const index: integer);
    function ServerCount: integer;
    function GetServer(const index: integer): TServerConfig; overload;
    function GetServer(const name: string): TServerConfig; overload;
    procedure SetInfo(const index: integer; const Action: TVarProc<TServerConfig>);

    //Will return -1 if not found
    function FindServer(const Name: string): integer;
  end;

  TProductConfigDefinitionDictionary = class(TObjectOrderedDictionary<string, TProductConfigDefinition>)
  public
    constructor Create;
    procedure BestMatch(const ProductId: string; const IfMatched: TFunc<TProductConfigDefinition, boolean>);
    procedure LoopOverAllMatches(const ProductId: string; const IfMatched: TProc<TProductConfigDefinition>);

  end;

  TConfigDefinition = class
  private
    FConfigFolder: string;
    FWorkingFolder: string;
    FWorkingFolderUsed: boolean;
    FProducts: TProductConfigDefinitionDictionary;
    ExcludedComponents, IncludedComponents, ExcludedComponentsCmd: TOrderedDictionary<string, string>;
    AdditionalProductsFolders: TOrderedDictionary<string, string>;
    Namings: TNamingList;
    FBuildCores: integer;
    FPreventSleep: boolean;
    FErrorIfSkipped: boolean;
    FAutoSnapshotFileNames: TOrderedDictionary<string, string>;
    FAlternateRegistryKey: string;
    FMaxVersionsPerProduct: integer;
    FServerConfig: TServerConfigList;
    FGitConfig: TGitConfig;
    FSvnConfig: TSvnConfig;
    FPrefixedProperties: TGlobalPrefixedPropertiesArray;
    FDcuMegafolders: TMegafolderList;
    FUnregistering: boolean;
    FForceSkipRegistering: boolean;
    FLoadedFileName: array[TConfigSource] of string;
    FLoadedFileHash: array[TConfigSource] of string;

    function GetSingleSettingsThatNeedRecompile(const Product: TProductConfigDefinition): string;

    function ReadIntProperty(const ProductId: string; const PropKey: string; const DefaultValue: integer): integer;
    function ReadStringProperty(const ProductId: string; const PropKey: string; const DefaultValue: string): string;
    function Match(const IdWithMask: string;
      const Projects: TDictionary<string, boolean>): boolean;
    function AllIDEsIfEmpty(const aIDENames: TIDENameSet): TIDENameSet;
    function AllPlatformsIfEmpty(const aPlatforms: TPlatformSet): TPlatformSet;
    function GetPrefixedProperties(
      index: TGlobalPrefixedProperties): TArrayOverrideBehavior;
    procedure SetPrefixedProperties(index: TGlobalPrefixedProperties;
      const Value: TArrayOverrideBehavior);
    function FullPathFromConfig(const Entry: string): string;
  public
    constructor Create(const AConfigFolder: string);
    destructor Destroy; override;
    function Folders: IBuildFolders;

    function GetProduct(ProductId: string): TProductConfigDefinition;

    procedure AddExcludedComponent(const Name, ErrorInfo: string);
    procedure AddIncludedComponent(const Name, ErrorInfo: string);
    procedure ReplaceIncludedComponents(const NewComponentCount: integer; const GetItem: TFunc<integer, string>);
    procedure ClearExcludedComponents;
    procedure ClearIncludedComponents;
    function GetExcludedComponents: TEnumerable<string>;
    function GetIncludedComponents: TEnumerable<string>;

    procedure AddAdditionalProductsFolder(const Name, ErrorInfo: string);
    procedure ClearAdditionalProductsFolders;
    function GetAdditionalProductsFolders: TEnumerable<string>;
    function GetAdditionalProductsFoldersCount: integer;
    function GetAllRootFolders: TArray<string>;

    function ReadBoolProperty(const ProductId: string; const PropKey: string; const DefaultValue: boolean): boolean;

    //Remembers the contents of the main config file when loading, so we can detect if another process modified it before we save.
    //Must be called while holding the ConfigProtector lock.
    procedure SetLoadedFile(const FileName: string; const ConfigSource: TConfigSource);
    procedure CheckLoadedFileNotModified(const FileName: string; const aConfigSource: TConfigSource);

    property BuildCores: integer read FBuildCores write FBuildCores;
    property PreventSleep: boolean read FPreventSleep write FPreventSleep;
    property AlternateRegistryKey: string read FAlternateRegistryKey write FAlternateRegistryKey;
    property MaxVersionsPerProduct: integer read FMaxVersionsPerProduct write FMaxVersionsPerProduct;

    property ServerConfig: TServerConfigList read FServerConfig write FServerConfig;

    property GitConfig: TGitConfig read FGitConfig write FGitConfig;
    property SvnConfig: TSvnConfig read FSvnConfig write FSvnConfig;

    property DcuMegafolders: TMegafolderList read FDcuMegafolders;

    //Not an option in the config file, but something you set externally with tms build -unregister
    property Unregistering: boolean read FUnregistering write FUnregistering;

    //not in the config file
    property ForceSkipRegistering: boolean read FForceSkipRegistering write FForceSkipRegistering;

    property PrefixedProperties[index: TGlobalPrefixedProperties]: TArrayOverrideBehavior read GetPrefixedProperties write SetPrefixedProperties;

    property ErrorIfSkipped: boolean read FErrorIfSkipped write FErrorIfSkipped;

    property AutoSnapshotFileNames: TOrderedDictionary<string, string> read FAutoSnapshotFileNames;
    function FullAutoSnapshotFileNames: TArray<string>;
    function FullAutoSnapshotFileName(const i: integer): string;

    property Products: TProductConfigDefinitionDictionary read FProducts;

    function GetWorkingFolder: string;
    function GetFullWorkingFolder: string;
    procedure SetWorkingFolder(const value: string);

    function Verbosity(const ProductId: String; DefaultVerbosity: TVerbosity): TVerbosity;
    function SkipRegistering(const ProductId: String; DefaultValue: integer): integer;
    function SkipRegisteringExt(const ProductId: String; DefaultValue: string): string;
    function DryRun(const ProductId: String): boolean;
    function IsExcluded(const ProductId: String): boolean;
    function IsExcludedWithCommandLine(const ProductId: String): boolean;
    function IsExcludedWithConfig(const ProductId: String): boolean;
    function IsIncluded(const ProductId: String; const IgnoreExcluded: boolean = false): boolean; overload;
    function IsIncluded(const ProductId, Mask: String; const IgnoreExcluded: boolean = false): boolean; overload;
    procedure GetAllCfgDefines(const ProductId: string; out AddDefines, RemoveDefines: TArray<string>);
    function GetDefinesOnlyForProject(const ProductId: string): TArray<string>;
    procedure SetCmdExcludedProjects(const Excluded: TArray<string>);
    function ExcludedMsg(const ProductId, ErrorMessage: string): string;

    function GetIDENames(const ProductId: string): TIDENameSet;
    function GetPlatforms(const dv: TIDEName; const ProductId: string): TPlatformSet;

    function CompilerPath(const ProductId: String; const dv: TIDEName): string;
    function CompilerParameters(const ProductId: String; const dv: TIDEName): string;

    function KeepParallelFolders(const ProductId: String): Boolean;
    function ModifySources(const ProductId: String): Boolean;
    function FileLinkType(const ProductId: String): TFileLinkType;
    function PartialBuilds(const ProductId: String): Boolean;

    function GetNaming(const NamingId: String; const ProjectFilename: string): TNaming;

    function GetSettingsThatNeedRecompile(const ProductId: string): string;

    procedure Validate(const Projects: TDictionary<string, boolean>);

    procedure EnsureAllProducts;
  end;

implementation
uses IOUtils, UTmsBuildSystemUtils, UHasher;

const
  MissingFileHash = 'missing';

function ConfigFileHash(const FileName: string): string;
begin
  if not TFile.Exists(FileName) then exit(MissingFileHash);
  Result := HashFile(FileName);
end;

{ TConfigDefinition }

constructor TConfigDefinition.Create(const AConfigFolder: string);
begin
  FConfigFolder := AConfigFolder;
  FProducts := TProductConfigDefinitionDictionary.Create;
  ExcludedComponents := TOrderedDictionary<string, string>.Create;
  ExcludedComponentsCmd := TOrderedDictionary<string, string>.Create;
  IncludedComponents := TOrderedDictionary<string, string>.Create;
  AdditionalProductsFolders := TOrderedDictionary<string, string>.Create;
  FServerConfig := TServerConfigList.Create;
  Namings := TNamingList.Create;
  FBuildCores := 0; // make it parallel by default
  FPreventSleep := true;
  FMaxVersionsPerProduct := -1;
  FErrorIfSkipped := false;
  FDcuMegafolders := TMegafolderList.Create;
  FAutoSnapshotFileNames := TOrderedDictionary<string, string>.Create;
end;

destructor TConfigDefinition.Destroy;
begin
  FAutoSnapshotFileNames.Free;
  FDcuMegafolders.Free;
  Namings.Free;
  FServerConfig.Free;
  IncludedComponents.Free;
  ExcludedComponents.Free;
  ExcludedComponentsCmd.Free;
  AdditionalProductsFolders.Free;
  FProducts.Free;
  inherited;
end;

function TConfigDefinition.DryRun(const ProductId: String): boolean;
begin
  Result := ReadBoolProperty(ProductId, ConfigKeys.DryRun, false);
end;

procedure TConfigDefinition.EnsureAllProducts;
begin
  if Products.ContainsKey(GlobalProductId) then exit;
  Products.Add(GlobalProductId, TProductConfigDefinition.Create(GlobalProductId));
end;

procedure TConfigDefinition.SetCmdExcludedProjects(
  const Excluded: TArray<string>);
begin
  for var Product in Excluded do ExcludedComponentsCmd.AddOrSetValue(Product, '');
end;

procedure TConfigDefinition.SetLoadedFile(const FileName: string; const ConfigSource: TConfigSource);
begin
  FLoadedFileName[ConfigSource] := TPath.GetFullPath(FileName);
  FLoadedFileHash[ConfigSource] := ConfigFileHash(FLoadedFileName[ConfigSource]);
end;

procedure TConfigDefinition.CheckLoadedFileNotModified(const FileName: string; const aConfigSource: TConfigSource);
begin
  var LoadedFileName := FLoadedFileName[aConfigSource];
  var LoadedFileHash := FLoadedFileHash[aConfigSource];

  //If the config wasn't loaded from this file (like when creating a new default config), there is nothing to check.
  if (LoadedFileName = '') or not SameFileName(LoadedFileName, TPath.GetFullPath(FileName)) then exit;

  if ConfigFileHash(LoadedFileName) <> LoadedFileHash then
    raise Exception.CreateFmt('The file "%s" was modified by another process while this command was running. Run the command again.', [LoadedFileName]);
end;

function TConfigDefinition.Folders: IBuildFolders;
begin
  Result := TBuildFolders.Create(GetFullWorkingFolder);
end;

function TConfigDefinition.FullAutoSnapshotFileNames: TArray<string>;
begin
  Result := nil;
  SetLength(Result, AutoSnapshotFileNames.Count);
  for var i := Low(Result) to High(Result) do
  begin
    Result[i] := FullAutoSnapshotFileName(i);
  end;
end;

function TConfigDefinition.FullPathFromConfig(const Entry: string): string;
begin
  if TPath_IsPathRooted(Entry) then
  begin
    exit(TPath.GetFullPath(Entry));
  end;
  Result := TPath.GetFullPath(TPath.Combine(FConfigFolder, Entry));
end;

function TConfigDefinition.FullAutoSnapshotFileName(const i: integer): string;
begin
  if (i < 0) or (i >= AutoSnapshotFileNames.Count) then raise Exception.Create('Internal error: invalid AutoSnapshotFileNames index.');

  var Entry := AutoSnapshotFileNames.KeyList[i].Trim;
  Result := FullPathFromConfig(Entry);
end;

function TConfigDefinition.AllIDEsIfEmpty(const aIDENames: TIDENameSet): TIDENameSet;
begin
  if AIDENames = [] then exit([Low(TIDEName)..High(TIDEName)]);
  Result := AIDENames;
end;

function TConfigDefinition.GetIDENames(const ProductId: string): TIDENameSet;
begin
  // behavior change: build for all IDEs if nothing is configured. Review this later, but this was changed to
  // allow using Smart Setup without any config file
  var ResultValue := AllIDEsIfEmpty([]);

  Products.BestMatch(ProductId, function(Product: TProductConfigDefinition): boolean
  begin
    if Product.FIdeNamesModified then
    begin
      ResultValue := AllIDEsIfEmpty(Product.FIdeNames); //we override the platform selection completely, it is more intuitive.
      exit(true);
    end;
    Result := false;
  end);
  Result := ResultValue;
end;

function TConfigDefinition.AllPlatformsIfEmpty(const aPlatforms: TPlatformSet): TPlatformSet;
begin
  if aPlatforms = [] then exit([Low(TPlatform)..High(TPlatform)]);
  Result := aPlatforms;
end;

function TConfigDefinition.GetPlatforms(
  const dv: TIDEName; const ProductId: string): TPlatformSet;
begin
  // behavior change: build for all platforms if nothing is configured. Review this later, but this was changed to
  // allow using Smart Setup without any config file
  var ResultValue := AllPlatformsIfEmpty([]);

  Products.BestMatch(ProductId, function(Product: TProductConfigDefinition): boolean
  begin
    if Product.FPlatformsModified then
    begin
      ResultValue := AllPlatformsIfEmpty(Product.FPlatforms); //we override the platform selection completely, it is more intuitive.
      exit(true);
    end;
    Result := false;
  end);

  Result := ResultValue;
end;

procedure TConfigDefinition.GetAllCfgDefines(
  const ProductId: string; out AddDefines, RemoveDefines: TArray<string>);
begin
  //Defines are case-insensitive in Delphi, so "Foo" and "FOO" are the same define. The last value set wins.
  var Defines := TDictionary<string, boolean>.Create(TIStringComparer.Ordinal);
  try
    Products.LoopOverAllMatches(ProductId, procedure(Product: TProductConfigDefinition)
      begin
        for var s in Product.CfgDefines.Keys do Defines.AddOrSetValue(s, Product.CfgDefines[s]);
      end);

    var AddList := TList<string>.Create;
    var RemoveList := TList<string>.Create;
    try
      for var Def in Defines do
      begin
        if Def.Value then AddList.Add(Def.Key) else RemoveList.Add(Def.Key);
      end;

      //We'll sort them to avoid returning always different values as this is a dictionary.
      AddList.Sort;
      RemoveList.Sort;
      AddDefines := AddList.ToArray;
      RemoveDefines := RemoveList.ToArray;
    finally
      RemoveList.Free;
      AddList.Free;
    end;
  finally
    Defines.Free;
  end;

end;

function TConfigDefinition.GetDefinesOnlyForProject(
  const ProductId: string): TArray<string>;
begin
  Result := nil;
  var Product: TProductConfigDefinition;
  if Products.TryGetValue(ProductId, Product) then
  begin
    //Both added and removed defines, so we can warn about typos in either.
    Result := Product.CfgDefines.Keys.ToArray;
  end;

  //We'll sort them to avoid returning always different values as this is a dictionary.
  if Result <> nil then TArray.Sort<string>(Result);
end;

procedure CheckSameDrive(First, Second, ErrorInfo: string);
begin
{$IFDEF MSWINDOWS}
    //The renaming trick that requires us to have all projects in the same drive only applies to Windows.
  var FirstDrive := ExtractFileDrive(First);
  var SecondDrive := ExtractFileDrive(Second);
  if not SameText(FirstDrive, SecondDrive) then raise Exception.Create('The additional products folder "' + Second
       + '" is in a different disk than the root folder.("' + First + '").'
       + 'TMS Smart setup requires all projects to be in the same physical drive.' + ErrorInfo);

{$ENDIF}
end;

function TConfigDefinition.GetAllRootFolders: TArray<string>;
begin
  var ResultList := TList<string>.Create;
  try
    var FullRoot := IncludeTrailingPathDelimiter(TPath.GetFullPath(Folders.RootFolder));
    var FullConf := IncludeTrailingPathDelimiter(TPath.GetFullPath(FConfigFolder));
    ResultList.Add(FullRoot);
    if FullRoot <> FullConf then ResultList.Add(FullConf);


    for var root in AdditionalProductsFolders do
    begin
      AddPathsWithWildcards(ResultList, TPath.GetFullPath(TPath.Combine(FConfigFolder, root.Key)), root.Value,
        CheckSameDrive);
    end;

    Result := ResultList.ToArray;
  finally
    ResultList.Free;
  end;
end;

function TConfigDefinition.GetPrefixedProperties(
  index: TGlobalPrefixedProperties): TArrayOverrideBehavior;
begin
  Result := FPrefixedProperties[index];
end;

function TConfigDefinition.GetNaming(const NamingId,
  ProjectFilename: string): TNaming;
begin
  Result := Namings.GetNaming(NamingId, Folders.RootFolder, ProjectFilename);
end;

function TConfigDefinition.GetProduct(
  ProductId: string): TProductConfigDefinition;
begin
  if (Products.TryGetValue(ProductId, Result)) then exit;
  Result := TProductConfigDefinition.Create(ProductId);
  Products.Add(ProductId, Result);
end;


function TConfigDefinition.GetSettingsThatNeedRecompile(
  const ProductId: string): string;
begin
  var ResultValue := AlternateRegistryKey;
  Products.LoopOverAllMatches(ProductId, procedure(Product: TProductConfigDefinition)
  begin
    ResultValue := ResultValue + '|' + GetSingleSettingsThatNeedRecompile(Product);
  end);
  Result := ResultValue;
end;

function TConfigDefinition.GetSingleSettingsThatNeedRecompile(
  const Product: TProductConfigDefinition): string;
begin
   Result := Product.ListDefines;
   var DebugDcus: boolean;
   // an optimization would be to not rebuild everything if debug dcus changed.
   // but it is complex to do, and changing between compiling with debug and without shouldn't be common.
   if not Product.BoolProperties.TryGetValue(ConfigKeys.DebugDcus, DebugDcus) then DebugDcus := false;
   Result := Result + '~' + BoolToStr(DebugDcus);

end;

function TConfigDefinition.IsExcludedWithConfig(const ProductId: String): boolean;
begin
  for var ExcludedId in ExcludedComponents.Keys do
    if MatchesMask(ProductId, ExcludedId) then
      Exit(True);

  Exit(False);
end;

function TConfigDefinition.IsExcludedWithCommandLine(const ProductId: String): boolean;
begin
  for var ExcludedId in ExcludedComponentsCmd.Keys do
    if MatchesMask(ProductId, ExcludedId) then
      Exit(True);

  Exit(False);
end;

function TConfigDefinition.IsExcluded(const ProductId: String): boolean;
begin
  if IsExcludedWithConfig(ProductId) then
      Exit(True);
  if IsExcludedWithCommandLine(ProductId) then
      Exit(True);

  Exit(False);
end;

function TConfigDefinition.ExcludedMsg(const ProductId, ErrorMessage: string): string;
begin
  if IsExcludedWithCommandLine(ProductId) then exit(Format(ErrorMessage, [ProductId]) + ' because it was excluded in the command line');
  if IsExcludedWithConfig(ProductId) then exit(Format(ErrorMessage, [ProductId]) + ' because it is in the "excluded products" section of tms.config.yaml');
  Result := '';
end;


function TConfigDefinition.IsIncluded(const ProductId: String; const IgnoreExcluded: boolean): boolean;
begin
  if not IgnoreExcluded and IsExcluded(ProductId) then
      Exit(False);

  if IncludedComponents.Count = 0 then
    Exit(True);

  Result := False;
  for var IncludedId in IncludedComponents.Keys do
    if MatchesMask(ProductId, IncludedId) then
      Exit(True);
end;

function TConfigDefinition.IsIncluded(const ProductId, Mask: String; const IgnoreExcluded: boolean): boolean;
begin
  //For tms update, we will come with an empty mask here if the user didn't set one (just run "tms update")
  //We will then use the included products.
  if Mask = '' then exit(IsIncluded(ProductId, IgnoreExcluded));

  if not MatchesMask(ProductId, Mask) then exit(false);
  if not IgnoreExcluded and IsExcluded(ProductId) then Exit(False);

  //We don't check included products when using masks
   Exit(true);
end;

procedure TConfigDefinition.ClearAdditionalProductsFolders;
begin
  AdditionalProductsFolders.Clear;
end;

procedure TConfigDefinition.ClearExcludedComponents;
begin
  ExcludedComponents.Clear;
end;

procedure TConfigDefinition.ClearIncludedComponents;
begin
  IncludedComponents.Clear;
end;

function TConfigDefinition.CompilerPath(const ProductId: String; const dv: TIDEName): string;
begin
  Result := ReadStringProperty(ProductId, ConfigKeys.CompilerPath + IDEId[dv], '').Trim;
  if Result = '' then exit;

  Result := FullPathFromConfig(Result); //relative to where config is, not to working folder.

end;

function TConfigDefinition.KeepParallelFolders(const ProductId: String): Boolean;
begin
  Result := ReadBoolProperty(ProductId, ConfigKeys.KeepParallelFolders, false);
end;

function TConfigDefinition.FileLinkType(const ProductId: String): TFileLinkType;
begin
  var UseSymLinks := ReadBoolProperty(ProductId, ConfigKeys.SymLinks, false);
  if UseSymLinks then Result := TFileLinkType.SymLink else Result := TFileLinkType.HardLink;
  
end;


function TConfigDefinition.ModifySources(const ProductId: String): Boolean;
begin
  Result := ReadBoolProperty(ProductId, ConfigKeys.ModifySources, false);
end;

function TConfigDefinition.PartialBuilds(const ProductId: String): Boolean;
begin
  Result := ReadBoolProperty(ProductId, ConfigKeys.PartialBuilds, false);
end;

function TConfigDefinition.CompilerParameters(const ProductId: String; const dv: TIDEName): string;
begin
  Result := ReadStringProperty(ProductId, ConfigKeys.CompilerParameters + IDEId[dv], '');
end;

function TConfigDefinition.ReadBoolProperty(const ProductId, PropKey: string;
  const DefaultValue: boolean): boolean;
begin
  var ResultValue := DefaultValue;
  MonitorEnter(Products);
  try
    Products.BestMatch(ProductId, function(Product: TProductConfigDefinition): boolean
    begin
      var LocalResultValue: boolean;
      Result := Product.BoolProperties.TryGetValue(PropKey, LocalResultValue);
      if Result then ResultValue := LocalResultValue;

    end);
  finally
    MonitorExit(Products);
  end;

  Result := ResultValue;
end;

function TConfigDefinition.ReadIntProperty(const ProductId, PropKey: string;
  const DefaultValue: integer): integer;
begin
  var ResultValue := DefaultValue;
  MonitorEnter(Products);
  try
    Products.BestMatch(ProductId, function(Product: TProductConfigDefinition): boolean
    begin
      var LocalResultValue: integer;
      Result := Product.IntProperties.TryGetValue(PropKey, LocalResultValue);
      if Result then ResultValue := LocalResultValue;

    end);
  finally
    MonitorExit(Products);
  end;

  Result := ResultValue;
end;

function TConfigDefinition.ReadStringProperty(const ProductId, PropKey,
  DefaultValue: string): string;
begin
  var ResultValue := DefaultValue;
  MonitorEnter(Products);
  try
    Products.BestMatch(ProductId, function(Product: TProductConfigDefinition): boolean
    begin
      var LocalResultValue: string;
      Result := Product.StringProperties.TryGetValue(PropKey, LocalResultValue);
      if Result then ResultValue := LocalResultValue;
      
    end);
  finally
    MonitorExit(Products);
  end;

  Result := ResultValue;
end;

procedure TConfigDefinition.ReplaceIncludedComponents(
  const NewComponentCount: integer; const GetItem: TFunc<integer, string>);
begin
  ClearIncludedComponents;
  for var i := 0 to NewComponentCount - 1 do
  begin
    AddIncludedComponent(GetItem(i), '');
  end;
end;

procedure TConfigDefinition.SetPrefixedProperties(index: TGlobalPrefixedProperties;
  const Value: TArrayOverrideBehavior);
begin
  FPrefixedProperties[index] := value;
end;

function TConfigDefinition.SkipRegistering(const ProductId: String;
  DefaultValue: integer): integer;
begin
  Result := ReadIntProperty(ProductId, ConfigKeys.SkipRegister, DefaultValue);
end;

function TConfigDefinition.SkipRegisteringExt(const ProductId: String;
  DefaultValue: string): string;
begin
  Result := ReadStringProperty(ProductId, ConfigKeys.SkipRegisterExt, DefaultValue);
end;

function TConfigDefinition.Match(const IdWithMask: string; const Projects: TDictionary<string, boolean>): boolean;
begin
  for var p in Projects.Keys do if MatchesMask(p, IdWithMask) then exit(true);
  Result := false;
end;

function TConfigDefinition.GetWorkingFolder: string;
begin
  FWorkingFolderUsed := true;
  Result := FWorkingFolder;
end;

function TConfigDefinition.GetFullWorkingFolder: string;
begin
  FWorkingFolderUsed := true;
  if (FWorkingFolder.Trim = '') then exit(FConfigFolder);
  Result := FullPathFromConfig(FWorkingFolder);
end;

procedure TConfigDefinition.SetWorkingFolder(const value: string);
begin
  //Make sure we don't try to change MetaDataFolders after we read the value.
  if FWorkingFolderUsed then raise Exception.Create('Internal error: Attempting to modify MetaData folders after they have been used.');
  FWorkingFolder := value;
end;

procedure TConfigDefinition.Validate(const Projects: TDictionary<string, boolean>);
begin
  for var p in Products.Values do
  begin
    if p.IsGlobal then continue;

    if not Match(p.ProductId, Projects) then
    begin
      Logger.Info('WARNING: The project "' + p.ProductId
      + '" was not found. Verify there are no typos. ' + p.CreatedBy);
    end;
  end;

  for var p in IncludedComponents do
  begin
    if not Match(p.Key, Projects) then
    begin
      Logger.Info('WARNING: The project "' + p.Key
      + '" in the section "included products" was not found. Verify there are no typos. ' + p.Value);
    end;
  end;

  for var p in ExcludedComponents do
  begin
    if not Match(p.Key, Projects) then
    begin
      Logger.Info('WARNING: The project "' + p.Key
      + '" in the section "excluded products" was not found. Verify there are no typos. ' + p.Value);
    end;
  end;

end;

function TConfigDefinition.Verbosity(const ProductId: String; DefaultVerbosity: TVerbosity): TVerbosity;
begin
  Result := TVerbosity(ReadIntProperty(ProductId, ConfigKeys.Verbosity, Ord(DefaultVerbosity)));
end;

procedure TConfigDefinition.AddAdditionalProductsFolder(const Name,
  ErrorInfo: string);
begin
  AdditionalProductsFolders.AddOrSetValue(Name, ErrorInfo);
end;

function TConfigDefinition.GetAdditionalProductsFolders: TEnumerable<string>;
begin
  Result := AdditionalProductsFolders.Keys;
end;

function TConfigDefinition.GetAdditionalProductsFoldersCount: integer;
begin
  Result := AdditionalProductsFolders.Count;
end;

procedure TConfigDefinition.AddExcludedComponent(const Name, ErrorInfo: string);
begin
  ExcludedComponents.AddOrSetValue(Name, ErrorInfo);
end;

procedure TConfigDefinition.AddIncludedComponent(const Name, ErrorInfo: string);
begin
  IncludedComponents.AddOrSetValue(Name, ErrorInfo);
end;

function TConfigDefinition.GetExcludedComponents: TEnumerable<string>;
begin
  Result := ExcludedComponents.Keys;
end;

function TConfigDefinition.GetIncludedComponents: TEnumerable<string>;
begin
  Result := IncludedComponents.Keys;
end;

{ TProductConfigDefinitionDictionary }

constructor TProductConfigDefinitionDictionary.Create;
begin
  inherited Create([doOwnsValues]);
end;

procedure TProductConfigDefinitionDictionary.BestMatch(const ProductId: string;
  const IfMatched: TFunc<TProductConfigDefinition, boolean>);
begin
  var Product: TProductConfigDefinition;

  //Always first see if an exact match.
  if TryGetValue(ProductId, Product) then
  begin
    if IfMatched(Product) then exit;
  end;

  //If no exact match, try wildcards
  var PartialMatches := TList<string>.Create;
  try
    for var ProductKey in Keys do
    begin
      if MatchesMask(ProductId, ProductKey) and (ProductId <> ProductKey) then PartialMatches.Add(ProductKey);
    end;

    //Sort them by length descending. So tms.biz.* is evaluated before tms.* in case you have both.
    //This is not perfect, as you could have more complex wildcards and not necessarily the longest is the
    //preferred match, but there is no other good criteria either. In most cases this should work.
    var WildcardComparer: IComparer<string> := TDelegatedComparer<string>.Create(
      function(const Left, Right: string): integer
      begin
        if Left.Length < Right.Length then
          Result := 1
        else if Left.Length > Right.Length then
          Result := -1
        else
          Result := 0;
      end);
    PartialMatches.Sort(WildcardComparer);

    for var Matched in PartialMatches do
    begin
      if IfMatched(Self[Matched]) then exit;
    end;

  finally
    PartialMatches.Free;
  end;


  //Last, try global config.
  if TryGetValue(GlobalProductId, Product) then
  begin
    if IfMatched(Product) then exit;
  end;
end;

procedure TProductConfigDefinitionDictionary.LoopOverAllMatches(
  const ProductId: string; const IfMatched: TProc<TProductConfigDefinition>);
begin
  var ProductNames := Self.Keys.ToArray;
  //See comments in WildcardComparer for method BestMatch
  var WildcardComparer: IComparer<string> := TDelegatedComparer<string>.Create(
    function(const Left, Right: string): integer
    begin
      if Left = Right then exit(0);
      if Left = GlobalProductId then exit(-1);
      if Right = GlobalProductId then exit(1);
      if Left = ProductId then exit(1);
      if Right = ProductId then exit(-1);

      if Left.Length = Right.Length then exit(CompareStr(Left, Right));

      exit (Left.Length - Right.Length);
    end);


  TArray.Sort<string>(ProductNames, WildcardComparer);

  for var Product in ProductNames do
  begin
    if MatchesMask(ProductId, Product) or (Product = GlobalProductId) then IfMatched(Self[Product]);
  end;
end;

{ TProductConfigDefinition }

procedure TProductConfigDefinition.SetBool(const v: string; const i: boolean);
begin
  BoolProperties.AddOrSetValue(v, i);
end;

procedure TProductConfigDefinition.SetInt(const v: string; const i: integer);
begin
  IntProperties.AddOrSetValue(v, i);
end;

procedure TProductConfigDefinition.SetString(const v, i: string);
begin
  StringProperties.AddOrSetValue(v, i);
end;

function TProductConfigDefinition.GetBool(const v: string; const DefaultValue: boolean): boolean;
begin
  if not BoolProperties.TryGetValue(v, Result) then exit(DefaultValue);
end;

function TProductConfigDefinition.GetInt(const v: string; const DefaultValue: integer): integer;
begin
  if not IntProperties.TryGetValue(v, Result) then exit(DefaultValue);
end;

function TProductConfigDefinition.GetString(const v: string; const DefaultValue: string): string;
begin
  if not StringProperties.TryGetValue(v, Result) then exit(DefaultValue);
end;

function TProductConfigDefinition.HasBool(const v: string): boolean;
begin
  Result := BoolProperties.ContainsKey(v);
end;

function TProductConfigDefinition.HasInt(const v: string): boolean;
begin
  Result := IntProperties.ContainsKey(v);
end;

function TProductConfigDefinition.HasString(const v: string): boolean;
begin
  Result := StringProperties.ContainsKey(v);
end;

procedure TProductConfigDefinition.RemoveBool(const v: string);
begin
  BoolProperties.Remove(v);
end;

procedure TProductConfigDefinition.RemoveInt(const v: string);
begin
  IntProperties.Remove(v);
end;

procedure TProductConfigDefinition.RemoveString(const v: string);
begin
  StringProperties.Remove(v);
end;

function TProductConfigDefinition.IsGlobal: boolean;
begin
  Result := ProductId = GlobalProductId;
end;

procedure TProductConfigDefinition.SetIDEName(const dv: TIDEName;
  const Include: boolean);
begin
  if Include then
    FIdeNames := FIdeNames + [dv]
  else
    FIdeNames := FIdeNames - [dv];
  FIdeNamesModified := True;
end;

procedure TProductConfigDefinition.SetPlatform(const dp: TPlatform;
  const Include: boolean);
begin
  if Include then
    FPlatforms := FPlatforms + [dp]
  else
    FPlatforms := FPlatforms - [dp];
  FPlatformsModified := True;
end;

procedure TProductConfigDefinition.SetPrefixedProperties(
  index: TProductPrefixedProperties; const Value: TArrayOverrideBehavior);
begin
  FPrefixedProperties[index] := value;
end;

procedure TProductConfigDefinition.ClearCfgDefines;
begin
  FCfgDefines.Clear;
end;

procedure TProductConfigDefinition.ClearIDENames;
begin
  FIdeNames := [];
  FIdeNamesModified := True;
end;

procedure TProductConfigDefinition.ClearPlatforms;
begin
  FPlatforms := [];
  FPlatformsModified := True;
end;

function TProductConfigDefinition.GetIDENames: TIDENameSet;
begin
  Result := FIdeNames;
end;

function TProductConfigDefinition.GetPlatforms: TPlatformSet;
begin
  Result := FPlatforms;
end;


function TProductConfigDefinition.GetPrefixedProperties(
  index: TProductPrefixedProperties): TArrayOverrideBehavior;
begin
  Result := FPrefixedProperties[index];
end;

procedure TProductConfigDefinition.AddCfgDefine(const def, LineInfo: string);
begin
  CfgDefines.Add(def, true);
end;

procedure TProductConfigDefinition.RemoveCfgDefine(const def, LineInfo: string);
begin
  CfgDefines.Add(def, false);
end;

constructor TProductConfigDefinition.Create(const aProductId: string);
begin
  inherited Create;
  FProductId := aProductId;
  StringProperties := TDictionary<string, string>.Create;
  BoolProperties := TDictionary<string, boolean>.Create;
  IntProperties := TDictionary<string, integer>.Create;
  FCfgDefines := TOrderedDictionary<string, boolean>.Create;
end;

destructor TProductConfigDefinition.Destroy;
begin
  BoolProperties.Free;
  StringProperties.Free;
  IntProperties.Free;
  FCfgDefines.Free;
  inherited;
end;

function TProductConfigDefinition.ListDefines: string;
begin
  var Defs := CfgDefines.Keys.ToArray;
  TArray.Sort<string>(Defs);
  //Removed defines get a "-" prefix, so switching a define from true to false changes the result and forces a rebuild.
  for var i := 0 to High(Defs) do
  begin
    if not CfgDefines[Defs[i]] then Defs[i] := '-' + Defs[i];
  end;
  Result := String.Join(', ', Defs);
end;

{ TSkipRegistering }

constructor TSkipRegistering.Create(const AOptions: TSkipRegisteringSet);
begin
  FOptions := AOptions;
end;

function TSkipRegistering.Help: boolean;
begin
  Result := TSkipRegisteringOptions.Help in FOptions;
end;

function TSkipRegistering.Packages: boolean;
begin
  Result := TSkipRegisteringOptions.Packages in FOptions;
end;

function TSkipRegistering.StartMenu: boolean;
begin
  Result := TSkipRegisteringOptions.StartMenu in FOptions;
end;

function TSkipRegistering.ToInteger: integer;
begin
  Result := Byte(FOptions);
end;

function TSkipRegistering.ToSkippedString: string;
begin
  Result := '';
  for var Option := Low(TSkipRegisteringOptions) to High(TSkipRegisteringOptions) do
  begin
    if Option in FOptions then
    begin
      if Result <> '' then Result := Result + ', ';
      Result := Result + TSkipRegisteringName[Option];
    end;
  end;
end;

function TSkipRegistering.ToIncludedString: string;
begin
  Result := '';
  for var Option := Low(TSkipRegisteringOptions) to High(TSkipRegisteringOptions) do
  begin
    if not(Option in FOptions) then
    begin
      if Result <> '' then Result := Result + ', ';
      Result := Result + TSkipRegisteringName[Option];
    end;
  end;
end;

function TSkipRegistering.WebCore: boolean;
begin
  Result := TSkipRegisteringOptions.WebCore in FOptions;
end;

function TSkipRegistering.WindowsPath: boolean;
begin
  Result := TSkipRegisteringOptions.WindowsPath in FOptions;
end;

function TSkipRegistering.Registry: boolean;
begin
  Result := TSkipRegisteringOptions.Registry in FOptions;
end;

function TSkipRegistering.FileLinks: boolean;
begin
  Result := TSkipRegisteringOptions.FileLinks in FOptions;
end;

class function TSkipRegistering.FromInteger(
  const AOptions: Integer): TSkipRegistering;
begin
  Result := TSkipRegistering.Create(TSkipRegisteringSet(byte(AOptions)));
end;

class function TSkipRegistering.All: TSkipRegistering;
begin
  Result := TSkipRegistering.Create([Low(TSkipRegisteringOptions)..High(TSkipRegisteringOptions)]);
end;

class function TSkipRegistering.None: TSkipRegistering;
begin
  Result := TSkipRegistering.Create([]);
end;

{ TServerConfigList }

procedure TServerConfigList.AddServer(const ServerConfig: TServerConfig);
begin
  if FindServer(ServerConfig.Name) >= 0 then raise Exception.Create('The server ' + ServerConfig.Name + ' was already added');

  SetLength(Servers, Length(Servers) + 1);
  Servers[Length(Servers) - 1] := ServerConfig;
end;

procedure TServerConfigList.ClearServers;
begin
  SetLength(Servers, Length(TServerConfig.BuiltinServers));
end;

constructor TServerConfigList.Create;
begin
  SetLength(Servers, Length(TServerConfig.BuiltinServers));
  for var i := Low(TServerConfig.BuiltinServers) to High(TServerConfig.BuiltinServers) do
  begin
    Servers[i] := TServerConfig.CreateInternalServer(TServerConfig.BuiltinServers[i]);
  end;
end;

destructor TServerConfigList.Destroy;
begin
  inherited;
end;

function TServerConfigList.FindServer(const Name: string): integer;
begin
  for var i := 0 to ServerCount - 1 do
  begin
    var Server := GetServer(i);
    if SameText(Server.Name.Trim, Name.Trim) then exit(i);
  end;

  Result := -1;
end;

function TServerConfigList.GetServer(const index: integer): TServerConfig;
begin
  if (Index < 0) or (Index >= Length(Servers)) then raise Exception.Create('Invalid index for server: ' + IntToStr(index));

  Result := Servers[index];
end;

function TServerConfigList.GetServer(const name: string): TServerConfig;
begin
  Result := GetServer(FindServer(name));
end;

function TServerConfigList.EnsureServer(const aName: string): integer;
begin
  Result := FindServer(aName);
  if Result >= 0 then exit;

  AddServer(TServerConfig.Create(aName, TServerType.ZipFile, '', true));
  Result := Length(Servers) - 1;
end;

procedure TServerConfigList.RemoveServer(const index: integer);
begin
  if index < Length(TServerConfig.BuiltinServers) then raise Exception.Create('Cannot remove a built-in server. Disable it instead.');

  for var i := index to Length(Servers) - 2 do
  begin
    Servers[i] := Servers[i + 1];
  end;
  SetLength(Servers, Length(Servers) - 1);
end;

function TServerConfigList.ServerCount: integer;
begin
  exit(Length(Servers));
end;

procedure TServerConfigList.SetInfo(const index: integer;
  const Action: TVarProc<TServerConfig>);
begin
  var Server := GetServer(index);
  Action(Server);
  Servers[index] := Server;
end;

{ TServerConfig }
constructor TServerConfig.CreateInternalServer(const aName: string);
begin
  if SameText(aName, 'tms') then
  begin
    name := 'tms';
    Url := TMSUrl;
    ServerType := TServerType.Api;
    Enabled := true;
  end
  else if SameText(aName, 'community') then
  begin
    name := 'community';
    Url := GitHubUrl;
    ServerType := TServerType.ZipFile;
    Enabled := false;
  end
  else raise Exception.Create('The name ' + aName + ' is not a valid internal name.');

end;

constructor TServerConfig.Create(const aName: string;
  const aServerType: TServerType; const aUrl: string;
  const aEnabled: boolean; const aAllowInsecureConnections: boolean = false);
begin
  Name := aName.Trim;
  ServerType := aServerType;
  Url := aUrl;
  Enabled := aEnabled;
  AllowInsecureConnections := aAllowInsecureConnections;
end;

function TServerConfig.IsReservedName: boolean;
begin
  Result := IsReservedName(Name);
end;

class function TServerConfig.IsReservedName(const aName: string): boolean;
begin
  for var server in BuiltinServers do if SameText(aName.Trim, server) then exit(true);
  Result := false;
end;

class function TServerConfig.ServerTypeFromString(
  const value: string; const ExtraInfo: string = ''): TServerType;
begin
 var s1 := AnsiLowerCase(value.Trim);
 if (s1 = 'api') then exit(TServerType.Api);
 if (s1 = 'zipfile') then exit(TServerType.ZipFile);

 raise Exception.Create('"' + value + '" is not a valid Server Type value. It must be "api" or "zipfile".' + ExtraInfo);

end;

function TServerConfig.ServerTypeString: string;
begin
  case ServerType of
    TServerType.Api: exit('api');
    TServerType.ZipFile: exit('zipfile');
  end;

  raise Exception.Create('Invalid Server Type.');
end;

class function TServerConfig.TryValidateUrlScheme(const aUrl: string; const aServerType: TServerType;
  const aAllowInsecureConnections: boolean; const aServerName: string; out ErrorMessage: string): boolean;
begin
  Result := true;
  var Url := aUrl.Trim;
  var ForServer := '';
  if aServerName <> '' then ForServer := ' for server "' + aServerName + '"';

  if Url.StartsWith('https://', true) then exit;

  if Url.StartsWith('file://', true) then
  begin
    if aServerType = TServerType.ZipFile then exit;
    ErrorMessage := 'Invalid URL "' + aUrl + '"' + ForServer +
      ': file:// URLs are only allowed for servers of type "zipfile".';
    exit(false);
  end;

  if Url.StartsWith('http://', true) then
  begin
    if aAllowInsecureConnections then exit;
    ErrorMessage := 'Refusing http:// URL "' + aUrl + '"' + ForServer +
      '. Use https:// instead, or, if you trust the network and cannot use https://, ' +
      'set "allow insecure connections: true" for this server in tms.config.yaml.';
    exit(false);
  end;

  ErrorMessage := 'Unsupported URL scheme in "' + aUrl + '"' + ForServer +
    '. Only https:// (always), file:// (for zipfile servers) and http:// (when "allow insecure connections" is true) are accepted.';
  exit(false);
end;

class procedure TServerConfig.ValidateUrlScheme(const aUrl: string; const aServerType: TServerType;
  const aAllowInsecureConnections: boolean; const aServerName: string = '');
begin
  var ErrorMessage := '';
  if not TryValidateUrlScheme(aUrl, aServerType, aAllowInsecureConnections, aServerName, ErrorMessage)
    then raise Exception.Create(ErrorMessage);


end;
end.
