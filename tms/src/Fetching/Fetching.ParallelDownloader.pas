unit Fetching.ParallelDownloader;

{$I ../../tmssetup.inc}

interface

uses
{$IFDEF MSWINDOWS}
  WinApi.Windows,
{$ENDIF}
  System.SysUtils, System.Threading, System.DateUtils, UAppTerminated, URepositoryManager,
  Fetching.ParallelProjectInfo, Fetching.InfoFile, Fetching.FetchItem, Fetching.InstallInfo,
  UConfigFolders, UGenericDecompressor, Deget.Version;

type
  TParallelDownloader = class
  private
    ProcessedSteps: Integer;
    ParallelProjects: TParallelProjectInfoList;
    Items: TFetchItems;
    Repo: TRepositoryManager;
    LastTime: TDateTime;
    Folders: IBuildFolders;
    SkipExtraction: boolean;
    procedure SetupLogger(TotalSteps: Integer);
    procedure FetchOneProject(const FetchItem: TFetchItem);
    procedure DownloadAndUnzip(const FetchItem: TFetchItem);
    class procedure CreateInstallInfoFile(const Folder, RootFolder, TextFileTempFolder: string; const ProductId: string; const Version: TLenientVersion; const Server: string); static;
    function DownloadFile(Info: TDownloadInfo; const FileNameOnDisk: string; out DownloadFormat: TDownloadFormat): string;
    function FindFile(const FileNameWithoutExtension: string; const FetchItemFileHash: string): string;

  public
    constructor Create(AItems: TFetchItems; ARepo: TRepositoryManager; AFolders: IBuildFolders; ASkipExtraction: boolean);
    destructor Destroy; override;
    procedure Fetch;

    class procedure ExtractFile(const Folders: IBuildFolders; const ZipFileName: string;
      const DownloadFormat: TDownloadFormat; const ProductId: string;
      const Version: TLenientVersion; const Server: string); static;  end;

implementation
uses
  ULogger, UMultiLogger, System.Zip, Fetching.OfflineHTTPClient, System.Generics.Collections, UTmsBuildSystemUtils,
  System.Classes, System.IOUtils, UHasher, Downloads.FileNameManager,
{$IFDEF POSIX}
  Posix.UniStd, Posix.Stdio,
{$ENDIF}
  Commands.GlobalConfig, Decompressor.ZSTD;



{ TParallelDownloader }

constructor TParallelDownloader.Create(AItems: TFetchItems; ARepo: TRepositoryManager; AFolders: IBuildFolders; ASkipExtraction: boolean);
begin
  inherited Create;
  Items := AItems;
  Repo := ARepo;
  ParallelProjects := TParallelProjectInfoList.Create;
  Folders := AFolders;
  SkipExtraction := ASkipExtraction;
end;

destructor TParallelDownloader.Destroy;
begin
  Logger.ResetPercentAction;
  ParallelProjects.Free;
  inherited;
end;

procedure TParallelDownloader.SetupLogger(TotalSteps: Integer);
begin
  Logger.SetPercentAction(
    function: integer
    begin
      if (TotalSteps = 0) or (ProcessedSteps > TotalSteps) then
        Exit(-1);
      Result := (ProcessedSteps * 100) div TotalSteps;
    end);
end;

procedure TParallelDownloader.Fetch;
begin
  var TotalSteps := 0;
  for var FetchItem in Items do
    if FetchItem.Status = TFetchStatus.Outdated then
    begin
      FetchOneProject(FetchItem);
      Inc(TotalSteps, 100);
    end;

  SetupLogger(TotalSteps);
  try
    LastTime := Now;
    ParallelProjects.Run;
    Logger.Info('Download tasks finished');
  finally
    Logger.ResetPercentAction;
    Logger.Info(Format('Total: %d, Processed: %d', [TotalSteps, ProcessedSteps]));
  end;
end;

procedure TParallelDownloader.FetchOneProject(const FetchItem: TFetchItem);
begin
  ParallelProjects.Add(FetchItem.ProductId, TParallelProjectInfo.Create);
  ParallelProjects.SetRun(FetchItem.ProductId,
    procedure
    begin
      FetchItem.Status := TFetchStatus.Failed;
      Logger.StartSection(TMessageType.Fetch, FetchItem.UniqueName);
      try
        CheckAppTerminated;
        DownloadAndUnzip(FetchItem);
      except
        on ex: Exception do
        begin
          FetchItem.Status := TFetchStatus.Failed;
          Logger.Error(Format('Error downloading %s: %s', [FetchItem.ProductId, ex.Message]));
        end;
      end;
      Logger.FinishSection(TMessageType.Fetch, FetchItem.Status = TFetchStatus.Failed);
    end);
end;

class procedure TParallelDownloader.CreateInstallInfoFile(const Folder, RootFolder, TextFileTempFolder: string; const ProductId: string; const Version: TLenientVersion; const Server: string);
begin
  //pinned must be false when downloading new products
  TFetchInfoFile.SaveInFolder(Folder, RootFolder, TextFileTempFolder, ProductId, Version, Server, false);
end;

function TParallelDownloader.FindFile(const FileNameWithoutExtension: string; const FetchItemFileHash: string): string;
begin
  Result := '';

  for var DownloadFormat := Low(TDownloadFormat) to High(TDownloadFormat) do
  begin
    var ext := DownloadFormatExtension[DownloadFormat];

    for var Folder in [Folders.DownloadsFolder, Folders.OldDownloadsFolder] do
    begin
      var FileName := CombinePath(Folder, FileNameWithoutExtension + ext);
      if TFile.Exists(FileName) then
      begin
        var ExistingFileHash := HashFile(FileName);
        if (ExistingFileHash = FetchItemFileHash) then exit(FileName);  //If hash doesn't match, corrupt, redownload.
      end;
    end;
  end;
end;

class procedure TParallelDownloader.ExtractFile(const Folders: IBuildFolders; const ZipFileName: string;
  const DownloadFormat: TDownloadFormat; const ProductId: string; const Version: TLenientVersion; const Server: string);
begin
    var ProductsTempFolder := Folders.ProductsTempFolder;
    //var FileName := TDownloadFileName.GenerateFileName(ProductId, Version);
    //var ExtractFolder := CombinePath(ProductsTempFolder, FileName);
    var ExtractFolder := CombinePath(ProductsTempFolder, GuidToStringN(TGUID.NewGuid)); //using the actual name can get too long
    if TDirectory.Exists(ExtractFolder) then
      TDirectory.Delete(ExtractFolder, True);

    TBundleDecompressor.ExtractCompressedFile(ZipFileName, ExtractFolder, DownloadFormat);
    CreateInstallInfoFile(ExtractFolder, Folders.RootFolder, Folders.TextFileTempFolder, ProductId, Version, Server);

    var FinalFolder := CombinePath(Folders.ProductsFolder, ProductId);
    DeleteFolderMovingToLocked(Folders.LockedFilesFolder, FinalFolder, true);
    RenameAndCheckFolder(ExtractFolder, FinalFolder);
    Logger.Info('Extracted ' + TPath.GetFileName(ZipFileName));

end;

procedure TParallelDownloader.DownloadAndUnzip(const FetchItem: TFetchItem);
begin
  // Check if the file is already locally downloaded, without hitting the server
  TDirectory_CreateDirectory(Folders.DownloadsFolder);
  
  var DownloadInfo: TDownloadInfo;
  var HasDownloadInfo := false;
  if FetchItem.FileHash = '' then
  begin
    DownloadInfo := Repo.GetDownloadInfo(FetchItem.ProductId, FetchItem.Version);
    FetchItem.FileHash := DownloadInfo.FileHash;
    HasDownloadInfo := true;
  end;

  var ExistingFileName := FindFile(FetchItem.UniqueName, FetchItem.FileHash);

  var DownloadFormat := TDownloadFormat.Unknown;
  if ExistingFileName = '' then
  begin
    if not HasDownloadInfo then DownloadInfo := Repo.GetDownloadInfo(FetchItem.ProductId, FetchItem.Version);
    ExistingFileName := DownloadFile(DownloadInfo, CombinePath(Folders.DownloadsFolder, FetchItem.UniqueName), DownloadFormat);
  end
  else
  begin
    DownloadFormat := TBundleDecompressor.GetFileFormat(ExistingFileName);
    Logger.Trace(Format('Cached download found for %s, no need to download again', [FetchItem.ProductId]));
    AtomicIncrement(ProcessedSteps, 100);
  end;

  FetchItem.BundleFileName := ExistingFileName;

  if not FetchItem.SkipExtraction and not SkipExtraction then
  begin
    ExtractFile(Folders, ExistingFileName, DownloadFormat, FetchItem.ProductId, TLenientVersion.Create(FetchItem.Version, TVersionType.Semantic), FetchItem.Server);
  end;

  FetchItem.Status := TFetchStatus.Downloaded;
end;


function TParallelDownloader.DownloadFile(Info: TDownloadInfo; const FileNameOnDisk: string; out DownloadFormat: TDownloadFormat): string;
begin
  Result := '';
  var Aborted := False;
  var AddedSteps := 0;
  var Client: TOfflineHTTPClient := TOfflineHTTPClient.Create;
  try
    // set receive data callback
    begin
      var LastStep := 0;
      Client.ReceiveDataCallback :=
        procedure(const Receiveer: TObject; AContentLength: Int64; AWriteCount: Int64; var AAbort: Boolean)
        begin
          if AppIsTerminated then
          begin
            AAbort := true;
            Aborted := true;
          end;

          var Step := 100;
          if AContentLength > 0 then Step := Trunc((double(AWriteCount) / double(AContentLength)) * 100.0);
          if Step > LastStep then
          begin
            AtomicIncrement(ProcessedSteps, Step - LastStep);
            AddedSteps := AddedSteps + Step - LastStep;
            LastStep := Step;
          end;

          TMonitor.Enter(Self);
          try
            if SecondsBetween(Now, LastTime) > 1 then
            begin
              LastTime := Now;
              Logger.Info(Format('Downloading %s (%d%%)', [TPath.GetFileName(FileNameOnDisk), Step]));
            end;
          finally
            TMonitor.Exit(Self);
          end;
        end
    end;

    // try download file
    TDirectory_CreateDirectory(TPath.GetDirectoryName(FileNameOnDisk));
    var AResponse: IHTTPResponse;
    var TempFileName := FileNameOnDisk + '.download';
    var fs := TFileStream.Create(TempFileName, fmCreate);
    try
      var Request := Client.GetRequest('GET', Info.DownloadUrl);
      if Info.RequiresToken and (Repo.AccessToken <> '') then
        Request.AddHeader('Authorization', 'Bearer ' + Repo.AccessToken);
      AResponse := Client.Execute(Request, fs);
      AtomicIncrement(ProcessedSteps, 100 - AddedSteps);
    finally
      fs.Free;
    end;

    // If the user cancelled, the temp file is partial. Delete it instead of renaming it to the final name (must be done after fs.Free).
    if Aborted then
    begin
      DeleteFileOrMoveToLocked(Config.Folders.LockedFilesFolder, TempFileName);
      raise Exception.Create(TPath.GetFileName(FileNameOnDisk) + ' download aborted');
    end;

    // Check if file was downloaded ok, if not, delete it (we must do this after fe.Free)
    if AResponse.StatusCode <> 200 then
    begin
      var ErrorMessage: string := '';
      if AResponse.HeaderValue['Content-Type'].StartsWith('text/', True) and TFile.Exists(FileNameOnDisk) then
        ErrorMessage := ': ' + TFile.ReadAllText(FileNameOnDisk);
      DeleteFileOrMoveToLocked(Config.Folders.LockedFilesFolder, TempFileName);

      raise Exception.Create(Format('Download for %s failed with status %d%s',
        [TPath.GetFileName(FileNameOnDisk), AResponse.StatusCode, ErrorMessage]));
    end;

    DownloadFormat := TBundleDecompressor.GetFileFormat(TempFileName);
    var FinalFileNameOnDisk := FileNameOnDisk + DownloadFormatExtension[DownloadFormat];
    Result := FinalFileNameOnDisk; 
    DeleteFileOrMoveToLocked(Config.Folders.LockedFilesFolder, FinalFileNameOnDisk);
    RenameFile(TempFileName, FinalFileNameOnDisk);

    Logger.Info('Downloaded ' + TPath.GetFileName(FinalFileNameOnDisk));
  finally
    Client.Free;
  end;
end;

end.
