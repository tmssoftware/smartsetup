unit Forms.Main;

interface

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Variants, System.Classes, System.UITypes, Vcl.Graphics,
  Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.StdCtrls, UProductInfo, Deget.Version,
  GUI.Environment, Forms.Credentials, System.Actions, Vcl.ActnList, Vcl.Buttons, Vcl.Menus, System.Types,
  Forms.Config, Forms.AddDefine, UConfigModel, UCommonTypes, Forms.Start, Vcl.ControlList, Generics.Collections, Forms.LogDetails,
  Vcl.VirtualImage, Util.Animator, Winapi.ShlObj, System.ImageList, Vcl.ImgList,
  Vcl.VirtualImageList, Vcl.BaseImageCollection, Vcl.ImageCollection,
  Vcl.ToolWin, Vcl.WinXCtrls, Vcl.WinXPanels, Clipbrd, Generics.Defaults;

const
  WM_UPDATE_DETAILS = WM_APP + 1;

type
  TMainForm = class(TForm)
    ActionList1: TActionList;
    acInstall: TAction;
    acUninstall: TAction;
    acCancelExecution: TAction;
    acFilterAll: TAction;
    acFilterInstalled: TAction;
    acFullBuild: TAction;
    BuildMenu: TPopupMenu;
    Rebuild1: TMenuItem;
    acPartialBuild: TAction;
    Partialbuild1: TMenuItem;
    acCredentials: TAction;
    acConfigure: TAction;
    Panel3: TPanel;
    PageControl1: TPageControl;
    tsProducts: TTabSheet;
    lvProducts: TListView;
    DetailsPanel: TPanel;
    tsOutput: TTabSheet;
    OutputMemo: TMemo;
    LogPanel: TPanel;
    StatusBar: TStatusBar;
    acVersionHistory: TAction;
    pmProducts: TPopupMenu;
    Openversionhistory1: TMenuItem;
    acSettings: TAction;
    TopPanel: TPanel;
    edSearch: TEdit;
    cbServer: TComboBox;
    lbServer: TLabel;
    acSearchFocus: TAction;
    acInstallVersion: TAction;
    Installversion1: TMenuItem;
    acPin: TAction;
    acUnpin: TAction;
    Pinversion1: TMenuItem;
    Unpinversion1: TMenuItem;
    lbLog: TControlList;
    lblError: TLabel;
    btnShowLog: TControlListButton;
    LogSplitter: TSplitter;
    lblErrorCaption: TLabel;
    lblTime: TLabel;
    btnOpenHTMLLog: TControlListButton;
    WorkingFolderDialog: TFileOpenDialog;
    ProgressPanel: TPanel;
    btnCancel: TSpeedButton;
    ProgressBar: TProgressBar;
    acLogDetails: TAction;
    acViewHtmlLog: TAction;
    ToolbarImageCollection: TImageCollection;
    ToolbarImageList: TVirtualImageList;
    acBackup: TAction;
    acSBOM: TAction;
    acDoctor: TAction;
    acRefresh: TAction;
    acBuild: TAction;
    cbAllOrInstalled: TComboBox;
    ConfigureMenu: TPopupMenu;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    acOpenConfigFile: TAction;
    Splitter1: TSplitter;
    PanelProd: TPanel;
    CardPanelDetails: TCardPanel;
    CardOneProduct: TCard;
    CardMultipleProducts: TCard;
    CardNoProducts: TCard;
    Label1: TLabel;
    NoProdSmartSetup: TLabel;
    MulProdProductNames: TLabel;
    MulProdSelCount: TLabel;
    Credentials1: TMenuItem;
    N1: TMenuItem;
    PanelToolbar: TPanel;
    ConfigToolBar: TToolBar;
    btnConfigure: TToolButton;
    MainToolBar: TToolBar;
    btnInstall: TToolButton;
    btnUninstall: TToolButton;
    btnBuild: TToolButton;
    btnRefresh: TToolButton;
    ToolSeparator: TToolButton;
    btnBackup: TToolButton;
    btnSBOM: TToolButton;
    btnDoctor: TToolButton;
    ProdUrlMenu: TPopupMenu;
    CopyURL1: TMenuItem;
    StackPanel1: TStackPanel;
    btnInfoUninstall: TButton;
    btnInfoInstallVersion: TButton;
    btnInfoInstallOrUpdate: TButton;
    lnkSmartSetup: TLabel;
    CardDetailsError: TCard;
    DetailsError: TLabel;
    ProdVersionMenu: TPopupMenu;
    CopyVersionHistoryMenu: TMenuItem;
    StackPanel2: TStackPanel;
    Button1: TButton;
    Button3: TButton;
    acRestore: TAction;
    btnRestore: TToolButton;
    CardsPanelInstalled: TCardPanel;
    CardOneProductInfo: TCard;
    SingleInfoPanel: TPanel;
    OneProdDescription: TLabel;
    OneProdUrl: TLabel;
    OneProdVersionHistory: TLabel;
    CardOneProductInstall: TCard;
    OneProdProductName: TLabel;
    OneProdInstalledPlats: TRichEdit;
    OneProdInstalledCaption: TLabel;
    BtnInfoSwitch: TButton;
    lbServerText: TLabel;
    OneProdDocs: TLabel;
    ProdDocsMenu: TPopupMenu;
    CopyDocsMenu: TMenuItem;
    TaskbarImageCollection: TImageCollection;
    TaskbarImageList: TVirtualImageList;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormShow(Sender: TObject);
    procedure acInstallUpdate(Sender: TObject);
    procedure acUninstallUpdate(Sender: TObject);
    procedure acCancelExecutionUpdate(Sender: TObject);
    procedure acCancelExecutionExecute(Sender: TObject);
    procedure acFilterAllExecute(Sender: TObject);
    procedure acFilterInstalledExecute(Sender: TObject);
    procedure acFilterAllUpdate(Sender: TObject);
    procedure acFilterInstalledUpdate(Sender: TObject);
    procedure acFullBuildExecute(Sender: TObject);
    procedure acFullBuildUpdate(Sender: TObject);
    procedure acInstallExecute(Sender: TObject);
    procedure acPartialBuildExecute(Sender: TObject);
    procedure acPartialBuildUpdate(Sender: TObject);
    procedure acCredentialsUpdate(Sender: TObject);
    procedure acCredentialsExecute(Sender: TObject);
    procedure acUninstallExecute(Sender: TObject);
    procedure acConfigureUpdate(Sender: TObject);
    procedure acConfigureExecute(Sender: TObject);
    procedure acVersionHistoryUpdate(Sender: TObject);
    procedure acVersionHistoryExecute(Sender: TObject);
    procedure lvProductsCompare(Sender: TObject; Item1, Item2: TListItem; Data: Integer; var Compare: Integer);
    procedure lvProductsColumnClick(Sender: TObject; Column: TListColumn);
    procedure acSettingsExecute(Sender: TObject);
    procedure acSettingsUpdate(Sender: TObject);
    procedure edSearchChange(Sender: TObject);
    procedure acSearchFocusExecute(Sender: TObject);
    procedure cbServerChange(Sender: TObject);
    procedure acInstallVersionUpdate(Sender: TObject);
    procedure acInstallVersionExecute(Sender: TObject);
    procedure lvProductsInfoTip(Sender: TObject; Item: TListItem; var InfoTip: string);
    procedure lvProductsMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure acUnpinUpdate(Sender: TObject);
    procedure acPinUpdate(Sender: TObject);
    procedure acUnpinExecute(Sender: TObject);
    procedure acPinExecute(Sender: TObject);
    procedure lbLogBeforeDrawItem(AIndex: Integer; ACanvas: TCanvas;
      ARect: TRect; AState: TOwnerDrawState);
    procedure StatusBarClick(Sender: TObject);
    procedure StatusBarResize(Sender: TObject);
    procedure WrappedLabelsContainerResize(Sender: TObject);
    procedure acLogDetailsExecute(Sender: TObject);
    procedure acViewHtmlLogExecute(Sender: TObject);
    procedure acBuildExecute(Sender: TObject);
    procedure acBuildUpdate(Sender: TObject);
    procedure acRefreshUpdate(Sender: TObject);
    procedure acRefreshExecute(Sender: TObject);
    procedure cbAllOrInstalledChange(Sender: TObject);
    procedure acDoctorExecute(Sender: TObject);
    procedure acDoctorUpdate(Sender: TObject);
    procedure acOpenConfigFileExecute(Sender: TObject);
    procedure lvProductsSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvProductsKeyPress(Sender: TObject; var Key: Char);
    procedure lvProductsKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure CopyURL1Click(Sender: TObject);
    procedure LinkClick(Sender: TObject);
    procedure CopyVersionHistoryMenuClick(Sender: TObject);
    procedure CopyDocsMenuClick(Sender: TObject);
    procedure acSBOMUpdate(Sender: TObject);
    procedure acSBOMExecute(Sender: TObject);
    procedure BtnInfoSwitchClick(Sender: TObject);
    procedure acRestoreExecute(Sender: TObject);
    procedure acRestoreUpdate(Sender: TObject);
    procedure acBackupExecute(Sender: TObject);
    procedure acBackupUpdate(Sender: TObject);
    procedure lbServerTextClick(Sender: TObject);
    procedure lbServerClick(Sender: TObject);
  private
    GUI: TGUIEnvironment;
    Relaunch: Boolean;
    SortColumn: Integer;
    SortDescending: Boolean;
    OverCaption: Boolean;
    LogDetailsForm: TLogDetailsForm;
    WorkingAnimator: TTextAnimator;
    TaskbarAnimator: TImageAnimator;
    InstallAnimator: TImageAnimator;
    UninstallAnimator: TImageAnimator;
    BuildAnimator: TImageAnimator;
    RefreshAnimator: TImageAnimator;
    BackupAnimator: TImageAnimator;
    RestoreAnimator: TImageAnimator;
    OverlayIcon: TObjectList<TIcon>;
    TaskbarList: ITaskbarList3;
    DetailsUpdatePending: Boolean;
    DisabledToolbarImageList: TImageList;
    procedure SetProgress(const Percent: Integer);
    procedure ClearProgress;
    procedure WMSettingChange(var Msg: TWMSettingChange); message WM_SETTINGCHANGE;
    procedure WMUpdateDetails(var Msg: TMessage); message WM_UPDATE_DETAILS;
    procedure UpdateToolbarImagesForTheme;
    procedure GetDarkToolbarBitmap(ASourceImage: TWICImage; AWidth, AHeight: Integer; out ABitmap: TBitmap);
    procedure UpdateDisabledToolbarImages;
    procedure FormAfterMonitorDpiChanged(Sender: TObject; OldDPI, NewDPI: Integer);
    function CompareStatus(const Status1, Status2: TProductStatus): Integer;
    function CompareVersion(const Version1, Version2: TLenientVersion): Integer;
    function CompareIcons(const Product1, Product2: TGUIProduct): Integer;
    function FindProductItem(const ProductId: string): TListItem;
    procedure ShowInfo;
    function ProductFromItem(Item: TListItem): TGUIProduct;
    function GetVersionHistoryUrl(Product: TGUIProduct): string;
    procedure SortProducts;
    procedure UpdateSortArrows;
    function GetCmdLineParameter(const Prefix: string): string;
    function Repository: string;
{$IFDEF DEBUG}
    function GetAutomationScript: string;
    function GetAutomationLog: string;
{$ENDIF}
    function GetLogIco(const Item: TGUILogItem): string;

    function GetLastError: string;
    function EnsureValidFolder(const RejectCaption: string): Boolean;
    procedure UpdateDetailsPane;
    procedure FillOneProductDetails;
    procedure FillMultipleProductDetails;
    procedure PopupOptions(const Control: TControl; const Menu: TPopupMenu);
    function GetListItemIds: TDictionary<string, TListItem>;
    procedure ShowConfigForm(const TabName: string);
    procedure ShowLastError(const RevIndex: integer; const ExtraMsg: string);
    function GetProductUrl(Product: TGUIProduct): string;
    function GetDocumentationUrl(Product: TGUIProduct): string;
    procedure StartBusy;
    procedure StopBusy;
    procedure LoadTaskbarIcons;
  public
    procedure InitiateAction; override;
    procedure ProductsUpdatedEvent(Products: TGUIProductList);
    procedure ServersUpdatedEvent(Servers: TServerConfigItems);
    procedure GetSelectedProductsEvent(Products: TGUIProductList);
    procedure RequestCredentialsEvent(var Email, Code: string; var Confirm: Boolean;
      LastWasInvalid: Boolean; var DisableServer: Boolean);
    procedure LogItemGeneratedEvent(const Item: TGUILogItem);
    procedure CommandOutputEvent(const Text: string);
    procedure ProgressEvent(const Percent: Integer);
    procedure ProductProgressEvent(const Info: TProductProgressInfo);
    procedure RunnerCreatedEvent(Runner: TTmsRunner);
    function AnimatorFor(const Command: TTmsCommand): TAnimator;
    procedure RunStartEvent(const Command: TTmsCommand);
    procedure RunFinishEvent(const Command: TTmsCommand);
    procedure NewVersionDetectedEvent;
    function GetWorkingFolder: string;
    procedure ChangeWorkingFolder(const NewFolder: string);

    {$IFDEF DEBUG}
    function ProductCount: integer;
    function IsGuiRunning: boolean;
    {$ENDIF}
  end;

var
  MainForm: TMainForm;

implementation

uses
  Winapi.ShellAPI, Winapi.CommCtrl, Winapi.ActiveX,
  Vcl.Themes, UTheming, IOUtils,
  GUI.Automation,
  Forms.VersionPicker, Forms.Dialogs, Forms.SBOMResults, Forms.DoctorWait, Forms.Restore,
  Forms.Backup, Forms.BackupResults;

{$R *.dfm}

const
  // Column indexes in lvProducts. Must match the column order in Forms.Main.dfm.
  // Column 0 is the item Caption; column N > 0 is SubItems[N - 1] (see SubItemIndex).
  ColIcons = 0;
  ColId = 1;
  ColName = 2;
  ColLocalVersion = 3;
  ColRemoteVersion = 4;
  ColStatus = 5;
  ColLast = ColStatus;

  // Panel indexes in StatusBar. Must match the panel order in Forms.Main.dfm.
  StatusVersion = 0;
  StatusWorkingFolder = 1;
  StatusRepository = 2;
  StatusActivity = 3;

function SubItemIndex(const Column: Integer): Integer;
begin
  Result := Column - 1;
end;

procedure TMainForm.acFullBuildExecute(Sender: TObject);
begin
  GUI.ExecuteFullBuild(ProductProgressEvent);
end;

procedure TMainForm.acFullBuildUpdate(Sender: TObject);
begin
  acFullBuild.Enabled := GUI.CanBuild;
end;

procedure TMainForm.acBuildExecute(Sender: TObject);
begin
  acFullBuild.Execute;
end;

procedure TMainForm.acBuildUpdate(Sender: TObject);
begin
  acBuild.Enabled := GUI.CanBuild;
end;

procedure TMainForm.acCancelExecutionExecute(Sender: TObject);
begin
  GUI.CancelRun;
end;

procedure TMainForm.acCancelExecutionUpdate(Sender: TObject);
begin
  acCancelExecution.Enabled := GUI.IsRunning;
end;

procedure TMainForm.PopupOptions(const Control: TControl; const Menu: TPopupMenu);
begin
  var Pt := ClientToScreen(TPoint.Create(Control.Left, Control.Top + Control.Height));
  Menu.Popup(Pt.X, Pt.Y);

end;

procedure TMainForm.acConfigureExecute(Sender: TObject);
begin
  PopupOptions(btnConfigure.Parent, ConfigureMenu);
end;

procedure TMainForm.acConfigureUpdate(Sender: TObject);
begin
  acConfigure.Enabled := GUI.CanConfigure;
end;

procedure TMainForm.acCredentialsExecute(Sender: TObject);
begin
  GUI.ExecuteRequestCredentials(procedure (s: string) begin TDialogForm.ShowMessage(s); end);
end;

procedure TMainForm.acCredentialsUpdate(Sender: TObject);
begin
  acCredentials.Enabled := GUI.CanRequestCredentials;
end;

procedure TMainForm.acDoctorExecute(Sender: TObject);
begin
  GUI.ExecuteDoctor(
    procedure (Process: THandle)
    begin
      TDoctorWaitForm.WaitFor(Process);
    end);
end;

procedure TMainForm.acDoctorUpdate(Sender: TObject);
begin
  acDoctor.Enabled := GUI.CanRunDoctor;
end;

procedure TMainForm.acFilterAllExecute(Sender: TObject);
begin
  GUI.ChangeProductFilter(TProductFilter.All);
end;

procedure TMainForm.acFilterAllUpdate(Sender: TObject);
begin
  acFilterAll.Checked := GUI.IsFilterActive(TProductFilter.All);
  acFilterAll.Enabled := GUI.CanApplyFilter;
end;

procedure TMainForm.acFilterInstalledExecute(Sender: TObject);
begin
  GUI.ChangeProductFilter(TProductFilter.Installed);
end;

procedure TMainForm.acFilterInstalledUpdate(Sender: TObject);
begin
  acFilterInstalled.Checked := GUI.IsFilterActive(TProductFilter.Installed);
  acFilterInstalled.Enabled := GUI.CanApplyFilter;
end;

procedure TMainForm.acInstallExecute(Sender: TObject);
begin
  GUI.ExecuteInstall(ProductProgressEvent);
end;

procedure TMainForm.acInstallUpdate(Sender: TObject);
begin
  acInstall.Enabled := GUI.CanInstallSelected;
  acInstall.Caption := GUI.GetInstallCaption;
end;

procedure TMainForm.acInstallVersionExecute(Sender: TObject);
begin
  var Product := ProductFromItem(lvProducts.Selected);
  if Product = nil then exit;

  var Versions := TVersionInfoList.Create;
  try
    var OldCursor := Screen.Cursor;
    Screen.Cursor := crHourGlass;
    try
      GUI.GetProductVersions(Product.Id, Versions);
    finally
      Screen.Cursor := OldCursor;
    end;

    var VersionToInstall := TVersionPickerForm.Execute(Product.DisplayName, Versions);
    if VersionToInstall <> '' then
    begin
      var InstallId := Format('%s:%s', [Product.Id, VersionToInstall]);
      GUI.ExecuteInstallProducts([InstallId], ProductProgressEvent);
    end;
  finally
    Versions.Free;
  end;
end;

procedure TMainForm.acInstallVersionUpdate(Sender: TObject);
begin
  var Product := ProductFromItem(lvProducts.Selected);
  TAction(Sender).Enabled := (Product <> nil) and GUI.CanInstallSelected;
end;

procedure TMainForm.ShowLastError(const RevIndex: integer; const ExtraMsg: string);
begin
  if (RevIndex < 0) or (RevIndex >= GUI.LogItems.Count) then
  begin
    if ExtraMsg <> '' then TDialogForm.ShowMessage(ExtraMsg);
    exit;
  end;
  var Extra := ExtraMsg;
  if Extra = '' then Extra := GUI.LogItems[RevIndex].Text;

  LogDetailsForm.SetLogText(Extra, GUI.LogItems[RevIndex].Output);
  LogDetailsForm.ShowModal;
end;

procedure TMainForm.acLogDetailsExecute(Sender: TObject);
begin
  var RevIndex := GUI.LogItems.Count - 1 - lbLog.ItemIndex;
  ShowLastError(RevIndex, '');
end;

procedure TMainForm.acOpenConfigFileExecute(Sender: TObject);
begin
  GUI.ExecuteConfigure;
end;

procedure TMainForm.acPartialBuildExecute(Sender: TObject);
begin
  GUI.ExecutePartialBuild(ProductProgressEvent);
end;

procedure TMainForm.acPartialBuildUpdate(Sender: TObject);
begin
  acPartialBuild.Enabled := GUI.CanBuild;
end;

procedure TMainForm.acPinExecute(Sender: TObject);
begin
  GUI.ExecutePinSelected;
end;

procedure TMainForm.acPinUpdate(Sender: TObject);
begin
  TAction(Sender).Enabled := GUI.CanPinSelected;
end;

procedure TMainForm.acRefreshExecute(Sender: TObject);
begin
  GUI.RefreshProductList;
end;

procedure TMainForm.acRefreshUpdate(Sender: TObject);
begin
  acRefresh.Enabled := not GUI.IsRunning;
end;

procedure TMainForm.acRestoreExecute(Sender: TObject);
begin
  var Options: TRestoreOptions;
  if not TRestoreForm.Execute(
    function(const FileName: string; out Products: TArray<TRestoreProduct>): Boolean
    begin
      var Infos: TArray<TBackupProductInfo>;
      Result := GUI.GetBackupProducts(FileName, Infos);
      Products := [];
      if not Result then exit;
      for var Info in Infos do
      begin
        var Product: TRestoreProduct;
        Product.Id := Info.Id;
        Product.Name := '';
        Product.Version := Info.Version;
        Product.InstalledVersion := '';
        Product.Server := Info.Server;
        Product.InFile := Info.InFile;
        var Known := GUI.FindProduct(Info.Id);
        if Known <> nil then
        begin
          Product.Name := Known.DisplayName;
          if Known.Status <> TProductStatus.NotInstalled then
            Product.InstalledVersion := Known.LocalVersion.ToString;
        end;
        Products := Products + [Product];
      end;
    end,
    Options) then exit;

  GUI.ExecuteRestore(ProductProgressEvent, Options.FileName, Options.SkipRegister, Options.ProductIds);
end;

procedure TMainForm.acRestoreUpdate(Sender: TObject);
begin
  acRestore.Enabled := not GUI.IsRunning;
end;

function ToBackupProducts(const Products: TArray<TGUIProduct>): TArray<TBackupProduct>;
begin
  Result := [];
  for var Product in Products do
  begin
    var BackupProduct: TBackupProduct;
    BackupProduct.Id := Product.Id;
    BackupProduct.Name := Product.DisplayName;
    if Product.Status = TProductStatus.NotInstalled then
      BackupProduct.InstalledVersion := ''
    else
      BackupProduct.InstalledVersion := Product.LocalVersion.ToString;
    Result := Result + [BackupProduct];
  end;
end;

procedure TMainForm.acBackupExecute(Sender: TObject);
begin
  var Servers := GUI.BackupServers;
  var Options: TBackupOptions;
  if not TBackupForm.Execute(
    Servers,
    ToBackupProducts(GUI.SelectedBackupCandidates),
    function(out Products: TArray<TBackupProduct>): Boolean
    begin
      Result := True;
      var Collected: TArray<TBackupProduct> := [];
      for var Server in Servers do
      begin
        if not GUI.GetRemoteProducts(Server,
          procedure(Info: TProductInfo)
          begin
            var BackupProduct: TBackupProduct;
            BackupProduct.Id := Info.Id;
            BackupProduct.Name := Info.Name;
            BackupProduct.InstalledVersion := '';
            var Known := GUI.FindProduct(Info.Id);
            if Known <> nil then
            begin
              BackupProduct.Name := Known.DisplayName;
              if Known.Status <> TProductStatus.NotInstalled then
                BackupProduct.InstalledVersion := Known.LocalVersion.ToString;
            end;
            Collected := Collected + [BackupProduct];
          end) then Result := False;
      end;
      Products := Collected;
    end,
    procedure(const ProductId: string; Versions: TVersionInfoList)
    begin
      GUI.GetProductVersions(ProductId, Versions);
    end,
    Options) then exit;

  GUI.ExecuteBackup(Options.FileName, Options.ProductIds, Options.BundlesOnly, ProductProgressEvent,
    procedure(const FileName: string; const Products: TArray<TBackupProductInfo>)
    begin
      var Results: TArray<TBackupResult> := [];
      for var Product in Products do
      begin
        var R: TBackupResult;
        R.ProductId := Product.Id;
        var GUIProduct := GUI.FindProduct(Product.Id);
        if GUIProduct <> nil then R.ProductName := GUIProduct.DisplayName else R.ProductName := '';
        R.Version := Product.Version;
        R.Server := Product.Server;
        R.InFile := Product.InFile;
        Results := Results + [R];
      end;
      TBackupResultsForm.Execute(FileName, Results);
    end);
end;

procedure TMainForm.acBackupUpdate(Sender: TObject);
begin
  acBackup.Enabled := GUI.CanBackup;
end;

procedure TMainForm.ShowConfigForm(const TabName: string);
begin
  var Form := TConfigForm.Create(Application);
  try
    var Ids: TArray<string> := nil;
    for var Product in GUI.Products do Ids := Ids + [Product.Id];
    Form.ProductIds := Ids;
    var Defines: TArray<TProductDefine> := nil;
    for var Product in GUI.Products do
      for var Define in Product.AvailableDefines do
      begin
        var ProductDefine: TProductDefine;
        ProductDefine.ProductId := Product.Id;
        ProductDefine.Name := Define.Name;
        ProductDefine.Description := Define.Description;
        Defines := Defines + [ProductDefine];
      end;
    Form.AvailableDefines := Defines;
    var Info := GUI.Info;
    Form.InstalledIDEs := Info.InstalledIDEs;
    Form.InstalledIDEsKnown := Info.InstalledIDEsKnown;

    Form.OnLoad := function(Config: TTmsConfig): Boolean
      begin
        Result := GUI.ReadConfig(Config);
      end;
    Form.OnSave := function(Config: TTmsConfig): Boolean
      begin
        Result := GUI.WriteConfig(Config);
      end;
    // The registry key, Delphi versions and platforms change what shows as installed.
    Form.OnSaved := procedure
      begin
        GUI.RefreshServers;
        GUI.RefreshProductList;
      end;
    Form.OnOpenConfigFile := procedure
      begin
        GUI.ExecuteConfigure();
      end;
    Form.OnShowLastError := Procedure(msg: string)
      begin
        ShowLastError(GUI.LogItems.Count - 1, msg);
      end;
    Form.Execute(TabName);
  finally
    Form.Free;
  end;
end;

procedure TMainForm.acSettingsExecute(Sender: TObject);
begin
  ShowConfigForm('');
end;

procedure TMainForm.acSettingsUpdate(Sender: TObject);
begin
  acSettings.Enabled := GUI.CanConfigure;
end;

procedure TMainForm.acSBOMExecute(Sender: TObject);
begin
  if TDialogForm.MessageDlg('Generate SBOM files for the selected products?', TMsgDlgType.mtConfirmation, [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbCancel], 0, TMsgDlgBtn.mbYes) <> mrYes then exit;

  var Results := TList<TSBOMResult>.Create;
  try
    var Force := False;
    var ProductIds := GUI.SelectedProductIds;
    repeat
      GUI.ExecuteSBOM(Force, ProductIds,
        procedure (Info: TSBOMInfo)
        begin
          var R: TSBOMResult;
          R.ProductId := Info.Id;
          var Product := GUI.Products.Find(Info.Id);
          if Product <> nil then
            R.ProductName := Product.DisplayName
          else
            R.ProductName := Info.Id;
          R.FileName := Info.FileName;
          R.Generated := Info.Generated;
          R.Error := Info.Error;

          // When regenerating, replace the previous result for the product.
          for var i := 0 to Results.Count - 1 do
            if Results[i].ProductId = Info.Id then
            begin
              Results[i] := R;
              Exit;
            end;
          Results.Add(R);
        end
      );

      if (Results.Count = 0) or not TSBOMResultsForm.Execute(Results.ToArray) then
        Exit;

      ProductIds := [];
      for var R in Results do
        if not R.Generated then
          ProductIds := ProductIds + [R.ProductId];
      Force := True;
    until Length(ProductIds) = 0;
  finally
    Results.Free;
  end;
end;

procedure TMainForm.acSBOMUpdate(Sender: TObject);
begin
  acSBOM.Enabled := GUI.CanRunSBOM;
end;

procedure TMainForm.acSearchFocusExecute(Sender: TObject);
begin
  if edSearch.CanFocus then
    edSearch.SetFocus;
end;

procedure TMainForm.acUninstallExecute(Sender: TObject);
begin
  GUI.ExecuteUninstall(ProgressEvent);
end;

procedure TMainForm.acUninstallUpdate(Sender: TObject);
begin
  acUninstall.Enabled := GUI.CanUninstallSelected;
end;

procedure TMainForm.acUnpinExecute(Sender: TObject);
begin
  GUI.ExecuteUnpinSelected;
end;

procedure TMainForm.acUnpinUpdate(Sender: TObject);
begin
  TAction(Sender).Enabled := GUI.CanUnpinSelected;
end;

procedure TMainForm.acVersionHistoryExecute(Sender: TObject);
begin
  var Product := ProductFromItem(lvProducts.Selected);
  var Url := GetVersionHistoryUrl(Product);

  if Url <> '' then
    ShellExecute(0, 'open', PChar(Url), '', '', SW_SHOWNORMAL);
end;

procedure TMainForm.acVersionHistoryUpdate(Sender: TObject);
begin
  var Product := ProductFromItem(lvProducts.Selected);
  TAction(Sender).Enabled := GetVersionHistoryUrl(Product) <> '';
end;


procedure TMainForm.acViewHtmlLogExecute(Sender: TObject);
begin
  var RevIndex := GUI.LogItems.Count - 1 - lbLog.ItemIndex;
  if (RevIndex < 0) or (RevIndex >= GUI.LogItems.Count) then exit;
  var SessionId := GUI.LogItems[RevIndex].SessionId;
  if SessionId = '' then exit;

  var LogFile := GUI.ExecuteLogView(SessionId, true);
  if not TFile.Exists(LogFile) then
  begin
    GUI.LogItems[RevIndex].SessionId := ''; //file was deleted, we won't show the log button anymore.
    exit;
  end;

  GUI.ExecuteLogView(SessionId, false);
end;

procedure TMainForm.cbAllOrInstalledChange(Sender: TObject);
begin
  if cbAllOrInstalled.ItemIndex = 1 then acFilterInstalled.Execute
  else acFilterAll.Execute;
end;

procedure TMainForm.cbServerChange(Sender: TObject);
begin
  var Server := '';
  if cbServer.ItemIndex > 0 then // ignore "all"
    Server := cbServer.Items[cbServer.ItemIndex];
  if not GUI.SetServer(Server) then
  begin
    // Another job is running and the list was not refreshed: show the server the list is really for.
    var Index := cbServer.Items.IndexOf(GUI.Server);
    if Index = -1 then
      Index := 0; // "all"
    cbServer.ItemIndex := Index;
  end;
end;

procedure TMainForm.CommandOutputEvent(const Text: string);
begin
  TThread.Queue(nil, procedure
    begin
      OutputMemo.Lines.Add(Text);
      SendMessage(OutputMemo.Handle, EM_LINESCROLL, 0, OutputMemo.Lines.Count);
    end);
end;

function TMainForm.CompareIcons(const Product1, Product2: TGUIProduct): Integer;

  function CompareBool(B1, B2: Boolean): Integer;
  begin
    if B1 and not B2 then
      Result := -1
    else
    if B2 and not B1 then
      Result := 1
    else
      Result := 0;
  end;

begin
  Result := CompareBool(Product1.IsOutdated, Product2.IsOutdated);
  if Result = 0 then
    Result := CompareBool(Product1.IsPinned, Product2.IsPinned);
end;

function TMainForm.CompareStatus(const Status1, Status2: TProductStatus): Integer;
const
  StatusValue: array[TProductStatus] of Integer = (
    2, // NotInstalled
    1, // Available
    0  // Installed
  );
begin
  Result := StatusValue[Status1] - StatusValue[Status2];
end;

function TMainForm.CompareVersion(const Version1, Version2: TLenientVersion): Integer;
begin
  if Version1 < Version2 then
    Result := -1
  else
  if Version1 > Version2 then
    Result := 1
  else
    Result := 0;
end;

procedure TMainForm.CopyURL1Click(Sender: TObject);
begin
  Clipboard.AsText := OneProdUrl.Hint;
end;

procedure TMainForm.CopyVersionHistoryMenuClick(Sender: TObject);
begin
  Clipboard.AsText := OneProdVersionHistory.Hint;
end;

procedure TMainForm.CopyDocsMenuClick(Sender: TObject);
begin
  Clipboard.AsText := OneProdDocs.Hint;
end;

procedure TMainForm.edSearchChange(Sender: TObject);
begin
  GUI.SetSearchFilter(edSearch.Text);
end;

function TMainForm.FindProductItem(const ProductId: string): TListItem;
begin
  for var Item in lvProducts.Items do
    if (Item.Data <> nil) and SameText(TGUIProduct(Item.Data).Id, ProductId) then
      Exit(Item);
  Result := nil;
end;

procedure TMainForm.StartBusy;
begin
  WorkingAnimator.Start;
  TaskbarAnimator.Start;
end;

procedure TMainForm.StopBusy;
begin
  try
    WorkingAnimator.Stop;
  except
    //nothing, we couldn't stop
  end;
  try
    TaskbarAnimator.Stop;
  except
    //nothing, we couldn't stop
  end;
end;

procedure TMainForm.LoadTaskbarIcons;
begin
  OverlayIcon := TObjectList<TIcon>.Create;
  for var i := 0 to TaskbarImageList.Count - 1 do
  begin
    OverlayIcon.Add(TIcon.Create);
    TaskbarImageList.GetIcon(i, OverlayIcon[i]);
  end;
end;

procedure TMainForm.FormCreate(Sender: TObject);
begin
  LoadTaskbarIcons;
  SortColumn := ColStatus;  // sort by status by default
  DisabledToolbarImageList := TImageList.Create(Self);
  DisabledToolbarImageList.ColorDepth := cd32Bit;
  MainToolBar.DisabledImages := DisabledToolbarImageList;
  ConfigToolBar.DisabledImages := DisabledToolbarImageList;
  OnAfterMonitorDpiChanged := FormAfterMonitorDpiChanged;
  UpdateToolbarImagesForTheme;
  CardPanelDetails.ActiveCard := CardNoProducts;
  CardsPanelInstalled.ActiveCard := CardOneProductInfo;

  // Progress on the taskbar button. If it isn't available (old Windows, no shell), we just don't show it.
  if Failed(CoCreateInstance(CLSID_TaskbarList, nil, CLSCTX_INPROC_SERVER, ITaskbarList3, TaskbarList))
    or Failed(TaskbarList.HrInit) then TaskbarList := nil;

  LogDetailsForm := TLogDetailsForm.Create(Self); //keep so it doesn't keep resizing when you reopen it.
  LogPanel.Height := 1; // 0 would not allow us to resize the box when closed.

  WorkingAnimator := TTextAnimator.Create(500, true, 'Working...', '',
    procedure (Value: string)
    begin
      StatusBar.Panels[StatusActivity].Text := Value;
    end);

  //animating the taskbar overlay looks nice but I am not sure it won't use resources.
  //In some tests here after a while windows starts drawing a blue dot instead, but that might be caused
  //by other apps. In any case, to be safe, we won't animate this one. The interval is big so we don't change it.
  TaskbarAnimator := TImageAnimator.Create(500000, 'busy', 'none',
    procedure (ImageIndex: Integer)
    begin
      if (TaskbarList = nil) or (OverlayIcon = nil) or (OverlayIcon.Count = 0) then exit;
      if (ImageIndex >= OverlayIcon.Count) or (ImageIndex < 0) or (OverlayIcon[ImageIndex] = nil)
        then TaskbarList.SetOverlayIcon(Handle, 0, '')
        else
        begin
          TaskbarList.SetOverlayIcon(Handle, OverlayIcon[ImageIndex].Handle, 'Working');
        end;
    end,
    function (ImageName: string): Integer
    begin
      if ImageName = 'none' then exit(TaskbarImageList.Count);

      Result := TaskbarImageList.GetIndexByName(ImageName);
    end);

  InstallAnimator := TImageAnimator.Create(50, 'install', acInstall.ImageName,
    procedure (ImageIndex: Integer)
    begin
      btnInstall.ImageIndex := ImageIndex;
    end,
    function (ImageName: string): Integer
    begin
      Result := ToolbarImageList.GetIndexByName(ImageName);
    end);

  UninstallAnimator := TImageAnimator.Create(50, 'uninstall', acUninstall.ImageName,
    procedure (ImageIndex: Integer)
    begin
      btnUninstall.ImageIndex := ImageIndex;
    end,
    function (ImageName: string): Integer
    begin
      Result := ToolbarImageList.GetIndexByName(ImageName);
    end);


  BuildAnimator := TImageAnimator.Create(50, 'build', acBuild.ImageName,
    procedure (ImageIndex: Integer)
    begin
      btnBuild.ImageIndex := ImageIndex;
    end,
    function (ImageName: string): Integer
    begin
      Result := ToolbarImageList.GetIndexByName(ImageName);
    end);

  RefreshAnimator := TImageAnimator.Create(50, 'refresh', acRefresh.ImageName,
    procedure (ImageIndex: Integer)
    begin
      btnRefresh.ImageIndex := ImageIndex;
    end,
    function (ImageName: string): Integer
    begin
      Result := ToolbarImageList.GetIndexByName(ImageName);
    end);

  BackupAnimator := TImageAnimator.Create(50, 'backup', acBackup.ImageName,
    procedure (ImageIndex: Integer)
    begin
      btnBackup.ImageIndex := ImageIndex;
    end,
    function (ImageName: string): Integer
    begin
      Result := ToolbarImageList.GetIndexByName(ImageName);
    end);

  RestoreAnimator := TImageAnimator.Create(50, 'restore', acRestore.ImageName,
    procedure (ImageIndex: Integer)
    begin
      btnRestore.ImageIndex := ImageIndex;
    end,
    function (ImageName: string): Integer
    begin
      Result := ToolbarImageList.GetIndexByName(ImageName);
    end);

  GUI := TGUIEnvironment.Create;

  GUI.OnProductsUpdated := ProductsUpdatedEvent;
  GUI.OnServersUpdated := ServersUpdatedEvent;
  GUI.OnRequestCredentials := RequestCredentialsEvent;
  GUI.OnGetSelectedProducts := GetSelectedProductsEvent;
  GUI.OnLogItemGenerated := LogItemGeneratedEvent;
  GUI.OnCommandOutput := CommandOutputEvent;
  GUI.OnRunStart := RunStartEvent;
  GUI.OnRunFinish := RunFinishEvent;
  GUI.OnNewVersionDetected := NewVersionDetectedEvent;
  GUI.OnRunnerCreated := RunnerCreatedEvent;
  GUI.StartWorking := StartBusy;
  GUI.StopWorking := StopBusy;

  ShowInfo;

  PageControl1.ActivePage := tsProducts;
  ActiveControl := lvProducts;

{$IFDEF DEBUG}
  var ActionScript := GetAutomationScript;
  if ActionScript <> '' then
  begin
    TGUIAutomator.LoadActions(ActionScript, GetAutomationLog);
  end;
{$ENDIF}
end;

procedure TMainForm.FormDestroy(Sender: TObject);
begin
  GUI.Free;
  // GUI.Free calls StopBusy, and the animators' Start/Stop only queue closures that capture them.
  // Run those queued stops now, while the animators, OverlayIcon and the form are still alive,
  // so they don't run later on freed objects.
  while CheckSynchronize do ;
  WorkingAnimator.Free;
  TaskbarAnimator.Free;
  InstallAnimator.Free;
  UninstallAnimator.Free;
  BuildAnimator.Free;
  RefreshAnimator.Free;
  BackupAnimator.Free;
  RestoreAnimator.Free;
  TaskbarList := nil;
  FreeAndNil(OverlayIcon);

  // at this point no tms.exe should be running anymore
  if Relaunch then
  begin
    var tmsgui := ParamStr(0);
    ShellExecute(0, 'open', PWideChar(tmsgui), '-no-self-update', '', SW_SHOWNORMAL);
  end;
end;

procedure TMainForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // Closing cancels the running job, which kills tms.exe wherever it is, so ask first.
  // Not when relaunching after a self-update: that job is the one closing us.
  if Relaunch or not GUI.WaitForCommand then exit;
  CanClose := TDialogForm.MessageDlg('An operation is still running. Closing will cancel it.' + sLineBreak + sLineBreak +
    'Close anyway?', TMsgDlgType.mtConfirmation, [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo], 0, TMsgDlgBtn.mbNo) = mrYes;
end;

function TMainForm.GetLastError: string;
begin
  if GUI.LogItems.Count = 0 then exit('Unknown error');
  exit(GUI.LogItems.Last.Output);
end;

procedure TMainForm.FormShow(Sender: TObject);
begin
  if not GUI.Info.Initialized then
  begin
    TDialogForm.ShowMessage('Error initializing SmartSetup: ' + GetLastError);
    Application.Terminate;
    exit;
  end;

  if EnsureValidFolder('E&xit application') then
  begin
    if not GUI.Start((procedure (s: string) begin TDialogForm.ShowMessage(s); end)) then
    begin
      Application.Terminate;
      exit;
    end
  end
  else
    Application.Terminate;
end;

function TMainForm.EnsureValidFolder(const RejectCaption: string): Boolean;
begin
  // We can't work in a folder without a tms config, so either the user lets us create one, or we return false.
  //Show the message only if there is no config file yet.
  if not TFile.Exists(GUI.Info.ConfigFile) then
  begin
    if not GUI.Info.IsValidTMSSetupFolder then
    begin
      var Response := TDialogForm.MessageDlg('The folder "' + GUI.Info.WorkingFolder + '" isn''t empty or recognized as a valid smartsetup folder. Are you sure you want to use this folder for installing components?',
                         mtInformation,
                         [mbYes, mbNo],
                         0,
                         mbNo,
                         ['&Use anyway', RejectCaption]);

      if Response <> mrYes then exit(False);
    end;


    var TMS, Community: Boolean;
    if TStartForm.Execute(TMS, Community) then
    begin
      GUI.ExecuteConfigure(True);
      GUI.EnableServerConfigItem('tms', TMS);
      GUI.EnableServerConfigItem('community', Community);
    end;
  end;

  Result := TFile.Exists(GUI.Info.ConfigFile);
end;

procedure TMainForm.GetSelectedProductsEvent(Products: TGUIProductList);
begin
  Products.Clear;
  for var Item in lvProducts.Items do
    if Item.Selected then
    begin
      var SelItem := ProductFromItem(Item);
      if SelItem <> nil then Products.Add(SelItem);
    end;
end;

function TMainForm.GetProductUrl(Product: TGUIProduct): string;
begin
  if Product.HomePage <> '' then exit(Product.HomePage);
  Result := Product.Url;
end;

function TMainForm.GetDocumentationUrl(Product: TGUIProduct): string;
begin
  Result := Product.DocsUrl;
end;

function TMainForm.GetVersionHistoryUrl(Product: TGUIProduct): string;
const
  // Let's just hard code specific version history pages for now, until when (if) Smart Setup has a more
  // generic mechanism for that.
  Urls: array[0..31] of string = (
    'tms.biz.aurelius', 'https://doc.tmssoftware.com/biz/aurelius/about/whats-new.html',
    'tms.biz.bcl', '',
    'tms.biz.echo', 'https://doc.tmssoftware.com/biz/echo/about/whats-new.html',
    'tms.biz.logging', 'https://doc.tmssoftware.com/biz/logging/about/whats-new.html',
    'tms.biz.remotedb', 'https://doc.tmssoftware.com/biz/remotedb/about/whats-new.html',
    'tms.biz.scripter', 'https://doc.tmssoftware.com/biz/scripter/about/whatsnew.html',
    'tms.biz.sparkle', 'https://doc.tmssoftware.com/biz/sparkle/about/whats-new.html',
    'tms.biz.sphinx', 'https://doc.tmssoftware.com/biz/sphinx/guide/release-notes.html',
    'tms.biz.xdata', 'https://doc.tmssoftware.com/biz/xdata/about/whats-new.html',
    'tms.flexcel.vcl', 'https://doc.tmssoftware.com/flexcel/vcl/about/whatsnew.html',
    'tms.fnc.excel.bridge', 'https://doc.tmssoftware.com/grid-excel-bridge/fnc/about/whatsnew.html',
    'tms.graphql', 'https://graphql-delphi.com/guide/release-notes.html',
    'tms.vcl.diagram', 'https://doc.tmssoftware.com/biz/diagram/about/whats-new.html',
    'tms.vcl.excel.bridge', 'https://doc.tmssoftware.com/grid-excel-bridge/vcl/about/whatsnew.html',
    'tms.vcl.query', 'https://doc.tmssoftware.com/biz/query/about/whats-new.html',
    'tms.vcl.workflow', 'https://doc.tmssoftware.com/biz/workflow/about/whats-new.html'
  );
begin
  if Product = nil then Exit('');
  if Product.VersionHistoryUrl <> '' then exit(Product.VersionHistoryUrl);


  var I := 0;
  while I < Length(Urls) - 1 do
  begin
    if SameText(Urls[I], Product.Id) then
      Exit(Urls[I + 1]);
    Inc(I, 2);
  end;

  if Product.VendorId <> '' then
    Exit(Format('https://www.tmssoftware.com/site/%s.asp?s=history', [Product.VendorId]));

  if Product.Url.StartsWith('https://github.com/') then
  begin
    var Url := Product.Url;
    if Url.EndsWith('/') then Url := Url.Substring(0, Url.Length - 1);
    if Url.EndsWith('.git') then Url := Url.Substring(0, Url.Length - '.git'.Length);

    Exit(Url + '/releases');
  end;


  Result := '';
end;

procedure TMainForm.InitiateAction;
begin
  inherited;
  //We will allow users to ask for credentials even if they have tms disabled.
  //If they enter correct credentials, we will just reenable them.
  //acCredentials.Visible := GUI.Servers.IsEnabled('tms');

  // Changing the server reloads the product list, which can't run while another job is running.
  cbServer.Enabled := not GUI.IsRunning;

  // Same for the filter. When idle, show the filter the list is really using, in case a change was rejected.
  cbAllOrInstalled.Enabled := GUI.CanApplyFilter;
  if not GUI.IsRunning and not cbAllOrInstalled.DroppedDown then
  begin
    var FilterIndex := 0; // "All"
    if GUI.IsFilterActive(TProductFilter.Installed) then
      FilterIndex := 1;
    if cbAllOrInstalled.ItemIndex <> FilterIndex then
      cbAllOrInstalled.ItemIndex := FilterIndex;
  end;
end;

function TMainForm.GetLogIco(const Item: TGUILogItem): string;
begin
  if Item.IsCanceled then exit('🚫');

  case Item.Level of
    TLogLevel.Error: exit('❌');
    TLogLevel.Info: exit('✔');
    TLogLevel.Trace: exit('✔');
  end;
  Result :='';
end;

procedure TMainForm.lbLogBeforeDrawItem(AIndex: Integer; ACanvas: TCanvas;
  ARect: TRect; AState: TOwnerDrawState);
begin
  var RevIndex := GUI.LogItems.Count - 1 - AIndex;

  if (RevIndex < 0) or (RevIndex >= GUI.LogItems.Count) then
  begin
    lblError.Caption := 'Internal Error';
    lblTime.Caption := '';
    exit;
  end;

  lblError.Caption := GUI.LogItems[RevIndex].Text;
  lblTime.Caption := TimeToStr(GUI.LogItems[RevIndex].DateTime);
  btnOpenHTMLLog.Enabled := GUI.LogItems[RevIndex].SessionId <> ''; //To be 100% sure, we would need to do a if File.Exists here, but it would be too time consuming to put in BeforeDrawItem. So we guess. It might be that the file isn't there anymore, but then the button just won't do anything.
  if btnOpenHTMLLog.Enabled then btnOpenHTMLLog.Caption := acViewHtmlLog.Caption else btnOpenHTMLLog.Caption := '';


  lblErrorCaption.Caption := GetLogIco(GUI.LogItems[RevIndex]);
  if GUI.LogItems[RevIndex].Level = TLogLevel.Error then
  begin
    lblErrorCaption.Font.Color := TColors.Red;
    lblErrorCaption.StyleElements := lblErrorCaption.StyleElements - [TStyleElement.SeFont];
  end
  else
  begin
    lblErrorCaption.Font.Color := TColors.Black;
    lblErrorCaption.StyleElements := lblErrorCaption.StyleElements + [TStyleElement.SeFont];
  end;
end;

procedure TMainForm.lbServerClick(Sender: TObject);
begin
  ShowConfigForm('servers');
end;

procedure TMainForm.lbServerTextClick(Sender: TObject);
begin
  ShowConfigForm('servers');
end;

procedure TMainForm.LogItemGeneratedEvent(const Item: TGUILogItem);
begin
  TThread.Queue(nil, procedure
    begin
      if (LogPanel.Height <= 5) and (Item.Level = TLogLevel.Error) then
      begin
        LogPanel.Height := 200;
      end;
      lbLog.ItemCount := GUI.LogItems.Count;
      lbLog.Refresh;
    end);
end;

procedure TMainForm.lvProductsColumnClick(Sender: TObject; Column: TListColumn);
begin
  if SortColumn = Column.Index then
    SortDescending := not SortDescending
  else
  begin
    SortColumn := Column.Index;
    SortDescending := False;
  end;
  SortProducts;
end;

procedure TMainForm.lvProductsCompare(Sender: TObject; Item1, Item2: TListItem; Data: Integer; var Compare: Integer);
var
  Product1, Product2: TGUIProduct;
begin
  Product1 := ProductFromItem(Item1);
  Product2 := ProductFromItem(Item2);
  if (Product1 = nil) and (Product2 = nil) then
    Compare := 0
  else
  if Product1 = nil then
    Compare := -1
  else
  if Product2 = nil then
    Compare := 1
  else
  begin
    // Review this in case we allow columns to be moved
    case SortColumn of
      ColIcons: Compare := CompareIcons(Product1, Product2);
      ColId: Compare := CompareText(Product1.Id, Product2.Id);
      ColName: Compare := CompareText(Product1.Name, Product2.Name);
      ColLocalVersion: Compare := CompareVersion(Product1.LocalVersion, Product2.LocalVersion);
      ColRemoteVersion: Compare := CompareVersion(Product1.RemoteVersion, Product2.RemoteVersion);
      ColStatus: Compare := CompareStatus(Product1.Status, Product2.Status);
    end;

    // add produt id as secondary comparison
    if Compare = 0 then
      Compare := CompareText(Product1.Id, Product2.Id);
  end;

  if SortDescending then
    Compare := -Compare;
end;

procedure TMainForm.lvProductsInfoTip(Sender: TObject; Item: TListItem; var InfoTip: string);
begin
  InfoTip := '';
  var Product := ProductFromItem(Item);
  if Product = nil then Exit;
  if not OverCaption then Exit;

  if Product.IsOutdated then
    InfoTip := InfoTip + 'New version available';
  if Product.IsPinned then
  begin
    if InfoTip <> '' then InfoTip := InfoTip + sLineBreak;
    InfoTip := InfoTip + 'Pinned version';
  end;
end;

procedure TMainForm.lvProductsKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  // The Windows list view has no Ctrl+A. Not an action shortcut: it would take Ctrl+A from the search box too.
  if (Key = Ord('A')) and (Shift = [ssCtrl]) then
  begin
    lvProducts.SelectAll;
    Key := 0;
  end;
end;

procedure TMainForm.lvProductsKeyPress(Sender: TObject; var Key: Char);
begin
  // Type-to-filter: characters typed anywhere in the products page go to the search box, without focusing it.
  // Controls that take text themselves (edits, memos, combos) keep their keys.
  if PageControl1.ActivePage <> tsProducts then exit;
  if (ActiveControl is TCustomEdit) or (ActiveControl is TCustomComboBox) then exit;
  if not edSearch.Enabled then exit;

  case Key of
    #8: // Backspace
      if edSearch.Text <> '' then
        edSearch.Text := Copy(edSearch.Text, 1, Length(edSearch.Text) - 1);
    #27: // Escape
      edSearch.Text := '';
    else
      if Key < ' ' then exit; // Ctrl+key and other control characters
      edSearch.Text := edSearch.Text + Key;
  end;
  edSearch.SelStart := Length(edSearch.Text);
  Key := #0;
end;

procedure TMainForm.lvProductsMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
begin
  var Item := lvProducts.GetItemAt(X, Y);
  if Item = nil then
  begin
    OverCaption := False;
    Exit;
  end;

  // drLabel = rectangle for the first column (caption)
  var R := Item.DisplayRect(drLabel);
  OverCaption := PtInRect(R, Point(X, Y));
end;

procedure TMainForm.FillOneProductDetails;
begin
  try
    var Product := ProductFromItem(lvProducts.Selected);

    if Product = nil then
    begin
      CardPanelDetails.ActiveCard := CardNoProducts;
      exit;
    end;
    OneProdProductName.Caption := Product.DisplayName;
    OneProdDescription.Caption := Product.Description;
    OneProdUrl.Caption := 'Website';
    OneProdUrl.Hint := GetProductUrl(Product);
    OneProdVersionHistory.Caption := 'Version History';
    OneProdVersionHistory.Hint := GetVersionHistoryUrl(Product);
    OneProdVersionHistory.Enabled := OneProdVersionHistory.Hint <> '';
    OneProdDocs.Caption := 'Documentation';
    OneProdDocs.Hint := GetDocumentationUrl(Product);
    OneProdDocs.Enabled := OneProdDocs.Hint <> '';
    var InstalledString := GUI.GetProductInstallInfo(Product);
    OneProdInstalledPlats.Text := InstalledString;
    if InstalledString = ''
      then OneProdInstalledCaption.Caption := 'Not installed or built in any IDE.'
      else OneProdInstalledCaption.Caption := 'Installed or built in:';
    OneProdInstalledPlats.Visible := InstalledString <> '';

    CardPanelDetails.ActiveCard := CardOneProduct;
  except on ex: Exception do
    begin
      DetailsError.Caption := 'ERROR ' + ex.Message;
      CardPanelDetails.ActiveCard := CardDetailsError;
    end;
  end;
end;

procedure TMainForm.FillMultipleProductDetails;
begin
  var AllProducts := TStringBuilder.Create;
  try
    for var Item in lvProducts.Items do
      if Item.Selected then
      begin
        if AllProducts.Length > 0 then AllProducts.Append(', ');
        AllProducts.Append(Item.SubItems[SubItemIndex(ColName)]);
      end;
    MulProdProductNames.Caption := AllProducts.ToString;
  finally
    AllProducts.Free;
  end;
  MulProdSelCount.Caption := IntToStr(lvProducts.SelCount) + ' products selected.';
  CardPanelDetails.ActiveCard := CardMultipleProducts;
end;

procedure TMainForm.UpdateDetailsPane;
begin
 var SelCount := lvProducts.SelCount;
 if SelCount = 1 then FillOneProductDetails
 else if SelCount > 1 then FillMultipleProductDetails
 else CardPanelDetails.ActiveCard := CardNoProducts;
end;

procedure TMainForm.lvProductsSelectItem(Sender: TObject; Item: TListItem;
  Selected: Boolean);
begin
  GUI.SelectionChanged;
  // This fires once per item: Ctrl+A on 500 products is 500 events. Posted, so we fill the pane once at the end.
  if not DetailsUpdatePending then
  begin
    DetailsUpdatePending := True;
    PostMessage(Handle, WM_UPDATE_DETAILS, 0, 0);
  end;
end;

procedure TMainForm.WMUpdateDetails(var Msg: TMessage);
begin
  DetailsUpdatePending := False;
  UpdateDetailsPane;
end;

procedure TMainForm.NewVersionDetectedEvent;
begin
  if (ParamCount = 0) or (ParamStr(1) <> '-no-self-update') then
  begin
    TThread.Queue(nil, procedure
      begin
        var DialogResult := TDialogForm.MessageDlg('A new version of TMS Smart Setup is available and ready. We will process with update and relaunch.',
          TMsgDlgType.mtInformation, [mbOk, mbCancel], 0, TMsgDlgBtn.mbOK);

        if DialogResult <> mrOk then
        begin
          exit;
        end;
        GUI.ExecuteSelfUpdate(ProgressEvent,
          procedure
          begin
            Relaunch := True;
            TThread.Synchronize(nil, Application.Terminate); //must be called from the main thread.
          end);
      end);
  end;
end;

procedure TMainForm.LinkClick(Sender: TObject);
begin
  ShellExecute(Application.Handle, 'open', PChar((Sender as TLabel).Hint), nil, nil, SW_SHOWNORMAL);
end;

function TMainForm.GetCmdLineParameter(const Prefix: string): string;
begin
  Result := '';
  // Quick and dirty parsing of a cmd line parameter. If we add more parameters later, we can improve the parsing, not needed now.
  for var I := 1 to ParamCount do
    if ParamStr(I).StartsWith(Prefix, True) then
    begin
      exit(ParamStr(I).Substring(Length(Prefix)).Trim);
    end;
end;

function TMainForm.Repository: string;
begin
  Result := GetCmdLineParameter('-repo:');
end;

{$IFDEF DEBUG}
function TMainForm.GetAutomationScript: string;
begin
  Result := GetCmdLineParameter('-automation-script:');
end;

function TMainForm.GetAutomationLog: string;
begin
  Result := GetCmdLineParameter('-automation-log:');
end;
{$ENDIF}

procedure TMainForm.RequestCredentialsEvent(var Email, Code: string; var Confirm: Boolean;
  LastWasInvalid: Boolean; var DisableServer: Boolean);
begin
  Confirm := TCredentialsForm.GetCredentials(Email, Code, LastWasInvalid, DisableServer);
  if DisableServer and not Confirm then
    TDialogForm.ShowMessage('The "tms" server is now disabled. To turn it back on, go to Configure (gear icon), then Common settings and select "Servers"');
end;

function TMainForm.AnimatorFor(const Command: TTmsCommand): TAnimator;
begin
  case Command of
    TTmsCommand.Build: Result := BuildAnimator; // full and partial: the partial build menu item wouldn't show it
    TTmsCommand.Install: Result := InstallAnimator;
    TTmsCommand.Uninstall: Result := UninstallAnimator;
    TTmsCommand.List: Result := RefreshAnimator;
    TTmsCommand.ListRemote: Result := RefreshAnimator;
    TTmsCommand.Backup: Result := BackupAnimator;
    TTmsCommand.Restore: Result := RestoreAnimator;

    else Result := nil;
  end;
end;

procedure TMainForm.BtnInfoSwitchClick(Sender: TObject);
begin
  if CardsPanelInstalled.ActiveCard = CardOneProductInfo then
  begin
    CardsPanelInstalled.ActiveCard := CardOneProductInstall;
    BtnInfoSwitch.Caption := #$276E;
    BtnInfoSwitch.Hint := 'Show information about the selected product';
  end else
  begin
    CardsPanelInstalled.ActiveCard := CardOneProductInfo;
    BtnInfoSwitch.Caption := #$276F;
    BtnInfoSwitch.Hint := 'Show where this component is installed';
  end
end;

procedure TMainForm.RunFinishEvent(const Command: TTmsCommand);
begin
  // Fired by the last job to finish, usually on a worker thread.
  TThread.Queue(nil, procedure
    begin
      ClearProgress;
    end);
  var Animator := AnimatorFor(Command);
  if Animator <> nil then Animator.Stop; // thread safe, it queues itself
end;

procedure TMainForm.RunnerCreatedEvent(Runner: TTmsRunner);
begin
  Runner.Repository := Repository;
end;

procedure TMainForm.RunStartEvent(const Command: TTmsCommand);
begin
  // Can be on a worker thread, see RunFinishEvent.
  var Animator := AnimatorFor(Command);
  if Animator <> nil then Animator.Start; // thread safe, it queues itself
  // ForceQueue, so the clear goes in order with the queued lines from CommandOutputEvent,
  // and we don't touch the memo from a worker thread.
  TThread.ForceQueue(nil, procedure
    begin
      OutputMemo.Lines.Clear;
    end);
end;

procedure TMainForm.ServersUpdatedEvent(Servers: TServerConfigItems);
begin
  var Selected := '';
  if cbServer.ItemIndex >= 0 then
    Selected := cbServer.Items[cbServer.ItemIndex];

  cbServer.Items.BeginUpdate;
  try
    cbServer.Items.Clear;
    cbServer.Items.Add('all');
    for var Item in Servers do
      if Item.Enabled then
        cbServer.Items.Add(Item.Name);
    var Index := cbServer.Items.IndexOf(Selected);
    if Index = -1 then
      Index := 0;
    cbServer.ItemIndex := Index;
  finally
    cbServer.Items.EndUpdate;
  end;
  cbServer.Visible := cbServer.Items.Count > 2;
  lbServer.Visible := cbServer.Visible;
  lbServerText.Visible := not cbServer.Visible;
  case cbServer.Items.Count of
    0..1: lbServerText.Caption := 'Server: None (offline)';
    2: lbServerText.Caption := 'Server: ' + cbServer.Items[1];
    else lbServerText.Caption := '';
  end;
end;

procedure TMainForm.ShowInfo;
const
  {$I ..\..\version.inc}
begin
  StatusBar.Panels[StatusVersion].Text := TMSVersion;
  StatusBar.Panels[StatusRepository].Text := Repository;

  StatusBar.Panels[StatusWorkingFolder].Text := GUI.Info.WorkingFolder;

  NoProdSmartSetup.Caption := 'TMS SmartSetup ' + TMSVersion;

end;

procedure TMainForm.SortProducts;
begin
  lvProducts.AlphaSort;
  UpdateSortArrows;
  if lvProducts.Selected <> nil then lvProducts.Selected.MakeVisible(false);
end;

procedure TMainForm.StatusBarClick(Sender: TObject);
begin
  // Only the panel showing the working folder changes it.
  var ClickPos := StatusBar.ScreenToClient(Mouse.CursorPos);
  var FolderStart := 0;
  for var i := 0 to StatusWorkingFolder - 1 do Inc(FolderStart, StatusBar.Panels[i].Width);
  if (ClickPos.X < FolderStart) or (ClickPos.X >= FolderStart + StatusBar.Panels[StatusWorkingFolder].Width) then exit;

  if GUI.IsRunning then exit;

  WorkingFolderDialog.DefaultFolder := GetWorkingFolder;
  if not WorkingFolderDialog.Execute then exit;

  ChangeWorkingFolder(WorkingFolderDialog.FileName);
end;

function TMainForm.GetWorkingFolder: string;
begin
  Result := GetCurrentDir;
end;

procedure TMainForm.StatusBarResize(Sender: TObject);
begin
  // The working folder panel takes whatever space the other panels don't use.
  var OthersWidth := 0;
  for var i := 0 to StatusBar.Panels.Count - 1 do
    if i <> StatusWorkingFolder then Inc(OthersWidth, StatusBar.Panels[i].Width);

  var FolderWidth := StatusBar.ClientWidth - OthersWidth;
  if FolderWidth < 0 then FolderWidth := 0;
  StatusBar.Panels[StatusWorkingFolder].Width := FolderWidth;
end;

procedure TMainForm.WrappedLabelsContainerResize(Sender: TObject);
begin
  // TLabel only recalculates its AutoSize height when the caption or font changes, not when its width does.
  // Force it for word-wrapped top/bottom aligned labels, so they grow or shrink and move the controls below them.
  var Container := Sender as TWinControl;
  for var i := 0 to Container.ControlCount - 1 do
  begin
    if not (Container.Controls[i] is TLabel) then continue;
    var Lbl := TLabel(Container.Controls[i]);
    if Lbl.AutoSize and Lbl.WordWrap and (Lbl.Align in [alTop, alBottom]) then
    begin
      Lbl.AutoSize := false;
      Lbl.AutoSize := true;
    end;
  end;
end;

{$IFDEF DEBUG}
function TMainForm.IsGuiRunning: boolean;
begin
  Result := GUI.IsRunning;
end;
{$ENDIF}

procedure TMainForm.ChangeWorkingFolder(const NewFolder: string);
begin
  if GUI.IsRunning then exit;

  var OldFolder := GetWorkingFolder;
  if not SetCurrentDir(NewFolder) then
  begin
    TDialogForm.ShowMessage('Cannot change to the folder "' + NewFolder + '".');
    exit;
  end;
  GUI.RefreshInfo;

  // Same checks as at startup, but a folder we can't use takes us back to the old one, not out of the app.
  var Valid := GUI.Info.Initialized;
  if not Valid then
    TDialogForm.ShowMessage('Error reading the folder "' + NewFolder + '": ' + GetLastError)
  else
    Valid := EnsureValidFolder('&Cancel');
  if not Valid then
  begin
    SetCurrentDir(OldFolder);
    GUI.RefreshInfo;
    exit;
  end;

  GUI.Start((procedure (s: string) begin TDialogForm.ShowMessage(s); end));
  ShowInfo;
end;

procedure TMainForm.UpdateSortArrows;
var
  Header: HWND;
  Item: THDItem;
  I: Integer;
begin
  Header := ListView_GetHeader(lvProducts.Handle);
  for I := 0 to lvProducts.Columns.Count - 1 do
  begin
    FillChar(Item, SizeOf(Item), 0);
    Item.Mask := HDI_FORMAT;
    Header_GetItem(Header, I, Item);
    Item.fmt := Item.fmt and not (HDF_SORTUP or HDF_SORTDOWN);
    if I = SortColumn then
      if SortDescending then
        Item.fmt := Item.fmt or HDF_SORTDOWN
      else
        Item.fmt := Item.fmt or HDF_SORTUP;
    Header_SetItem(Header, I, Item);
  end;
end;

procedure TMainForm.WMSettingChange(var Msg: TWMSettingChange);
begin
  inherited;
  if SameText('ImmersiveColorSet', String(Msg.Section)) then
  begin
    ApplyThemeFromWindows;
    UpdateToolbarImagesForTheme;
  end;
end;

// Toolbar icons are stored once, black on transparent. In dark mode we tint them with the
// style text color while the image list rasterizes them, so we don't ship a second light copy.
procedure TMainForm.UpdateToolbarImagesForTheme;
begin
  if IsDarkStyle then
    ToolbarImageCollection.OnGetBitmap := GetDarkToolbarBitmap
  else
    ToolbarImageCollection.OnGetBitmap := nil;
  ToolbarImageList.UpdateImageList;
  UpdateDisabledToolbarImages;
  MainToolBar.Invalidate;
  ConfigToolBar.Invalidate;
end;

procedure TMainForm.FormAfterMonitorDpiChanged(Sender: TObject; OldDPI, NewDPI: Integer);
begin
  // ToolbarImageList rescales itself, but the disabled list is a plain TImageList we build.
  UpdateDisabledToolbarImages;
end;

// Animation frames are named like 'install\install-01'.
function IsAnimationFrame(const CollectionName: string): Boolean;
var
  Frame: Integer;
begin
  var Dash := CollectionName.LastDelimiter('-');
  Result := (Dash >= 0) and TryStrToInt(CollectionName.Substring(Dash + 1), Frame);
end;

// Disabled images are the toolbar images (already tinted for dark mode) with reduced opacity.
// Light icons on a dark background look brighter, so dark mode fades them a little more.
// Animation frames are copied as is: a button can be disabled while its command runs,
// and the animation should still look alive.
procedure TMainForm.UpdateDisabledToolbarImages;
const
  LightDisabledOpacity = 100;
  DarkDisabledOpacity = 80;
begin
  var Opacity: Byte := LightDisabledOpacity;
  if IsDarkStyle then Opacity := DarkDisabledOpacity;

  DisabledToolbarImageList.BeginUpdate;
  try
    DisabledToolbarImageList.Clear;
    DisabledToolbarImageList.SetSize(ToolbarImageList.Width, ToolbarImageList.Height);
    for var i := 0 to ToolbarImageList.Images.Count - 1 do
    begin
      var CollectionName := ToolbarImageList.Images[i].CollectionName;
      var CollectionIndex := ToolbarImageCollection.GetIndexByName(CollectionName);
      var Bmp: TBitmap := nil;
      if CollectionIndex >= 0 then
        Bmp := ToolbarImageCollection.GetBitmap(CollectionIndex, ToolbarImageList.Width, ToolbarImageList.Height);
      if Bmp = nil then
      begin
        // Keep the indexes in sync with ToolbarImageList.
        Bmp := TBitmap.Create;
        Bmp.PixelFormat := pf32bit;
        Bmp.SetSize(ToolbarImageList.Width, ToolbarImageList.Height);
      end;
      try
        Bmp.AlphaFormat := afIgnored; // straight alpha, so we can scale it.
        if not IsAnimationFrame(CollectionName) then FadeBitmap(Bmp, Opacity);
        ImageList_Add(DisabledToolbarImageList.Handle, Bmp.Handle, 0);
      finally
        Bmp.Free;
      end;
    end;
  finally
    DisabledToolbarImageList.EndUpdate;
  end;
end;

procedure TMainForm.GetDarkToolbarBitmap(ASourceImage: TWICImage; AWidth, AHeight: Integer; out ABitmap: TBitmap);
var
  Scaled: TWICImage;
begin
  // Same as TImageCollection.GetBitmap does by default for styled apps, plus the tint.
  ABitmap := TBitmap.Create;
  try
    if (ASourceImage.Width = AWidth) and (ASourceImage.Height = AHeight) then
      ABitmap.Assign(ASourceImage)
    else
    begin
      Scaled := ASourceImage.CreateScaledCopy(AWidth, AHeight, wipmHighQualityCubic);
      try
        ABitmap.Assign(Scaled);
      finally
        Scaled.Free;
      end;
    end;
    ABitmap.AlphaFormat := afIgnored; // un-premultiplies, so we can recolor RGB without touching alpha.
    TintBitmap(ABitmap, StyleServices.GetSystemColor(clBtnText));
  except
    FreeAndNil(ABitmap);
    raise;
  end;
end;

function TMainForm.ProductFromItem(Item: TListItem): TGUIProduct;
begin
  if (Item <> nil) and (Item.Data <> nil) and GUI.IsValidProduct(TGUIProduct(Item.Data)) then
    Result := TGUIProduct(Item.Data)
  else
    Result := nil;
end;

procedure TMainForm.ProductProgressEvent(const Info: TProductProgressInfo);
begin
  TThread.Queue(nil, procedure
    begin
      SetProgress(Info.Percent);
      if Info.ProductId <> '' then
      begin
        TThread.Queue(nil, procedure
          begin
            var ListItem := FindProductItem(Info.ProductId);
            if (ListItem <> nil) and (ListItem.SubItems.Count > SubItemIndex(ColStatus)) then
              ListItem.SubItems[SubItemIndex(ColStatus)] := Format('%d%%', [Info.ProductPercent])
          end);
      end;
    end);
end;

function TMainForm.GetListItemIds: TDictionary<string, TListItem>;
begin
  Result := TDictionary<string, TListItem>.Create(TIStringComparer.Ordinal);
  try
    for var i := 0 to lvProducts.Items.Count - 1 do
    begin
      lvProducts.Items[i].Data := nil;
      Result.AddOrSetValue(lvProducts.Items[i].SubItems[SubItemIndex(ColId)], lvProducts.Items[i]);
    end;
  except
    FreeAndNil(Result);
    raise;
  end;
end;

procedure TMainForm.ProductsUpdatedEvent(Products: TGUIProductList);
const
  PinnedChar = #$D83D#$DCCC;
  OutdatedChar = #$D83D#$DD52;
  StatusToStr: array[TProductStatus] of string = ('not installed', 'available', 'installed');
begin
  lvProducts.Items.BeginUpdate;
  try
    var ExistingIds := GetListItemIds;
    try
      for var Product in Products do
      begin
        var Item: TListItem;
        if not ExistingIds.TryGetValue(Product.Id, Item)
          then Item := lvProducts.Items.Add;

        var Icons := '';
        if Product.IsOutdated then
          Icons := Icons + OutdatedChar;
        if Product.IsPinned then
          Icons := Icons + PinnedChar;
        Item.Caption := Icons;  // ColIcons

        for var i := Item.SubItems.Count + 1 to ColLast do
          Item.SubItems.Add('');

        Item.SubItems[SubItemIndex(ColId)] := Product.Id;
        Item.SubItems[SubItemIndex(ColName)] := Product.Name;
        Item.SubItems[SubItemIndex(ColLocalVersion)] := Product.LocalVersion.ToString;
        Item.SubItems[SubItemIndex(ColRemoteVersion)] := Product.RemoteVersion.ToString;
        Item.SubItems[SubItemIndex(ColStatus)] := StatusToStr[Product.Status];
        Item.Data := Product;
      end;
    finally
      ExistingIds.Free;
    end;
    for var i := lvProducts.Items.Count - 1 downto 0 do
    begin
      if lvProducts.Items[i].Data = nil then lvProducts.Items.Delete(i);
    end;
    SortProducts;
  finally
    lvProducts.Items.EndUpdate;
  end;
  UpdateDetailsPane;
end;

procedure TMainForm.ProgressEvent(const Percent: Integer);
begin
  TThread.Queue(nil, procedure
    begin
      SetProgress(Percent);
    end);
end;

procedure TMainForm.SetProgress(const Percent: Integer);
begin
  // Main thread only.
  ProgressBar.Position := Percent;
  if TaskbarList = nil then exit;
  // MainFormOnTaskbar is true, so the taskbar button belongs to our own Handle.
  TaskbarList.SetProgressState(Handle, TBPF_NORMAL);
  TaskbarList.SetProgressValue(Handle, Percent, ProgressBar.Max);
end;

procedure TMainForm.ClearProgress;
begin
  // Main thread only.
  ProgressBar.Position := 0;
  if TaskbarList = nil then exit;
  TaskbarList.SetProgressState(Handle, TBPF_NOPROGRESS);
end;

{$IFDEF DEBUG}
//for testing
function TMainForm.ProductCount: integer;
begin
  Result := lvProducts.Items.Count;
end;
{$ENDIF}


end.
