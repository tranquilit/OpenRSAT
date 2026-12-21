unit ufrmmodulesitesandservices;

{$mode objfpc}{$H+}
{$WARN 6058 off : Call to subroutine "$1" marked as inline is not inlined}
interface

uses
  Classes,
  SysUtils,
  Forms,
  Controls,
  ComCtrls,
  ExtCtrls,
  StdCtrls,
  ActnList,
  Dialogs,
  Menus,
  Types,
  VirtualTrees,
  tis.ui.grid.core,
  tis.ui.searchedit,
  mormot.core.base,
  mormot.core.log,
  mormot.core.variants,
  mormot.net.ldap,
  ucoredatamodule,
  ufrmmodule,
  ufrmmoduleadssoptions,
  ufrmoption,
  umoduleadss,
  umoduleadssoption,
  umodule,
  uopenrsatuicontextinterface,
  ursatldapclient,
  uoption,
  ursat,
  ulog;

type

  { TSSNode }

  { TADSSTreeNode }

  TADSSTreeNode = class(TTreeNode)
  private
    fAttributes: TLdapAttributeList;

    function GetDistinguishedName: String;
    function GetName: String;
    function GetObjectType: String;
    procedure SetDistinguishedName(AValue: String);
    procedure SetObjectTypes(AValue: TRawUtf8DynArray);
  public
    constructor Create(AnOwner: TTreeNodes); override;
    destructor Destroy; override;
  published
    property DistinguishedName: String read GetDistinguishedName write SetDistinguishedName;
    property ObjectType: String read GetObjectType;
    property Name: String read GetName;
  end;

  { TFrmModuleSitesAndServices }

  TFrmModuleSitesAndServices = class(TFrameModule)
    Action_NewMsDNSServerSettings: TAction;
    Action_NewMsImagingPSPs: TAction;
    Action_NewMsDSShadowPrincipalContainer: TAction;
    Action_NewSiteLinkBridge: TAction;
    Action_NewSharedFolder: TAction;
    Action_NewMsDSKeyCredential: TAction;
    Action_NewUser: TAction;
    Action_NewInetOrgPerson: TAction;
    Action_NewPrinter: TAction;
    Action_NewComputer: TAction;
    Action_NewContact: TAction;
    Action_NewGroup: TAction;
    Action_NewSiteLink: TAction;
    Action_NewServer: TAction;
    Action_NewAll: TAction;
    Action_Delete: TAction;
    Action_Property: TAction;
    Action_Rename: TAction;
    Action_NewSubnet: TAction;
    Action_NewSite: TAction;
    Action_Previous: TAction;
    Action_Next: TAction;
    Action_Parent: TAction;
    Action_Refresh: TAction;
    ActionList1: TActionList;
    Image1: TImage;
    Image2: TImage;
    Label1: TLabel;
    MenuItem_NewPrinter: TMenuItem;
    MenuItem_NewUser: TMenuItem;
    MenuItem_NewSharedFolder: TMenuItem;
    MenuItem_NewMsDSKeyCredential: TMenuItem;
    MenuItem_NewInetOrgPerson: TMenuItem;
    MenuItem_NewComputer: TMenuItem;
    MenuItem_NewContact: TMenuItem;
    MenuItem_NewGroup: TMenuItem;
    MenuItem_Delete: TMenuItem;
    MenuItem_NewServer: TMenuItem;
    MenuItem_NewConnection: TMenuItem;
    MenuItem_NewSiteSettings: TMenuItem;
    MenuItem_NewSitesContainer: TMenuItem;
    MenuItem_NewServersContainer: TMenuItem;
    MenuItem_NewMsDSShadowPrincipal: TMenuItem;
    MenuItem_NewMsDNSServerSettings: TMenuItem;
    MenuItem_NewMsDSShadowPrincipalContainer: TMenuItem;
    MenuItem_NewMsImagingPSPs: TMenuItem;
    MenuItem_NewSiteLinkBridge: TMenuItem;
    MenuItem_NewSiteLink: TMenuItem;
    MenuItem_NewSite: TMenuItem;
    MenuItem_NewSubnet: TMenuItem;
    MenuItem_DelegateControl: TMenuItem;
    MenuItem_New: TMenuItem;
    MenuItem_Refresh: TMenuItem;
    MenuItem_Property: TMenuItem;
    MenuItem_Rename: TMenuItem;
    Panel1: TPanel;
    Panel2: TPanel;
    Panel3: TPanel;
    Panel4: TPanel;
    Panel5: TPanel;
    Panel6: TPanel;
    PopupMenu1: TPopupMenu;
    Separator1: TMenuItem;
    Separator4: TMenuItem;
    Splitter1: TSplitter;
    Splitter2: TSplitter;
    StatusBar1: TStatusBar;
    Timer_TreeChangeNode: TTimer;
    Timer_SearchInGrid: TTimer;
    TisGrid1: TTisGrid;
    TisGrid_GridAttributes: TTisGrid;
    TisSearchEdit_TreeADSS: TTisSearchEdit;
    TisSearchEdit_GridADSS: TTisSearchEdit;
    ToolBar1: TToolBar;
    ToolButton1: TToolButton;
    ToolButton2: TToolButton;
    ToolButton3: TToolButton;
    ToolButton4: TToolButton;
    ToolButton5: TToolButton;
    ToolButton6: TToolButton;
    ToolButton7: TToolButton;
    ToolButton8: TToolButton;
    TreeView1: TTreeView;
    {$push}{$warn 5024 off}

    procedure Action_NewAllUpdate(Sender: TObject);
    procedure Action_DeleteExecute(Sender: TObject);
    procedure Action_DeleteUpdate(Sender: TObject);
    procedure Action_RenameExecute(Sender: TObject);
    procedure Action_RenameUpdate(Sender: TObject);
    procedure Action_NewComputerExecute(Sender: TObject);
    procedure Action_NewComputerUpdate(Sender: TObject);
    procedure Action_NewContactExecute(Sender: TObject);
    procedure Action_NewContactUpdate(Sender: TObject);
    procedure Action_NewGroupExecute(Sender: TObject);
    procedure Action_NewGroupUpdate(Sender: TObject);
    procedure Action_NewInetOrgPersonExecute(Sender: TObject);
    procedure Action_NewInetOrgPersonUpdate(Sender: TObject);
    procedure Action_NewMsDNSServerSettingsExecute(Sender: TObject);
    procedure Action_NewMsDNSServerSettingsUpdate(Sender: TObject);
    procedure Action_NewMsDSKeyCredentialExecute(Sender: TObject);
    procedure Action_NewMsDSKeyCredentialUpdate(Sender: TObject);
    procedure Action_NewMsDSShadowPrincipalContainerExecute(Sender: TObject);
    procedure Action_NewMsDSShadowPrincipalContainerUpdate(Sender: TObject);
    procedure Action_NewMsImagingPSPsExecute(Sender: TObject);
    procedure Action_NewMsImagingPSPsUpdate(Sender: TObject);
    procedure Action_NewPrinterExecute(Sender: TObject);
    procedure Action_NewPrinterUpdate(Sender: TObject);
    procedure Action_NewServerExecute(Sender: TObject);
    procedure Action_NewServerUpdate(Sender: TObject);
    procedure Action_NewSharedFolderExecute(Sender: TObject);
    procedure Action_NewSharedFolderUpdate(Sender: TObject);
    procedure Action_NewSiteExecute(Sender: TObject);
    procedure Action_NewSiteLinkBridgeExecute(Sender: TObject);
    procedure Action_NewSiteLinkBridgeUpdate(Sender: TObject);
    procedure Action_NewSiteLinkExecute(Sender: TObject);
    procedure Action_NewSiteLinkUpdate(Sender: TObject);
    procedure Action_NewSiteUpdate(Sender: TObject);
    procedure Action_NewSubnetExecute(Sender: TObject);
    procedure Action_NewSubnetUpdate(Sender: TObject);
    procedure Action_NewUserExecute(Sender: TObject);
    procedure Action_NewUserUpdate(Sender: TObject);
    procedure Action_PropertyExecute(Sender: TObject);
    procedure Action_PropertyUpdate(Sender: TObject);
    procedure Action_RefreshExecute(Sender: TObject);
    procedure Action_RefreshUpdate(Sender: TObject);
    procedure PopupMenu1Popup(Sender: TObject);
    procedure Timer_TreeChangeNodeTimer(Sender: TObject);
    procedure Timer_SearchInGridTimer(Sender: TObject);
    function TisGrid1CompareByRow(aSender: TTisGrid;
      const aPropertyName: RawUtf8; const aRow1, aRow2: PDocVariantData;
      var aHandled: Boolean): PtrInt;
    procedure TisGrid1DblClick(Sender: TObject);
    procedure TisGrid1GetImageIndex(Sender: TBaseVirtualTree;
      Node: PVirtualNode; Kind: TVTImageKind; Column: TColumnIndex;
      var Ghosted: Boolean; var ImageIndex: Integer);
    procedure TisGrid1KeyPress(Sender: TObject; var Key: char);
    procedure TisGrid1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure TisSearchEdit_TreeADSSSearch(Sender: TObject; const aText: string);
    procedure TisSearchEdit_GridADSSSearch(Sender: TObject; const aText: string);
    procedure ToolButton8Click(Sender: TObject);
    procedure TreeView1Change(Sender: TObject; Node: TTreeNode);
    procedure TreeView1Collapsing(Sender: TObject; Node: TTreeNode; var AllowCollapse: Boolean);
    procedure TreeView1CreateNodeClass(Sender: TCustomTreeView;
      var NodeClass: TTreeNodeClass);
    procedure TreeView1Expanding(Sender: TObject; Node: TTreeNode;
      var AllowExpansion: Boolean);
    procedure TreeView1GetImageIndex(Sender: TObject; Node: TTreeNode);
    {$pop}
  private
    fLog: TSynLogClass;
    fEnabled: Boolean;
    fUpdating: Integer;

    fIContext: IOpenRSATUIContext;
    fSearchWord: RawUtf8;

    fADSSRootNode: TADSSTreeNode;
    fADSSSiteNode: TADSSTreeNode;
    fADSSServiceNode: TADSSTreeNode;

    fModule: TModuleADSS;

    function GetLdapClient: TRsatLdapClient;
    procedure RefreshLdapNode(Node: TADSSTreeNode = nil);

    procedure UpdateGrid(Node: TADSSTreeNode);
    procedure UpdateGridColumns(Names: TStringArray);
    procedure UpdateRootGrid;

    procedure BackupNodes(BackupData: PDocVariantData);
    procedure RestoreNodes(BackupData: PDocVariantData; RootNode: TADSSTreeNode);
    procedure BeginUpdate;
    procedure EndUpdate;

    function GetSelectedObjects: TRawUtf8DynArray;
    function GetFocusedObject(OnlyContainer: Boolean = False): RawUtf8;
    function GetFocusedObjectClass: RawUtf8;

    procedure LdapConnectEvent(Sender: TObject);
    procedure LdapCloseEvent(Sender: TObject);

    procedure OnADSSOptionsChanged(Option: TOption);

    function CustomSortSitesNode(Node1, Node2: TTreeNode): integer;
    function CustomSortSubnetsNode(Node1, Node2: TTreeNode): integer;
  public
    constructor Create(Context: IOpenRSATUIContext); reintroduce;
    destructor Destroy; override;

    property LdapClient: TRsatLdapClient read GetLdapClient;
  protected
    function GetModule: TModule; override;
    function GetFrmOptionClass: TFrameOptionClass; override;
    function GetOnLdapConnect: TNotifyEvent; override;
    function GetOnLdapClose: TNotifyEvent; override;
  published
    ////////////////
    /// TFrameModule
    procedure Refresh; override;
    procedure Load; override;
    ///
    ////////////////
  end;

implementation
uses
  math,
  mormot.core.text,
  ucommon,
  ucommonui,
  utheme,
  ursatldapclientui,
  uvisnewobject;

{$R *.lfm}

type
  TNewAction = (
    naComputer,                      // New Computer
    naContact,                       // New Contact
    naGroup,                         // New Group
    naInetOrgPerson,                 // New InetOrgPerson
    naPrinter,                       // New Printer
    naMsDNSServerSettings,           // New Ms-DS ServerSettings
    naMsDSKeyCredential,             // New Ms-DS KeyCredential
    naMsDSShadowPrincipal,           // New Ms-DS ShadowPrincipal
    naMsDSShadowPrincipalContainer,  // New Ms-DS ShadowPrincipalContainer
    naMsImagingPSPs,                 // New Ms-DS ImagingPSPs
    naConnection,                    // New Connection
    naSiteSettings,                  // New Site Settings
    naServersContainer,              // New Server Container
    naSite,                          // New Site
    naSiteLink,                      // New Site Link
    naSiteLinkBridge,                // New Site Link Bridge
    naSitesContainer,                // New Sites Container
    naSubnet,                        // New Subnet
    naServer,                        // New Server
    naUser,                          // New User
    naSharedFolder                   // New Shared Folder
  );

type
  TIPAddress = record
    IsIPV6: Boolean;
    Parts: array[0..7] of Integer;
  end;

function CompareIP(const A, B: TIPAddress): Integer;
var
  i: Integer;
begin
  for i := 0 to High(A.Parts) do
  begin
    if A.Parts[i] < B.Parts[i] then
    begin
      Result := -1;
      Exit;
    end
    else if A.Parts[i] > B.Parts[i] then
    begin
      Result := 1;
      Exit;
    end;
  end;
  Result := 0;
end;

function ParseIP(const IP: string): TIPAddress;
var
  parts: TStringArray;
  i: Integer;
begin
  if Pos(':', IP) > 0 then // IPv6
  begin
    Result.IsIPv6 := True;
    parts := IP.Split(':');
    for i := 0 to 7 do
      Result.Parts[i] := StrToIntDef(parts[Min(i, High(parts))], 0);
  end
  else // IPv4
  begin
    Result.IsIPv6 := False;
    parts := IP.Split('.');
    for i := 0 to 3 do
      Result.Parts[i] := StrToIntDef(parts[i], 0);
    for i := 4 to 7 do
      Result.Parts[i] := 0;
  end;
end;

function IsIP(const IP: String): Boolean;
begin
  result := (Pos(':', IP) > 0) or ((Pos('.', IP) > 0) and (Length(IP.Split('.')) = 4));
end;

{ TSSNode }

function TADSSTreeNode.GetDistinguishedName: String;
begin
  result := fAttributes.Find('distinguishedName').GetReadable();
end;

function TADSSTreeNode.GetName: String;
begin
  result := fAttributes.Find('name').GetReadable();
end;

function TADSSTreeNode.GetObjectType: String;
var
  Attribute: TLdapAttribute;
begin
  result := '';
  Attribute := fAttributes.Find('objectClass');
  if not Assigned(Attribute) then
    Exit;
  result := Attribute.GetReadable(Attribute.Count - 1);
end;

procedure TADSSTreeNode.SetDistinguishedName(AValue: String);
var
  Attribute: TLdapAttribute;
begin
  if not Assigned(fAttributes) then
    fAttributes := TLdapAttributeList.Create;
  Attribute := fAttributes.Find('distinguishedName');
  if not Assigned(Attribute) then
    Attribute := fAttributes.Add('distinguishedName');
  Attribute.Clear;
    Attribute.Add(AValue);
end;

procedure TADSSTreeNode.SetObjectTypes(AValue: TRawUtf8DynArray);
var
  Attribute: TLdapAttribute;
  AV: RawUtf8;
begin
  if not Assigned(fAttributes) then
    fAttributes := TLdapAttributeList.Create;
  Attribute := fAttributes.Find('objectClass');
  if not Assigned(Attribute) then
    Attribute := fAttributes.Add('objectClass');
  Attribute.Clear;
  for AV in AValue do
    Attribute.Add(AV);
end;

constructor TADSSTreeNode.Create(AnOwner: TTreeNodes);
begin
  inherited Create(AnOwner);

  fAttributes := nil;
end;

destructor TADSSTreeNode.Destroy;
begin
  inherited Destroy;
  FreeAndNil(fAttributes);
end;

{ TFrmModuleSitesAndServices }

procedure TFrmModuleSitesAndServices.Action_RefreshExecute(Sender: TObject);
begin
  Refresh;
end;

procedure TFrmModuleSitesAndServices.Action_RefreshUpdate(Sender: TObject);
begin
  Action_Refresh.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.PopupMenu1Popup(Sender: TObject);
begin
  MenuItem_NewSite.Visible := (GetFocusedObjectClass = 'sitesContainer');
  MenuItem_NewSubnet.Visible := (GetFocusedObjectClass = 'site');
end;

procedure TFrmModuleSitesAndServices.Timer_TreeChangeNodeTimer(Sender: TObject);
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Timer Tree Change', Self);

  Timer_TreeChangeNode.Enabled := False;

  RefreshLdapNode((TreeView1.Selected as TADSSTreeNode));
  UpdateGrid((TreeView1.Selected as TADSSTreeNode));
end;

procedure TFrmModuleSitesAndServices.Timer_SearchInGridTimer(Sender: TObject);
begin
  Timer_SearchInGrid.Enabled := False;
end;

function TFrmModuleSitesAndServices.TisGrid1CompareByRow(aSender: TTisGrid;
  const aPropertyName: RawUtf8; const aRow1, aRow2: PDocVariantData;
  var aHandled: Boolean): PtrInt;
begin
  if (aPropertyName = 'name') then
  begin
    if not Assigned(aRow1) or not Assigned(aRow2) or
       not aRow1^.Exists('name') or not aRow2^.Exists('name') or
       not IsIP(aRow1^.S['name']) or not IsIP(aRow2^.S['name']) then
      Exit;

    aHandled := True;
    result := CompareIP(ParseIP(aRow1^.S['name'].Split('/')[0]), ParseIP(aRow2^.S['name'].Split('/')[0]))
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewSiteExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotSite, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewSiteLinkBridgeExecute(
  Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotSiteLinkBridge, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewSiteLinkBridgeUpdate(
  Sender: TObject);
begin
  Action_NewSiteLinkBridge.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewSiteLinkExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotSiteLink, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewSiteLinkUpdate(Sender: TObject);
begin
  Action_NewSiteLink.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_DeleteExecute(Sender: TObject);
var
  RowData: PDocVariantData;
  mResult, mResultNonLeaf: TModalResult;

  procedure InnerDelete(distinguishedName: String);
  var
    BakOnError: TNotifyEvent;
  begin
    if (mResult <> mrYesToAll) then
      mResult := MessageDlg('Delete object', FormatUtf8('Do you want to delete "%"?', [distinguishedName]), mtConfirmation, [mbYesToAll, mbYes, mbNo, mbNoToAll, mbCancel], 0);

    if (mResult <> mrYes) and (mResult <> mrYesToAll) then
      Exit;

    try
      BakOnError := LdapClient.OnError;
      LdapClient.OnError := nil;
      LdapClient.Delete(distinguishedName);
    finally
      LdapClient.OnError := BakOnError;
    end;

    case LdapClient.ResultError of
      leNotAllowedOnNonLeaf:
      begin
        if (mResultNonLeaf = mrNoToAll) or (mResultNonLeaf = mrCancel) then
          Exit;

        if (mResultNonLeaf <> mrYesToAll) then
          mResultNonLeaf := MessageDlg('Non leaf object', 'Object has children. Do you want to delete them ?', mtConfirmation, [mbYesToAll, mbYes, mbNo, mbNoToAll, mbCancel], 0);

        if (mResultNonLeaf <> mrYes) and (mResultNonLeaf <> mrYesToAll) then
          Exit;

        if not LdapClient.Delete((TreeView1.Selected as TADSSTreeNode).DistinguishedName, True) then
          Exit;
      end;
    end;
  end;

begin
  mResult := mrNone;
  mResultNonLeaf := mrNone;

  if TisGrid1.Focused then
  begin
    for RowData in TisGrid1.SelectedRows.Objects do
    begin
      if not Assigned(RowData) or not RowData^.Exists('distinguishedName') then
        continue;
      InnerDelete(RowData^.S['distinguishedName']);
      if (mResult = mrNoToAll) or (mResult = mrCancel) then
        Exit;
    end;
  end
  else if TreeView1.Focused then
  begin
    InnerDelete((TreeView1.Selected as TADSSTreeNode).DistinguishedName);
  end;
  Action_RefreshExecute(nil);
end;

procedure TFrmModuleSitesAndServices.Action_NewAllUpdate(Sender: TObject);
var
  menuItems: Array of TMenuItem;
  newList: Set of TNewAction;
  item, i: Integer;
  filter: UInt64;
  listItem: TNewAction;
  ObjectClass: String;
const
  SitesContainerNew = [
    naSite
  ];

  SubnetContainerNew = [
    naSubnet
  ];

  ServersContainerNew = [
    naServer
  ];

  ServerNew = [
    naMsDNSServerSettings,
    naMsDSShadowPrincipalContainer,
    naMsImagingPSPs
  ];

  NTDSDSANew = [
    naConnection
  ];

  InterSiteTransportNew = [
    naSiteLink,
    naSiteLinkBridge
  ];

  ServicesNew = [
    naComputer,
    naContact,
    naGroup,
    naInetOrgPerson,
    naMsDSKeyCredential,
    naMsDSShadowPrincipalContainer,
    naMsImagingPSPs,
    naPrinter,
    naUser,
    naSharedFolder
  ];

begin
  menuItems := [
    MenuItem_NewComputer,
    MenuItem_NewContact,
    MenuItem_NewGroup,
    MenuItem_NewInetOrgPerson,
    MenuItem_NewPrinter,
    MenuItem_NewMsDNSServerSettings,
    MenuItem_NewMsDSKeyCredential,
    MenuItem_NewMsDSShadowPrincipal,
    MenuItem_NewMsDSShadowPrincipalContainer,
    MenuItem_NewMsImagingPSPs,
    MenuItem_NewConnection,
    MenuItem_NewSiteSettings,
    MenuItem_NewServersContainer,
    MenuItem_NewSite,
    MenuItem_NewSiteLink,
    MenuItem_NewSiteLinkBridge,
    MenuItem_NewSitesContainer,
    MenuItem_NewSubnet,
    MenuItem_NewServer,
    MenuItem_NewUser,
    MenuItem_NewSharedFolder
  ];
  filter := 0;
  newList := [];

  ObjectClass := GetFocusedObjectClass;

  case ObjectClass of
    'sitesContainer': newList := SitesContainerNew;
    'subnetContainer': newList := SubnetContainerNew;
    'serversContainer': newList := ServersContainerNew;
    'server': newList := ServerNew;
    'nTDSDSA': newList := NTDSDSANew;
    'interSiteTransport': newList := InterSiteTransportNew;
    'container': newList := ServicesNew;
    else
      TOpenRSATLog.Add.Log(sllWarning, FormatUtf8('"objectClass" not yet implemented: %', [ObjectClass]));
  end;

  // Create filter to allow MenuItem_TreeNew visibility
  for listItem in newList do
    filter := filter or (UInt64(1) shl Ord(listItem));

  // Set MenuItem_TreeNew visibility
  for item := 0 to High(menuItems) do
  begin
    menuItems[item].Visible := ((filter and (UInt64(1) shl item)) > 0);
    menuItems[item].Enabled := Assigned(menuItems[item].Action){ and Assigned(menuItems[item].Action.OnExecute)};
  end;

  // Hide new MenuItem_TreeNew if no new action allowed
  for i := 0 to MenuItem_New.Count - 1 do
  begin
    if MenuItem_New.Items[i].Visible then
    begin
      Action_NewAll.Visible := True;
      Exit;
    end;
  end;
  Action_NewAll.Visible := False;
end;

procedure TFrmModuleSitesAndServices.Action_DeleteUpdate(Sender: TObject);
var
  Allowed: Boolean;
  NodeData: PDocVariantData;
  Node: PVirtualNode;

  function TypeIsAllowed(ObjectType: String): Boolean;
  begin
    case ObjectType of
      'subnetContainer',
      'interSiteTransportContainer': Result := False;
      else
        Result := True;
    end;
  end;

begin
  Allowed := False;
  if TisGrid1.Focused then
  begin
    Allowed := True;
    Node := TisGrid1.GetFirstSelected();
    while Assigned(Node) do
    begin
      NodeData := TisGrid1.GetNodeAsPDocVariantData(Node);
      Node := TisGrid1.GetNextSelected(Node);
      if not Assigned(NodeData) then
        continue;
      Allowed := Allowed and TypeIsAllowed(NodeData^.S['type']);
    end;
  end
  else if TreeView1.Focused then
  begin
    Allowed := Assigned(TreeView1.selected) and TypeIsAllowed((TreeView1.Selected as TADSSTreeNode).ObjectType);
  end;
  Action_Delete.Enabled := Allowed;
end;

procedure TFrmModuleSitesAndServices.Action_RenameExecute(Sender: TObject);
var
  DistinguishedName, NewName: RawUtf8;
  Pairs: TNameValueDNs;
  RenameInTree: Boolean;
  ParentNode: TADSSTreeNode;
begin
  RenameInTree := not TisGrid1.Focused;
  DistinguishedName := GetFocusedObject();
  if not ParseDN(DistinguishedName, Pairs, True) or (Length(Pairs) = 0) then
    Exit;

  NewName := Trim(Dialogs.InputBox(rsRename, '', Pairs[0].Value));
  if (NewName = '') or (NewName = Pairs[0].Value) then
    Exit;

  if not LdapClient.RenameLdapEntry(DistinguishedName, FormatUtf8('%=%', [Pairs[0].Name, LdapEscapeCN(NewName)])) then
    Exit;

  // The selected tree node still holds the old DN: reload its parent instead
  if RenameInTree and Assigned(TreeView1.Selected) and Assigned(TreeView1.Selected.Parent) then
  begin
    ParentNode := TreeView1.Selected.Parent as TADSSTreeNode;
    TreeView1.Selected := ParentNode;
    RefreshLdapNode(ParentNode);
    if Assigned(ParentNode.FindNode(NewName)) then
      TreeView1.Selected := ParentNode.FindNode(NewName)
    else
      UpdateGrid(ParentNode);
  end
  else
    Action_RefreshExecute(nil);
end;

procedure TFrmModuleSitesAndServices.Action_RenameUpdate(Sender: TObject);
var
  Allowed: Boolean;
begin
  Allowed := Assigned(LdapClient) and LdapClient.Connected and
    ((TisGrid1.Focused and (TisGrid1.SelectedCount = 1)) or
     (TreeView1.Focused and Assigned(TreeView1.Selected)));
  if Allowed then
    case GetFocusedObjectClass of
      'site', 'subnet', 'siteLink', 'siteLinkBridge', 'server': ;
      else
        Allowed := False;
    end;
  Action_Rename.Enabled := Allowed;
end;

procedure TFrmModuleSitesAndServices.Action_NewComputerExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, '% - Execute', [Action_NewComputer.Caption]);

  vis := TVisNewObject.Create(Self, vnotComputer, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewComputerUpdate(Sender: TObject);
begin
  Action_NewComputer.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewContactExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, '% - Execute', [Action_NewContact.Caption]);

  vis := TVisNewObject.Create(Self, vnotContact, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewContactUpdate(Sender: TObject);
begin
  Action_NewContact.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewGroupExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, '% - Execute', [Action_NewGroup.Caption]);

  vis := TVisNewObject.Create(Self, vnotGroup, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewGroupUpdate(Sender: TObject);
begin
  Action_NewGroup.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewInetOrgPersonExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotInetOrgPerson, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewInetOrgPersonUpdate(Sender: TObject);
var
  vis: TVisNewObject;
begin
  Action_NewInetOrgPerson.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsDNSServerSettingsExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotMsDNSServerSettings, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsDNSServerSettingsUpdate(
  Sender: TObject);
begin
  Action_NewMsDNSServerSettings.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsDSKeyCredentialExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotMsDSKeyCredential, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsDSKeyCredentialUpdate(
  Sender: TObject);
begin
  Action_NewMsDSKeyCredential.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsDSShadowPrincipalContainerExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotMsDSShadowPrincipalContainer, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsDSShadowPrincipalContainerUpdate(Sender: TObject);
begin
  Action_NewMsDSShadowPrincipalContainer.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsImagingPSPsExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotMsImagingPSPs, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewMsImagingPSPsUpdate(Sender: TObject);
begin
  Action_NewMsImagingPSPs.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewPrinterExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotPrinter, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewPrinterUpdate(Sender: TObject);
begin
  Action_NewPrinter.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewServerExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotServer, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewServerUpdate(Sender: TObject);
begin
  Action_NewServer.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewSharedFolderExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotSharedFolder, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewSharedFolderUpdate(
  Sender: TObject);
begin
  Action_NewSharedFolder.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewSiteUpdate(Sender: TObject);
begin
  Action_NewSite.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewSubnetExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  vis := TVisNewObject.Create(Self, vnotSubnet, GetFocusedObject(True), LdapClient.ConfigDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewSubnetUpdate(Sender: TObject);
begin
  Action_NewSubnet.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_NewUserExecute(Sender: TObject);
var
  vis: TVisNewObject;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, '% - Execute', [Action_NewUser.Caption]);

  vis := TVisNewObject.Create(Self, vnotUser, GetFocusedObject(True), LdapClient.DefaultDN, LdapClient);
  try
    vis.ShowModal;
    Action_RefreshExecute(nil);
  finally
    FreeAndNil(vis);
  end;
end;

procedure TFrmModuleSitesAndServices.Action_NewUserUpdate(Sender: TObject);
begin
  Action_NewUser.Enabled := Assigned(LdapClient) and LdapClient.Connected;
end;

procedure TFrmModuleSitesAndServices.Action_PropertyExecute(Sender: TObject);
var
  PropertyName, DistinguishedName: String;
begin
  if TreeView1.Focused and Assigned(TreeView1.Selected) then
  begin
    PropertyName := (TreeView1.Selected as TADSSTreeNode).Name;
    DistinguishedName := (TreeView1.Selected as TADSSTreeNode).DistinguishedName;
  end
  else if Assigned(TisGrid1.FocusedRow) then
  begin
    PropertyName := TisGrid1.FocusedRow^.S['name'];
    DistinguishedName := TisGrid1.FocusedRow^.S['distinguishedName'];
  end
  else if (TisGrid1.SelectedCount = 1) then
  begin
    PropertyName := TisGrid1.SelectedRows._[0]^.S['name'];
    DistinguishedName := TisGrid1.SelectedRows._[0]^.S['distinguishedName'];
  end;
  if (DistinguishedName <> '') then
    fIContext.OpenProperty(DistinguishedName);
end;

procedure TFrmModuleSitesAndServices.Action_PropertyUpdate(Sender: TObject);
begin
  Action_Property.Enabled := Assigned(LdapClient) and LdapClient.Connected and (Assigned(TreeView1.Selected) or (TisGrid1.SelectedCount > 0));
end;

procedure TFrmModuleSitesAndServices.TisGrid1DblClick(Sender: TObject);
var
  n: String;
  Node: TTreeNode;
begin
  if not Assigned(TisGrid1.FocusedRow) then
    Exit;
  n := TisGrid1.FocusedRow^.S['name'];
  Node := TreeView1.Selected.FindNode(n);
  if Assigned(Node) then
    Node.Selected := True
  else
    fIContext.OpenProperty(TisGrid1.FocusedRow^.S['distinguishedName']);
end;

procedure TFrmModuleSitesAndServices.TisGrid1GetImageIndex(
  Sender: TBaseVirtualTree; Node: PVirtualNode; Kind: TVTImageKind;
  Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
var
  NodeData: PDocVariantData;
begin
  NodeData := TisGrid1.GetNodeAsPDocVariantData(Node);
  if not Assigned(NodeData) then
    Exit;

  case TisGrid1.FindColumnByIndex(Column).PropertyName of
    'name':
    begin
      if ImageIndex < 0 then
        ImageIndex := ObjectClassToImageIndex(NodeData^.S['type']);
    end;
  end;
end;

procedure TFrmModuleSitesAndServices.TisGrid1KeyPress(Sender: TObject;
  var Key: char);
begin
  SearchInGrid(Timer_SearchInGrid, TisGrid1, fSearchWord, Key);
end;


procedure TFrmModuleSitesAndServices.TisGrid1MouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  HitInfo: THitInfo;
begin
  TisGrid1.GetHitTestInfoAt(X, Y, True, HitInfo);

  if not (hiOnItem in HitInfo.HitPositions) then
  begin
    TisGrid1.ClearSelection;
    TisGrid1.FocusedNode := nil;
  end;
end;


procedure TFrmModuleSitesAndServices.TisSearchEdit_TreeADSSSearch(Sender: TObject;
  const aText: string);

  function HasVisibleChild(Node: TTreeNode; LowerText: String): Boolean;
  var
    ChildNode: TTreeNode;
  begin
    result := False;
    ChildNode := Node.GetFirstChild;
    if Assigned(ChildNode) then
    begin
      repeat
        ChildNode.Visible := HasVisibleChild(ChildNode, LowerText) or (LowerText = '') or (ChildNode.Text.ToLower.Contains(LowerText));
        if ChildNode.Visible and (LowerText <> '') then
          ChildNode.Expand(False);
        result := ChildNode.Visible or result;
        ChildNode := Node.GetNextChild(ChildNode);
      until not Assigned(ChildNode);
    end;
  end;

var
  Node: TTreeNode;
  LowerText: String;
begin
  Node := TreeView1.Items.GetFirstNode;
  if not Assigned(Node) then
    Exit;

  LowerText := aText.ToLower;

  repeat
    Node.Visible := (HasVisibleChild(Node, LowerText)) or (LowerText = '') or (Node.Text.ToLower.Contains(LowerText));
    Node := Node.GetNextSibling;
  until not Assigned(Node);
end;

procedure TFrmModuleSitesAndServices.TisSearchEdit_GridADSSSearch(Sender: TObject;
  const aText: string);
var
  lowerText: String;
  Node: PVirtualNode;
  NodeData: PDocVariantData;
  Filtered: Boolean;
  FieldName: RawUtf8;
begin
  lowerText := aText.ToLower;
  Node := TisGrid1.GetFirst();
  while Assigned(Node) do
  begin
    if (aText = '') then
    begin
      TisGrid1.IsFiltered[Node] := False;
      Node := TisGrid1.GetNext(Node);
      Continue;
    end;

    NodeData := TisGrid1.GetNodeAsPDocVariantData(Node);
    if not Assigned(NodeData) then
    begin
      TisGrid1.IsFiltered[Node] := True;
      Node := TisGrid1.GetNext(Node);
      Continue;
    end;

    with NodeData^ do
    begin
      Filtered := True;
      for FieldName in Names do
      begin
        if not TisGrid1.IsVisibleColumnByPropertyName(FieldName) or not Exists(FieldName) then
          Continue;
        Filtered := not S[FieldName].ToLower.Contains(lowerText);
        if not Filtered then
          Break;
      end;
      TisGrid1.IsFiltered[Node] := Filtered;
    end;
    Node := TisGrid1.GetNext(Node);
  end;
end;

procedure TFrmModuleSitesAndServices.ToolButton8Click(Sender: TObject);
begin
  if Panel5.Visible then
  begin
    Splitter2.Visible := False;
    Panel6.Visible := False;
  end
  else
  begin
    Panel6.Visible := True;
    Splitter2.Visible := True;
    UpdateGrid(nil);
  end;
end;

procedure TFrmModuleSitesAndServices.TreeView1Change(Sender: TObject;
  Node: TTreeNode);
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Tree Change', Self);

  if Timer_TreeChangeNode.Enabled then
    Timer_TreeChangeNode.Enabled := False;
  Timer_TreeChangeNode.Enabled := True;
end;

procedure TFrmModuleSitesAndServices.TreeView1Collapsing(Sender: TObject;
  Node: TTreeNode; var AllowCollapse: Boolean);
begin
  AllowCollapse := Node <> fADSSRootNode;
end;

procedure TFrmModuleSitesAndServices.TreeView1CreateNodeClass(
  Sender: TCustomTreeView; var NodeClass: TTreeNodeClass);
begin
  NodeClass := TADSSTreeNode;
end;

procedure TFrmModuleSitesAndServices.TreeView1Expanding(Sender: TObject;
  Node: TTreeNode; var AllowExpansion: Boolean);
begin
  RefreshLdapNode((Node as TADSSTreeNode));
end;

procedure TFrmModuleSitesAndServices.TreeView1GetImageIndex(Sender: TObject;
  Node: TTreeNode);
begin
  if Node.ImageIndex >= 0 then
    Exit;
  Node.ImageIndex := ObjectClassToImageIndex((Node as TADSSTreeNode).ObjectType);
  Node.SelectedIndex := Node.ImageIndex;
end;

procedure TFrmModuleSitesAndServices.RefreshLdapNode(Node: TADSSTreeNode);
var
  SearchResult: TLdapResult;
  ChildNode: TADSSTreeNode;
  cn: RawUtf8;
  ChildCache: TDocVariantData;
  i: Integer;
  c: TCursor;
  Filter: String;
begin
  if not Assigned(Node) then
    Node := (TreeView1.Selected as TADSSTreeNode);

  if not Assigned(Node) or (fUpdating > 0) then
    Exit;

  { Should be probably changed }
  if Node = fADSSRootNode then
    Exit;

  ChildCache.Init;
  LdapClient.SearchBegin();
  try
    c := Screen.Cursor;
    Screen.Cursor := crHourGlass;
    LdapClient.SearchScope := lssSingleLevel;
    Filter := '(&(!(objectClass=nTDSSiteSettings))(!(objectClass=nTDSConnection)))';
    repeat
      if not LdapClient.Search(Node.DistinguishedName, False, Filter, ['*']) then
        Exit;

      for SearchResult in LdapClient.SearchResult.Items do
      begin
        if not Assigned(SearchResult) then
          Continue;
        cn := SearchResult.Find('cn').GetReadable();
        ChildCache.B[cn] := True;
        ChildNode := (Node.FindNode(cn) as TADSSTreeNode);
        if not Assigned(ChildNode) then
        begin
          ChildNode := (TreeView1.Items.AddChild(Node, SearchResult.Find('cn').GetReadable()) as TADSSTreeNode);
          ChildNode.HasChildren := True;
        end;
        if Assigned(ChildNode.fAttributes) then
          FreeAndNil(ChildNode.fAttributes);
        ChildNode.fAttributes := TLdapAttributeList(SearchResult.Attributes.Clone);
      end;
    until LdapClient.SearchCookie = '';

    for i := Node.Count - 1 downto 0 do
    begin
      if not ChildCache.Exists(Node.Items[i].Text) then
        TreeView1.Items.Delete(node.Items[i]);
    end;
    Node.HasChildren := Node.Count > 0;
  finally
    LdapClient.SearchEnd;
    Screen.Cursor := c;
  end;

  if node = fADSSSiteNode then
    Node.CustomSort(@CustomSortSitesNode);
  if node.Text = 'Subnets' then
  begin
    Node.CustomSort(@CustomSortSubnetsNode);
  end;
end;

function TFrmModuleSitesAndServices.GetLdapClient: TRsatLdapClient;
begin
  result := fModule.RSAT.LdapClient;
end;

procedure TFrmModuleSitesAndServices.UpdateGrid(Node: TADSSTreeNode);
var
  SearchResult: TLdapResult;
  RowData: TDocVariantData;
  Attribute: TLdapAttribute;
  c: TCursor;
  Filter: String;
  options: RawUtf8;
  optionsValue: Longint;

  procedure FillFromServer(RowData: PDocVariantData; Attribute: TLdapAttribute);
  var
    fromServer, fromServerCN: RawUtf8;
    fromServerCNSplitted: TStringArray;
  begin
    if not Assigned(Attribute) then
      Exit;

    fromServer := Attribute.GetReadable();
    if (fromServer = '') then
      Exit;
    fromServerCN := DNToCN(fromServer);
    if (fromServerCN = '') then
      Exit;
    fromServerCNSplitted := String(fromServerCN).Split('/');
    if (Length(fromServerCNSplitted) < 6) then
      Exit;
    RowData^.AddOrUpdateValue('fromServer', fromServerCNSplitted[5]);
    RowData^.AddOrUpdateValue('fromSite', fromServerCNSplitted[3]);
  end;

  procedure FillSiteObject(RowData: PDocVariantData; Attribute: TLdapAttribute);
  var
    site, siteCN: RawUtf8;
    siteCNSplitted: TStringArray;
  begin
    if not Assigned(Attribute) then
      Exit;

    site := Attribute.GetReadable();
    if (site = '') then
      Exit;
    siteCN := DNToCN(site);
    if (siteCN = '') then
      Exit;
    siteCNSplitted := String(siteCN).Split('/');
    RowData^.AddOrUpdateValue('site', siteCNSplitted[high(siteCNSplitted)]);
  end;

begin
  TisGrid1.Clear;
  RowData.Init();

  if not Assigned(Node) then
    Node := (TreeView1.Selected as TADSSTreeNode);
  if not Assigned(Node) then
  begin
    if Assigned(fLog) then
      fLog.Add.Log(sllError, '% - No node assigned.', [TisGrid1.Name]);
    Exit;
  end;

  if Node = fADSSRootNode then
  begin
    UpdateRootGrid;
    Exit;
  end;


  case Node.ObjectType of
    'siteContainer': UpdateGridColumns(['name', 'type', 'description', 'location']);
    'subnetContainer': UpdateGridColumns(['name', 'site', 'location', 'type', 'description']);
    'interSiteTransport': UpdateGridColumns(['name', 'type', 'description', 'cost', 'replicationInterval']);
    'serverContainer': UpdateGridColumns(['name', 'domain', 'bridgehead', 'dcType', 'description']);
    'nTDSDSA': UpdateGridColumns(['name', 'fromServer', 'fromSite', 'type', 'description']);
    else
      UpdateGridColumns(['name', 'type', 'description']);
  end;

  TisGrid1.BeginUpdate;
  LdapClient.SearchBegin();
  try
    c := Screen.Cursor;
    Screen.Cursor := crHourGlass;
    LdapClient.SearchScope := lssSingleLevel;
    Filter := '';
    repeat
      if not LdapClient.Search(Node.DistinguishedName, False, Filter, ['*']) then
        Exit;

      for SearchResult in LdapClient.SearchResult.Items do
      begin
        if not Assigned(SearchResult) then
          continue;
        RowData.AddOrUpdateValue('distinguishedName', SearchResult.Find('distinguishedName').GetReadable());
        Attribute := SearchResult.Find('objectClass');
        if Assigned(Attribute) then
          RowData.AddOrUpdateValue('type', Attribute.GetReadable(Attribute.Count - 1));
        options := SearchResult.Find('options').GetReadable();
        if (RowData.S['type'] = 'nTDSConnection') and (options <> '') and TryStrToInt(options, optionsValue) and ((optionsValue and 1) = 1) then
          RowData.AddOrUpdateValue('name', '<automatically generated>')
        else
          RowData.AddOrUpdateValue('name', SearchResult.Find('cn').GetReadable());
        RowData.AddOrUpdateValue('description', SearchResult.Find('description').GetReadable());
        RowData.AddOrUpdateValue('cost', SearchResult.Find('cost').GetReadable());
        RowData.AddOrUpdateValue('replicationInterval', SearchResult.Find('replInterval').GetReadable());

        FillSiteObject(@RowData, SearchResult.Find('siteObject'));
        FillFromServer(@RowData, SearchResult.Find('fromServer'));

        TisGrid1.Data.AddItem(RowData);
        RowData.Clear;
      end;
    until LdapClient.SearchCookie = '';
  finally
    LdapClient.SearchEnd;
    TisGrid1.EndUpdate;
    TisGrid1.LoadData();
    TisGrid1.ClearSelection;
    TisGrid1.FocusedNode := nil;
    Screen.Cursor := c;
  end;
end;

procedure TFrmModuleSitesAndServices.UpdateGridColumns(Names: TStringArray);
var
  i: Integer;
  Column: TTisGridColumn;

  function ArrayContains(Names: TStringArray; str: String): Boolean;
  var
    N: String;
  begin
    result := False;

    for N in Names do
      if (N = str) then
        Exit(True);
  end;
begin
  i := 0;
  Column := TisGrid1.FindColumnByIndex(i);
  while Assigned(Column) do
  begin
    Inc(i);
    if ArrayContains(Names, Column.PropertyName) then
      Column.Options := Column.Options + [coVisible]
    else
      Column.Options := Column.Options - [coVisible];
    Column := TisGrid1.FindColumnByIndex(i);
  end;
  for i := 0 to High(Names) do
  begin
    Column := TisGrid1.FindColumnByPropertyName(Names[i]);
    Column.Position := i;
  end;
end;

procedure TFrmModuleSitesAndServices.UpdateRootGrid;
var
  RowData: TDocVariantData;
begin
  TisGrid1.Clear;
  UpdateGridColumns(['name', 'type']);

  RowData.Init;

  RowData.AddOrUpdateValue('name', fADSSSiteNode.Text);
  RowData.AddOrUpdateValue('type', fADSSSiteNode.ObjectType);
  RowData.AddOrUpdateValue('distinguishedName',
    fADSSSiteNode.DistinguishedName);
  TisGrid1.Data.AddItem(RowData);

  RowData.Clear;

  if fADSSServiceNode.Visible then
  begin
    RowData.AddOrUpdateValue('name', fADSSServiceNode.Text);
    RowData.AddOrUpdateValue('type', fADSSServiceNode.ObjectType);
    RowData.AddOrUpdateValue('distinguishedName',
      fADSSServiceNode.DistinguishedName);
    TisGrid1.Data.AddItem(RowData);
  end;

  TisGrid1.LoadData;
  TisGrid1.ClearSelection;
  TisGrid1.FocusedNode := nil;
end;


procedure TFrmModuleSitesAndServices.BackupNodes(BackupData: PDocVariantData);
var
  Item: TTreeNode;
  BackupRow: PDocVariantData;
begin
  if not Assigned(BackupData) then
    Exit;

  for Item in TreeView1.Items do
  begin
    if not Assigned(Item.Parent) then
      continue;
    BackupRow := BackupData^.O_[(Item.Parent as TADSSTreeNode).DistinguishedName]^.O_[(Item as TADSSTreeNode).DistinguishedName];
    BackupRow^.AddOrUpdateValue('name', Item.Text);
    BackupRow^.AddOrUpdateValue('selected', Item.Selected);
    BackupRow^.AddOrUpdateValue('focused', Item.Focused);
    BackupRow^.AddOrUpdateValue('hasChildren', Item.HasChildren);
    BackupRow^.AddOrUpdateValue('expanded', Item.Expanded);
    BackupRow^.AddOrUpdateValue('imageIndex', Item.ImageIndex);
    BackupRow^.AddOrUpdateValue('selectedIndex', Item.SelectedIndex);
    BackupRow^.AddOrUpdateValue('distinguishedName', (Item as TADSSTreeNode).DistinguishedName);
    BackupRow^.AddOrUpdateValue('objectClass', (Item as TADSSTreeNode).fAttributes.Find('objectClass').GetVariant());
  end;
end;

procedure TFrmModuleSitesAndServices.RestoreNodes(BackupData: PDocVariantData;
  RootNode: TADSSTreeNode);
  procedure RestoreNode(Node: TADSSTreeNode);
  var
    NewNode: TADSSTreeNode;
    BackupRow: PDocVariantData;
  begin
    if not BackupData^.Exists(Node.DistinguishedName) then
      Exit;

    for BackupRow in BackupData^.O[Node.DistinguishedName]^.Objects do
    begin
      NewNode := (TreeView1.Items.AddChild(Node, '') as TADSSTreeNode);
      NewNode.DistinguishedName := BackupRow^.S['distinguishedName'];
      NewNode.SetObjectTypes(BackupRow^.A['objectClass']^.ToRawUtf8DynArray);
      NewNode.Text := BackupRow^.S['name'];
      RestoreNode(NewNode);
      NewNode.Selected := BackupRow^.B['selected'];
      NewNode.HasChildren := BackupRow^.B['hasChildren'];
      NewNode.Focused := BackupRow^.B['focused'];
      if BackupRow^.B['expanded'] then
        NewNode.Expand(False);
      NewNode.ImageIndex := BackupRow^.I['imageIndex'];
      NewNode.SelectedIndex := BackupRow^.I['selectedIndex'];
    end;
  end;

begin
  RestoreNode(RootNode);
end;

procedure TFrmModuleSitesAndServices.BeginUpdate;
begin
  TreeView1.BeginUpdate;
  Inc(fUpdating);
end;

procedure TFrmModuleSitesAndServices.EndUpdate;
begin
  TreeView1.EndUpdate;
  Dec(fUpdating);
end;

function TFrmModuleSitesAndServices.GetSelectedObjects: TRawUtf8DynArray;

  function GetSelecteedObjectsInTree: TRawUtf8DynArray;
  begin
    result := nil;
    if Assigned(fLog) then
      fLog.Add.Log(sllTrace, 'Focus on TreeView', Self);

    if not Assigned(TreeView1.Selected) then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllTrace, 'No selected node.', Self);
      Exit;
    end;

    Insert((TreeView1.Selected as TADSSTreeNode).DistinguishedName, result, 0);
  end;

  function GetSelecteedObjectsInGrid: TRawUtf8DynArray;
  var
    SelectedRows: TDocVariantData;
    Count: Integer;
    Row: PDocVariantData;
  begin
    result := nil;
    if Assigned(fLog) then
      fLog.Add.Log(sllTrace, 'Focus on Grid', Self);
    if (TisGrid1.SelectedCount <= 0) then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllTrace, 'No selected item', Self);
      Exit;
    end;

    SelectedRows := TisGrid1.SelectedRows;
    SetLength(result, SelectedRows.Count);

    Count := 0;
    for Row in SelectedRows.Objects do
    begin
      if not Assigned(Row) then
        continue;

       if Row^.Exists('distinguishedName') then
       begin
         Insert(Row^.U['distinguishedName'], result, Count);
         Inc(Count);
       end;
    end;
  end;
begin
  result := [];

  if TisGrid1.Focused then
  begin
    result := GetSelecteedObjectsInGrid;
    if (Length(result) = 0) then
      result := GetSelecteedObjectsInTree;
  end
  else
  if TreeView1.Focused then
  begin
    result := GetSelecteedObjectsInTree;
  end
  else
    if Assigned(fLog) then
      fLog.Add.Log(sllWarning, 'Focus is not on grid nor tree.', Self);
end;

function TFrmModuleSitesAndServices.GetFocusedObject(OnlyContainer: Boolean
  ): RawUtf8;
var
  ObjectClass: RawUtf8;

  function GetFocusedObjectInGrid(var ObjectClass: RawUtf8): RawUtf8;
  var
    Row: PDocVariantData;
  begin
    Row := TisGrid1.FocusedRow;
    if not Assigned(Row) or not Row^.Exists('distinguishedName') then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllTrace, 'No focused Row on Grid', Self);
      Exit;
    end;

    result := Row^.U['distinguishedName'];
    if Row^.Exists('objectClass') then
      ObjectClass := Row^.U['objectClass']
    else
      ObjectClass := Row^.U['type']
  end;

  function GetFocusedObjectInTree(var ObjectClass: RawUtf8): RawUtf8;
  begin
    if not Assigned(TreeView1.Selected) then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllTrace, 'No node selected on TreeView', Self);
      Exit;
    end;

    result := (TreeView1.Selected as TADSSTreeNode).DistinguishedName;
    ObjectClass := (TreeView1.Selected as TADSSTreeNode).ObjectType;
  end;
begin
  result := '';

  if TisGrid1.Focused then
  begin
    result := GetFocusedObjectInGrid(ObjectClass);
    if (result = '') then // If no result, fallback to tree selection
      result := GetFocusedObjectInTree(ObjectClass);
  end
  else if TreeView1.Focused then
  begin
    result := GetFocusedObjectInTree(ObjectClass);
  end
  else
  begin
    if Assigned(fLog) then
      fLog.Add.Log(sllWarning, 'Focus is not on grid nor tree.', Self);
    Exit;
  end;

  if OnlyContainer and not IsContainer(ObjectClass) then
    result := GetParentDN(result);
end;

function TFrmModuleSitesAndServices.GetFocusedObjectClass: RawUtf8;
var
  Row: PDocVariantData;

  function GetFocusedObjectClassInTree: RawUtf8;
  begin
    if not Assigned(TreeView1.Selected) then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllTrace, 'No node selected', Self);
      Exit;
    end;

    result := (TreeView1.Selected as TADSSTreeNode).ObjectType;
  end;
begin
  result := '';

  if TisGrid1.Focused then
  begin
    Row := TisGrid1.FocusedRow;
    if not Assigned(Row) or not Row^.Exists('objectClass') then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllTrace, 'Not assigned Row in grid or no objectClass', Self);
      result := GetFocusedObjectClassInTree;
    end
    else
      Result := Row^.U['objectClass'];
  end
  else if TreeView1.Focused then
  begin
    result := GetFocusedObjectClassInTree;
  end
  else
  begin
    if Assigned(fLog) then
      fLog.Add.Log(sllWarning, 'Focus is not on grid nor tree.', Self);
    Exit;
  end;
end;

procedure TFrmModuleSitesAndServices.LdapConnectEvent(Sender: TObject);
begin
  fModule.NeedRefresh := True;
end;

procedure TFrmModuleSitesAndServices.LdapCloseEvent(Sender: TObject);
begin
  fADSSServiceNode.DeleteChildren;
  fADSSSiteNode.DeleteChildren;
  FreeAndNil(fADSSServiceNode.fAttributes);
  FreeAndNil(fADSSSiteNode.fAttributes);

  TisGrid1.Clear;
end;

procedure TFrmModuleSitesAndServices.OnADSSOptionsChanged(Option: TOption);
var
  ADSSOption: TModuleADSSOption absolute Option;
begin
  if Assigned(fADSSSiteNode) then
  begin
    fADSSSiteNode.DeleteChildren;
    fADSSSiteNode.Expand(False);
  end;

  if Assigned(fADSSServiceNode) then
  begin
    fADSSServiceNode.DeleteChildren;
    fADSSServiceNode.Visible := ADSSOption.ShowService;
  end;
end;

function TFrmModuleSitesAndServices.CustomSortSitesNode(Node1, Node2: TTreeNode
  ): integer;
begin
  if Node1.Text = 'Subnets' then
  begin
    result := -10;
    Exit;
  end;
  if Node2.Text = 'Subnets' then
  begin
    result := 10;
    Exit;
  end;
  if Node1.Text = 'Inter-Site Transports' then
  begin
    result := -10;
    Exit;
  end;
  if Node2.Text = 'Inter-Site Transports' then
  begin
    result := 10;
    Exit;
  end;
  result := Node1.DefaultTreeViewSort(Node1, Node2);
end;

function TFrmModuleSitesAndServices.CustomSortSubnetsNode(Node1,
  Node2: TTreeNode): integer;
var
  IP1, IP2: String;
begin
  IP1 := Node1.Text.Split('/')[0];
  IP2 := Node2.Text.Split('/')[0];

  result := CompareIP(ParseIP(IP1), ParseIP(IP2));
end;

constructor TFrmModuleSitesAndServices.Create(Context: IOpenRSATUIContext);
begin
  inherited Create(Context.ComponentOwner);

  fEnabled := True;
  fUpdating := 0;
  fLog := TADSSLog;
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Create', Self);

  fIContext := Context;
  fModule := TModuleADSS.Create(Context.RSAT);

  fModule.Option.RegisterObserver(@OnADSSOptionsChanged);

  Image1.Visible := not IsDarkMode;
  Image2.Visible := not Image1.Visible;

  fADSSRootNode := (TreeView1.Items.Add(nil, 'Active Directory Sites and Services') as TADSSTreeNode);
  fADSSRootNode.ImageIndex := Ord(ileADSiteTool);
  fADSSRootNode.SelectedIndex := fADSSRootNode.ImageIndex;

  fADSSSiteNode := (TreeView1.Items.AddChild(fADSSRootNode, 'Sites') as TADSSTreeNode);
  fADSSSiteNode.HasChildren := True;
  fADSSServiceNode := (TreeView1.Items.AddChild(fADSSRootNode, 'Services') as TADSSTreeNode);
  fADSSServiceNode.HasChildren := True;
  fADSSServiceNode.Visible := fModule.ShowService;
  fADSSRootNode.Expand(False);
end;

destructor TFrmModuleSitesAndServices.Destroy;
begin
  FreeAndNil(fModule);

  inherited Destroy;
end;

procedure TFrmModuleSitesAndServices.Refresh;
var
  c: TCursor;
  SearchResult: TLdapResult;
  Filter, cn: RawUtf8;
  BackupCursor: TCursor;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Refresh');

  if not Assigned(fADSSServiceNode.fAttributes) or not Assigned(fADSSSiteNode.fAttributes) then
  begin
    LdapClient.SearchBegin();
    BeginUpdate;
    try
      BackupCursor := Screen.Cursor;
      Screen.Cursor := crHourGlass;

      LdapClient.SearchScope := lssSingleLevel;

      Filter := '(|(cn=Sites)(cn=Services))';
      repeat
        if not LdapClient.Search(LdapClient.ConfigDN, False, Filter, ['*']) then
          Exit;
        for SearchResult in LdapClient.SearchResult.Items do
        begin
          if not Assigned(SearchResult) then
            continue;

          cn := SearchResult.Find('cn').GetReadable();

          if (cn = fADSSServiceNode.Text) then
            fADSSServiceNode.fAttributes := TLdapAttributeList(SearchResult.Attributes.Clone)
          else if (cn = fADSSSiteNode.Text) then
            fADSSSiteNode.fAttributes := TLdapAttributeList(SearchResult.Attributes.Clone);
        end;
      until LdapClient.SearchCookie = '';
    finally
      EndUpdate;
      LdapClient.SearchEnd;
      Screen.Cursor := BackupCursor;
    end;
    fADSSSiteNode.Expand(False);
    if fADSSServiceNode.Visible then
      fADSSServiceNode.Expand(False);
  end;

  c := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  try
    RefreshLdapNode();
    UpdateGrid(nil);
  finally
    Screen.Cursor := c;
  end;
end;

procedure TFrmModuleSitesAndServices.Load;
begin

end;

function TFrmModuleSitesAndServices.GetModule: TModule;
begin
  result := fModule;
end;

function TFrmModuleSitesAndServices.GetFrmOptionClass: TFrameOptionClass;
begin
  result := TFrmModuleADSSOptions;
end;

function TFrmModuleSitesAndServices.GetOnLdapConnect: TNotifyEvent;
begin
  result := @LdapConnectEvent;
end;

function TFrmModuleSitesAndServices.GetOnLdapClose: TNotifyEvent;
begin
  result := @LdapCloseEvent;
end;

end.

