unit uvisproperties;

{$mode ObjFPC}{$H+}
{$modeSwitch advancedRecords}
{$WARN 6058 off : Call to subroutine "$1" marked as inline is not inlined}
interface

uses
  ActnList,
  Buttons,
  Classes,
  ComCtrls,
  DateTimePicker,
  Dialogs,
  ExtCtrls,
  Forms,
  Menus,
  Graphics,
  StdCtrls,
  ShellCtrls,
  PairSplitter,
  IniPropStorage,
  SysUtils,
  tis.ui.grid.core,
  VirtualTrees,
  mormot.core.base,
  mormot.core.log,
  mormot.core.os.security,
  mormot.core.variants,
  mormot.crypt.x509,
  mormot.net.ldap,
  Controls,
  ucommon,
  uopenrsatuicontextinterface,
  ucoredatamodule,
  upropertyframe,
  uproperty,
  ulog,
  ursat;

type

  TAttributEditorFilter = (
    aefOnlyAvailableValues,
    aefOnlyWritableValues,
    aefMandatory,
    aefOptional,
    aefConstructed,
    aefBacklinks,
    aefSystemOnly
  );

  TAttributEditorFilters = set of TAttributEditorFilter;

  { TVisProperties }

  TVisProperties = class(TForm)
    Action_Cancel: TAction;
    Action_AttributesModify: TAction;
    Action_LAPSCopyPassword: TAction;
    Action_LAPSShowPassword: TAction;
    Action_LAPSExpireNow: TAction;
    IniPropStorage1: TIniPropStorage;
    PageControl: TPageControl;
    // Bottom Panel ---------------------------------------------------------
    Panel_Bottom: TPanel;
      Btn_BottomApply: TBitBtn;
      Btn_BottomCancel: TBitBtn;
      Btn_BottomOK: TBitBtn;
    // Actions
    ActionList: TActionList;
      Action_AttributesOptional: TAction;
      Action_AttributesConstructed: TAction;
      Action_AttributesBacklinks: TAction;
      Action_AttributesSystemOnly: TAction;
      Action_AttributesMandatory: TAction;
      Action_AttributesShowWritable: TAction;
      Action_AttributesShowValues: TAction;
      Action_AttributesFilter: TAction;
      Action_CertificateView: TAction;
      Action_CertificateCopy: TAction;
      Action_CertificateRemove: TAction;
      Action_MemberOfAdd: TAction;
      Action_MemberOfDelete: TAction;
      Action_Apply: TAction;
      Action_OK: TAction;
      Action_MembersDelete: TAction;
      Action_MembersAdd: TAction;
      Action_ManagedByCheckBox: TAction;
      Action_ManagedByClear: TAction;
      Action_ManagedByProperties: TAction;
      Action_ManagedByChange: TAction;
      Action_OrganizationClear: TAction;
      Action_OrganizationProperties: TAction;
      Action_SecurityDeleteUser: TAction;
      Action_SecurityAddUser: TAction;
      Action_SecurityAdvanced: TAction;
    procedure Action_ApplyExecute(Sender: TObject);
    procedure Action_ApplyUpdate(Sender: TObject);
    procedure Action_CancelExecute(Sender: TObject);
    procedure Action_OKExecute(Sender: TObject);

    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormDropFiles(Sender: TObject; const FileNames: array of string);
    function FormHelp(Command: Word; Data: PtrInt; var CallHelp: Boolean
      ): Boolean;
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormShow(Sender: TObject);
    procedure IniPropStorage1RestoreProperties(Sender: TObject);
    procedure IniPropStorage1SaveProperties(Sender: TObject);

    procedure PageControlChange(Sender: TObject);

    procedure Show; reintroduce;
    procedure SetFocus; reintroduce;
  private
    fProperty: TProperty;
    fIContext: IOpenRSATUIContext;
    fPropertyFrameList: Array of TPropertyFrame;
    fDistinguishedName: RawUtf8;

    function DoBeforeApply: Boolean;
    procedure DoAfterApply;
    function GetLdapClient: TLdapClient;
    function LoadAttributes: Boolean;
    procedure OnSearchEventFillAttributes(Sender: TObject);
    procedure LoadView;
    procedure UpdateTabs;
    procedure NewTab(NewFrameClass: TPropertyFrameClass);
  public
    constructor Create(Context: IOpenRSATUIContext; ADistinguishedName: RawUtf8); reintroduce;
    destructor Destroy(); override;

    property DistinguishedName: RawUtf8 read fDistinguishedName;
    property LdapClient: TLdapClient read GetLdapClient;
  end;

const
  ACCOUNTDISABLE             = $000002;
  PASSWD_CANT_CHANGE         = $000040;
  ENCRYPTED_TEXT_PWD_ALLOWED = $000080;
  DONT_EXPIRE_PASSWORD       = $010000;
  SMARTCARD_REQUIRED         = $040000;
  NOT_DELEGATED              = $100000;
  USE_DES_KEY_ONLY           = $200000;
  DONT_REQUIRE_PREAUTH       = $400000;
  AES128 = $08;
  AES256 = $10;

  /// standard long identifier of Certificate usage
  // - i.e. match OpenSSL PX509.ExtendedKeyUsage/KeyUsage text
  CEKU_FULLTEXT: array[TXExtendedKeyUsage] of RawUtf8 = (
    'None',                                       //xkuNone
    'Server Authentification',                    //xkuServerAuth
    'Client Authentification',                    //xkuClientAuth
    'Code Signing',                               //xkuCodeSigning
    'Email Protection',                           //xkuEmailProtection
    'Time Stamping',                              //xkuTimeStamping
    'Online Certificate Status Protocol Signing', //xkuOcspSigning
    'Ms Publisher');                              //xkuMsPublisher

  SELF_MEMBERSHIP_TEXT_GUID = '{bf9679c0-0de6-11d0-a285-00aa003049e2}';

  WELL_KNOWN_SID_NAMES: array[TWellKnownSid] of String = (
    rsWellKnownSidNull,                                            // wksNull,
    rsWellKnownSidWorld,                                           // wksWorld,
    rsWellKnownSidLocal,                                           // wksLocal,
    rsWellKnownSidConsoleLogon,                                    // wksConsoleLogon,
    rsWellKnownSidCreatorOwner,                                    // wksCreatorOwner,
    rsWellKnownSidCreatorGroup,                                    // wksCreatorGroup,
    rsWellKnownSidCreatorOwnerServer,                              // wksCreatorOwnerServer,
    rsWellKnownSidCreatorGroupServer,                              // wksCreatorGroupServer,
    rsWellKnownSidCreatorOwnerRights,                              // wksCreatorOwnerRights,
    rsWellKnownSidIntegrityUntrusted,                              // wksIntegrityUntrusted,
    rsWellKnownSidIntegrityLow,                                    // wksIntegrityLow,
    rsWellKnownSidIntegrityMedium,                                 // wksIntegrityMedium,
    rsWellKnownSidIntegrityMediumPlus,                             // wksIntegrityMediumPlus,
    rsWellKnownSidIntegrityHigh,                                   // wksIntegrityHigh,
    rsWellKnownSidIntegritySystem,                                 // wksIntegritySystem,
    rsWellKnownSidIntegrityProtectedProcess,                       // wksIntegrityProtectedProcess,
    rsWellKnownSidIntegritySecureProcess,                          // wksIntegritySecureProcess,
    rsWellKnownSidAuthenticationAuthorityAsserted,                 // wksAuthenticationAuthorityAsserted,
    rsWellKnownSidAuthenticationServiceAsserted,                   // wksAuthenticationServiceAsserted,
    rsWellKnownSidAuthenticationFreshKeyAuth,                      // wksAuthenticationFreshKeyAuth,
    rsWellKnownSidAuthenticationKeyTrust,                          // wksAuthenticationKeyTrust,
    rsWellKnownSidAuthenticationKeyPropertyMfa,                    // wksAuthenticationKeyPropertyMfa,
    rsWellKnownSidAuthenticationKeyPropertyAttestation,            // wksAuthenticationKeyPropertyAttestation,
    rsWellKnownSidNtAuthority,                                     // wksNtAuthority,
    rsWellKnownSidDialup,                                          // wksDialup,
    rsWellKnownSidNetwork,                                         // wksNetwork,
    rsWellKnownSidBatch,                                           // wksBatch,
    rsWellKnownSidInteractive,                                     // wksInteractive,
    rsWellKnownSidService,                                         // wksService,
    rsWellKnownSidAnonymous,                                       // wksAnonymous,
    rsWellKnownSidProxy,                                           // wksProxy,
    rsWellKnownSidEnterpriseControllers,                           // wksEnterpriseControllers,
    rsWellKnownSidSelf,                                            // wksSelf,
    rsWellKnownSidAuthenticatedUser,                               // wksAuthenticatedUser,
    rsWellKnownSidRestrictedCode,                                  // wksRestrictedCode,
    rsWellKnownSidTerminalServer,                                  // wksTerminalServer,
    rsWellKnownSidRemoteLogonId,                                   // wksRemoteLogonId,
    rsWellKnownSidThisOrganisation,                                // wksThisOrganisation,
    rsWellKnownSidIisUser,                                         // wksIisUser,
    rsWellKnownSidLocalSystem,                                     // wksLocalSystem,
    rsWellKnownSidLocalService,                                    // wksLocalService,
    rsWellKnownSidNetworkService,                                  // wksNetworkService,
    rsWellKnownSidLocalAccount,                                    // wksLocalAccount,
    rsWellKnownSidLocalAccountAndAdministrator,                    // wksLocalAccountAndAdministrator,
    rsWellKnownSidBuiltinDomain,                                   // wksBuiltinDomain,
    rsWellKnownSidBuiltinAdministrators,                           // wksBuiltinAdministrators,
    rsWellKnownSidBuiltinUsers,                                    // wksBuiltinUsers,
    rsWellKnownSidBuiltinGuests,                                   // wksBuiltinGuests,
    rsWellKnownSidBuiltinPowerUsers,                               // wksBuiltinPowerUsers,
    rsWellKnownSidBuiltinAccountOperators,                         // wksBuiltinAccountOperators,
    rsWellKnownSidBuiltinSystemOperators,                          // wksBuiltinSystemOperators,
    rsWellKnownSidBuiltinPrintOperators,                           // wksBuiltinPrintOperators,
    rsWellKnownSidBuiltinBackupOperators,                          // wksBuiltinBackupOperators,
    rsWellKnownSidBuiltinReplicator,                               // wksBuiltinReplicator,
    rsWellKnownSidBuiltinRasServers,                               // wksBuiltinRasServers,
    rsWellKnownSidBuiltinPreWindows2000CompatibleAccess,           // wksBuiltinPreWindows2000CompatibleAccess,
    rsWellKnownSidBuiltinRemoteDesktopUsers,                       // wksBuiltinRemoteDesktopUsers,
    rsWellKnownSidBuiltinNetworkConfigurationOperators,            // wksBuiltinNetworkConfigurationOperators,
    rsWellKnownSidBuiltinIncomingForestTrustBuilders,              // wksBuiltinIncomingForestTrustBuilders,
    rsWellKnownSidBuiltinPerfMonitoringUsers,                      // wksBuiltinPerfMonitoringUsers,
    rsWellKnownSidBuiltinPerfLoggingUsers,                         // wksBuiltinPerfLoggingUsers,
    rsWellKnownSidBuiltinAuthorizationAccess,                      // wksBuiltinAuthorizationAccess,
    rsWellKnownSidBuiltinTerminalServerLicenseServers,             // wksBuiltinTerminalServerLicenseServers,
    rsWellKnownSidBuiltinDcomUsers,                                // wksBuiltinDcomUsers,
    rsWellKnownSidBuiltinIUsers,                                   // wksBuiltinIUsers,
    rsWellKnownSidBuiltinCryptoOperators,                          // wksBuiltinCryptoOperators,
    rsWellKnownSidBuiltinUnknown,                                  // wksBuiltinUnknown,
    rsWellKnownSidBuiltinCacheablePrincipalsGroups,                // wksBuiltinCacheablePrincipalsGroups,
    rsWellKnownSidBuiltinNonCacheablePrincipalsGroups,             // wksBuiltinNonCacheablePrincipalsGroups,
    rsWellKnownSidBuiltinEventLogReadersGroup,                     // wksBuiltinEventLogReadersGroup,
    rsWellKnownSidBuiltinCertSvcDComAccessGroup,                   // wksBuiltinCertSvcDComAccessGroup,
    rsWellKnownSidBuiltinRdsRemoteAccessServers,                   // wksBuiltinRdsRemoteAccessServers,
    rsWellKnownSidBuiltinRdsEndpointServers,                       // wksBuiltinRdsEndpointServers,
    rsWellKnownSidBuiltinRdsManagementServers,                     // wksBuiltinRdsManagementServers,
    rsWellKnownSidBuiltinHyperVAdmins,                             // wksBuiltinHyperVAdmins,
    rsWellKnownSidBuiltinAccessControlAssistanceOperators,         // wksBuiltinAccessControlAssistanceOperators,
    rsWellKnownSidBuiltinRemoteManagementUsers,                    // wksBuiltinRemoteManagementUsers,
    rsWellKnownSidBuiltinDefaultSystemManagedGroup,                // wksBuiltinDefaultSystemManagedGroup,
    rsWellKnownSidBuiltinStorageReplicaAdmins,                     // wksBuiltinStorageReplicaAdmins,
    rsWellKnownSidBuiltinDeviceOwners,                             // wksBuiltinDeviceOwners,
    rsWellKnownSidBuiltinWriteRestrictedCode,                      // wksBuiltinWriteRestrictedCode,
    rsWellKnownSidBuiltinUserModeDriver,                           // wksBuiltinUserModeDriver,
    rsWellKnownSidCapabilityInternetClient,                        // wksCapabilityInternetClient,
    rsWellKnownSidCapabilityInternetClientServer,                  // wksCapabilityInternetClientServer,
    rsWellKnownSidCapabilityPrivateNetworkClientServer,            // wksCapabilityPrivateNetworkClientServer,
    rsWellKnownSidCapabilityPicturesLibrary,                       // wksCapabilityPicturesLibrary,
    rsWellKnownSidCapabilityVideosLibrary,                         // wksCapabilityVideosLibrary,
    rsWellKnownSidCapabilityMusicLibrary,                          // wksCapabilityMusicLibrary,
    rsWellKnownSidCapabilityDocumentsLibrary,                      // wksCapabilityDocumentsLibrary,
    rsWellKnownSidCapabilityEnterpriseAuthentication,              // wksCapabilityEnterpriseAuthentication,
    rsWellKnownSidCapabilitySharedUserCertificates,                // wksCapabilitySharedUserCertificates,
    rsWellKnownSidCapabilityRemovableStorage,                      // wksCapabilityRemovableStorage,
    rsWellKnownSidCapabilityAppointments,                          // wksCapabilityAppointments,
    rsWellKnownSidCapabilityContacts,                              // wksCapabilityContacts,
    rsWellKnownSidBuiltinAnyPackage,                               // wksBuiltinAnyPackage,
    rsWellKnownSidBuiltinAnyRestrictedPackage,                     // wksBuiltinAnyRestrictedPackage,
    rsWellKnownSidNtlmAuthentication,                              // wksNtlmAuthentication,
    rsWellKnownSidSChannelAuthentication,                          // wksSChannelAuthentication,
    rsWellKnownSidDigestAuthentication                             // wksDigestAuthentication,
  );

implementation
uses
  DateUtils,
  LCLIntf,
  LCLType,
  variants,
  mormot.core.data,
  mormot.core.text,
  mormot.core.os,
  mormot.crypt.secure,
  uvispropertieslist,
  uvisadvancedsecurity,
  uvislogonhours,
  uvislogonworkstation,
  uvislistother,
  uvisattributeeditor,
  ufrmpropertyattributes,
  ufrmpropertyunixattributes,
  ufrmpropertyaccount,
  ufrmpropertyaddress,
  ufrmpropertybitlocker,
  ufrmpropertyconnections,
  ufrmpropertygeneraldefault,
  ufrmpropertygeneralsubnet,
  ufrmpropertygeneralcomputer,
  ufrmpropertygeneralgroup,
  ufrmpropertygeneralou,
  ufrmpropertygeneralsite,
  ufrmpropertygeneraluser,
  ufrmpropertygeneralvolume,
  ufrmpropertygeneralsitelink,
  ufrmpropertygeneralsitelinkbridge,
  ufrmpropertygeneralntdssitesettings,
  ufrmpropertygeneralntdsdsa,
  ufrmpropertygeneralintersitetransport,
  ufrmpropertygeneralserver,
  ufrmpropertygeneralgpo,
  ufrmpropertylaps,
  ufrmpropertylocation,
  ufrmpropertymanagedby,
  ufrmpropertymember,
  ufrmpropertymemberof,
  ufrmpropertyobject,
  ufrmpropertyoperatingsystem,
  ufrmpropertyorganization,
  ufrmpropertypublishedcertificates,
  ufrmpropertyprofile,
  ufrmpropertyntauthcertificates,
  ufrmpropertygplinks,
  ufrmpropertysecurity,
  ufrmpropertytelephone,
  ufrmpropertypso,
  ursatldapclient,
  ursatldapclientui,
  uconfig,
  uldapedit,
  ucommonui,
  udns;

{$R *.lfm}

const
  PROPERTY_USER: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralUser,
    TFrmPropertyAddress,
    TFrmPropertyAccount,
    TFrmPropertyProfile,
    TFrmPropertyTelephone,
    TFrmPropertyOrganization,
    TFrmPropertyPublishedCertificates,
    TFrmPropertyMemberOf,
    TFrmPropertyObject,
    TFrmPropertyGPLinks,
    TFrmPropertySecurity,
    TFrmPropertyAttributes,
    TFrmPropertyUnixAttributes
  );

  PROPERTY_GROUP: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralGroup,
    TFrmPropertyMember,
    TFrmPropertyMemberOf,
    TFrmPropertyManagedBy,
    TFrmPropertyObject,
    TFrmPropertyGPLinks,
    TFrmPropertySecurity,
    TFrmPropertyAttributes,
    TFrmPropertyUnixAttributes
  );

  PROPERTY_COMPUTER: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralComputer,
    TFrmPropertyOperatingSystem,
    TFrmPropertyMemberOf,
    TFrmPropertyLAPS,
    TFrmPropertyBitLocker,
    TFrmPropertyLocation,
    TFrmPropertyManagedBy,
    TFrmPropertyObject,
    TFrmPropertyGPLinks,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_ORGANIZATIONAL_UNIT: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralOU,
    TFrmPropertyManagedBy,
    TFrmPropertyObject,
    TFrmPropertyGPLinks,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_CONTACT: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralUser,
    TFrmPropertyAddress,
    TFrmPropertyTelephone,
    TFrmPropertyOrganization,
    TFrmPropertyMemberOf,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_VOLUME: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralVolume,
    TFrmPropertyManagedBy,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_SITE: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralSite,
    TFrmPropertyLocation,
    TFrmPropertyObject,
    TFrmPropertyGPLinks,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );
  
  PROPERTY_INTER_SITE_TRANSPORT: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralInterSiteTransport,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  ); 
  
  PROPERTY_SITE_LINK: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralSiteLink,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  ); 
  
  PROPERTY_SITE_LINK_BRIDGE: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralSiteLinkBridge,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );
  
  PROPERTY_NO_GENERAL: Array of TPropertyFrameClass = (
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );
  
  PROPERTY_SERVER: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralServer,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_SUBNET: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralSubnet,
    TFrmPropertyLocation,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_DOMAIN_DNS: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralDefault,
    TFrmPropertyManagedBy,
    TFrmPropertyObject,
    TFrmPropertyNTAuthCertificates,
    TFrmPropertyGPLinks,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );
  
  PROPERTY_NTDS_SITE_SETTINGS: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralNTDSSiteSettings,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );
  
  PROPERTY_NTDSDSA: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralNTDSDSA,
    TFrmPropertyConnections,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_GPO: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralGPO,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_CERTIFICATION_AUTHORITY: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralDefault,
    TFrmPropertyPublishedCertificates,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_PSO: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralDefault,
    TFrmPropertyObject,
    TFrmPropertyPSO,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

  PROPERTY_DEFAULT: Array of TPropertyFrameClass = (
    TFrmPropertyGeneralDefault,
    TFrmPropertyObject,
    TFrmPropertySecurity,
    TFrmPropertyAttributes
  );

//procedure TVisProperties.InitPanelDnsProperties();
//var
//  dnsPropertyAttr: TLdapAttribute;
//  i: Integer;
//  DNSProperty: TDNSProperty;
//  data: TDocVariantData;
//begin
//  Tab_dnsProperties.TabVisible := True;
//
//  dnsPropertyAttr := Attributes.Find('dNSProperty');
//
//  if not Assigned(dnsPropertyAttr) then
//    Exit;
//
//  data.init();
//  TisGrid2.Clear;
//  TisGrid2.BeginUpdate;
//  try
//    for i := 0 to dnsPropertyAttr.Count - 1 do
//    begin
//      if not DNSPropertyBytesToRecord(DNSProperty, PByteArray(dnsPropertyAttr.GetRaw(i))^) then
//        Exit;
//      data.AddOrUpdateValue('dataLength', DNSProperty.DataLength);
//      data.AddOrUpdateValue('nameLength', DNSProperty.NameLength);
//      data.AddOrUpdateValue('flag', DNSProperty.Flag);
//      data.AddOrUpdateValue('version', DNSProperty.Version);
//      data.AddOrUpdateValue('_id', DNSProperty.Id);
//      data.AddOrUpdateValue('id', DnsPropertyIdToString(TDnsPropertyId(DNSProperty.Id)));
//      data.AddOrUpdateValue('data', DNSPropertyDataToString(DNSProperty));
//      data.AddOrUpdateValue('name', DNSProperty.Name);
//      TisGrid2.Data.AddItem(data);
//      data.clear;
//    end;
//  finally
//    TisGrid2.EndUpdate;
//    TisGrid2.LoadData();
//  end;
//end;

//procedure TVisProperties.InitPanelDnsRecord();
//var
//  dnsRecordsAttr: TLdapAttribute;
//  i: Integer;
//  DNSRecord: TDNSRecord;
//  data: TDocVariantData;
//begin
//  Tab_dnsRecords.TabVisible := True;
//
//  dnsRecordsAttr := Attributes.Find('dnsRecord');
//  if not Assigned(dnsRecordsAttr) then
//    Exit;
//
//  data.init();
//  TisGrid3.Clear;
//  TisGrid3.BeginUpdate;
//  try
//    for i := 0 to dnsRecordsAttr.Count - 1 do
//    begin
//      DNSRecordBytesToRecord(DNSRecord, PByteArray(dnsRecordsAttr.GetRaw(i))^);
//      data.AddOrUpdateValue('dataLength', DNSRecord.DataLength);
//      data.AddOrUpdateValue('type', DNSRecord.RecType);
//      data.AddOrUpdateValue('version', DNSRecord.Version);
//      data.AddOrUpdateValue('rank', DNSRecord.Rank);
//      data.AddOrUpdateValue('flags', DNSRecord.Flags);
//      data.AddOrUpdateValue('serial', DNSRecord.Serial);
//      data.AddOrUpdateValue('ttlSeconds', DNSRecord.TtlSeconds);
//      data.AddOrUpdateValue('reserved', DNSRecord.Reserved);
//      data.AddOrUpdateValue('timestamp', DNSRecord.Timestamp);
//      data.AddOrUpdateValue('data', DNSRecordDataToString(DNSRecord));
//      TisGrid3.Data.AddItem(data);
//      data.Clear;
//    end;
//  finally
//    TisGrid3.EndUpdate;
//    TisGrid3.LoadData();
//  end;
//end;

{ TVisProperties }

constructor TVisProperties.Create(Context: IOpenRSATUIContext;
  ADistinguishedName: RawUtf8);
begin
  Inherited Create(Context.ComponentOwner);

  fDistinguishedName := ADistinguishedName;
  fIContext := Context;

  fProperty := TProperty.Create(Context.RSAT);
  if not Assigned(LdapClient) or
     not LdapClient.Connected or
     (fDistinguishedName = '') then
    Exit;

  IniPropStorage1.IniFileName := VisBakFilePath;
  UnifyButtonsWidth([Btn_BottomApply, Btn_BottomCancel, Btn_BottomOK]);
end;

destructor TVisProperties.Destroy();
begin
  FreeAndNil(fProperty);

  Inherited;
end;

procedure TVisProperties.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  fIContext.CloseProperty(Self.DistinguishedName);
end;

procedure TVisProperties.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if (ModalResult = mrCancel) and fProperty.IsModified then
  begin
    CanClose := Dialogs.MessageDlg(rsWarning, rsUnsavedChangeQuit, mtWarning, mbYesNoCancel, 0) = mrYes;
    Exit;
   end;
  CanClose := True;
end;

procedure TVisProperties.FormDropFiles(Sender: TObject;
  const FileNames: array of string);
begin
  (PageControl.ActivePage.controls[0] as TPropertyFrame).DropFiles(FileNames);
end;

function TVisProperties.FormHelp(Command: Word; Data: PtrInt;
  var CallHelp: Boolean): Boolean;
begin
  result := CallHelp;
  ShowMessage('Help!');
end;

procedure TVisProperties.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  case Key of
    27: Close;
  end;
end;

procedure TVisProperties.FormShow(Sender: TObject);
begin
  if LoadAttributes then
    LoadView;
  MakeFullyVisible;
end;

procedure TVisProperties.IniPropStorage1RestoreProperties(Sender: TObject);
begin
  IniPropStorage1.IniSection := Name;
  Width := MulDiv(IniPropStorage1.ReadInteger(FormatUtf8('%_Width', [Name]), Width), PixelsPerInch, 96);
  Top := MulDiv(IniPropStorage1.ReadInteger(FormatUtf8('%_Top', [Name]), Top), PixelsPerInch, 96);
  Left := MulDiv(IniPropStorage1.ReadInteger(FormatUtf8('%_Left', [Name]), Left), PixelsPerInch, 96);
  Height := MulDiv(IniPropStorage1.ReadInteger(FormatUtf8('%_Height', [Name]), Height), PixelsPerInch, 96);
  IniPropStorage1.IniSection := '';
end;

procedure TVisProperties.IniPropStorage1SaveProperties(Sender: TObject);
begin
  IniPropStorage1.IniSection := Name;
  IniPropStorage1.WriteInteger(FormatUtf8('%_Width', [Name]), MulDiv(Width, 96, PixelsPerInch));
  IniPropStorage1.WriteInteger(FormatUtf8('%_Top', [Name]), MulDiv(Top, 96, PixelsPerInch));
  IniPropStorage1.WriteInteger(FormatUtf8('%_Left', [Name]), MulDiv(Left, 96, PixelsPerInch));
  IniPropStorage1.WriteInteger(FormatUtf8('%_Height', [Name]), MulDiv(Height, 96, PixelsPerInch));
  IniPropStorage1.IniSection := '';
end;

procedure TVisProperties.Show;
begin
  {$ifndef OPENRSATTESTS}
  inherited Show();
  {$endif}
end;

procedure TVisProperties.SetFocus;
begin
  {$ifndef OPENRSATTESTS}
  inherited SetFocus;
  {$endif}
end;

function TVisProperties.DoBeforeApply: Boolean;
var
  Cancel: Boolean;
  i: Integer;
begin
  result := False;
  Cancel := False;

  for i := 0 to Length(fPropertyFrameList) - 1 do
  begin
    fPropertyFrameList[i].DoBeforeApply(Cancel);
    if Cancel then
      Exit;
  end;
  result := True;
end;

procedure TVisProperties.DoAfterApply;
var
  i: Integer;
begin
  for i := 0 to Length(fPropertyFrameList) - 1 do
    fPropertyFrameList[i].DoAfterApply;
end;

function TVisProperties.LoadAttributes: Boolean;
var
  LdapObject: TLdapResult;
begin
  result := False;
  // Fetch data
  fProperty.RSAT.LdapClient.SearchRangeBegin;
  try
    LdapObject := fProperty.RSAT.LdapClient.SearchObject(DistinguishedName, '', ['*']);
  finally
    fProperty.RSAT.LdapClient.SearchRangeEnd;
    OnSearchEventFillAttributes(fProperty.RSAT.LdapClient);
  end;
  if not Assigned(LdapObject) then
  begin
    Close();
    Exit;
  end;
  result := True;
end;

function TVisProperties.GetLdapClient: TLdapClient;
begin
  result := fProperty.RSAT.LdapClient;
end;

procedure TVisProperties.OnSearchEventFillAttributes(Sender: TObject);
var
  Ldap: TRsatLdapClient;
  GroupDN: RawUtf8;
begin
  Ldap := (Sender as TRsatLdapClient);

  // Fill Attributes
  if Ldap.SearchResult.Count > 0 then
  begin
    fProperty.EditSession.Load(LdapClient.SearchResult.Items[0].ObjectName, LdapClient.SearchResult.Items[0].Attributes);
    for GroupDN in fProperty.EditSession.GetAllReadable('memberOf') do
      fProperty.EditSession.LoadValueState(GroupDN, 'member', distinguishedName, lpPresent);
  end;
end;

procedure TVisProperties.LoadView;
var
  property_tabs: Array of TPropertyFrameClass;
  property_tab: TPropertyFrameClass;
begin
  property_tabs := PROPERTY_DEFAULT;
  case fProperty.objectType of
  'user', 'inetOrgPerson': property_tabs := PROPERTY_USER;
  'group': property_tabs := PROPERTY_GROUP;
  'computer': property_tabs := PROPERTY_COMPUTER;
  'organizationalUnit': property_tabs := PROPERTY_ORGANIZATIONAL_UNIT;
  'contact': property_tabs := PROPERTY_CONTACT;
  'volume': property_tabs := PROPERTY_VOLUME;
  'domainDNS': property_tabs := PROPERTY_DOMAIN_DNS;
  {$ifdef DEVMODE}
  'dnsZone':
  begin
    //InitPanelDefaultGeneral();
    //InitPanelObject();
    //InitPanelSecurity();
    //InitPanelAttributes();
    //InitPanelDnsProperties();
  end;
  'dnsNode':
  begin
    //InitPanelDefaultGeneral();
    //InitPanelObject();
    //InitPanelSecurity();
    //InitPanelAttributes();
    //InitPanelDnsRecord();
  end;
  {$endif}
  'site': property_tabs := PROPERTY_SITE;
  'siteLink': property_tabs := PROPERTY_SITE_LINK;
  'siteLinkBridge': property_tabs := PROPERTY_SITE_LINK_BRIDGE;
  'mSMQEnterpriseSettings': property_tabs := PROPERTY_NO_GENERAL;
  'nTDSSiteSettings': property_tabs := PROPERTY_NTDS_SITE_SETTINGS;
  'nTDSDSA': property_tabs := PROPERTY_NTDSDSA;
  'server': property_tabs := PROPERTY_SERVER;
  'subnet': property_tabs := PROPERTY_SUBNET;
  'interSiteTransport': property_tabs := PROPERTY_INTER_SITE_TRANSPORT;
  'groupPolicyContainer': property_tabs := PROPERTY_GPO;
  'certificationAuthority': property_tabs := PROPERTY_CERTIFICATION_AUTHORITY;
  'msDS-PasswordSettings': property_tabs := PROPERTY_PSO;
  end;

  for property_tab in property_tabs do
    NewTab(property_tab);
  UpdateTabs;
end;

procedure TVisProperties.UpdateTabs;
var
  PropertyFrame: TPropertyFrame;
begin
  for PropertyFrame in fPropertyFrameList do
    PropertyFrame.Update(fProperty);
end;

procedure TVisProperties.NewTab(NewFrameClass: TPropertyFrameClass);
var
  Tab: TTabSheet;
  Frame: TPropertyFrame;
begin
  Tab := PageControl.AddTabSheet;
  Frame := NewFrameClass.Create(Self, fIContext);
  Frame.Parent := Tab;
  Frame.Align := alClient;
  Tab.Caption := Frame.Caption;
  Insert(Frame, fPropertyFrameList, High(fPropertyFrameList));
end;

procedure TVisProperties.PageControlChange(Sender: TObject);
begin
  TOpenRSATLog.Add.Log(sllDebug, FormatUtf8('TVisProperties: PageControlChange: %', [PageControl.ActivePage.Name]));
end;

procedure TVisProperties.Action_ApplyExecute(Sender: TObject);
begin
  if not DoBeforeApply then
    Exit;
  fProperty.ApplyModification;
  DoAfterApply;
end;

procedure TVisProperties.Action_ApplyUpdate(Sender: TObject);
begin
  Action_Apply.Enabled := fProperty.IsModified;
end;

procedure TVisProperties.Action_CancelExecute(Sender: TObject);
begin
  Close();
end;

procedure TVisProperties.Action_OKExecute(Sender: TObject);
begin
  Action_Apply.Execute();
  Close();
end;

end.
