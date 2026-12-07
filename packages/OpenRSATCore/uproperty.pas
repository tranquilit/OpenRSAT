unit uproperty;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  mormot.core.base,
  mormot.core.os.security,
  mormot.core.variants,
  mormot.net.ldap,
  ucommon,
  ursatldapclient,
  uldapedit,
  ursat;

type

  TLAPSV1Information = record
    Expiration: TDateTime;
    Password: SpiUtf8;
  end;

  TLAPSV2Inforamtion = record
    Expiration: TDateTime;
    EncryptedPassword: RawByteString;
    WhenChanged: TDateTime;
    Account: RawUtf8;
    Password: SpiUtf8;
  end;

  TLAPSInformation = record
    LAPSV1: TLAPSV1Information;
    LAPSV2: TLAPSV2Inforamtion;
  end;

  PLAPSInformation = ^TLAPSInformation;

  TFVERecoveryInformation = record
    cn: RawUtf8;
    msFVERecoveryPassword: RawUtf8;
  end;

  PFVERecoveryInformation = ^TFVERecoveryInformation;

  TFVERecoveryInformationDynArray = Array of TFVERecoveryInformation;

  { TProperty }

  TProperty = class
  private
    fEditSession: TLdapEditSession;

    //fModifiedAttributes, fAttributes: TLdapAttributeList;
    //fTempModify: TDocVariantData;

    fRSAT: TRSAT;

    fLAPSInformation: TLAPSInformation;

    function GetDCTypeFromUAC: RawUtf8;
    function GetDirectReportsNames: TRawUtf8DynArray;
    function GetLAPSInformation: PLAPSInformation;
    function GetManagerName: RawUtf8;
    function GetSiteFromServerReference: RawUtf8;
    function GetSubnetsFromSiteObject: TRawUtf8DynArray;
  public
    /// TProperty default constructor.
    /// ARSAT: Provide an access to TRSAT instance.
    constructor Create(ARSAT: TRSAT = nil);
    destructor Destroy; override;

    /// Check for local changes.
    function IsModified: Boolean;
    /// Check for local changes on the attributeName.
    function IsModified(AttributeName: RawUtf8): Boolean;
    /// Apply changes on the active directory.
    function ApplyModification: Boolean;

    /// Retrieve all readable values of an attribute.
    function GetAllReadable(Name: RawUtf8): TRawUtf8DynArray;
    /// Retrieve a readable value at a given index of an attribute.
    function GetReadable(Name: RawUtf8; index: Integer = 0): RawUtf8;
    /// Retrieve a raw value at a given index of an attribute.
    function GetRaw(Name: RawUtf8; index: Integer = 0): RawByteString;
    function SearchObject(const AttributeNames: TRawUtf8DynArray): Boolean;

    /// Add a value to an attribute by name.
    procedure Add(Name: RawUtf8; Value: RawUtf8; Option: TLdapAddOption = aoReplaceValue);
    /// Restore the default value of an attribute by name.
    procedure Restore(Name: RawUtf8);

    procedure AddMemberOf(MemberOfList: TRawUtf8DynArray);
    procedure DeleteMemberOf(MemberOfList: TRawUtf8DynArray);

    procedure Subnets(Data: PDocVariantData);
    function UPNSuffixes: TRawUtf8DynArray;

    /// Retrieve site name from `serverReference`.
    property SiteFromServerReference: RawUtf8 read GetSiteFromServerReference;
    /// Retrieve subnets cn from `siteObject`.
    property SubnetsFromSiteObject: TRawUtf8DynArray read GetSubnetsFromSiteObject;
    /// Retrieve DC type name from User Account Control (UAC).
    property DCTypeFromUAC: RawUtf8 read GetDCTypeFromUAC;
    /// Retrieve manager name.
    property ManagerName: RawUtf8 read GetManagerName;
    /// Retrieve direct reports names.
    property DirectReportsNames: TRawUtf8DynArray read GetDirectReportsNames;
    /// Modify ACL so entry cannot change password.
    function CannotChangePassword: Boolean;
    /// Retrieve recovery informations of an object.
    /// It is object's single level subentry has an objectClass of msFVE-RecoveryInformation
    function msFVERecoveryInformation: TFVERecoveryInformationDynArray;
    /// Retrieve available attributes for an objectClass.
    function AttributesFromSchema: TRawUtf8DynArray;

    property LAPSInformation: PLAPSInformation read GetLAPSInformation;
    function NTAuthCertificatesDN: RawUtf8;
    function NTAuthCertificates: TRawByteStringDynArray;
    procedure AddNTAuthCertificate(Cert: RawByteString);
    procedure DelNTAuthCertificate(Cert: RawByteString);

    procedure UserAccountControlExclude(UserAccountControl: TUserAccountControl);
    procedure UserAccountControlInclude(UserAccountControl: TUserAccountControl);
    procedure msDSSupportedEncryptionTypeInclude(msDSSupportedEncrytionType: TMsdsSupportedEncryptionType);
    procedure msDSSupportedEncryptionTypeExclude(msDSSupportedEncrytionType: TMsdsSupportedEncryptionType);
  private
    fSecurityDescriptor: TSecurityDescriptor;

    function GetcanonicalName: RawUtf8;
    function GetCN: RawUtf8;
    function Getdescription: RawUtf8;
    function GetdistinguishedName: RawUtf8;
    function GetLdapClient: TRsatLdapClient;
    function GetmanagedBy: RawUtf8;
    function Getname: RawUtf8;
    function GetobjectClass: TRawUtf8DynArray;
    function GetobjectGuid: RawUtf8;
    function GetobjectSid: RawUtf8;
    function GetobjectType: RawUtf8;
    function GetsAMAccountName: RawUtf8;
    function GetSecurityDescriptor: PSecurityDescriptor;
    function GetwhenChanged: TDateTime;
    function GetwhenCreated: TDateTime;
    procedure SetCN(AValue: RawUtf8);
    procedure Setdescription(AValue: RawUtf8);
    procedure SetdistinguishedName(AValue: RawUtf8);
    procedure SetmanagedBy(AValue: RawUtf8);
    procedure Setname(AValue: RawUtf8);
    procedure SetobjectClass(AValue: TRawUtf8DynArray);
    procedure SetobjectGuid(AValue: RawUtf8);
    procedure SetobjectSid(AValue: RawUtf8);
    procedure SetsAMAccountName(AValue: RawUtf8);
    procedure SetSecurityDescriptor(AValue: PSecurityDescriptor);
    procedure SetwhenChanged(AValue: TDateTime);
    procedure SetwhenCreated(AValue: TDateTime);
  public
    property RSAT: TRSAT read fRSAT write fRSAT;
    property LdapClient: TRsatLdapClient read GetLdapClient;

    property EditSession: TLdapEditSession read fEditSession;
    property sAMAccountName: RawUtf8 read GetsAMAccountName write SetsAMAccountName;
    property distinguishedName: RawUtf8 read GetdistinguishedName write SetdistinguishedName;
    property canonicalName: RawUtf8 read GetcanonicalName;
    property name: RawUtf8 read Getname write Setname;
    property CN: RawUtf8 read GetCN write SetCN;
    property description: RawUtf8 read Getdescription write Setdescription;
    property managedBy: RawUtf8 read GetmanagedBy write SetmanagedBy;
    property objectClass: TRawUtf8DynArray read GetobjectClass write SetobjectClass;
    property objectType: RawUtf8 read GetobjectType;
    property objectSid: RawUtf8 read GetobjectSid write SetobjectSid;
    property objectGuid: RawUtf8 read GetobjectGuid write SetobjectGuid;
    property SecurityDescriptor: PSecurityDescriptor read GetSecurityDescriptor write SetSecurityDescriptor;
    property whenCreated: TDateTime read GetwhenCreated write SetwhenCreated;
    property whenChanged: TDateTime read GetwhenChanged write SetwhenChanged;
  end;


function ConvertLAPSPassword(const LAPSPassword: RawByteString; out Account: RawUtf8; out Password: RawUtf8; out WhenChanged: TDateTime): Boolean;
/// Invalid function (missing time)
function BuildLAPSPassword(const Account: RawUtf8; const Password: RawUtf8; const WhenChanged: TDateTime): RawUtf8;

implementation

uses
  uhelpers,
  DateUtils,
  mormot.core.datetime,
  mormot.core.text;

function FileTimeToDateTime(FileTime: RawUtf8): TDateTime;
begin
  AttributeValueMakeReadable(FileTime, atsFileTime);
  result := Iso8601ToDateTime(FileTime);
end;

function ConvertLAPSPassword(const LAPSPassword: RawByteString; out
  Account: RawUtf8; out Password: RawUtf8; out WhenChanged: TDateTime): Boolean;
var
  PasswordData: TDocVariantData;
begin
  result := False;
  if LAPSPassword = '' then
    Exit;

  PasswordData.InitJson(LAPSPassword);
  if PasswordData.Exists('n') then
    Account := PasswordData.U['n'];
  if PasswordData.Exists('t') then
    WhenChanged := FileTimeToDateTime(PasswordData.U['t']);
  if PasswordData.Exists('p') then
    Password := PasswordData.U['p'];
  result := True;
end;

function BuildLAPSPassword(const Account: RawUtf8; const Password: RawUtf8;
  const WhenChanged: TDateTime): RawUtf8;
var
  PasswordData: TDocVariantData;
begin
  result := '';
  PasswordData.Init(JSON_FAST);
  PasswordData.U['n'] := Account;
  PasswordData.U['p'] := Password;
  result := PasswordData.ToJson;
end;

{ TProperty }

function TProperty.GetcanonicalName: RawUtf8;
begin
  result := DNToCN(distinguishedName);
end;

function TProperty.GetCN: RawUtf8;
begin
  result := GetReadable('cn');
end;

function TProperty.Getdescription: RawUtf8;
begin
  result := GetReadable('description');
end;

function TProperty.GetdistinguishedName: RawUtf8;
begin
  result := GetReadable('distinguishedName');
end;

function TProperty.GetLdapClient: TRsatLdapClient;
begin
  result := nil;

  if Assigned(fRSAT) then
    result := fRSAT.LdapClient;
end;

function TProperty.GetmanagedBy: RawUtf8;
begin
  result := GetReadable('managedBy');
end;

function TProperty.Getname: RawUtf8;
begin
  result := GetReadable('name');
end;

function TProperty.GetobjectClass: TRawUtf8DynArray;
begin
  result := GetAllReadable('objectClass');
end;

function TProperty.GetobjectGuid: RawUtf8;
begin
  result := GetReadable('objectGuid');
end;

function TProperty.GetobjectSid: RawUtf8;
begin
  result := GetReadable('objectSid');
end;

function TProperty.GetobjectType: RawUtf8;
var
  Values: TRawUtf8DynArray;
  Count: SizeInt;
begin
  result := '';
  Values := GetAllReadable('objectClass');
  Count := Length(Values);
  if Count > 0 then
    result := Values[Count - 1];
end;

function TProperty.GetsAMAccountName: RawUtf8;
begin
  result := GetReadable('sAMAccountName');
end;

function TProperty.GetSecurityDescriptor: PSecurityDescriptor;
begin
  result := nil;
  fSecurityDescriptor.Clear;
  if not fSecurityDescriptor.FromBinary(GetRaw('nTSecurityDescriptor')) then
    Exit;
  result := @fSecurityDescriptor;
end;

function TProperty.GetwhenChanged: TDateTime;
begin
  result := LdapToDate(GetReadable('whenChanged'));
end;

function TProperty.GetwhenCreated: TDateTime;
begin
  result := LdapToDate(GetReadable('whenCreated'));
end;

procedure TProperty.SetCN(AValue: RawUtf8);
begin
  Add('cn', AValue);
end;

procedure TProperty.Setdescription(AValue: RawUtf8);
begin
  Add('description', AValue);
end;

procedure TProperty.SetdistinguishedName(AValue: RawUtf8);
begin
  Add('distinguishedName', AValue);
end;

procedure TProperty.SetmanagedBy(AValue: RawUtf8);
begin
  Add('managedBy', AValue);
end;

procedure TProperty.Setname(AValue: RawUtf8);
begin
  Add('name', AValue);
end;

procedure TProperty.SetobjectClass(AValue: TRawUtf8DynArray);
var
  Count, i: Integer;
begin
  Count := Length(AValue);
  if (Count <= 0) then
  begin
    Add('objectClass', '');
    Exit;
  end;
  Add('objectClass', AValue[0]);
  for i := 1 to Count - 1 do
    Add('objectClass', AValue[i], aoAlways);
end;

procedure TProperty.SetobjectGuid(AValue: RawUtf8);
begin
  Add('objectGuid', AValue);
end;

procedure TProperty.SetobjectSid(AValue: RawUtf8);
begin
  Add('objectSid', AValue);
end;

procedure TProperty.SetsAMAccountName(AValue: RawUtf8);
begin
  Add('sAMAccountName', AValue);
end;

procedure TProperty.SetSecurityDescriptor(AValue: PSecurityDescriptor);
begin
  if not Assigned(AValue) then
    Exit;

  Add('nTSecurityDescriptor', AValue^.ToBinary);
end;

procedure TProperty.SetwhenChanged(AValue: TDateTime);
begin
  Add('whenChanged', DateTimeToIso8601(AValue, False));
end;

procedure TProperty.SetwhenCreated(AValue: TDateTime);
begin
  Add('whenCreated', DateTimeToIso8601(AValue, False));
end;

function TProperty.GetReadable(Name: RawUtf8; index: Integer): RawUtf8;
begin
  result := fEditSession.GetReadable(Name, Index);
end;

function TProperty.GetRaw(Name: RawUtf8; index: Integer): RawByteString;
begin
  result := fEditSession.GetRaw(Name, Index);
end;

function TProperty.SearchObject(const AttributeNames: TRawUtf8DynArray
  ): Boolean;
var
  Obj: TLdapResult;
begin
  result := false;

  Obj := LdapClient.SearchObject(distinguishedName, '', AttributeNames, lssBaseObject);
  if not Assigned(Obj) then
    Exit;

  result := True;
  fEditSession.Load(Obj.Attributes, True);
end;

procedure TProperty.Add(Name: RawUtf8; Value: RawUtf8; Option: TLdapAddOption);
begin
  case Option of
    aoReplaceValue: fEditSession.SetValue(Name, Value);
    else
      fEditSession.AddValue(Name, Value);
  end;
end;

procedure TProperty.Restore(Name: RawUtf8);
begin
  fEditSession.Restore(Name);
end;

function TProperty.GetSiteFromServerReference: RawUtf8;
var
  Attribute: TLdapAttribute;
  Pairs: TNameValueDNs;
  OnErrorBak: TNotifyEvent;
begin
  result := '';
  if not Assigned(LdapClient) then
    Exit;
  OnErrorBak := LdapClient.OnError;
  try
    LdapClient.OnError := nil;
    Attribute := LdapClient.SearchObject(LdapClient.ConfigDN, FormatUtf8('(serverReference=%)', [LdapEscape(distinguishedName)]), 'distinguishedName', lssWholeSubtree);
  finally
    LdapClient.OnError := OnErrorBak;
  end;
  if not Assigned(Attribute) then
    Exit;
  if not ParseDN(Attribute.GetReadable(), Pairs, True) then
    Exit;
  if Length(Pairs) < 3 then
    Exit;
  result := Pairs[2].Value;
end;

function TProperty.GetSubnetsFromSiteObject: TRawUtf8DynArray;
var
  SearchResult: TLdapResult;
  Count: Integer;
begin
  result := nil;
  Count := 0;

  if not Assigned(LdapClient) then
    Exit;

  LdapClient.SearchBegin();
  try
    LdapClient.SearchScope := lssWholeSubtree;
    repeat
      if not LdapClient.Search(LdapClient.ConfigDN, False, FormatUtf8('(siteObject=%)', [LdapEscape(distinguishedName)]), ['cn']) then
        Exit;
      SetLength(result, Count + LdapClient.SearchResult.Count);
      for SearchResult in LdapClient.SearchResult.Items do
      begin
        if not Assigned(SearchResult) then
          continue;
        Insert(SearchResult.Find('cn').GetReadable(), result, Count);
        Inc(Count);
      end;
    until LdapClient.SearchCookie = '';
  finally
    LdapClient.SearchEnd;
  end;
end;

function TProperty.GetDCTypeFromUAC: RawUtf8;
var
  UserAccountControls: TUserAccountControls;
begin
  result := '';

  UserAccountControls := UserAccountControlsFromText(GetReadable('userAccountControl'));
  if uacWorkstationTrusted in UserAccountControls then
    result := rsUACWorkstation
  else if uacServerTrusted in UserAccountControls then
    result := rsUACServer
end;

function TProperty.GetDirectReportsNames: TRawUtf8DynArray;
var
  DirectReports: TRawUtf8DynArray;
  DirectReport, Filter: RawUtf8;
  Count: Integer;
  SearchResult: TLdapResult;
begin
  result := nil;
  if not Assigned(LdapClient) then
    Exit;

  DirectReports := GetAllReadable('directReports');
  Filter := '';
  for DirectReport in DirectReports do
    Filter := FormatUtf8('%(distinguishedName=%)', [Filter, LdapEscape(DirectReport)]);
  if Filter = '' then
    Exit;
  Filter := FormatUtf8('(|%)', [Filter]);
  Count := 0;

  LdapClient.SearchBegin();
  try
    LdapClient.SearchScope := lssWholeSubtree;
    repeat
      if not LdapClient.Search(LdapClient.DefaultDN, False, Filter, ['name']) then
        Exit;
      SetLength(result, Count + LdapClient.SearchResult.Count);
      for SearchResult in LdapClient.SearchResult.Items do
      begin
        if not Assigned(SearchResult) then
          Continue;
        Insert(SearchResult.Find('name').GetReadable(), result, Count);
        Inc(Count);
      end;
    until LdapClient.SearchCookie = '';
  finally
    LdapClient.SearchEnd;
  end;
end;

function ExpirationTimeToDateTime(ExpirationTime: RawUtf8): TDateTime;
begin
  AttributeValueMakeReadable(ExpirationTime, atsFileTime);
  if not TryISOStrToDateTime(ExpirationTime, result) then
    Exit;
end;

function TProperty.GetLAPSInformation: PLAPSInformation;
var
  AAccount, APassword: RawUtf8;
  AWhenChanged: TDateTime;
begin
  fLAPSInformation.LAPSV1.Expiration := ExpirationTimeToDateTime(GetReadable('ms-Mcs-AdmPwdExpirationTime'));
  fLAPSInformation.LAPSV1.Password := GetReadable('ms-Mcs-AdmPwd');

  fLAPSInformation.LAPSV2.Expiration := ExpirationTimeToDateTime(GetReadable('msLAPS-PasswordExpirationTime'));
  fLAPSInformation.LAPSV2.EncryptedPassword := GetRaw('msLAPS-EncryptedPassword');

  ConvertLAPSPassword(GetReadable('msLAPS-Password'), AAccount, APassword, AWhenChanged);

  fLAPSInformation.LAPSV2.Account := AAccount;
  fLAPSInformation.LAPSV2.Password := APassword;
  fLAPSInformation.LAPSV2.WhenChanged := AWhenChanged;

  result := @fLAPSInformation;
end;

function TProperty.GetManagerName: RawUtf8;
var
  Manager: RawUtf8;
begin
  result := '';
  Manager := GetReadable('manager');
  if Manager <> '' then
    result := LdapClient.SearchObject(Manager, '', 'name').GetReadable();
end;

constructor TProperty.Create(ARSAT: TRSAT);
begin
  fRSAT := ARSAT;

  fEditSession := TLdapEditSession.Create;
end;

destructor TProperty.Destroy;
begin
  FreeAndNil(fEditSession);

  inherited Destroy;
end;

function TProperty.IsModified: Boolean;
begin
  result := fEditSession.IsModified;
end;

function TProperty.IsModified(AttributeName: RawUtf8): Boolean;
begin
  result := fEditSession.IsModified(AttributeName);
end;

function TProperty.ApplyModification: Boolean;
var
  i, j: Integer;
  Changes: TLdapChangeDynArray;
  LdapObject: TLdapResult;
begin
  Changes := fEditSession.BuildChangeSet;

  for i := 0 to High(Changes) do
  begin
    if not Assigned(Changes[i].Values) and (Changes[i].Operation = lmoDelete) then
    begin
      if not LdapClient.Modify(Changes[i].DN, lmoDelete, Changes[i].AttributeName, '') then
        raise Exception.Create('Fail to modify');
      Continue;
    end;
    for j := 0 to High(Changes[i].Values) do
      if not LdapClient.Modify(Changes[i].DN, Changes[i].Operation, Changes[i].AttributeName, Changes[i].Values[j]) then
        raise Exception.Create('Fail to modify');
  end;

  LdapObject := LdapClient.SearchObject(distinguishedName, '', ['*']);
  if not Assigned(LdapObject) then
    Exit;

  FreeAndNil(fEditSession);
  fEditSession := TLdapEditSession.Create;
  fEditSession.Load(LdapObject.ObjectName, LdapObject.Attributes);
end;

function TProperty.GetAllReadable(Name: RawUtf8): TRawUtf8DynArray;
begin
  result := fEditSession.GetAllReadable(Name);
end;

procedure TProperty.AddMemberOf(MemberOfList: TRawUtf8DynArray);
var
  i: Integer;
begin
  for i := 0 to High(MemberOfList) do
    fEditSession.SetValueState(MemberOfList[i], 'member', distinguishedName, lpPresent);
end;

procedure TProperty.DeleteMemberOf(MemberOfList: TRawUtf8DynArray);
var
  i: Integer;
begin
  for i := 0 to High(MemberOfList) do
    fEditSession.SetValueState(MemberOfList[i], 'member', distinguishedName, lpAbsent);
end;

procedure TProperty.Subnets(Data: PDocVariantData);
var
  SearchResult: TLdapResult;
  SiteName, SiteDistinguishedName: RawUtf8;
begin
  if not Assigned(LdapClient) then
    Exit;
  LdapClient.SearchBegin();
  try
    LdapClient.SearchScope := lssWholeSubtree;
    repeat
      if not LdapClient.Search(LdapClient.ConfigDN, False, '(objectClass=site)', ['name', 'distinguishedName']) then
        Exit;

      for SearchResult in LdapClient.SearchResult.Items do
      begin
        if not Assigned(SearchResult) then
          continue;
        SiteName := SearchResult.Find('name').GetReadable();
        SiteDistinguishedName := SearchResult.Find('distinguishedName').GetReadable();
        Data^.O_['name']^.S[SiteName] := SiteDistinguishedName;
        Data^.O_['dn']^.S[SiteDistinguishedName] := SiteName;
      end;
    until LdapClient.SearchCookie = '';
  finally
    LdapClient.SearchEnd;
  end;
end;

function TProperty.UPNSuffixes: TRawUtf8DynArray;
var
  Attribute: TLdapAttribute;
  OnErrorBak: TNotifyEvent;
begin
  if not Assigned(LdapClient) then
    Exit;
  LdapClient.SearchRangeBegin;
  OnErrorBak := LdapClient.OnError;
  try
    LdapClient.OnError := nil;
    Attribute := LdapClient.SearchObject(FormatUtf8('CN=Partitions,%', [LdapClient.ConfigDN]), '', 'uPNSuffixes');
    if not Assigned(Attribute) and (LdapClient.ResultCode > 0) then
      Exit;
  finally
    LdapClient.OnError := OnErrorBak;
    LdapClient.SearchRangeEnd;
  end;
  result := Attribute.GetAllReadable;
  Insert(DNToCN(LdapClient.DefaultDN), result, 0);
  if (LdapClient.DefaultDN <> LdapClient.RootDN) then
    Insert(DNToCN(LdapClient.RootDN), result, 1);
end;

function TProperty.CannotChangePassword: Boolean;
var
  PSecDesc: PSecurityDescriptor;
  AceSelf, AceWorld: Integer;
begin
  // https://learn.microsoft.com/fr-fr/windows/win32/adsi/reading-user-cannot-change-password-ldap-provider
  result := False;
  PSecDesc := SecurityDescriptor;

  if not Assigned(PSecDesc) then
    Exit;

  AceSelf  := SecDescFindACE(PSecDesc,
    satObjectAccessDenied, KnownRawSid(wksSelf),
    [samControlAccess], @ATTR_UUID[kaUserChangePassword]);
  AceWorld := SecDescFindACE(PSecDesc,
    satObjectAccessDenied, KnownRawSid(wksWorld),
    [samControlAccess], @ATTR_UUID[kaUserChangePassword]);

  result := (AceSelf <> -1) and (AceWorld <> -1);
end;

function TProperty.msFVERecoveryInformation: TFVERecoveryInformationDynArray;
var
  SearchResult: TLdapResult;
  Count: Integer;
begin
  result := nil;
  Count := 0;

  LdapClient.SearchBegin();
  try
    LdapClient.SearchScope := lssSingleLevel;
    repeat
      if not LdapClient.Search(DistinguishedName, False, '(objectClass=msFVE-RecoveryInformation)', ['cn', 'msFVE-RecoveryPassword']) then
        Exit;

      SetLength(result, Count + LdapClient.SearchResult.Count);
      for SearchResult in LdapClient.SearchResult.Items do
      begin
        if not Assigned(SearchResult) then
          continue;
        result[Count].cn := SearchResult.Find('cn').GetReadable();
        result[Count].msFVERecoveryPassword := SearchResult.Find('msFVE-RecoveryPassword').GetReadable();
        Inc(Count);
      end;
    until (LdapClient.SearchCookie = '');
  finally
    LdapClient.SearchEnd;
  end;
end;

function TProperty.AttributesFromSchema: TRawUtf8DynArray;
var
  AObjectClass: TRawUtf8DynArray;
  ObjClass: RawUtf8;
  SearchResult: TLdapResult;
  Attribute: TLdapAttribute;
  Filter, Value, r: RawUtf8;
  Count: Integer;
  found: Boolean;
begin
  result := [];
  AObjectClass := ObjectClass;
  Count := 0;

  repeat
    if not assigned(AObjectClass) or (Length(AObjectClass) <= 0) then
      Exit;
    Filter := '';
    for ObjClass in AObjectClass do
      Filter := FormatUtf8('%(lDAPDisplayName=%)', [Filter, LdapEscape(ObjClass)]);
    if Filter <> '' then
      Filter := FormatUtf8('(|%)', [Filter]);
    AObjectClass := [];

    RSAT.LdapClient.SearchBegin();
    try
      RSAT.LdapClient.SearchScope := lssWholeSubtree;
      repeat
        if not RSAT.LdapClient.Search(RSAT.LdapClient.SchemaDN, False, Filter, ['mustContain', 'systemMustContain', 'mayContain', 'systemMayContain', 'auxiliaryClass', 'systemAuxiliaryClass']) then
          Exit;

        for SearchResult in RSAT.LdapClient.SearchResult.Items do
        begin
          if not Assigned(SearchResult) then
            continue;
          for Attribute in SearchResult.Attributes.Items do
          begin
            if not Assigned(Attribute) then
              continue;

            case Attribute.AttributeName of
              'mustContain', 'systemMustContain', 'mayContain', 'systemMayContain':
              begin
                for Value in Attribute.GetAllReadable do
                begin
                  found := False;
                  for r in result do
                  begin
                    found := (r = value);
                    if found then
                      break;
                  end;
                  if not found then
                  begin
                    Insert(value, result, Count);
                    Inc(Count);
                  end;
                end;
              end;
              'auxiliaryClass', 'systemAuxiliaryClass': AObjectClass := Concat(AObjectClass, Attribute.GetAllReadable);
            end;
          end;
        end;
      until RSAT.LdapClient.SearchCookie = '';
    finally
      RSAT.LdapClient.SearchEnd;
    end;
  until not Assigned(AObjectClass) or (Length(AObjectClass) <= 0);
end;

function TProperty.NTAuthCertificatesDN: RawUtf8;
begin
  result := FormatUtf8('CN=NTAuthCertificates,CN=Public Key Services,CN=Services,%', [RSAT.LdapClient.ConfigDN]);
end;

function TProperty.NTAuthCertificates: TRawByteStringDynArray;
var
  Attribute: TLdapAttribute;
  i: Integer;
  Bak: TNotifyEvent;
begin
  result := nil;
  Bak := RSAT.LdapClient.OnError;
  RSAT.LdapClient.OnError := nil;
  try
    Attribute := RSAT.LdapClient.SearchObject(NTAuthCertificatesDN, '', 'cACertificate');
    if not Assigned(Attribute) then
      Exit;
  finally
    RSAT.LdapClient.OnError := Bak;
  end;

  for i := 0 to Attribute.Count - 1 do
    fEditSession.LoadValueState(NTAuthCertificatesDN, 'cACertificate', Attribute.GetRaw(i), lpPresent);

  result := fEditSession.GetValuesState(NTAuthCertificatesDN, 'cACertificate', lsWorking);
end;

procedure TProperty.AddNTAuthCertificate(Cert: RawByteString);
begin
  fEditSession.SetValueState(NTAuthCertificatesDN, 'cACertificate', Cert, lpPresent);
end;

procedure TProperty.DelNTAuthCertificate(Cert: RawByteString);
begin
  fEditSession.SetValueState(NTAuthCertificatesDN, 'cACertificate', Cert, lpAbsent);
end;

procedure TProperty.UserAccountControlExclude(
  UserAccountControl: TUserAccountControl);
var
  UserAccountControls: TUserAccountControls;
begin
  UserAccountControls := UserAccountControlsFromText(GetReadable('userAccountControl'));
  Exclude(UserAccountControls, UserAccountControl);
  Add('userAccountControl', IntToStr(UserAccountControlsValue(UserAccountControls)));
end;

procedure TProperty.UserAccountControlInclude(
  UserAccountControl: TUserAccountControl);
var
  UserAccountControls: TUserAccountControls;
begin
  UserAccountControls := UserAccountControlsFromText(GetReadable('userAccountControl'));
  Include(UserAccountControls, UserAccountControl);
  Add('userAccountControl', IntToStr(UserAccountControlsValue(UserAccountControls)));
end;

procedure TProperty.msDSSupportedEncryptionTypeInclude(
  msDSSupportedEncrytionType: TMsdsSupportedEncryptionType);
var
  msDSSupportedEncrytionTypes: TMsdsSupportedEncryptionTypes;
begin
  msDSSupportedEncrytionTypes := MsdsSupportedEncryptionTypesFromText(GetReadable('msDS-SupportedEncryptionTypes'));
  Include(msDSSupportedEncrytionTypes, msDSSupportedEncrytionType);
  Add('msDS-SupportedEncryptionTypes', IntToStr(MsdsSupportedEncryptionTypesValue(msDSSupportedEncrytionTypes)));
end;

procedure TProperty.msDSSupportedEncryptionTypeExclude(
  msDSSupportedEncrytionType: TMsdsSupportedEncryptionType);
var
  msDSSupportedEncrytionTypes: TMsdsSupportedEncryptionTypes;
begin
  msDSSupportedEncrytionTypes := MsdsSupportedEncryptionTypesFromText(GetReadable('msDS-SupportedEncryptionTypes'));
  Exclude(msDSSupportedEncrytionTypes, msDSSupportedEncrytionType);
  Add('msDS-SupportedEncryptionTypes', IntToStr(MsdsSupportedEncryptionTypesValue(msDSSupportedEncrytionTypes)));
end;

{$IFDEF OPENRSATTESTS}

{$ENDIF OPENRSATTESTS}

end.

