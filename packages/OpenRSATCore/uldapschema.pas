unit uldapschema;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  mormot.core.base,
  mormot.core.text,
  mormot.net.ldap;

const
  LDAP_ATTRIBUTE_SCHEMA_FIELDS:
    array[0..16] of RawUtf8 = (
      'distinguishedName',
      'lDAPDisplayName',
      'cn',
      'description',
      'attributeID',
      'schemaIDGUID',
      'attributeSyntax',
      'oMSyntax',
      'oMObjectClass',
      'isSingleValued',
      'systemOnly',
      'isDefunct',
      'rangeLower',
      'rangeUpper',
      'searchFlags',
      'systemFlags',
      'linkID'
    );

  LDAP_CLASS_SCHEMA_FIELDS:
    array[0..12] of RawUtf8 = (
      'distinguishedName',
      'lDAPDisplayName',
      'cn',
      'governsID',
      'schemaIDGUID',
      'subClassOf',
      'objectClassCategory',
      'mustContain',
      'mayContain',
      'systemMustContain',
      'systemMayContain',
      'auxiliaryClass',
      'systemAuxiliaryClass'
    );

type

  ELdapSchemaException = class(ESynException);

  TLdapSyntax = (
    lsInvalid,
    lsBoolean,                    // 2.5.5.8  - 1   // bool
    lsEnumeration,                // 2.5.5.9  - 10  // integer
    lsInteger,                    // 2.5.5.9  - 2   // integer
    lsLargeInteger,               // 2.5.5.16 - 65  // integer
    lsObjectAccessPoint,          // 2.5.5.14 - 127 // string
    lsObjectDNString,             // 2.5.5.14 - 127 // string
    lsObjectORName,               // 2.5.5.7  - 127 // string
    lsObjectDNBinary,             // 2.5.5.7  - 127 // binary
    lsObjectDSDN,                 // 2.5.5.1  - 127 // string
    lsObjectPresentationAddress,  // 2.5.5.13 - 127 // string
    lsObjectReplicaLink,          // 2.5.5.10 - 127 // binary
    lsStringCase,                 // 2.5.5.3  - 27  // string
    lsStringIA5,                  // 2.5.5.5  - 22  // string
    lsStringNTSecDesc,            // 2.5.5.15 - 66  // binary
    lsStringNumeric,              // 2.5.5.6  - 18  // integer
    lsStringObjectIdentifier,     // 2.5.5.2  - 6   // string
    lsStringOctet,                // 2.5.5.10 - 4   // binary
    lsStringPrintable,            // 2.5.5.5  - 19  // string
    lsStringSid,                  // 2.5.5.17 - 4   // string
    lsStringTeletex,              // 2.5.5.4  - 20  // string
    lsStringUnicode,              // 2.5.5.12 - 64  // string
    lsStringUTCTime,              // 2.5.5.11 - 23  // time
    lsStringGenerelizedTime       // 2.5.5.11 - 24  // time
  );

  TLdapSchemaBoolean = (
    lsbUnknown,
    lsbFalse,
    lsbTrue
  );

  TLdapSchemaRange = record
    HasLower: Boolean;
    HasUpper: Boolean;
    Lower: Int64;
    Upper: Int64;
  end;

  TLdapAttributeSchema = record
    DistinguishedName: RawUtf8;
    LdapDisplayName: RawUtf8;
    CommonName: RawUtf8;
    Description: RawUtf8;

    // Identifiers
    AttributeID: RawUtf8;
    SchemaIDGUID: RawUtf8;

    // Syntax
    AttributeSyntax: RawUtf8;
    OMSyntax: Integer;
    OMObjectClass: RawByteString;
    Syntax: TLdapSyntax;

    // Constraints
    IsSingleValued: TLdapSchemaBoolean;
    SystemOnly: TLdapSchemaBoolean;
    IsDefunct: TLdapSchemaBoolean;
    Range: TLdapSchemaRange;

    // Additional information
    SearchFlags: Integer;
    SystemFlags: Integer;
    LinkID: Integer;
  end;
  TLdapAttributeSchemaDynArray = array of TLdapAttributeSchema;

  TLdapClassSchema = record
    DistinguishedName: RawUtf8;
    LdapDisplayName: RawUtf8;
    CommonName: RawUtf8;
    GovernsID: RawUtf8;
    SchemaIDGUID: RawUtf8;

    SubClassOf: RawUtf8;
    ObjectClassCategory: Integer;

    MustContain: TRawUtf8DynArray;
    MayContain: TRawUtf8DynArray;

    SystemMustContain: TRawUtf8DynArray;
    SystemMayContain: TRawUtf8DynArray;

    AuxiliaryClass: TRawUtf8DynArray;
    SystemAuxiliaryClass: TRawUtf8DynArray;
  end;
  TLdapClassSchemaDynArray = array of TLdapClassSchema;

  TLdapSchemaLoadState = (
    slsNotLoaded,
    slsLoaded,
    slsError
  );

  { TLdapSchema }

  TLdapSchema = class
  private
    fLdapClient: TLdapClient;

    fAttributes: TLdapAttributeSchemaDynArray;
    fClasses: TLdapClassSchemaDynArray;

    fAttributeLoadState: TLdapSchemaLoadState;
    fClassLoadState: TLdapSchemaLoadState;

    fLastError: RawUtf8;

  public
    constructor Create(ALdapClient: TLdapClient);
    destructor Destroy; override;

    procedure Clear;

    function LoadAttributes: Boolean;
    function LoadClasses: Boolean;
    function Reload: Boolean;

    function TryGetAttribute(const AName: RawUtf8; out ADefinition: TLdapAttributeSchema): Boolean;
    function TryGetClass(const AName: RawUtf8; out ADefinition: TLdapClassSchema): Boolean;

    function GetAttributeNames: TRawUtf8DynArray;
    function GetClassNames: TRawUtf8DynArray;

    function TryGetClassAttributes(const AClassNames: TRawUtf8DynArray; out AAttributes: TRawUtf8DynArray): Boolean;

    property AttributeLoadState: TLdapSchemaLoadState read fAttributeLoadState;
    property ClassLoadState: TLdapSchemaLoadState read fClassLoadState;
    property LastError: RawUtf8 read fLastError;
  end;


function TryParseAttributeSchema(AEntry: TLdapResult; out ADefinition: TLdapAttributeSchema): Boolean;
function TryParseClassSchema(AEntry: TLdapResult; out ADefinition: TLdapClassSchema): Boolean;
function ResolveLdapSyntax(const AttributeSyntax: RawUtf8; OMSyntax: Integer; const OMObjectClass: RawByteString): TLdapSyntax;

function LdapSyntaxIsBinary(Syntax: TLdapSyntax): Boolean;
function LdapSyntaxIsInteger(Syntax: TLdapSyntax): Boolean;
function LdapSyntaxIsString(Syntax: TLdapSyntax): Boolean;
function LdapSyntaxIsTime(Syntax: TLdapSyntax): Boolean;

implementation

function ResolveLdapSyntax(const AttributeSyntax: RawUtf8; OMSyntax: Integer;
  const OMObjectClass: RawByteString): TLdapSyntax;
begin
  case AttributeSyntax of
  '2.5.5.8': result := lsBoolean;
  '2.5.5.9':
    case oMSyntax of
      10: result := lsEnumeration;
      2: result := lsInteger;
      else
        result := lsInvalid;
    end;
  '2.5.5.16': result := lsLargeInteger;
  '2.5.5.14':
    case oMObjectClass of
      '1.3.12.2.1011.28.0.702': result := lsObjectAccessPoint;
      '1.2.840.113556.1.1.1.12': result := lsObjectDNString;
      else
        result := lsInvalid;
    end;
  '2.5.5.7':
    case oMObjectClass of
      '2.6.6.1.2.5.11.29': result := lsObjectORName;
      '1.2.840.113556.1.1.1.11': result := lsObjectDNBinary;
      else
        result := lsInvalid;
    end;
  '2.5.5.1': result := lsObjectDSDN;
  '2.5.5.13': result := lsObjectPresentationAddress;
  '2.5.5.3': result := lsStringCase;
  '2.5.5.5':
    case oMSyntax of
      22: result := lsStringIA5;
      19: result := lsStringPrintable;
      else
        result := lsInvalid;
    end;
  '2.5.5.15': result := lsStringNTSecDesc;
  '2.5.5.6': result := lsStringNumeric;
  '2.5.5.2': result := lsStringObjectIdentifier;
  '2.5.5.10':
    case oMSyntax of
      127: result := lsObjectReplicaLink;
      4: result := lsStringOctet;
      else
        result := lsInvalid;
    end;
  '2.5.5.17': result := lsStringSid;
  '2.5.5.4': result := lsStringTeletex;
  '2.5.5.12': result := lsStringUnicode;
  '2.5.5.11':
    case oMSyntax of
      23: result := lsStringUTCTime;
      24: result := lsStringGenerelizedTime;
      else
        result := lsInvalid;
    end;
  else
    result := lsInvalid;
  end;
end;

function LdapSyntaxIsBinary(Syntax: TLdapSyntax): Boolean;
begin
  result := Syntax in [lsInvalid, lsObjectDNBinary, lsStringNTSecDesc, lsObjectReplicaLink];
end;

function LdapSyntaxIsInteger(Syntax: TLdapSyntax): Boolean;
begin
  Result := Syntax in [lsInteger, lsLargeInteger, lsEnumeration];
end;

function LdapSyntaxIsString(Syntax: TLdapSyntax): Boolean;
begin
  result := Syntax in [lsStringOctet, lsObjectAccessPoint, lsObjectDNString, lsObjectORName, lsObjectDSDN, lsObjectPresentationAddress,
  lsStringCase, lsStringIA5, lsStringNumeric, lsStringObjectIdentifier, lsStringPrintable, lsStringSid, lsStringTeletex, lsStringUnicode];
end;

function LdapSyntaxIsTime(Syntax: TLdapSyntax): Boolean;
begin
  result := Syntax in [lsStringUTCTime, lsStringGenerelizedTime];
end;

function AttributeToRawUtf8(Attribute: TLdapAttribute; out Value: RawUtf8): Boolean;
begin
  result := False;
  if not Assigned(Attribute) or (Attribute.Count <= 0) then
    Exit;
  Value := Attribute.GetReadable(0);
  result := True;
end;

function AttributeToRawByteString(Attribute: TLdapAttribute; out Value: RawByteString): Boolean;
begin
  result := False;
  if not Assigned(Attribute) or (Attribute.Count <= 0) then
    Exit;
  Value := Attribute.GetRaw(0);
  result := True;
end;

function AttributeToRawUtf8DynArray(Attribute: TLdapAttribute; out Value: TRawUtf8DynArray): Boolean;
var
  i: Integer;
begin
  result := False;
  if not Assigned(Attribute) then
    Exit;
  SetLength(Value, Attribute.Count);
  for i := 0 to Attribute.Count - 1 do
    Value[i] := Attribute.GetReadable(i);
  result := True;
end;

function AttributeToInt64(Attribute: TLdapAttribute; out Value: Int64): Boolean;
begin
  result := False;
  if not Assigned(Attribute) or (Attribute.Count <= 0) then
    Exit;

  result := VariantToInt64(Attribute.GetVariant(), Value);
end;

function AttributeToInteger(Attribute: TLdapAttribute; out Value: Integer): Boolean;
begin
  result := False;
  if not Assigned(Attribute) or (Attribute.Count <= 0) then
    Exit;

  result := VariantToInteger(Attribute.GetVariant(), Value);
end;

function AttributeToSchemaBool(Attribute: TLdapAttribute; out Value: TLdapSchemaBoolean): Boolean;
var
  B: boolean;
begin
  result := False;
  if not Assigned(Attribute) or (Attribute.Count <= 0) then
    Exit;

  Value := lsbUnknown;
  result := VariantToBoolean(Attribute.GetVariant(), B);
  if result then
  begin
    if B then
      Value := lsbTrue
    else
      Value := lsbFalse;
  end;
end;

function TryParseAttributeSchema(AEntry: TLdapResult; out
  ADefinition: TLdapAttributeSchema): Boolean;
begin
  result := False;
  ADefinition := Default(TLdapAttributeSchema);

  try
    AttributeToRawUtf8(AEntry.Find('distinguishedName'), ADefinition.DistinguishedName);
    AttributeToRawUtf8(AEntry.Find('lDAPDisplayName'), ADefinition.LdapDisplayName);
    AttributeToRawUtf8(AEntry.Find('cn'), ADefinition.CommonName);
    AttributeToRawUtf8(AEntry.Find('attributeID'), ADefinition.AttributeID);
    AttributeToRawUtf8(AEntry.Find('schemaIDGUID'), ADefinition.SchemaIDGUID);
    AttributeToRawUtf8(AEntry.Find('attributeSyntax'), ADefinition.AttributeSyntax);
    AttributeToInteger(AEntry.Find('oMSyntax'), ADefinition.OMSyntax);
    AttributeToSchemaBool(AEntry.Find('isSingleValued'), ADefinition.IsSingleValued);
    AttributeToSchemaBool(AEntry.Find('systemOnly'), ADefinition.SystemOnly);
    AttributeToSchemaBool(AEntry.Find('isDefunct'), ADefinition.IsDefunct);
    AttributeToInteger(AEntry.Find('searchFlags'), ADefinition.SearchFlags);
    AttributeToInteger(AEntry.Find('systemFlags'), ADefinition.SystemFlags);
    AttributeToInteger(AEntry.Find('linkID'), ADefinition.LinkID);
    AttributeToRawByteString(AEntry.Find('OMObjectClass'), ADefinition.OMObjectClass);
    AttributeToRawUtf8(AEntry.Find('description'), ADefinition.Description);
    ADefinition.Range.HasLower := AttributeToInt64(AEntry.Find('rangeLower'), ADefinition.Range.Lower);
    ADefinition.Range.HasUpper := AttributeToInt64(AEntry.Find('rangeUpper'), ADefinition.Range.Upper);
    ADefinition.Syntax := ResolveLdapSyntax(ADefinition.AttributeSyntax, ADefinition.OMSyntax, ADefinition.OMObjectClass);
    result := True;
  finally
  end;
end;

function TryParseClassSchema(AEntry: TLdapResult; out
  ADefinition: TLdapClassSchema): Boolean;
begin
  result := False;
  ADefinition := Default(TLdapClassSchema);

  try
    AttributeToRawUtf8(AEntry.Find('distinguishedName'), ADefinition.DistinguishedName);
    AttributeToRawUtf8(AEntry.Find('lDAPDisplayName'), ADefinition.LdapDisplayName);
    AttributeToRawUtf8(AEntry.Find('cn'), ADefinition.CommonName);
    AttributeToRawUtf8(AEntry.Find('governsID'), ADefinition.GovernsID);
    AttributeToRawUtf8(AEntry.Find('schemaIDGUID'), ADefinition.SchemaIDGUID);
    AttributeToRawUtf8(AEntry.Find('subClassOf'), ADefinition.SubClassOf);
    AttributeToInteger(AEntry.Find('objectClassCategory'), ADefinition.ObjectClassCategory);
    AttributeToRawUtf8DynArray(AEntry.Find('mustContain'), ADefinition.MustContain);
    AttributeToRawUtf8DynArray(AEntry.Find('mayContain'), ADefinition.MayContain);
    AttributeToRawUtf8DynArray(AEntry.Find('systemMustContain'), ADefinition.SystemMustContain);
    AttributeToRawUtf8DynArray(AEntry.Find('systemMayContain'), ADefinition.SystemMayContain);
    AttributeToRawUtf8DynArray(AEntry.Find('auxiliaryClass'), ADefinition.AuxiliaryClass);
    AttributeToRawUtf8DynArray(AEntry.Find('systemAuxiliaryClass'), ADefinition.SystemAuxiliaryClass);
    result := True;
  finally
  end;
end;

{ TLdapSchema }

constructor TLdapSchema.Create(ALdapClient: TLdapClient);
begin
  inherited Create;

  fLdapClient := ALdapClient;

  Clear;

  fLastError := '';
end;

destructor TLdapSchema.Destroy;
begin
  inherited Destroy;
end;

procedure TLdapSchema.Clear;
begin
  fAttributes := nil;
  fClasses := nil;

  fAttributeLoadState := slsNotLoaded;
  fClassLoadState := slsNotLoaded;
end;

function TLdapSchema.LoadAttributes: Boolean;
var
  c: SizeInt;
  i: Integer;
begin
  result := False;

  try
    if fAttributeLoadState = slsLoaded then
      ELdapSchemaException.RaiseU('Attributes schema already loaded');
    if not Assigned(fLdapClient) or not fLdapClient.Connected then
      ELdapSchemaException.RaiseU('Missing LDAP client or LDAP client not connected');

    fLdapClient.SearchBegin();
    try
      repeat
        if not fLdapClient.Search(fLdapClient.SchemaDN, False, '(objectClass=attributeSchema)', LDAP_ATTRIBUTE_SCHEMA_FIELDS) then
          ELdapSchemaException.RaiseU(fLdapClient.ResultString);
        c := Length(fAttributes);
        SetLength(fAttributes, c + fLdapClient.SearchResult.Count);
        for i := 0 to fLdapClient.SearchResult.Count - 1 do
          TryParseAttributeSchema(fLdapClient.SearchResult.Items[i], fAttributes[c + i]);
      until fLdapClient.SearchCookie = '';
    finally
      fLdapClient.SearchEnd;
    end;
    fAttributeLoadState := slsLoaded;
    result := True;
  except
    on E: Exception do
    begin
      fLastError := FormatUtf8('LoadAttributes failure: %', [E.Message]);
      fAttributeLoadState := slsError;
    end;
  end;
end;

function TLdapSchema.LoadClasses: Boolean;
var
  c: SizeInt;
  i: Integer;
begin
  result := False;

  try
    if fClassLoadState = slsLoaded then
      ELdapSchemaException.RaiseU('Classes schema already loaded');
    if not Assigned(fLdapClient) or not fLdapClient.Connected then
      ELdapSchemaException.RaiseU('Missing LDAP client or LDAP client not connected');

    fLdapClient.SearchBegin();
    try
      repeat
        if not fLdapClient.Search(fLdapClient.SchemaDN, False, '(objectClass=classSchema)', LDAP_CLASS_SCHEMA_FIELDS) then
          ELdapSchemaException.RaiseU(fLdapClient.ResultString);
        c := Length(fClasses);
        SetLength(fClasses, c + fLdapClient.SearchResult.Count);
        for i := 0 to fLdapClient.SearchResult.Count - 1 do
          TryParseClassSchema(fLdapClient.SearchResult.Items[i], fClasses[c + i]);
      until fLdapClient.SearchCookie = '';
    finally
      fLdapClient.SearchEnd;
    end;
    fClassLoadState := slsLoaded;
    result := True;
  except
    on E: Exception do
    begin
      fLastError := FormatUtf8('LoadClasses failure: %', [E.Message]);
      fAttributeLoadState := slsError;
    end;
  end;
end;

function TLdapSchema.Reload: Boolean;
begin
  Clear;
  result := LoadAttributes and LoadClasses;
end;

function TLdapSchema.TryGetAttribute(const AName: RawUtf8; out
  ADefinition: TLdapAttributeSchema): Boolean;
var
  i: Integer;
begin
  result := True;

  for i := 0 to High(fAttributes) do
  begin
    if fAttributes[i].LdapDisplayName = AName then
    begin
      ADefinition := fAttributes[i];
      Exit;
    end;
  end;
  result := False;
end;

function TLdapSchema.TryGetClass(const AName: RawUtf8; out
  ADefinition: TLdapClassSchema): Boolean;
var
  i: Integer;
begin
  result := True;

  for i := 0 to High(fClasses) do
  begin
    if fClasses[i].LdapDisplayName = AName then
    begin
      ADefinition := fClasses[i];
      Exit;
    end;
  end;
  result := False;
end;

function TLdapSchema.GetAttributeNames: TRawUtf8DynArray;
var
  i: Integer;
begin
  result := Nil;
  SetLength(result, Length(fAttributes));
  for i := 0 to High(fAttributes) do
    result[i] := fAttributes[i].LdapDisplayName;
end;

function TLdapSchema.GetClassNames: TRawUtf8DynArray;
var
  i: Integer;
begin
  result := nil;
  SetLength(result, Length(fClasses));
  for i := 0 to High(fClasses) do
    result[i] := fClasses[i].LdapDisplayName;
end;

function TLdapSchema.TryGetClassAttributes(const AClassNames: TRawUtf8DynArray;
  out AAttributes: TRawUtf8DynArray): Boolean;
begin
  result := False;

  raise Exception.Create('Not implemented');
end;

end.

