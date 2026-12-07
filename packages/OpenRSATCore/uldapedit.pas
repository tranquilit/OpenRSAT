unit uldapedit;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  mormot.core.base,
  mormot.core.text,
  mormot.net.ldap;

type

  TLdapPresence = (
    lpUnknown,
    lpAbsent,
    lpPresent
  );

  TLdapAttributeLoadState = (
    alsNotLoaded,
    alsPartial,
    alsComplete,
    alsAccessDenied
  );

  TLdapAttributeLoadEntry = record
    Name: RawUtf8;
    State: TLdapAttributeLoadState;
  end;
  TLdapAttributeLoadEntries = Array of TLdapAttributeLoadEntry;

  TLdapSnapshot = (
    lsInitial,
    lsWorking
  );

  TLdapValueState = record
    DN: RawUtf8;
    AttributeName: RawUtf8;
    Value: RawByteString;

    InitialPresence: TLdapPresence;
    WorkingPresence: TLdapPresence;
  end;
  TLdapValueStateDynArray = Array of TLdapValueState;

  // Représente un changement LDAP
  TLdapChange = record
    DN: RawUtf8;
    AttributeName: RawUtf8;
    Operation: TLdapModifyOp;
    Values: TRawByteStringDynArray;
  end;
  // Représente un ensemble de changement LDAP
  TLdapChangeDynArray = Array of TLdapChange;

  TLdapDNChangeSet = record
    DN: RawUtf8;
    Changes: TLdapChangeDynArray;
  end;
  TLdapDNChangeSetDynArray = Array of TLdapDNChangeSet;

  TLdapChangeError = record
    LdapMessage: RawUtf8;
    LdapCode: Integer;
    DistinguishedName: RawUtf8;
  end;
  TLdapChangeErrors = Array of TLdapChangeError;

  // Représente l'état d'application des changements. Permet de mettre à jour l'état initial à partir des modifications effectué
  // Gère les erreurs pour ne pas les comptabilisé comme modifié

  { TLdapChangeApplier }

  TLdapChangeApplier = class
  private
    fLdapClient: TLdapClient;
    fChanges: TLdapChangeDynArray;
    fErrors: TLdapChangeErrors;

    procedure AddError(const LdapMessage: RawUtf8; LdapCode: Integer; const DistinguishedName: RawUtf8);
    function ApplyNextDN: Boolean;
  public
    constructor Create(const LdapClient: TLdapClient; const Changes: TLdapChangeDynArray);

    function Apply: Boolean;

    property Errors: TLdapChangeErrors read fErrors;
  end;

//function ComputeAttributeDiff(const DN: RawUtf8; const Initial, Working: TLdapAttributeList): TLdapChangeDynArray;

  // Prends en charge les modifications entre un état initial et courant.

  { TLdapEditSession }

  TLdapEditSession = class
  protected
    fDN: RawUtf8;
    fInitial: TLdapAttributeList;
    fWorking: TLdapAttributeList;

    fExternalValueStates: TLdapValueStateDynArray;

    fRevision: Int64;

    fAttributeLoads: TLdapAttributeLoadEntries;
    fFullDeleteNames: TRawUtf8DynArray;
    fRequireCompleteSnapshots: Boolean;

    function FullDeleteIndex(const Name: RawUtf8): Integer;
    procedure RequireNotFullDelete(const Name: RawUtf8);
    procedure CheckAttributeComplete(const Name: RawUtf8);

    function GetAttr(const Name: RawUtf8): TLdapAttribute;
    function GetValueStateIndex(const DN, Name: RawUtf8; const Value: RawByteString): Integer;
    function AttributeEqual(A, B: TLdapAttribute): Boolean;
    function GetStatePresence(const State: TLdapValueState; Snapshot: TLdapSnapshot): TLdapPresence;
    procedure BuildLocalChanges(var Changes: TLdapChangeDynArray);
    procedure BuildExternalChanges(var Changes: TLdapChangeDynArray);
    procedure AppendChange(var Changes: TLdapChangeDynArray; const DN, AttributeName: RawUtf8; Op: TLdapModifyOp; const Value: RawByteString);
    function GetChangeIndex(var Changes: TLdapChangeDynArray; const DN, AttributeName: RawUtf8; Op: TLdapModifyOp): Integer;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Load(const DN: RawUtf8; Attributes: TLdapAttributeList); overload;
    procedure Load(const Attributes: TLdapAttributeList;
      PreserveLocalChanges: Boolean); overload;

    function GetRaw(const Name: RawUtf8; Index: Integer = 0): RawByteString;
    function GetReadable(const Name: RawUtf8; index: Integer = 0): RawUtf8;
    function GetAllRaw(const Name: RawUtf8): TRawByteStringDynArray;
    function GetAllReadable(const Name: RawUtf8): TRawUtf8DynArray;
    function Get(const Name: RawUtf8): TLdapAttribute;
    function GetVariant(const Name: RawUtf8): Variant;

    procedure SetValue(const Name: RawUtf8; const Value: RawByteString);
    procedure SetValues(const Name: RawUtf8; const Values: TRawByteStringDynArray);
    procedure AddValue(const Name: RawUtf8; const Value: RawByteString);
    procedure RemoveValue(const Name: RawUtf8; const Value: RawByteString);
    procedure ClearAttribute(const Name: RawUtf8);
    procedure DeleteAttributeCompletely(const Name: RawUtf8);
    procedure MarkAttributeLoadState(const Name: RawUtf8; State: TLdapAttributeLoadState);
    function GetAttributeLoadState(const Name: RawUtf8): TLdapAttributeLoadState;
    procedure Restore(const Name: RawUtf8);
    procedure RestoreAll;

    // Set initial value presence to lpPresent
    procedure LoadValueState(const DN, Name: RawUtf8; const Value: RawByteString; Presence: TLdapPresence = lpPresent);
    // Set working value precence
    procedure SetValueState(const DN, Name: RawUtf8; const Value: RawByteString; Presence: TLdapPresence);
    function GetValuesState(const DN, Name: RawUtf8; Snapshot: TLdapSnapshot = lsWorking
      ): TRawByteStringDynArray;
    function GetValuesStateBackward(const Name: RawUtf8;
      const Value: RawByteString; Snapshot: TLdapSnapshot = lsWorking): TRawUtf8DynArray;
    procedure RestoreValueState(const DN, Name: RawUtf8; const Value: rawbytestring);

    function IsModified: Boolean; overload;
    function IsModified(const Name: RawUtf8): Boolean; overload;

    function BuildChangeSet: TLdapChangeDynArray;

    property Revision: Int64 read fRevision;
    property RequireCompleteSnapshots: Boolean read fRequireCompleteSnapshots write fRequireCompleteSnapshots;
  end;

implementation
uses
  mormot.core.os.security;

{ TLdapChangeApplier }

procedure TLdapChangeApplier.AddError(const LdapMessage: RawUtf8;
  LdapCode: Integer; const DistinguishedName: RawUtf8);
var
  Count: Integer;
begin
  Count := Length(fErrors);
  SetLength(fErrors, Count + 1);
  fErrors[Count].LdapMessage := LdapMessage;
  fErrors[Count].LdapCode := LdapCode;
  fErrors[Count].DistinguishedName := DistinguishedName;
end;

function TLdapChangeApplier.ApplyNextDN: Boolean;
var
  DN: RawUtf8;
  i, j: Integer;
  Modifications: TAsnObjects;
  ValuesAsn: TAsnObject;
begin
  if Length(fChanges) = 0 then
  begin
    result := True;
    Exit;
  end;
  result := False;

  if not Assigned(fLdapClient) then
    raise Exception.Create('Missing LDAP client');

  DN := fChanges[0].DN;

  if DN = '' then
    raise Exception.Create('Empty distinguishedName');

  Modifications := nil;
  for i := 0 to High(fChanges) do
  begin
    if fChanges[i].DN <> DN then
      Continue;

    if fChanges[i].AttributeName = '' then
      raise Exception.Create('Empty LDAP attribute name');

    if (fChanges[i].Operation = lmoAdd) and (Length(fChanges[i].Values) = 0) then
      raise Exception.Create('LDAP add without values');

    ValuesAsn := '';

    for j := 0 to High(fChanges[i].Values) do
      AsnAdd(ValuesAsn, fChanges[i].Values[j], ASN1_OCTSTR);

    AsnAddItem(Modifications, Modifier(fChanges[i].Operation, Asn(ASN1_SEQ, [AsnOctStr(fChanges[i].AttributeName), AsnSetOf(ValuesAsn)])));
  end;

  if not fLdapClient.Modify(DN, Modifications) then
  begin
    AddError(fLdapClient.ResultString, fLdapClient.ResultCode, DN);
    Exit;
  end;

  for i := High(fChanges) downto 0 do
    if fChanges[i].DN = DN then
      Delete(fChanges, i, 1);

  result := True;
end;

constructor TLdapChangeApplier.Create(const LdapClient: TLdapClient;
  const Changes: TLdapChangeDynArray);
var
  i: Integer;
begin
  fLdapClient := LdapClient;

  SetLength(fChanges, Length(Changes));
  for i := 0 to High(Changes) do
  begin
    fChanges[i] := Changes[i];
    fChanges[i].Values := Copy(Changes[i].Values, 0, Length(Changes[i].Values));
  end;
end;

function TLdapChangeApplier.Apply: Boolean;
begin
  result := False;
  while (Length(fChanges) > 0) do
    if not ApplyNextDN then
      Exit;
  result := False;
end;

{ TLdapEditSession }

function TLdapEditSession.FullDeleteIndex(const Name: RawUtf8): Integer;
var
  i: Integer;
begin
  result := -1;

  for i := 0 to High(fFullDeleteNames) do
    if fFullDeleteNames[i] = Name then
    begin
      result := i;
      Exit;
    end;
end;

procedure TLdapEditSession.RequireNotFullDelete(const Name: RawUtf8);
begin
  if FullDeleteIndex(Name) >= 0 then
    raise Exception.Create('Restore attribute before editing after full delete');
end;

procedure TLdapEditSession.CheckAttributeComplete(const Name: RawUtf8);
begin
  if fRequireCompleteSnapshots and (GetAttributeLoadState(Name) <> alsComplete) then
    raise Exception.Create(FormatUtf8('Incomplete LDAP snapshot for attribute: %', [Name]));
end;

function TLdapEditSession.GetAttr(const Name: RawUtf8): TLdapAttribute;
begin
  result := fWorking.Find(Name);
  if not Assigned(result) then
    result := fWorking.Add(Name);
end;

function TLdapEditSession.GetValueStateIndex(const DN, Name: RawUtf8;
  const Value: RawByteString): Integer;
var
  i: Integer;
begin
  result := -1;

  for i := 0 to Length(fExternalValueStates) - 1 do
    if (fExternalValueStates[i].DN = DN) and (fExternalValueStates[i].AttributeName = Name) and (fExternalValueStates[i].Value = Value) then
    begin
      result := i;
      Exit;
    end;
end;

function TLdapEditSession.AttributeEqual(A, B: TLdapAttribute): Boolean;
var
  CountA, CountB, i, j, HitsA, HitsB: Integer;
  Value: RawByteString;
begin
  result := False;

  CountA := 0;
  CountB := 0;

  if Assigned(A) then
    CountA := A.Count;
  if Assigned(B) then
    CountB := B.Count;

  if (CountA <> CountB) then
    Exit;

  if (CountA = 0) then
  begin
    result := True;
    Exit;
  end;

  for i := 0 to CountA - 1 do
  begin
    Value := A.GetRaw(i);
    HitsA := 0;
    HitsB := 0;
    for j := 0 to CountA - 1 do
      if A.GetRaw(j) = Value then
        Inc(HitsA);
    for j := 0 to CountB - 1 do
      if B.GetRaw(j) = Value then
        Inc(HitsB);
    if HitsA <> HitsB then
      Exit;
  end;

  result := True;
end;

function TLdapEditSession.GetStatePresence(const State: TLdapValueState;
  Snapshot: TLdapSnapshot): TLdapPresence;
begin
  case Snapshot of
    lsInitial: result := State.InitialPresence;
    lsWorking: result := State.WorkingPresence;
  end;
end;

procedure TLdapEditSession.BuildLocalChanges(var Changes: TLdapChangeDynArray);
var
  i, j: Integer;
  initialAttr, WorkingAttr: TLdapAttribute;
  value: RawByteString;
begin
  if not Assigned(fInitial) or not Assigned(fWorking) then
    raise Exception.Create('LDAP edit session is not loaded');

  for i := 0 to fInitial.Count - 1 do
  begin
    initialAttr := fInitial.Items[i];
    if (FullDeleteIndex(initialAttr.AttributeName) >= 0) or (initialAttr.Count = 0) then
      Continue;
    WorkingAttr := fWorking.Find(initialAttr.AttributeName);

    for j := 0 to initialAttr.Count - 1 do
    begin
      value := initialAttr.GetRaw(j);

      if Assigned(WorkingAttr) then
        if WorkingAttr.FindIndex(value) >= 0 then
          continue;
      CheckAttributeComplete(initialAttr.AttributeName);
      AppendChange(Changes, fDN, initialAttr.AttributeName, lmoDelete, value);
    end;
  end;

  for i := 0 to fWorking.Count - 1 do
  begin
    WorkingAttr := fWorking.Items[i];
    if WorkingAttr.Count = 0 then
      Continue;
    initialAttr := fInitial.Find(WorkingAttr.AttributeName);

    for j := 0 to WorkingAttr.Count - 1 do
    begin
      value := WorkingAttr.GetRaw(j);

      if Assigned(initialAttr) then
        if initialAttr.FindIndex(value) >= 0 then
          continue;
      CheckAttributeComplete(WorkingAttr.AttributeName);
      AppendChange(Changes, fDN, WorkingAttr.AttributeName, lmoAdd, value);
    end;
  end;
  for i := 0 to High(fFullDeleteNames) do
  begin
    CheckAttributeComplete(fFullDeleteNames[i]);
    if Assigned(fInitial.Find(fFullDeleteNames[i])) then
    begin
      SetLength(Changes, Length(Changes) + 1);
      Changes[High(Changes)].DN := fDN;
      Changes[High(Changes)].AttributeName := fFullDeleteNames[i];
      Changes[High(Changes)].Operation := lmoDelete;
      Changes[High(Changes)].Values := nil;
    end;
  end;
end;

procedure TLdapEditSession.BuildExternalChanges(var Changes: TLdapChangeDynArray
  );
var
  i: Integer;
begin
  for i := 0 to High(fExternalValueStates) do
  begin
    if fExternalValueStates[i].InitialPresence = fExternalValueStates[i].WorkingPresence then
      Continue;

    if (fExternalValueStates[i].InitialPresence = lpUnknown) or
       (fExternalValueStates[i].WorkingPresence = lpUnknown) then
      raise Exception.Create('Unresolved value presence');

    case fExternalValueStates[i].WorkingPresence of
      lpPresent: AppendChange(Changes,
        fExternalValueStates[i].DN,
        fExternalValueStates[i].AttributeName,
        lmoAdd,
        fExternalValueStates[i].Value);
      lpAbsent: AppendChange(Changes,
        fExternalValueStates[i].DN,
        fExternalValueStates[i].AttributeName,
        lmoDelete,
        fExternalValueStates[i].Value);
    end;
  end;
end;

procedure TLdapEditSession.AppendChange(var Changes: TLdapChangeDynArray;
  const DN, AttributeName: RawUtf8; Op: TLdapModifyOp;
  const Value: RawByteString);
var
  i: Integer;
  c: SizeInt;
begin
  i := GetChangeIndex(Changes, DN, AttributeName, Op);
  if (i < 0) then
  begin
    i := Length(Changes);
    SetLength(Changes, i + 1);
    Changes[i].DN := DN;
    Changes[i].AttributeName := AttributeName;
    Changes[i].Operation := Op;
  end;
  c := Length(Changes[i].Values);
  SetLength(Changes[i].Values, c + 1);
  Changes[i].Values[c] := Value;
end;

function TLdapEditSession.GetChangeIndex(var Changes: TLdapChangeDynArray;
  const DN, AttributeName: RawUtf8; Op: TLdapModifyOp): Integer;
var
  i: Integer;
begin
  result := -1;

  for i := 0 to High(Changes) do
    if (Changes[i].DN = DN) and (Changes[i].AttributeName = AttributeName) and (Changes[i].Operation = Op) then
    begin
      result := i;
      Exit;
    end;
end;

constructor TLdapEditSession.Create;
begin
  fRevision := 0;
  fInitial := nil;
  fWorking := nil;
  fExternalValueStates := nil;
  fAttributeLoads := nil;
  fFullDeleteNames := nil;
  fRequireCompleteSnapshots := False;
end;

destructor TLdapEditSession.Destroy;
begin
  FreeAndNil(fInitial);
  FreeAndNil(fWorking);

  inherited Destroy;
end;

procedure TLdapEditSession.Load(const DN: RawUtf8;
  Attributes: TLdapAttributeList);
begin
  if (DN = '') then
    raise Exception.Create('Empty DN');
  if not Assigned(Attributes) then
    raise Exception.Create('Missing attributes');
  if Assigned(fInitial) or Assigned(fWorking) then
    raise Exception.Create('Already loaded');
  fDN := DN;
  fInitial := TLdapAttributeList(Attributes.Clone);
  fWorking := TLdapAttributeList(Attributes.Clone);
end;

procedure TLdapEditSession.Load(const Attributes: TLdapAttributeList;
  PreserveLocalChanges: Boolean);
var
  i, idx: Integer;
  AttributeName: RawUtf8;
  Attr: TLdapAttribute;

  procedure LoadAttr(const AttrList: TLdapAttributeList; const AttributeName: RawUtf8; const NewAttr: TLdapAttribute);
  var
    Attr: TLdapAttribute;
  begin
    Attr := AttrList.Find(AttributeName);
    if not Assigned(Attr) then
      Attr := AttrList.Add(AttributeName)
    else
      Attr.Clear;
    Attr.AddFrom(NewAttr);
  end;

begin
  if not Assigned(fInitial) or not Assigned(fWorking) then
    raise Exception.Create('Missing initial loading');


  for i := 0 to Attributes.Count - 1 do
  begin
    AttributeName := Attributes.Items[i].AttributeName;
    if not IsModified(AttributeName) or not PreserveLocalChanges then
    begin
      LoadAttr(fInitial, AttributeName, Attributes.Items[i]);
      LoadAttr(fWorking, AttributeName, Attributes.Items[i]);
      idx := FullDeleteIndex(AttributeName);
      if (idx >= 0) then
        Delete(fFullDeleteNames, idx, 1);
      Continue;
    end;

    if not AttributeEqual(fInitial.Find(AttributeName), Attributes.Items[i]) then
      raise Exception.Create(FormatUtf8('LDAP concurrent change for attribute with local changes: %', [AttributeName]));
  end;
end;

function TLdapEditSession.GetRaw(const Name: RawUtf8; Index: Integer
  ): RawByteString;
begin
  result := fWorking.Find(Name).GetRaw(Index);
end;

function TLdapEditSession.GetReadable(const Name: RawUtf8; index: Integer
  ): RawUtf8;
begin
  result := fWorking.Find(Name).GetReadable(index);
end;

function TLdapEditSession.GetAllRaw(const Name: RawUtf8
  ): TRawByteStringDynArray;
var
  Attr: TLdapAttribute;
  i: Integer;
begin
  result := nil;
  Attr := fWorking.Find(Name);
  if not Assigned(Attr) then
    Exit;

  SetLength(result, Attr.Count);
  for i := 0 to Attr.Count - 1 do
    result[i] := Attr.GetRaw(i);
end;

function TLdapEditSession.GetAllReadable(const Name: RawUtf8
  ): TRawUtf8DynArray;
var
  Values: TRawUtf8DynArray;
begin
  Values := fWorking.Find(Name).GetAllReadable;
  result := Copy(Values, 0, Length(Values));
end;

function TLdapEditSession.Get(const Name: RawUtf8): TLdapAttribute;
begin
  result := fWorking.Find(Name);
end;

function TLdapEditSession.GetVariant(const Name: RawUtf8): Variant;
begin
  result := Get(Name).GetVariant();
end;

procedure TLdapEditSession.SetValue(const Name: RawUtf8;
  const Value: RawByteString);
var
  Attr: TLdapAttribute;
begin
  RequireNotFullDelete(Name);
  Attr := GetAttr(Name);
  Attr.Add(Value, aoReplaceValue);
  Inc(fRevision);
end;

procedure TLdapEditSession.SetValues(const Name: RawUtf8;
  const Values: TRawByteStringDynArray);
var
  Attr: TLdapAttribute;
  i: Integer;
begin
  RequireNotFullDelete(Name);
  Attr := GetAttr(Name);
  Attr.Clear;
  for i := 0 to Length(Values) - 1 do
    Attr.Add(Values[i], aoNoDuplicateValue);
  Inc(fRevision);
end;

procedure TLdapEditSession.AddValue(const Name: RawUtf8;
  const Value: RawByteString);
var
  Attr: TLdapAttribute;
begin
  RequireNotFullDelete(Name);
  Attr := GetAttr(Name);
  Attr.Add(Value, aoNoDuplicateValue);
  Inc(fRevision);
end;

procedure TLdapEditSession.RemoveValue(const Name: RawUtf8;
  const Value: RawByteString);
var
  Attr: TLdapAttribute;
  Values: TRawByteStringDynArray;
  Idx: PtrInt;
  i: Integer;
begin
  RequireNotFullDelete(Name);
  Attr := fWorking.Find(Name);
  if not Assigned(Attr) then
    Exit;

  Idx := Attr.FindIndex(Value);
  if Idx < 0 then
    Exit;

  Values := Copy(Attr.List, 0, Attr.Count);
  Attr.Clear;

  for i := 0 to High(Values) do
    if (i <> Idx) then
      Attr.Add(Values[i], aoAlways);

  if Attr.Count = 0 then
    fWorking.Delete(name);

  Inc(fRevision);
end;

procedure TLdapEditSession.ClearAttribute(const Name: RawUtf8);
begin
  RequireNotFullDelete(Name);
  if not Assigned(fWorking.Find(Name)) then
    Exit;

  fWorking.Delete(Name);
  Inc(fRevision);
end;

procedure TLdapEditSession.DeleteAttributeCompletely(const Name: RawUtf8);
var
  i: SizeInt;
begin
  if not Assigned(fInitial) then
    raise Exception.Create('LDAP edit session is not loaded');
  if Name = '' then
    raise Exception.Create('Empty attribute name');
  if FullDeleteIndex(Name) >= 0 then
    Exit;
  if not Assigned(fInitial.Find(Name)) then
    Exit;
  fWorking.Delete(Name);
  i := Length(fFullDeleteNames);
  SetLength(fFullDeleteNames, i + 1);
  fFullDeleteNames[i] := Name;
  Inc(fRevision);
end;

procedure TLdapEditSession.MarkAttributeLoadState(const Name: RawUtf8;
  State: TLdapAttributeLoadState);
var
  i: Integer;
begin
  if not Assigned(fInitial) or (Name = '') then
    raise Exception.Create('Load the session and specify an attribute');
  for i := 0 to High(fAttributeLoads) do
    if fAttributeLoads[i].Name = Name then
    begin
      fAttributeLoads[i].State := State;
      Exit;
    end;
  i := Length(fAttributeLoads);
  SetLength(fAttributeLoads, i + 1);
  fAttributeLoads[i].Name := Name;
  fAttributeLoads[i].State := State;
end;

function TLdapEditSession.GetAttributeLoadState(const Name: RawUtf8
  ): TLdapAttributeLoadState;
var
  i: Integer;
begin
  result := alsNotLoaded;
  for i := 0 to High(fAttributeLoads) do
    if fAttributeLoads[i].Name = Name then
    begin
      result := fAttributeLoads[i].State;
      Exit;
    end;
end;

procedure TLdapEditSession.Restore(const Name: RawUtf8);
var
  Attr, InitialAttr: TLdapAttribute;
  i, j: Integer;
begin
  i := FullDeleteIndex(Name);
  if (i >= 0) then
  begin
    for j := 0 to High(fFullDeleteNames) - 1 do
      fFullDeleteNames[j] := fFullDeleteNames[j + 1];
    SetLength(fFullDeleteNames, Length(fFullDeleteNames) - 1);
  end;
  InitialAttr := fInitial.Find(Name);
  if not Assigned(InitialAttr) then
    fWorking.Delete(Name)
  else
  begin
    Attr := GetAttr(Name);
    Attr.Assign(InitialAttr);
  end;
  Inc(fRevision);
end;

procedure TLdapEditSession.RestoreAll;
var
  i: Integer;
begin
  FreeAndNil(fWorking);
  fWorking := TLdapAttributeList(fInitial.Clone);
  fFullDeleteNames := nil;

  for i := 0 to High(fExternalValueStates) do
    fExternalValueStates[i].WorkingPresence := fExternalValueStates[i].InitialPresence;
  Inc(fRevision);
end;

procedure TLdapEditSession.LoadValueState(const DN, Name: RawUtf8;
  const Value: RawByteString; Presence: TLdapPresence);
var
  i: Integer;
begin
  if Presence = lpUnknown then
    Exit;

  i := GetValueStateIndex(DN, Name, Value);
  if (i < 0) then
  begin
    i := Length(fExternalValueStates);
    SetLength(fExternalValueStates, i + 1);
    fExternalValueStates[i].DN := DN;
    fExternalValueStates[i].AttributeName := Name;
    fExternalValueStates[i].Value := Value;
    fExternalValueStates[i].InitialPresence := Presence;
    fExternalValueStates[i].WorkingPresence := Presence;
    Inc(fRevision);
    Exit;
  end;

  if fExternalValueStates[i].InitialPresence <> lpUnknown then
    Exit;
  fExternalValueStates[i].InitialPresence := Presence;

  if fExternalValueStates[i].WorkingPresence = lpUnknown then
    fExternalValueStates[i].WorkingPresence := Presence;

  Inc(fRevision);
end;

procedure TLdapEditSession.SetValueState(const DN, Name: RawUtf8;
  const Value: RawByteString; Presence: TLdapPresence);
var
  i: Integer;
begin
  i := GetValueStateIndex(DN, Name, Value);
  if (i < 0) then
  begin
    i := Length(fExternalValueStates);
    SetLength(fExternalValueStates, i + 1);
    fExternalValueStates[i].DN := DN;
    fExternalValueStates[i].AttributeName := Name;
    fExternalValueStates[i].Value := Value;
    fExternalValueStates[i].InitialPresence := lpAbsent;
  end;
  fExternalValueStates[i].WorkingPresence := Presence;
  Inc(fRevision);
end;

function TLdapEditSession.GetValuesState(const DN, Name: RawUtf8;
  Snapshot: TLdapSnapshot): TRawByteStringDynArray;
var
  i, c: Integer;
begin
  result := nil;
  c := 0;
  for i := 0 to Length(fExternalValueStates) - 1 do
    if (fExternalValueStates[i].DN = DN) and (fExternalValueStates[i].AttributeName = Name) and (GetStatePresence(fExternalValueStates[i], Snapshot) = lpPresent) then
    begin
      SetLength(result, c + 1);
      result[c] := fExternalValueStates[i].Value;
      Inc(c);
    end;
end;

function TLdapEditSession.GetValuesStateBackward(const Name: RawUtf8;
  const Value: RawByteString; Snapshot: TLdapSnapshot): TRawUtf8DynArray;
var
  c, i: Integer;
begin
  result := nil;
  c := 0;
  for i := 0 to Length(fExternalValueStates) - 1 do
    if (fExternalValueStates[i].AttributeName = Name) and (fExternalValueStates[i].Value = Value) and (GetStatePresence(fExternalValueStates[i], Snapshot) = lpPresent) then
    begin
      SetLength(result, c + 1);
      result[c] := fExternalValueStates[i].DN;
      Inc(c);
    end;
end;

procedure TLdapEditSession.RestoreValueState(const DN, Name: RawUtf8;
  const Value: rawbytestring);
var
  i: Integer;
begin
  i := GetValueStateIndex(DN, Name, Value);
  if i < 0 then
    Exit;

  fExternalValueStates[i].WorkingPresence := fExternalValueStates[i].InitialPresence;
  Inc(fRevision);
end;

function TLdapEditSession.IsModified: Boolean;
var
  i: Integer;
begin
  result := True;

  for i := 0 to fInitial.Count - 1 do
    if IsModified(fInitial.Items[i].AttributeName) then
      Exit;

  for i := 0 to fWorking.Count - 1 do
    if IsModified(fWorking.Items[i].AttributeName) then
      Exit;

  if Length(fFullDeleteNames) > 0 then
    Exit;

  for i := 0 to High(fExternalValueStates) do
    if fExternalValueStates[i].InitialPresence <> fExternalValueStates[i].WorkingPresence then
      Exit;

  result := False;

end;

function TLdapEditSession.IsModified(const Name: RawUtf8): Boolean;
begin
  result := (FullDeleteIndex(Name) >= 0) or not AttributeEqual(fInitial.Find(Name), fWorking.Find(Name));
end;

function TLdapEditSession.BuildChangeSet: TLdapChangeDynArray;
begin
  result := nil;
  if not Assigned(fInitial) or not Assigned(fWorking) then
    raise Exception.Create('LDAP edit session is not loaded');

  BuildLocalChanges(result);
  BuildExternalChanges(result);
end;

end.

