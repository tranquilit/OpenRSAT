unit umoduleaducoption;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  IniFiles,
  mormot.core.base,
  mormot.core.log,
  uoption,
  ulog;

type

  { TModuleADUCOption }

  TModuleADUCOption = class(TOption)
  private
    fLog: TSynLogClass;
    fChanged: Boolean;

    fObservers: Array of TProcRsatOptionOfObject;

    fVersion: Int64;
    fSearchPageSize: Integer;
    fGridFilter: RawUtf8;
    fTreeFilter: RawUtf8;
    fTreeObjectClasses: TRawUtf8DynArray;
    fShowGPO: Boolean;
    fGridAttributesFilter: TRawUtf8DynArray;
    fSavedQueries: RawUtf8;

    procedure SetGridAttributesFilter(AValue: TRawUtf8DynArray);
    procedure SetGridFilter(AValue: RawUtf8);
    procedure SetSavedQueries(AValue: RawUtf8);
    procedure SetSearchPageSize(AValue: Integer);
    procedure SetShowGPO(AValue: Boolean);
    procedure SetTreeFilter(AValue: RawUtf8);
    procedure SetTreeObjectClasses(AValue: TRawUtf8DynArray);
    procedure SetVersion(AValue: Int64);

    procedure UpgradeVersion;
  public
    constructor Create;
    destructor Destroy; override;

    property Version: Int64 read fVersion write SetVersion;
    property SearchPageSize: Integer read fSearchPageSize write SetSearchPageSize;
    property GridFilter: RawUtf8 read fGridFilter write SetGridFilter;
    property TreeFilter: RawUtf8 read fTreeFilter write SetTreeFilter;
    property TreeObjectClasses: TRawUtf8DynArray read fTreeObjectClasses write SetTreeObjectClasses;
    property ShowGPO: Boolean read fShowGPO write SetShowGPO;
    property GridAttributesFilter: TRawUtf8DynArray read FGridAttributesFilter write SetGridAttributesFilter;
    // Saved queries of the ADUC tree, as a JSON array.
    property SavedQueries: RawUtf8 read fSavedQueries write SetSavedQueries;

  /// TOption
  public
    procedure Load(IniFile: TIniFile); override; overload;
    procedure Save(IniFile: TIniFile); override; overload;
    function Changed: Boolean; override;
    procedure RegisterObserver(Observer: TProcRsatOptionOfObject); override;
    procedure RemoveObserver(Observer: TProcRsatOptionOfObject); override;
  end;

const
  DEFAULT_GRID_ATTRIBUTES_FILTER: RawUtf8 = 'name;objectClass;description';
  CURRENT_VERSION: Int64 = 1;

implementation

{ TModuleADUCOption }

procedure TModuleADUCOption.SetGridFilter(AValue: RawUtf8);
begin
  if fGridFilter = AValue then
    Exit;
  fGridFilter := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetGridAttributesFilter(AValue: TRawUtf8DynArray);
begin
  if FGridAttributesFilter = AValue then
    Exit;
  fGridAttributesFilter := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetSavedQueries(AValue: RawUtf8);
begin
  if fSavedQueries = AValue then
    Exit;
  fSavedQueries := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetSearchPageSize(AValue: Integer);
begin
  if fSearchPageSize = AValue then
    Exit;
  fSearchPageSize := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetShowGPO(AValue: Boolean);
begin
  if fShowGPO = AValue then
    Exit;
  fShowGPO := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetTreeFilter(AValue: RawUtf8);
begin
  if fTreeFilter = AValue then
    Exit;
  fTreeFilter := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetTreeObjectClasses(AValue: TRawUtf8DynArray);
begin
  if fTreeObjectClasses = AValue then
    Exit;
  fTreeObjectClasses := AValue;

  fChanged := True;
end;

procedure TModuleADUCOption.SetVersion(AValue: Int64);
begin
  if fVersion = AValue then
    Exit;

  fVersion := AValue;
  fChanged := True;
end;

procedure TModuleADUCOption.UpgradeVersion;
var
  c: SizeInt;
begin
  if fVersion < 1 then
  begin
    c := Length(fTreeObjectClasses);
    SetLength(fTreeObjectClasses, c + 1);
    fTreeObjectClasses[c] := 'msDS-PasswordSettingsContainer';
    fVersion := 1;
  end;

  Save;
end;

constructor TModuleADUCOption.Create;
begin
  fLog := TADUCLog;
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Create', Self);

  fObservers := [];
  fChanged := False;
end;

destructor TModuleADUCOption.Destroy;
begin
  inherited Destroy;
end;

procedure TModuleADUCOption.Load(IniFile: TIniFile);
const
  Section = 'ADUC';
  DEFAULT_TREE_OBJECT_CLASSES = 'container;organizationalUnit;lostAndFound;builtinDomain;msDS-QuotaContainer;msTPM-InformationObjectsContainer;msDS-PasswordSettingsContainer';
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllDebug, 'Load', Self);

  fVersion := IniFile.ReadInt64(Section, 'Version', 0);
  fSearchPageSize := IniFile.ReadInt64(Section, 'SearchPageSize', 1000);
  fGridFilter := IniFile.ReadString(Section, 'GridFilter', '');
  fTreeFilter := IniFile.ReadString(Section, 'TreeFilter', '');
  fTreeObjectClasses := TRawUtf8DynArray(IniFile.ReadString(Section, 'TreeObjectClasses', DEFAULT_TREE_OBJECT_CLASSES).Split(';'));
  fShowGPO := IniFile.ReadBool(Section, 'ShowGPO', False);
  fGridAttributesFilter := TRawUtf8DynArray(IniFile.ReadString(Section, 'GridAttributesFilter', DEFAULT_GRID_ATTRIBUTES_FILTER).Split(';'));
  fSavedQueries := IniFile.ReadString(Section, 'SavedQueries', '');

  fChanged := False;
  if fVersion < CURRENT_VERSION then
    UpgradeVersion;
end;

procedure TModuleADUCOption.Save(IniFile: TIniFile);
const
  SECTION = 'ADUC';
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllDebug, 'Save', Self);

  IniFile.WriteInt64(SECTION, 'Version', fVersion);
  IniFile.WriteInt64(SECTION, 'SearchPageSize', fSearchPageSize);
  IniFile.WriteString(SECTION, 'GridFilter', fGridFilter);
  IniFile.WriteString(SECTION, 'TreeFilter', fTreeFilter);
  IniFile.WriteString(SECTION, 'TreeObjectClasses', String.Join(';', TStringArray(fTreeObjectClasses)));
  IniFile.WriteBool(SECTION, 'ShowGPO', fShowGPO);
  IniFile.WriteString(SECTION, 'GridAttributesFilter', String.Join(';', TStringArray(fGridAttributesFilter)));
  IniFile.WriteString(SECTION, 'SavedQueries', fSavedQueries);

  fChanged := False;
end;

function TModuleADUCOption.Changed: Boolean;
begin
  result := fChanged;
end;

procedure TModuleADUCOption.RegisterObserver(Observer: TProcRsatOptionOfObject);
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'RegisterObserver', Self);

  MultiEventAdd(fObservers, TMethod(Observer));
end;

procedure TModuleADUCOption.RemoveObserver(Observer: TProcRsatOptionOfObject);
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'RemoveObserver', Self);

  MultiEventRemove(fObservers, TMethod(Observer));
end;

end.

