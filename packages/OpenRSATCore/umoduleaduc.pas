unit umoduleaduc;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  mormot.core.base,
  mormot.core.log,
  umoduleaducoption,
  uoption,
  umodule,
  ursat,
  ulog;

type

  TResetPasswordCallback = function(const LockerAccount: Boolean; out ANewPassword: RawUtf8; out AUserMustChangePassword: Boolean; out AUnlockAccount: Boolean): Boolean of object;
  TResetPasswordConfirm = function(Sender: TObject): Boolean of object;

  { TModuleADUC }

  TModuleADUC = class(TModule)
  private
    fLog: TSynLogClass;
    function GetADUCOption: TModuleADUCOption;
  public
    constructor Create(ARSAT: TRSAT);
    destructor Destroy; override;

    property ADUCOption: TModuleADUCOption read GetADUCOption;

    function ResetPassword(AResetPasswordCallback: TResetPasswordCallback; AObjectDN: RawUtf8; AComputerWarning: TResetPasswordConfirm; AOnUnlockedAccount, AOnPasswordChanged: TNotifyEvent): Boolean;
  end;

implementation
uses
  ucommon,
  mormot.net.ldap;

{ TModuleADUC }

function TModuleADUC.GetADUCOption: TModuleADUCOption;
begin
  result := (fOption as TModuleADUCOption);
end;

constructor TModuleADUC.Create(ARSAT: TRSAT);
begin
  inherited Create('UsersAndComputers', rsModuleADUCDisplayName);

  fRSAT := ARSAT;
  fLog := TADUCLog;
  fOption := TModuleADUCOption.Create;
  fOption.Load;
end;

destructor TModuleADUC.Destroy;
begin
  FreeAndNil(fOption);

  inherited Destroy;
end;

function TModuleADUC.ResetPassword(
  AResetPasswordCallback: TResetPasswordCallback; AObjectDN: RawUtf8;
  AComputerWarning: TResetPasswordConfirm; AOnUnlockedAccount,
  AOnPasswordChanged: TNotifyEvent): Boolean;
var
  NewPassword, LockoutTime: RawUtf8;
  UserMustChangePassword, UnlockAccount: Boolean;
  Attribute, ObjectClassAttr: TLdapAttribute;
  UserData: TLdapResult;
begin
  result := False;

  UserData := RSAT.LdapClient.SearchObject(AObjectDN, '', ['lockoutTime', 'objectClass']);
  if not Assigned(UserData) then
  begin
    if Assigned(fLog) then
      fLog.Add.Log(sllError, 'Cannot retrieve information about "%". (%)', [AObjectDN, RSAT.LdapClient.ResultString], Self);
    Exit;
  end;

  ObjectClassAttr := UserData.Attributes.Find('objectClass');
  if not Assigned(ObjectClassAttr) then
  begin
    if Assigned(fLog) then
      fLog.Add.Log(sllError, 'Cannot retrieve objectClass about "%".', [AObjectDN], Self);
    Exit;
  end;

  if Assigned(fLog) then
    fLog.Add.Log(sllInfo, 'Reset password on %.', [ObjectClassAttr.GetReadable(Pred(ObjectClassAttr.Count))], Self);

  if Assigned(AComputerWarning) and not AComputerWarning(ObjectClassAttr) then
    Exit;

  // Since Windows Server 2003 the lockout bit is computed (msDS-User-Account-Control-Computed),
  // not stored in userAccountControl: lockoutTime holds the state, 0 means unlocked.
  // https://learn.microsoft.com/troubleshoot/windows-server/active-directory/useraccountcontrol-manipulate-account-properties#list-of-property-flags
  LockoutTime := UserData.Attributes.Find('lockoutTime').GetRaw();

  if not AResetPasswordCallback((LockoutTime <> '') and (LockoutTime <> '0'), NewPassword, UserMustChangePassword, UnlockAccount) then
    Exit;

  if UnlockAccount then
  begin
    Attribute := TLdapAttribute.Create('lockoutTime', atUndefined);
    try
      Attribute.Add('0');
      if not RSAT.LdapClient.Modify(AObjectDN, lmoReplace, Attribute) then
      begin
        if Assigned(fLog) then
          fLog.Add.Log(sllError, 'Ldap Modify Error: %', [RSAT.LdapClient.ResultString], Self);
        Exit;
      end;
      AOnUnlockedAccount(RSAT.LdapClient);
    finally
      FreeAndNil(Attribute);
    end;
  end;
  Attribute := TLdapAttribute.Create('unicodePwd', atUndefined);
  try
    Attribute.add(LdapUnicodePwd(NewPassword));
    if not RSAT.LdapClient.Modify(AObjectDN, lmoReplace, Attribute) then
    begin
      if Assigned(fLog) then
        fLog.Add.Log(sllError, 'Ldap Modify Error: %', [RSAT.LdapClient.ResultString], Self);
      Exit;
    end;
    AOnPasswordChanged(RSAT.LdapClient);
  finally
    FreeAndNil(Attribute);
  end;

  // Set reset password
  if UserMustChangePassword then
  begin
    Attribute := TLdapAttribute.Create('pwdLastSet', atPwdLastSet);
    try
      Attribute.Add(IntToStr(0));
      if not RSAT.LdapClient.Modify(AObjectDN, lmoReplace, Attribute) then
      begin
        if Assigned(fLog) then
          fLog.Add.Log(sllError, 'Ldap Modify Error: %', [RSAT.LdapClient.ResultString], Self);
        Exit;
      end;
    finally
      FreeAndNil(Attribute);
    end;
  end;
  result := True;
end;

end.

