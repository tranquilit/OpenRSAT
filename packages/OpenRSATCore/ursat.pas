unit ursat;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  ursatldapclient,
  uldapconfigs,
  ursatoption,
  uoption,
  uldapschema;

type

  { TRSAT }

  TRSAT = class
  private
    fLdapClient: TRsatLdapClient;
    fLdapConfig: TLdapConfigs;
    fRSATOption: TRSATOption;
    fLdapSchema: TLdapSchema;

  public
    constructor Create(AOnOptionChange: TProcRsatOptionOfObject);
    destructor Destroy; override;
    procedure Load;
  published
    property LdapClient: TRsatLdapClient read fLdapClient write fLdapClient;
    property LdapConfigs: TLdapConfigs read fLdapConfig;
    property RsatOption: TRsatOption read fRsatOption;
    property LdapSchema: TLdapSchema read fLdapSchema;
  end;

implementation

{ TRSAT }

constructor TRSAT.Create(AOnOptionChange: TProcRsatOptionOfObject);
begin
  fLdapClient := TRsatLdapClient.Create;
  fLdapConfig := TLdapConfigs.Create;
  fRSATOption := TRsatOption.Create;
  fRSATOption.RegisterObserver(AOnOptionChange);
  fLdapSchema := TLdapSchema.Create(fLdapClient);
end;

destructor TRSAT.Destroy;
begin
  FreeAndNil(fLdapClient);
  FreeAndNil(fLdapConfig);
  FreeAndNil(fRSATOption);
  FreeAndNil(fLdapSchema);

  inherited Destroy;
end;

procedure TRSAT.Load;
begin
  LdapConfigs.LoadConfig();
  RsatOption.Load;
end;

end.

