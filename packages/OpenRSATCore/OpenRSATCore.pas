{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit OpenRSATCore;

{$warn 5023 off : no warning about unused units}
interface

uses
  uhelpers, ursatldapclient, ucommon, uldapconfigs, uconfig, uoption, umodule, 
  umoduleaducoption, umoduleaduc, ursat, ursatoption, umoduleadssoption, 
  umoduleadss, umoduleaddns, umoduleaddnsoption, umoduleadsi, 
  umoduleadsioption, udns, ugplink, uproperty, usidcache, 
  uadvancedsecuritypresenter, uguidcache, uselectobjectguidpresenter, 
  uviewkeytabpresenter, unewsitelink, ugeneralpropertysitelink, 
  ugeneralpropertysitelinkbridge, udoublelistlogic, unewsitelinkbridge, ulog, 
  ugeneralpropertyserver, ugeneralpropertyntdsdsa, uschedulinglogic, 
  ugeneralpropertyntds, uwindows.ncrypt, uldapclient, udnsservice, uldapedit, 
  uldapschema, LazarusPackageIntf;

implementation

procedure Register;
begin
end;

initialization
  RegisterPackage('OpenRSATCore', @Register);
end.
