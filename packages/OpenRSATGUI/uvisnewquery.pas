unit uvisnewquery;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  Forms,
  Controls,
  Graphics,
  Dialogs,
  StdCtrls,
  Buttons,
  ExtCtrls, ActnList,
  mormot.core.base,
  mormot.net.ldap;

type

  { TVisNewQuery }

  TVisNewQuery = class(TForm)
    Action_OK: TAction;
    Action_Cancel: TAction;
    Action_Browse: TAction;
    ActionList1: TActionList;
    BitBtn_Browse: TBitBtn;
    BitBtn_Cancel: TBitBtn;
    BitBtn_OK: TBitBtn;
    CheckBox_IncludeSubcontainers: TCheckBox;
    Edit_Name: TEdit;
    Edit_Description: TEdit;
    Edit_QueryRoot: TEdit;
    Label_Name: TLabel;
    Label_Description: TLabel;
    Label_QueryRoot: TLabel;
    Label_QueryString: TLabel;
    Memo_QueryString: TMemo;
    Panel1: TPanel;
    Panel2: TPanel;
    procedure Action_BrowseExecute(Sender: TObject);
    procedure Action_OKExecute(Sender: TObject);
    procedure Action_OKUpdate(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
  private
    fLdap: TLdapClient;
    fQueryRoot: RawUtf8;

    function GetDescription: RawUtf8;
    function GetIncludeSubContainers: Boolean;
    function GetQueryName: RawUtf8;
    function GetQueryString: RawUtf8;
    procedure SetDescription(AValue: RawUtf8);
    procedure SetIncludeSubContainers(AValue: Boolean);
    procedure SetQueryName(AValue: RawUtf8);
    procedure SetQueryRoot(AValue: RawUtf8);
    procedure SetQueryString(AValue: RawUtf8);
  public
    constructor Create(TheOwner: TComponent; ALdap: TLdapClient); reintroduce;

    property QueryName: RawUtf8 read GetQueryName write SetQueryName;
    property Description: RawUtf8 read GetDescription write SetDescription;
    property QueryRoot: RawUtf8 read fQueryRoot write SetQueryRoot;
    property IncludeSubContainers: Boolean read GetIncludeSubContainers write SetIncludeSubContainers;
    // LDAP filter, always enclosed in parentheses.
    property QueryString: RawUtf8 read GetQueryString write SetQueryString;
  end;

implementation
uses
  uvischangedn;
{$R *.lfm}

{ TVisNewQuery }

procedure TVisNewQuery.Action_BrowseExecute(Sender: TObject);
begin
  with TVisChangeDN.Create(Self, fLdap, fQueryRoot, fLdap.DefaultDN) do
  try
    if (ShowModal = mrOK) and (SelectedDN <> '') then
      QueryRoot := SelectedDN;
  finally
    Free;
  end;
end;

procedure TVisNewQuery.Action_OKExecute(Sender: TObject);
begin
  ModalResult := mrOK;
end;

procedure TVisNewQuery.Action_OKUpdate(Sender: TObject);
begin
  Action_OK.Enabled := (Trim(Edit_Name.Text) <> '') and (QueryString <> '');
end;

procedure TVisNewQuery.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  case Key of
    27: Close;
  end;
end;

function TVisNewQuery.GetDescription: RawUtf8;
begin
  result := Edit_Description.Text;
end;

function TVisNewQuery.GetIncludeSubContainers: Boolean;
begin
  result := CheckBox_IncludeSubcontainers.Checked;
end;

function TVisNewQuery.GetQueryName: RawUtf8;
begin
  result := Trim(Edit_Name.Text);
end;

function TVisNewQuery.GetQueryString: RawUtf8;
var
  Filter: String;
begin
  Filter := Memo_QueryString.Text;
  Filter := StringReplace(Filter, #13, '', [rfReplaceAll]);
  Filter := Trim(StringReplace(Filter, #10, '', [rfReplaceAll]));
  if (Filter <> '') and (Filter[1] <> '(') then
    Filter := '(' + Filter + ')';
  result := Filter;
end;

procedure TVisNewQuery.SetDescription(AValue: RawUtf8);
begin
  Edit_Description.Text := AValue;
end;

procedure TVisNewQuery.SetIncludeSubContainers(AValue: Boolean);
begin
  CheckBox_IncludeSubcontainers.Checked := AValue;
end;

procedure TVisNewQuery.SetQueryName(AValue: RawUtf8);
begin
  Edit_Name.Text := AValue;
end;

procedure TVisNewQuery.SetQueryRoot(AValue: RawUtf8);
begin
  fQueryRoot := AValue;
  Edit_QueryRoot.Text := DNToCN(fQueryRoot);
end;

procedure TVisNewQuery.SetQueryString(AValue: RawUtf8);
begin
  Memo_QueryString.Text := AValue;
end;

constructor TVisNewQuery.Create(TheOwner: TComponent; ALdap: TLdapClient);
begin
  inherited Create(TheOwner);

  fLdap := ALdap;

  QueryRoot := fLdap.DefaultDN;
end;

end.

