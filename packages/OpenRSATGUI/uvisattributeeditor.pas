unit uvisattributeeditor;

{$mode ObjFPC}{$H+}

interface

uses
  Classes,
  SysUtils,
  Forms,
  Controls,
  Graphics,
  Dialogs,
  ExtCtrls,
  StdCtrls,
  Buttons,
  ActnList,
  ComCtrls,
  DateTimePicker,
  mormot.core.variants,
  mormot.net.ldap,
  mormot.core.base,
  ursat;

type

  { TVisAttributeEditor }

  TVisAttributeEditor = class(TForm)
    Action_Up: TAction;
    Action_Down: TAction;
    Action_OK: TAction;
    Action_Cancel: TAction;
    Action_Add: TAction;
    Action_Delete: TAction;
    ActionList1: TActionList;
    BitBtn_Up: TBitBtn;
    BitBtn_Down: TBitBtn;
    BitBtn_Add: TBitBtn;
    BitBtn_Delete: TBitBtn;
    BitBtn_OK: TBitBtn;
    BitBtn_Cancel: TBitBtn;
    DateTimePicker1: TDateTimePicker;
    Edit1: TEdit;
    Edit_String: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    Label_StringList: TLabel;
    Label_String: TLabel;
    ListBox_StringList: TListBox;
    PageControl1: TPageControl;
    Panel_Bottom: TPanel;
    TS_TimeEditor: TTabSheet;
    TS_MultiTimeEditor: TTabSheet;
    TS_StringEditor: TTabSheet;
    TS_MultiStringEditor: TTabSheet;
    procedure Action_AddExecute(Sender: TObject);
    procedure Action_AddUpdate(Sender: TObject);
    procedure Action_CancelUpdate(Sender: TObject);
    procedure Action_DeleteExecute(Sender: TObject);
    procedure Action_DeleteUpdate(Sender: TObject);
    procedure Action_DownExecute(Sender: TObject);
    procedure Action_DownUpdate(Sender: TObject);
    procedure Action_OKUpdate(Sender: TObject);
    procedure Action_UpExecute(Sender: TObject);
    procedure Action_UpUpdate(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormShow(Sender: TObject);
  private
    fLdapClient: TLdapClient;
    fData: TLdapAttribute;
    fAttr: TLdapAttribute;
    fRSAT: TRSAT;

    procedure EditString(isSingleValue: Boolean);
    procedure EditTime(isSingleValue: Boolean);
    function GetAttr: TLdapAttribute;

    procedure GetAttrSingleString;
    procedure GetAttrMultiString;
    procedure GetAttrSingleTime;
    procedure GetAttrMultiTime;
  public
    constructor Create(TheOwner: TComponent; AAttribute: TLdapAttribute); reintroduce;
    destructor Destroy; override;

    property Attr: TLdapAttribute read GetAttr;
    property RSAT: TRSAT read fRSAT write fRSAT;
  end;

implementation

uses
  mormot.core.text,
  mormot.core.datetime,
  mormot.core.os,
  ucommon,
  ucommonui,
  uldapschema;

{$R *.lfm}

{ TVisAttributeEditor }

procedure TVisAttributeEditor.Action_AddExecute(Sender: TObject);
begin
  ListBox_StringList.Items.Add(Edit1.Text);
  ListBox_StringList.Update;
end;

procedure TVisAttributeEditor.Action_AddUpdate(Sender: TObject);
begin
  Action_Add.Enabled := Edit1.Text <> '';
end;

procedure TVisAttributeEditor.Action_CancelUpdate(Sender: TObject);
begin
  Action_Cancel.Enabled := True;
end;

procedure TVisAttributeEditor.Action_DeleteExecute(Sender: TObject);
var
  i: Integer;
begin
  for i := 0 to ListBox_StringList.Count - 1 do
  begin
    if ListBox_StringList.Selected[i] then
    begin
      ListBox_StringList.Items.Delete(i);
      break;
    end;
  end;
end;

procedure TVisAttributeEditor.Action_DeleteUpdate(Sender: TObject);
begin
  Action_Delete.Enabled := ListBox_StringList.SelCount > 0;
end;

procedure TVisAttributeEditor.Action_DownExecute(Sender: TObject);
var
  i: Integer;
  item: String;
begin
  for i := 0 to ListBox_StringList.Count - 1 do
  begin
    if (ListBox_StringList.Selected[i] and (i < ListBox_StringList.Count - 1)) then
    begin
      item := ListBox_StringList.Items[i];
      ListBox_StringList.Items.Delete(i);
      ListBox_StringList.Items.Insert(i + 1, item);
      ListBox_StringList.ClearSelection;
      ListBox_StringList.Selected[i + 1] := True;
      break;
    end;
  end;
end;

procedure TVisAttributeEditor.Action_DownUpdate(Sender: TObject);
begin
  Action_Down.Enabled := ListBox_StringList.SelCount = 1;
end;

procedure TVisAttributeEditor.Action_OKUpdate(Sender: TObject);
begin
  Action_OK.Enabled := True;
end;

procedure TVisAttributeEditor.Action_UpExecute(Sender: TObject);
var
  item: String;
  i: Integer;
begin
  for i := 0 to ListBox_StringList.Count - 1 do
  begin
    if (ListBox_StringList.Selected[i] and (i > 0)) then
    begin
      item := ListBox_StringList.Items[i];
      ListBox_StringList.Items.Delete(i);
      ListBox_StringList.Items.Insert(i - 1, item);
      ListBox_StringList.ClearSelection;
      ListBox_StringList.Selected[i - 1] := True;
      break;
    end;
  end;
end;

procedure TVisAttributeEditor.Action_UpUpdate(Sender: TObject);
begin
  Action_Up.Enabled := ListBox_StringList.SelCount = 1;
end;

procedure TVisAttributeEditor.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  case Key of
    27: Close;
  end;
end;

procedure TVisAttributeEditor.FormShow(Sender: TObject);
var
  AttributeSchema: TLdapAttributeSchema;
begin
  PageControl1.ShowTabs := False;

  if (fRSAT.LdapSchema.AttributeLoadState = slsNotLoaded) then
    if not fRSAT.LdapSchema.LoadAttributes then
      Exit;

  if not fRSAT.LdapSchema.TryGetAttribute(fData.AttributeName, AttributeSchema) then
    Exit;

  case AttributeSchema.Syntax of
    lsStringCase,
    lsStringIA5,
    lsStringNTSecDesc,
    lsStringNumeric,
    lsStringObjectIdentifier,
    lsStringOctet,
    lsStringPrintable,
    lsStringSid,
    lsStringTeletex,
    lsStringUnicode: EditString(AttributeSchema.IsSingleValued = lsbTrue);
    lsStringUTCTime,
    lsStringGenerelizedTime: EditTime(AttributeSchema.IsSingleValued = lsbTrue);
    else
      EditString(AttributeSchema.IsSingleValued = lsbTrue);
  end;

  UnifyButtonsWidth([BitBtn_OK, BitBtn_Cancel]);
  UnifyButtonsWidth([BitBtn_Add, BitBtn_Delete, BitBtn_Down, BitBtn_Up]);
end;

procedure TVisAttributeEditor.EditString(isSingleValue: Boolean);
var
  value: RawUtf8;
begin
  if isSingleValue then
  begin
    PageControl1.ActivePage := TS_StringEditor;
    Edit_String.Text := fData.GetReadable();
  end
  else
  begin
    PageControl1.ActivePage := TS_MultiStringEditor;
    ListBox_StringList.Items.BeginUpdate;
    try
      for Value in fData.GetAllReadable do
        ListBox_StringList.Items.Add(Value);
    finally
      ListBox_StringList.Items.EndUpdate;
      ListBox_StringList.Update;
    end;
  end;
end;

procedure TVisAttributeEditor.EditTime(isSingleValue: Boolean);
begin
  if isSingleValue then
  begin
    PageControl1.ActivePage := TS_TimeEditor;
    DateTimePicker1.DateTime := Iso8601ToDateTime(fData.GetReadable());
  end
  else
  begin
    PageControl1.ActivePage := TS_MultiTimeEditor;

  end;
end;

function TVisAttributeEditor.GetAttr: TLdapAttribute;
var
  CustomGetAttr: Array of Procedure of Object;
begin
  if not Assigned(fAttr) then
    fAttr := TLdapAttribute.Create(fData.AttributeName, AttributeNameType(fData.AttributeName));
  fAttr.Clear;

  SetLength(CustomGetAttr, PageControl1.PageCount);

  CustomGetAttr[TS_StringEditor.PageIndex] := @GetAttrSingleString;
  CustomGetAttr[TS_MultiStringEditor.PageIndex] := @GetAttrMultiString;
  CustomGetAttr[TS_TimeEditor.PageIndex] := @GetAttrSingleTime;
  CustomGetAttr[TS_MultiTimeEditor.PageIndex] := @GetAttrMultiTime;

  CustomGetAttr[PageControl1.PageIndex];
  result := fAttr;
end;

procedure TVisAttributeEditor.GetAttrSingleString;
begin
  Caption := rsSingleStringEditor;
  fAttr.Add(Edit_String.Text);
end;

procedure TVisAttributeEditor.GetAttrMultiString;
var
  Value: String;
begin
  Caption := rsMultiStringEditor;
  for Value in ListBox_StringList.Items do
    fAttr.Add(Value);
end;

procedure TVisAttributeEditor.GetAttrSingleTime;
var
  d: RawUtf8;
begin
  Caption := rsSingleTimeEditor;
  d := DateTimeToIso8601(DateTimePicker1.DateTime, False);
  fAttr.add(d);
end;

procedure TVisAttributeEditor.GetAttrMultiTime;
begin
  Caption := rsMultiTimeEditor;
end;

constructor TVisAttributeEditor.Create(TheOwner: TComponent;
  AAttribute: TLdapAttribute);
begin
  inherited Create(TheOwner);

  fData := nil;
  if Assigned(AAttribute) then
    fData := TLdapAttribute(AAttribute.Clone);
end;

destructor TVisAttributeEditor.Destroy;
begin
  FreeAndNil(fData);
  FreeAndNil(fAttr);

  inherited Destroy;
end;

end.

