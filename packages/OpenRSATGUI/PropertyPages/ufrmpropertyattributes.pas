unit ufrmpropertyattributes;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  Forms,
  Controls,
  StdCtrls,
  Dialogs,
  Buttons, ExtCtrls, ActnList,
  tis.ui.grid.core,
  mormot.core.base,
  mormot.core.log, mormot.core.variants, mormot.net.ldap,
  uproperty,
  upropertyframe, VirtualTrees, Graphics, Menus,
  ulog, uldapschema;

type

  { TFrmPropertyAttributes }

  TFrmPropertyAttributes = class(TPropertyFrame)
    Action_Filter: TAction;
    Action_Modify: TAction;
    ActionList1: TActionList;
    BitBtn_Modify: TBitBtn;
    BitBtn_Filter: TBitBtn;
    Label_Attributes: TLabel;
    List_Attributes: TTisGrid;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Timer_SearchInGrid: TTimer;
    procedure Action_ModifyExecute(Sender: TObject);
    procedure Action_ModifyUpdate(Sender: TObject);
    procedure BitBtn_FilterClick(Sender: TObject);
    function List_AttributesCompareByRow(aSender: TTisGrid;
      const aPropertyName: RawUtf8; const aRow1, aRow2: PDocVariantData;
      var aHandled: Boolean): PtrInt;
    procedure List_AttributesDblClick(Sender: TObject);
    procedure List_AttributesDrawText(Sender: TBaseVirtualTree;
      TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      const CellText: String; const CellRect: TRect; var DefaultDraw: Boolean);
    procedure List_AttributesGetText(aSender: TBaseVirtualTree;
      aNode: PVirtualNode; const aCell: TDocVariantData; aColumn: TColumnIndex;
      aTextType: TVSTTextType; var aText: string);
    procedure List_AttributesKeyPress(Sender: TObject; var Key: char);
    procedure MenuItem1Click(Sender: TObject);
    procedure Timer_SearchInGridTimer(Sender: TObject);
  private
    fLog: TSynLogClass;
    fProperty: TProperty;
    fSearchWord: RawUtf8;
  public
    constructor Create(TheOwner: TComponent); override;
    procedure Update(Props: TProperty); override;
  end;

implementation
uses
  mormot.core.text,
  ucommon,
  ucommonui,
  uhelpersui,
  uvisproperties,
  uvisattributeeditor;

{$R *.lfm}

const
  MAX_ATTRIBUTE_RAW_PREVIEW = 4096;
  MAX_ATTRIBUTE_TEXT_PREVIEW = 160;

function BuildAttributePreview(AAttribute: TLdapAttribute; ABinary: Boolean = False): RawUtf8;
var
  TotalSize, ValueSize, i: Integer;
  Value: RawUtf8;
  Suffix: String;
begin
  result := '';

  if not Assigned(AAttribute) or (AAttribute.Count = 0) then
    Exit;

  if AAttribute.KnownTypeStorage = atsUnicodePwd then
  begin
    result := AAttribute.GetReadable(0);
    Exit;
  end;

  TotalSize := 0;

  for i := 0 to AAttribute.Count - 1 do
  begin
    ValueSize := Length(AAttribute.GetRaw(i));
    Inc(TotalSize, ValueSize);
  end;

  if ABinary then
  begin
    if AAttribute.Count = 1 then
      result := FormatUtf8(rsBinaryValueSummary, [TotalSize])
    else
      result := FormatUtf8(rsBinaryValuesSummary, [AAttribute.Count, TotalSize]);
    Exit;
  end;

  if TotalSize > MAX_ATTRIBUTE_RAW_PREVIEW then
  begin
    if AAttribute.Count = 1 then
      result := FormatUtf8(rsLargeValueSummary, [TotalSize])
    else
      result := FormatUtf8(rsLargeValuesSummary, [AAttribute.Count, TotalSize]);
    Exit;
  end;

  Value := AAttribute.GetReadable(0);

  Suffix := '';

  if AAttribute.Count > 1 then
    Suffix := FormatUtf8(rsAdditionalValues, [AAttribute.Count - 1]);

  if Length(Value) > MAX_ATTRIBUTE_TEXT_PREVIEW - Length(Suffix) then
    Value := FormatUtf8('%...' , [Copy(Value, 1, MAX_ATTRIBUTE_TEXT_PREVIEW - Length(Suffix) - 3)]);
  result := FormatUtf8('%%', [Value, Suffix]);
end;

{ TFrmPropertyAttributes }

procedure TFrmPropertyAttributes.Timer_SearchInGridTimer(Sender: TObject);
begin
  Timer_SearchInGrid.Enabled := False;
end;

procedure TFrmPropertyAttributes.List_AttributesKeyPress(Sender: TObject;
  var Key: char);
begin
  SearchInGrid(Timer_SearchInGrid, List_Attributes, fSearchWord, Key);
end;

procedure TFrmPropertyAttributes.MenuItem1Click(Sender: TObject);
begin
  (Owner as TVisProperties).IniPropStorage1.WriteBoolean('PropertyAttributesFilterHaveValue', MenuItem1.Checked);
  Update(fProperty);
end;

procedure TFrmPropertyAttributes.List_AttributesDblClick(Sender: TObject);
begin
  Action_Modify.Execute;
end;

procedure TFrmPropertyAttributes.Action_ModifyUpdate(Sender: TObject);
begin
  Action_Modify.Enabled := Assigned(List_Attributes.FocusedRow);
end;

procedure TFrmPropertyAttributes.BitBtn_FilterClick(Sender: TObject);
var
  P: TPoint;
begin
  P := Point(BitBtn_Filter.ClientRect.Left, BitBtn_Filter.ClientRect.Bottom);
  P := BitBtn_Filter.ControlToScreen(P);
  PopupMenu1.PopUp(P.X, P.Y);
end;

function TFrmPropertyAttributes.List_AttributesCompareByRow(aSender: TTisGrid;
  const aPropertyName: RawUtf8; const aRow1, aRow2: PDocVariantData;
  var aHandled: Boolean): PtrInt;
begin
  aHandled := Assigned(aRow1) and Assigned(aRow2) and (aPropertyName <> '') and aRow1^.Exists(aPropertyName) and aRow2^.Exists(aPropertyName);
  if aHandled then
    result := String.Compare(aRow1^.S[aPropertyName], aRow2^.S[aPropertyName], True);
end;

procedure TFrmPropertyAttributes.Action_ModifyExecute(Sender: TObject);
var
  Vis: TVisAttributeEditor;
  Attribute: TLdapAttribute;
  i: Integer;
begin
  try
    Attribute := fProperty.EditSession.Get(List_Attributes.FocusedRow^.S['attribute']);
    if not Assigned(Attribute) then
      raise Exception.Create('Cannot retrieve attribute');

    Vis := TVisAttributeEditor.Create(Self, Attribute);
    try
      Vis.RSAT := fProperty.RSAT;

      if (vis.ShowModal <> mrOK) then
        Exit;

      if vis.Attr.Count <= 0 then
      begin
        fProperty.Add(Vis.Attr.AttributeName, '');
        Exit;
      end;
      fProperty.Add(vis.Attr.AttributeName, vis.Attr.GetReadable(0));
      for i := 1 to Vis.Attr.Count - 1 do
        fProperty.Add(Vis.Attr.AttributeName, Vis.Attr.GetReadable(i), aoAlways);
    finally
      FreeAndNil(Vis);
    end;
  except
    on E: Exception do
      MessageDlg('Property Attributes', E.Message, mtWarning, mbOKCancel, 0);
  end;
end;

procedure TFrmPropertyAttributes.List_AttributesDrawText(
  Sender: TBaseVirtualTree; TargetCanvas: TCanvas; Node: PVirtualNode;
  Column: TColumnIndex; const CellText: String; const CellRect: TRect;
  var DefaultDraw: Boolean);
var
  NodeData: PDocVariantData;
  AttributeName: RawUtf8;
begin
  if Column <> 1 then
    Exit;

  NodeData := List_Attributes.GetNodeAsPDocVariantData(Node);
  if not Assigned(NodeData) then
    Exit;
  AttributeName := NodeData^.U['attribute'];


  if not fProperty.IsModified(AttributeName) then // check if diff exists
    Exit;

  if fProperty.GetReadable(AttributeName) = '' then
    TargetCanvas.Font.Style := [TFontStyle.fsItalic, TFontStyle.fsStrikeOut]
  else
    TargetCanvas.Font.Style := [TFontStyle.fsItalic, TFontStyle.fsBold];
end;

procedure TFrmPropertyAttributes.List_AttributesGetText(
  aSender: TBaseVirtualTree; aNode: PVirtualNode; const aCell: TDocVariantData;
  aColumn: TColumnIndex; aTextType: TVSTTextType; var aText: string);
var
  NodeData: PDocVariantData;
  AttributeName: RawUtf8;
  Attribute: TLdapAttribute;
  AttributeSyntax: TLdapSyntax;
begin
  if aColumn <> 1 then
    Exit;

  aText := '';

  NodeData := List_Attributes.GetNodeAsPDocVariantData(aNode);
  if not Assigned(NodeData) then
    Exit;

  AttributeName := NodeData^.U['attribute'];
  AttributeSyntax := TLdapSyntax(NodeData^.I['syntax']);
  Attribute := fProperty.EditSession.Get(AttributeName);

  aText := BuildAttributePreview(Attribute, LdapSyntaxIsBinary(AttributeSyntax));
end;

constructor TFrmPropertyAttributes.Create(TheOwner: TComponent);
begin
  inherited Create(TheOwner);

  fLog := TOpenRSATLog;
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Create', Self);

  MenuItem1.Checked := (Owner as TVisProperties).IniPropStorage1.ReadBoolean('PropertyAttributesFilterHaveValue', True);
  Caption := 'Attributes';
end;

procedure TFrmPropertyAttributes.Update(Props: TProperty);
var
  Row: TDocVariantData;
  Attributes, value: TRawUtf8DynArray;
  Attribute: RawUtf8;
  Schema: TLdapSchema;
  AttributeDefinition: TLdapAttributeSchema;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'Update', Self);

  fProperty := Props;
  Attributes := fProperty.AttributesFromSchema;

  Row.Init(JSON_FAST);
  List_Attributes.Clear;
  List_Attributes.FocusedColumn := 0;

  Schema := fProperty.RSAT.LdapSchema;
  if Assigned(Schema) then
  begin
    if Schema.AttributeLoadState = slsNotLoaded then
      Schema.LoadAttributes;
  end;

  List_Attributes.BeginUpdate;
  try
    for Attribute in Attributes do
    begin
      value := fProperty.GetAllReadable(Attribute);
      if (not MenuItem1.Checked) or (MenuItem1.Checked and Assigned(value)) then
      begin
        Row.AddOrUpdateValue('attribute', Attribute);
        Row.AddOrUpdateValue('value', fProperty.EditSession.GetVariant(Attribute));
        if Schema.TryGetAttribute(Attribute, AttributeDefinition) then
          Row.AddOrUpdateValue('syntax', Integer(AttributeDefinition.Syntax));
        List_Attributes.Data.AddItem(Row);
        Row.Clear;
      end;
    end;
  finally
    List_Attributes.EndUpdate;
    List_Attributes.LoadData();
  end;
end;

end.

