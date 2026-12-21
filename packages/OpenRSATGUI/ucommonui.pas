unit ucommonui;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  controls,
  StdCtrls,
  ExtCtrls,
  ActnList,
  Menus,
  tis.ui.grid.core,
  VirtualTrees,
  mormot.core.base;

procedure SearchInGrid(const Timer: TTimer; const TisGrid: TTisGrid; var SearchWord: RawUtf8; const Key: Char);
procedure TTisGridClearSelection(grid: TTisGrid);
function TTisGridGetNextUnselected(grid: TTisGrid; Node: PVirtualNode): PVirtualNode;
procedure UnifyButtonsWidth(Butons: array of TControl; default: Integer = -1);
procedure AlignLabelWidths(const Labels: array of TLabel);

procedure RegisterNewMenuAction(ObjectClass: RawUtf8; Action: TAction);
procedure RegisterNewMenuActions(ObjectClass: RawUtf8; Actions: Array of TAction);
procedure BuildNewMenuItem(var NewMenuItem: TMenuItem; ObjectClass: RawUtf8);

implementation
uses
  mormot.core.variants;

procedure SearchInGrid(const Timer: TTimer;
  const TisGrid: TTisGrid; var SearchWord: RawUtf8; const Key: Char);
var
  RowData: PDocVariantData;
  ColumnName: RawUtf8;
  Node, NextNode: PVirtualNode;
begin
  case Timer.Enabled of
    True: Timer.Enabled := False;
    False: SearchWord := '';
  end;

  Insert(Key, SearchWord, Length(SearchWord) + 1);
  ColumnName := TisGrid.FocusedColumnObject.PropertyName;
  NextNode := TisGrid.GetFirst();
  TisGrid.FocusedNode := nil;
  TisGrid.ClearSelection;
  while Assigned(NextNode) do
  begin
    RowData := TisGrid.GetNodeAsPDocVariantData(NextNode);
    Node := NextNode;
    NextNode := TisGrid.GetNext(NextNode);
    if not Assigned(RowData) or not RowData^.Exists(ColumnName) then
      continue;

    if RowData^.S[ColumnName].StartsWith(SearchWord, True) then
    begin
      TisGrid.FocusedNode := Node;
      TisGrid.AddToSelection(Node);
      Break;
    end;
  end;
  Timer.Enabled := True;
  TisGrid.ScrollIntoView(TisGrid.FocusedNode, True);
end;

procedure TTisGridClearSelection(grid: TTisGrid);
var
  i: Integer;
  Selection: TNodeArray;
begin
  Selection := grid.GetSortedSelection(True);
  for i := Length(Selection) - 1 downto 0 do
    grid.RemoveFromSelection(Selection[i]);
  grid.FocusedNode := grid.RootNode;
end;

function TTisGridGetNextUnselected(grid: TTisGrid; Node: PVirtualNode
  ): PVirtualNode;
begin
  repeat
    Node := grid.GetNext(Node);
  until not grid.Selected[Node];
  result := Node;
end;

// Laz
procedure UnifyButtonsWidth(Butons: array of TControl; default: Integer);
var
  BtnWidth, i: Integer;
begin
  BtnWidth := 0;
  if default = -1 then
  begin
    for i := 0 to Length(Butons) - 1 do
      if BtnWidth < Butons[i].Width then
        BtnWidth := Butons[i].Width;
  end else
    BtnWidth := default;
  for i := 0 to Length(Butons) - 1 do
  begin
    Butons[i].Constraints.MinWidth := BtnWidth;
    Butons[i].Width := BtnWidth;
  end;
end;

type
  TLabelColumn = class(TComponent)
  private
    FLabels: array of TLabel;
    procedure LabelResized(Sender: TObject);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  end;

procedure TLabelColumn.Notification(AComponent: TComponent; Operation: TOperation);
var
  i: Integer;
begin
  inherited Notification(AComponent, Operation);
  if Operation = opRemove then
    for i := High(FLabels) downto 0 do
      if FLabels[i] = AComponent then
        Delete(FLabels, i, 1);
end;

procedure SetLabelMinWidth(const Labels: array of TLabel; ColumnWidth: Integer);
var
  LabelControl: TLabel;
begin
  for LabelControl in Labels do
    if LabelControl.Constraints.MinWidth < ColumnWidth then
      LabelControl.Constraints.MinWidth := ColumnWidth;
end;

procedure TLabelColumn.LabelResized(Sender: TObject);
begin
  TLabel(Sender).RemoveHandlerOnResize(@LabelResized);
  SetLabelMinWidth(FLabels, TLabel(Sender).Width);
end;

procedure AlignLabelWidths(const Labels: array of TLabel);
var
  Column: TLabelColumn;
  LabelControl: TLabel;
  ColumnWidth, i: Integer;
begin
  Column := nil;
  ColumnWidth := 0;
  for LabelControl in Labels do
  begin
    // In constructors and hidden tabs, wait for the first autosized width.
    if LabelControl.AutoSize and Assigned(LabelControl.Owner) and LabelControl.AutoSizeDelayed then
    begin
      if not Assigned(Column) then
      begin
        Column := TLabelColumn.Create(LabelControl.Owner);
        SetLength(Column.FLabels, Length(Labels));
        for i := 0 to High(Labels) do
          Column.FLabels[i] := Labels[i];
      end;
      LabelControl.AddHandlerOnResize(@Column.LabelResized);
    end
    else if ColumnWidth < LabelControl.Width then
      ColumnWidth := LabelControl.Width;
  end;
  SetLabelMinWidth(Labels, ColumnWidth);
end;

type
  TActionObjectClassLink = record
    ObjectClass: RawUtf8;
    Actions: Array of TAction;
  end;

  TActionObjectClassLinks = Array of TActionObjectClassLink;

var
  ActionObjectClassLinks: TActionObjectClassLinks;

function GetObjectClassIndex(ObjectClass: RawUtf8): Integer;
var
  i: Integer;
begin
  result := -1;
  for i := 0 to High(ActionObjectClassLinks) do
    if ActionObjectClassLinks[i].ObjectClass = ObjectClass then
    begin
      result := i;
      Exit;
    end;
end;

procedure RegisterNewMenuAction(ObjectClass: RawUtf8; Action: TAction);
var
  Idx, c: SizeInt;
begin
  Idx := GetObjectClassIndex(ObjectClass);
  if Idx < 0 then
  begin
    Idx := Length(ActionObjectClassLinks);
    SetLength(ActionObjectClassLinks, Idx + 1);
    ActionObjectClassLinks[Idx].ObjectClass := ObjectClass;
  end;
  c := Length(ActionObjectClassLinks[Idx].Actions);
  SetLength(ActionObjectClassLinks[Idx].Actions, c + 1);
  ActionObjectClassLinks[Idx].Actions[c] := Action;
end;

procedure RegisterNewMenuActions(ObjectClass: RawUtf8; Actions: array of TAction
  );
var
  Action: TAction;
begin
  for Action in Actions do
    RegisterNewMenuAction(ObjectClass, Action);
end;

function AnyContainsArray(const Elements1, Elements2: TRawUtf8DynArray): Boolean;
var
  i, j: Integer;
begin
  result := true;
  for i := 0 to High(Elements1) do
    for j := 0 to High(Elements2) do
      if Elements1[i] = Elements2[j] then
        Exit;
  result := False;
end;

procedure BuildNewMenuItem(var NewMenuItem: TMenuItem;
  ObjectClass: RawUtf8);
var
  ActionLink: TActionObjectClassLink;
  MenuItem: TMenuItem;
  MenuItemList: array of TMenuItem;
  Idx, i: Integer;
  Count: SizeInt;
begin
  NewMenuItem.Clear;
  try
    Idx := GetObjectClassIndex(ObjectClass);
    if Idx < 0 then
      Exit;
    Count := Length(ActionObjectClassLinks[Idx].Actions);

    SetLength(MenuItemList, Count);
    for i := 0 to Count - 1 do
    begin
      MenuItemList[i] := TMenuItem.Create(NewMenuItem);
      MenuItemList[i].Action := ActionObjectClassLinks[Idx].Actions[i];
    end;

    NewMenuItem.Add(MenuItemList);
  finally
    NewMenuItem.Visible := NewMenuItem.Count > 0;
  end;
end;

end.

