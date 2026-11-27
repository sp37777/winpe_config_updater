unit Unit1;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  ComCtrls, Buttons, fpjson, jsonparser;

type
  TRowKind = (rkHeader, rkText, rkBool, rkRemove);

  TRow = record
    Kind: TRowKind;
    Key: string;         // settings key (text/bool) or catalog id (remove)
    Group: Integer;
    SearchText: string;  // lower-cased caption + key
    GroupText: string;   // lower-cased title of the group header
    Lab: TLabel;         // header and text rows
    Ed: TEdit;           // text rows
    Cb: TCheckBox;       // bool and remove rows
  end;

  { TForm1 }
  TForm1 = class(TForm)
    BtnSave: TButton;
    EditSearch: TEdit;
    ScrollBox1: TScrollBox;
    BtnClearSearch: TSpeedButton;
    StatusBar1: TStatusBar;
    procedure FormCreate(Sender: TObject);
    procedure BtnSaveClick(Sender: TObject);
    procedure EditSearchKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormCloseQuery(Sender: TObject; var CanClose: boolean);
    procedure BtnClearSearchClick(Sender: TObject);
  private
    FRows: array of TRow;
    FGroup: Integer;
    FGroupText: string;
    FSaved: Boolean;
    function GetConfigPath: string;
    function NewRow(AKind: TRowKind): Integer;
    procedure AddHeader(const ATitle: string);
    procedure AddText(const AKey, ACaption, AValue, AHint: string);
    procedure AddBool(AKind: TRowKind; const AKey, ACaption, AHint: string;
      AChecked: Boolean);
    procedure LoadTemplate(const FileName: string);
    procedure LoadCatalog(const FileName: string);
    function HasTextKey(const AKey: string): Boolean;
    procedure Relayout;
  end;

var
  Form1: TForm1;

implementation

{$R *.lfm}

const
  OUTPUT_NAME = 'user_choices.json';

{ ---------- helpers ---------- }

function ReadAllText(const FileName: string): string;
var
  FS: TFileStream;
begin
  FS := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Result, Integer(FS.Size));
    if FS.Size > 0 then
      FS.ReadBuffer(Result[1], Integer(FS.Size));
  finally
    FS.Free;
  end;
  // strip UTF-8 BOM (Notepad may add one when you edit the template)
  if (Length(Result) >= 3) and (Result[1] = #$EF) and (Result[2] = #$BB) and
     (Result[3] = #$BF) then
    Delete(Result, 1, 3);
end;

// Raw bytes, no BOM: the string already holds UTF-8.
procedure WriteAllText(const FileName, S: string);
var
  FS: TFileStream;
begin
  FS := TFileStream.Create(FileName, fmCreate);
  try
    if Length(S) > 0 then
      FS.WriteBuffer(S[1], Length(S));
  finally
    FS.Free;
  end;
end;

function JStr(O: TJSONObject; const AName, ADefault: string): string;
var
  D: TJSONData;
begin
  D := O.Find(AName);
  if (D <> nil) and (D.JSONType = jtString) then
    Result := D.AsString
  else
    Result := ADefault;
end;

function JBool(O: TJSONObject; const AName: string; ADefault: Boolean): Boolean;
var
  D: TJSONData;
begin
  D := O.Find(AName);
  if D = nil then
    Result := ADefault
  else if D.JSONType = jtBoolean then
    Result := D.AsBoolean
  else if D.JSONType = jtNumber then
    Result := D.AsInteger <> 0
  else
    Result := ADefault;
end;

{ ---------- TForm1 ---------- }

function TForm1.GetConfigPath: string;
var
  SR: TSearchRec;
  BaseDir, ParamVal: string;
begin
  Result := '';
  BaseDir := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));

  if Application.HasOption('c', 'config') then
  begin
    ParamVal := Application.GetOptionValue('c', 'config');
    // absolute path or path relative to the exe folder
    if FileExists(ParamVal) then
      Result := ParamVal
    else if FileExists(BaseDir + ParamVal) then
      Result := BaseDir + ParamVal;
  end;

  // fallback: first *default*.json next to the exe
  if Result = '' then
  begin
    if FindFirst(BaseDir + '*default*.json', faAnyFile, SR) = 0 then
    begin
      Result := BaseDir + SR.Name;
      SysUtils.FindClose(SR);
    end;
  end;
end;

function TForm1.NewRow(AKind: TRowKind): Integer;
begin
  Result := Length(FRows);
  SetLength(FRows, Result + 1);   // new elements are zero-initialised
  FRows[Result].Kind := AKind;
  FRows[Result].Group := FGroup;
  FRows[Result].GroupText := FGroupText;
end;

procedure TForm1.AddHeader(const ATitle: string);
var
  i: Integer;
begin
  Inc(FGroup);
  FGroupText := LowerCase(ATitle);
  i := NewRow(rkHeader);
  FRows[i].Group := FGroup;
  FRows[i].GroupText := FGroupText;
  FRows[i].SearchText := FGroupText;
  FRows[i].Lab := TLabel.Create(Self);
  FRows[i].Lab.Parent := ScrollBox1;
  FRows[i].Lab.Caption := '--- ' + ATitle + ' ---';
  FRows[i].Lab.Font.Style := [fsBold];
  FRows[i].Lab.Left := 10;
end;

procedure TForm1.AddText(const AKey, ACaption, AValue, AHint: string);
var
  i: Integer;
begin
  i := NewRow(rkText);
  FRows[i].Key := AKey;
  FRows[i].SearchText := LowerCase(ACaption + ' ' + AKey);

  FRows[i].Lab := TLabel.Create(Self);
  FRows[i].Lab.Parent := ScrollBox1;
  FRows[i].Lab.Caption := ACaption;
  FRows[i].Lab.Left := 10;

  FRows[i].Ed := TEdit.Create(Self);
  FRows[i].Ed.Parent := ScrollBox1;
  FRows[i].Ed.Text := AValue;
  FRows[i].Ed.Left := 150;
  FRows[i].Ed.Width := 200;
  FRows[i].Ed.Anchors := [akTop, akLeft, akRight];
  if AHint <> '' then
  begin
    FRows[i].Ed.Hint := AHint;
    FRows[i].Ed.ShowHint := True;
  end;
end;

procedure TForm1.AddBool(AKind: TRowKind; const AKey, ACaption, AHint: string;
  AChecked: Boolean);
var
  i: Integer;
begin
  i := NewRow(AKind);
  FRows[i].Key := AKey;
  FRows[i].SearchText := LowerCase(ACaption + ' ' + AKey);

  FRows[i].Cb := TCheckBox.Create(Self);
  FRows[i].Cb.Parent := ScrollBox1;
  FRows[i].Cb.Caption := ACaption;
  FRows[i].Cb.Checked := AChecked;
  FRows[i].Cb.Left := 10;
  if AHint <> '' then
  begin
    FRows[i].Cb.Hint := AHint;
    FRows[i].Cb.ShowHint := True;
  end;
end;

function TForm1.HasTextKey(const AKey: string): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to High(FRows) do
    if (FRows[i].Kind = rkText) and SameText(FRows[i].Key, AKey) then
      Exit(True);
end;

procedure TForm1.LoadCatalog(const FileName: string);
var
  Root: TJSONData;
  Items: TJSONData;
  It: TJSONObject;
  i: Integer;
  Id: string;
  HeaderAdded: Boolean;
begin
  Root := GetJSON(ReadAllText(FileName));
  try
    if not (Root is TJSONObject) then
      raise Exception.Create('Catalog root must be a JSON object');
    Items := TJSONObject(Root).Find('items');
    if not (Items is TJSONArray) then
      raise Exception.Create('Catalog has no "items" array');

    HeaderAdded := False;
    for i := 0 to TJSONArray(Items).Count - 1 do
    begin
      if not (TJSONArray(Items).Items[i] is TJSONObject) then
        Continue;
      It := TJSONObject(TJSONArray(Items).Items[i]);
      // already removed by unattend.xml: nothing to offer in WinPE
      if JBool(It, 'in_unattend', False) then
        Continue;
      Id := JStr(It, 'id', '');
      if Id = '' then
        Continue;
      if not HeaderAdded then
      begin
        AddHeader('Remove components');
        HeaderAdded := True;
      end;
      AddBool(rkRemove, Id, JStr(It, 'label', Id), JStr(It, 'hint', ''),
        JBool(It, 'default', False));
    end;
  finally
    Root.Free;
  end;
end;

procedure TForm1.LoadTemplate(const FileName: string);
var
  Root: TJSONData;
  Obj, GroupObj, Item: TJSONObject;
  Groups, Items: TJSONData;
  g, k: Integer;
  Typ, Key, Cap, CatName, CatPath, BaseDir: string;
begin
  Root := GetJSON(ReadAllText(FileName));
  try
    if not (Root is TJSONObject) then
      raise Exception.Create('Template root must be a JSON object');
    Obj := TJSONObject(Root);

    Groups := Obj.Find('groups');
    if Groups is TJSONArray then
      for g := 0 to TJSONArray(Groups).Count - 1 do
      begin
        if not (TJSONArray(Groups).Items[g] is TJSONObject) then
          Continue;
        GroupObj := TJSONObject(TJSONArray(Groups).Items[g]);
        AddHeader(JStr(GroupObj, 'title', 'Group ' + IntToStr(g + 1)));

        Items := GroupObj.Find('items');
        if not (Items is TJSONArray) then
          Continue;
        for k := 0 to TJSONArray(Items).Count - 1 do
        begin
          if not (TJSONArray(Items).Items[k] is TJSONObject) then
            Continue;
          Item := TJSONObject(TJSONArray(Items).Items[k]);
          Key := JStr(Item, 'key', '');
          if Key = '' then
            Continue;
          Cap := JStr(Item, 'label', Key);
          Typ := LowerCase(JStr(Item, 'type', 'bool'));
          if Typ = 'text' then
            AddText(Key, Cap, JStr(Item, 'default', ''), JStr(Item, 'hint', ''))
          else
            AddBool(rkBool, Key, Cap, JStr(Item, 'hint', ''),
              JBool(Item, 'default', False));
        end;
      end;

    // optional: removables catalog (absolute path or next to the template)
    CatName := JStr(Obj, 'catalog', '');
    if CatName <> '' then
    begin
      BaseDir := IncludeTrailingPathDelimiter(ExtractFilePath(FileName));
      if FileExists(CatName) then
        CatPath := CatName
      else
        CatPath := BaseDir + CatName;
      try
        LoadCatalog(CatPath);
      except
        on E: Exception do
          MessageDlg('Catalog error',
            CatPath + sLineBreak + E.Message, mtError, [mbOK], 0);
      end;
    end;
  finally
    Root.Free;
  end;
end;

procedure TForm1.Relayout;
var
  i, j, y: Integer;
  Filter: string;
  Vis: array of Boolean;
begin
  Filter := LowerCase(Trim(EditSearch.Text));
  SetLength(Vis, Length(FRows));

  // pass 1: ordinary rows (a match on the group title shows the whole group)
  for i := 0 to High(FRows) do
    if FRows[i].Kind = rkHeader then
      Vis[i] := False
    else
      Vis[i] := (Filter = '') or (Pos(Filter, FRows[i].SearchText) > 0) or
                (Pos(Filter, FRows[i].GroupText) > 0);

  // pass 2: a header is visible if any row of its group is visible
  for i := 0 to High(FRows) do
    if FRows[i].Kind = rkHeader then
    begin
      Vis[i] := Filter = '';
      for j := 0 to High(FRows) do
        if (FRows[j].Group = FRows[i].Group) and (FRows[j].Kind <> rkHeader) and
           Vis[j] then
        begin
          Vis[i] := True;
          Break;
        end;
    end;

  // pass 3: place
  ScrollBox1.DisableAlign;
  try
    ScrollBox1.VertScrollBar.Position := 0;
    y := 10;
    for i := 0 to High(FRows) do
    begin
      if FRows[i].Lab <> nil then FRows[i].Lab.Visible := Vis[i];
      if FRows[i].Ed <> nil then FRows[i].Ed.Visible := Vis[i];
      if FRows[i].Cb <> nil then FRows[i].Cb.Visible := Vis[i];
      if not Vis[i] then
        Continue;

      case FRows[i].Kind of
        rkHeader:
          begin
            FRows[i].Lab.Top := y + 6;
            Inc(y, 30);
          end;
        rkText:
          begin
            FRows[i].Lab.Top := y + 4;
            FRows[i].Ed.Top := y;
            Inc(y, 32);
          end;
      else
        begin
          FRows[i].Cb.Top := y;
          Inc(y, 28);
        end;
      end;
    end;
  finally
    ScrollBox1.EnableAlign;
  end;
end;

procedure TForm1.FormCreate(Sender: TObject);
var
  Path: string;
begin
  ExitCode := 1;                      // 1 = closed without saving
  Position := poScreenCenter;
  OnCloseQuery := @FormCloseQuery;    // not wired in the .lfm
  FGroup := -1;
  FGroupText := '';
  FSaved := False;

  Path := GetConfigPath;
  if Path = '' then
    StatusBar1.SimpleText := ' No template found. Using defaults.'
  else
  begin
    StatusBar1.SimpleText := ' Template: ' + Path;
    try
      LoadTemplate(Path);
    except
      on E: Exception do
      begin
        StatusBar1.SimpleText := ' Template error: ' + E.Message;
        MessageDlg('Template error', Path + sLineBreak + E.Message,
          mtError, [mbOK], 0);
      end;
    end;
  end;

  if not HasTextKey('UserName') then
  begin
    AddHeader('Identity');
    AddText('UserName', 'UserName', 'User', '');
  end;

  Relayout;
end;

procedure TForm1.EditSearchKeyUp(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  BtnClearSearch.Visible := EditSearch.Text <> '';
  Relayout;
end;

procedure TForm1.BtnClearSearchClick(Sender: TObject);
begin
  EditSearch.Text := '';
  BtnClearSearch.Visible := False;
  Relayout;
  EditSearch.SetFocus;
end;

procedure TForm1.BtnSaveClick(Sender: TObject);
var
  Root, Meta, Sett: TJSONObject;
  Rem: TJSONArray;
  i: Integer;
  OutputPath, TmpPath: string;
begin
  // output always goes next to the exe (the Ventoy flash drive)
  OutputPath := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) +
    OUTPUT_NAME;
  TmpPath := OutputPath + '.tmp';

  Root := TJSONObject.Create;
  try
    Meta := TJSONObject.Create;
    Meta.Add('lastSaved', FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
    Root.Add('metadata', Meta);

    Sett := TJSONObject.Create;
    Root.Add('settings', Sett);
    Rem := TJSONArray.Create;
    Root.Add('remove', Rem);

    for i := 0 to High(FRows) do
      case FRows[i].Kind of
        rkText:   Sett.Add(FRows[i].Key, FRows[i].Ed.Text);
        rkBool:   Sett.Add(FRows[i].Key, FRows[i].Cb.Checked);
        rkRemove: if FRows[i].Cb.Checked then Rem.Add(FRows[i].Key);
      end;

    try
      // write to a temp file first, so a half-written file never appears
      WriteAllText(TmpPath, Root.FormatJSON);
      if FileExists(OutputPath) and not DeleteFile(OutputPath) then
        raise Exception.Create('Cannot replace ' + OutputPath);
      if not RenameFile(TmpPath, OutputPath) then
        raise Exception.Create('Cannot rename ' + TmpPath);

      FSaved := True;
      ExitCode := 0;                  // 0 = saved
      StatusBar1.SimpleText := ' Saved: ' + OutputPath;
      Application.ProcessMessages;
      Sleep(1000);
      Application.Terminate;
    except
      on E: Exception do
        MessageDlg('Critical Save Error',
          'Error writing to USB: ' + E.Message, mtError, [mbOK], 0);
    end;
  finally
    Root.Free;
  end;
end;

procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: boolean);
begin
  if FSaved then
    CanClose := True
  else
    CanClose := QuestionDlg('Exit', 'Close without saving?', mtConfirmation,
      [mrYes, mrNo], 0) = mrYes;
end;

end.
