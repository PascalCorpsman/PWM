(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of PWM                                                   *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit5;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, CheckLst,
  upwm;

Type

  { TForm5 }

  TForm5 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Button7: TButton;
    Button8: TButton;
    RotateMasterKeyButton: TButton;
    RotationSaveDialog: TSaveDialog;
    CheckBox1: TCheckBox;
    CheckListBox1: TCheckListBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    ListBox1: TListBox;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure Button8Click(Sender: TObject);
    Procedure RotateMasterKeyButtonClick(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
  private
    fDatabase: TPWM;
    fDatasets: TDataSetArray;
    fRotatedDatabaseFilename: String;
    Function RequestRotationPassword(Const UserName: String;
      Out Password: String): Boolean;
  public
    Property RotatedDatabaseFilename: String read fRotatedDatabaseFilename;
    Procedure InitData(Const DataBase: TPWM);

  End;

Var
  Form5: TForm5;

Implementation

{$R *.lfm}

Uses unit6, unit7, LCLType, ulanguage, upwmcrypto;

{ TForm5 }

Procedure TForm5.FormCreate(Sender: TObject);
Begin
  caption := 'Usermanagement';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
End;

Procedure TForm5.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If key = VK_ESCAPE Then close;
End;

Procedure TForm5.Button1Click(Sender: TObject);
Begin
  // Add User
  form6.Label1.Caption := Format(RF_EnterPasswordFor, [Label3.Caption]);
  form6.Edit1.Text := '';
  form6.Edit2.Text := '';
  form6.Edit3.Text := '';
  form6.Edit2Change(Nil);
  form6.fDatabase := fDatabase;
  If form6.ShowModal = mrOK Then Begin
    InitData(fDatabase);
  End;
  form6.Edit1.Text := '';
  form6.Edit3.Text := '';
End;

Procedure TForm5.Button2Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm5.Button3Click(Sender: TObject);
Var
  msg: String;
Begin
  If ListBox1.ItemIndex = -1 Then Begin
    ShowMessage(R_NoUserSelected);
    exit;
  End;
  If CheckBox1.Checked Then
    msg := RF_DeleteUserAndData
  Else
    msg := RF_DeleteUser;
  msg := Format(msg, [ListBox1.Items[ListBox1.ItemIndex]]);
  If ID_YES <> Application.MessageBox(PChar(msg), PChar(R_Warning), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then exit;
  If fDatabase.delUser(ListBox1.Items[ListBox1.ItemIndex], CheckBox1.Checked) Then Begin
    InitData(fDatabase);
  End
  Else Begin
    ShowMessage(fDatabase.LastError);
  End;
End;

Procedure TForm5.Button4Click(Sender: TObject);
Var
  i: Integer;
Begin
  // All
  For i := 0 To CheckListBox1.Items.Count - 1 Do Begin
    CheckListBox1.Checked[i] := true;
  End;
End;

Procedure TForm5.Button5Click(Sender: TObject);
Var
  i: Integer;
Begin
  // None
  For i := 0 To CheckListBox1.Items.Count - 1 Do Begin
    CheckListBox1.Checked[i] := false;
  End;
End;

Procedure TForm5.Button6Click(Sender: TObject);
Var
  c, i: integer;
  s: String;
Begin
  // Remove Rights
  If ListBox1.ItemIndex = -1 Then Begin
    ShowMessage(R_NoUserSelected);
    exit;
  End;
  c := 0;
  For i := 0 To CheckListBox1.Items.Count - 1 Do Begin
    If CheckListBox1.Checked[i] Then Begin
      inc(c);
      break;
    End;
  End;
  If c = 0 Then Begin
    ShowMessage(R_NoDataSetsSelected);
    exit;
  End;
  If ListBox1.Items[ListBox1.ItemIndex] = Label3.Caption Then Begin
    If ID_YES <> Application.MessageBox(PChar(R_RemoveOwnRights), PChar(R_Warning), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then Begin
      exit;
    End;
  End;
  s := '';
  For i := 0 To high(fDatasets) Do Begin
    If CheckListBox1.Checked[i] Then Begin
      If Not fDatabase.RemoveUser(fDatasets[i], ListBox1.Items[ListBox1.ItemIndex]) Then Begin
        If s <> '' Then Begin
          s := s + LineEnding;
        End;
        s := s + fDatasets[i].Description;
      End;
    End;
  End;
  If s <> '' Then Begin
    ShowMessage(Format(RF_RemoveRightsFailed, [s]));
  End;
  i := ListBox1.ItemIndex;
  InitData(fDatabase);
  ListBox1.ItemIndex := i;
End;

Procedure TForm5.Button7Click(Sender: TObject);
Var
  c, i: Integer;
Begin
  // Add Rights
  If ListBox1.ItemIndex = -1 Then Begin
    ShowMessage(R_NoUserSelected);
    exit;
  End;
  c := 0;
  For i := 0 To CheckListBox1.Items.Count - 1 Do Begin
    If CheckListBox1.Checked[i] Then Begin
      inc(c);
      break;
    End;
  End;
  If c = 0 Then Begin
    ShowMessage(R_NoDataSetsSelected);
    exit;
  End;
  For i := 0 To high(fDatasets) Do Begin
    If CheckListBox1.Checked[i] Then Begin
      fDatabase.AddUser(fDatasets[i], ListBox1.Items[ListBox1.ItemIndex]);
    End;
  End;
  i := ListBox1.ItemIndex;
  InitData(fDatabase);
  ListBox1.ItemIndex := i;
End;

Procedure TForm5.Button8Click(Sender: TObject);
Var
  u: TUser;
Begin
  // Change Password
  form7.Edit1.Text := '';
  form7.Edit2.Text := '';
  form7.Edit3.Text := '';
  If Form7.ShowModal = mrOK Then Begin
    u.Password := form7.Edit1.Text;
    u.UserName := fDataBase.AktualUser;
    If fDatabase.ChangePassword(u, form7.Edit2.Text) Then Begin
      ShowMessage(R_PasswordChanged);
    End
    Else Begin
      showmessage(fDatabase.LastError);
    End;
  End;
  form7.Edit1.Text := '';
  form7.Edit2.Text := '';
  form7.Edit3.Text := '';
End;

Function TForm5.RequestRotationPassword(Const UserName: String;
  Out Password: String): Boolean;
Begin
  Password := PasswordBox(RotateMasterKeyButton.Caption,
    Format(RF_EnterPasswordFor, [UserName]));
  Result := Password <> '';
End;

Procedure TForm5.RotateMasterKeyButtonClick(Sender: TObject);
Begin
  If MessageDlg(R_RotationExplanation, mtConfirmation, [mbOK, mbCancel], 0) <> mrOK Then Exit;
  If Not RotationSaveDialog.Execute Then Exit;
  Try
    If fDatabase.RotateMasterKey(RotationSaveDialog.FileName, @RequestRotationPassword) Then Begin
      fRotatedDatabaseFilename := RotationSaveDialog.FileName;
      ModalResult := mrOK;
    End
    Else If fDatabase.LastError <> '' Then
      ShowMessage(fDatabase.LastError);
  Except
    On E: EStreamError Do ShowMessage(Format(RF_RotationSaveFailed, [E.Message]));
    On E: EOSError Do ShowMessage(Format(RF_RotationSaveFailed, [E.Message]));
    On E: EPWMCryptoError Do ShowMessage(Format(RF_RotationSaveFailed, [E.Message]));
  End;
End;

Procedure TForm5.InitData(Const DataBase: TPWM);
  Procedure Quick(li, re: integer);
  Var
    l, r: Integer;
    p: String;
    h: TDataSet;
  Begin
    If Li < Re Then Begin
      // Achtung, das Pivotelement darf nur einam vor den While schleifen ausgelesen werden, danach nicht mehr !!
      p := fDatasets[Trunc((li + re) / 2)].Description;
      l := Li;
      r := re;
      While l < r Do Begin
        While CompareStr(fDatasets[l].Description, p) < 0 Do
          inc(l);
        While CompareStr(fDatasets[r].Description, p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := fDatasets[l];
          fDatasets[l] := fDatasets[r];
          fDatasets[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;
Var
  sl, l: TStringList;
  i: Integer;
Begin
  fRotatedDatabaseFilename := '';
  fDatabase := DataBase;
  ListBox1.Clear;
  sl := fDataBase.getUserList;
  For i := 0 To sl.count - 1 Do Begin
    ListBox1.Items.Add(sl[i]);
  End;
  sl.free;
  label3.Caption := fDataBase.AktualUser;
  CheckListBox1.Clear;
  fDatasets := fDataBase.LocateDataSets('');
  // Sort Datasets by Description
  quick(0, high(fDatasets));
  For i := 0 To high(fDatasets) Do Begin
    l := fDataBase.getUsersFor(fDatasets[i]);
    CheckListBox1.Items.Add(fDatasets[i].Description + '(' + fDatasets[i].UserName + ') [' + l.CommaText + ']');
    l.free;
    CheckListBox1.Checked[CheckListBox1.Count - 1] := false;
  End;
  button1.Enabled := fDataBase.AktualUserRights = urAdminRights;
  Checkbox1.Enabled := fDataBase.AktualUserRights = urAdminRights;
  button3.Enabled := fDataBase.AktualUserRights = urAdminRights;
  RotateMasterKeyButton.Visible := fDataBase.AktualUserRights = urAdminRights;
  SenderFormWhereMouseIs(self);
End;

End.

