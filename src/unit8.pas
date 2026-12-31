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
Unit Unit8;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Spin;

Type

  { TForm8 }

  TForm8 = Class(TForm)
    Button1: TButton;
    Button10: TButton;
    Button11: TButton;
    Button2: TButton;
    CheckBox1: TCheckBox;
    ComboBox1: TComboBox;
    Edit6: TEdit;
    Edit7: TEdit;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    LiveSearchCheckBox: TCheckBox;
    ShowAllEntriesCheckBox: TCheckBox;
    SpinEdit1: TSpinEdit;
    SpinEdit2: TSpinEdit;
    Procedure Button10Click(Sender: TObject);
    Procedure Button11Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormShow(Sender: TObject);
  private
    fUser: String;
    fLanguageFiles: Array Of String;

  public
    Procedure Init(aUser: String);
    Procedure LoadLanguages(Const Directory, ActiveLanguage: String);
    Function SelectedLanguageFile: String;

  End;

Var
  Form8: TForm8;

Implementation

{$R *.lfm}

{ TForm8 }

Uses usslconnector, upwm, LCLType, LazFileUtils, ulanguage, unit1;

Procedure TForm8.FormCreate(Sender: TObject);
Begin
  caption := 'Options';
End;

Procedure TForm8.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If key = VK_ESCAPE Then button1.Click;
End;

Procedure TForm8.FormShow(Sender: TObject);
Begin
  SenderFormWhereMouseIs(self);
  ComboBox1.SetFocus;
  ActiveDefaultControl := Nil; // GTK2 hält sonst den Knopf mit dem der Dialog zuletzt beendet wurde für den Default Knopf
End;

Procedure TForm8.Init(aUser: String);
Begin
  fuser := aUser;
End;

Procedure TForm8.LoadLanguages(Const Directory, ActiveLanguage: String);
Var
  Search: TSearchRec;
  Files: TStringList;
  Code, DisplayName: String;
  i: Integer;
Begin
  Files := TStringList.Create;
  Try
    Files.Sorted := True;
    If FindFirstUTF8(Directory + LanguageFileMask, faAnyFile, Search) = 0 Then Begin
      Try
        Repeat
          If ((Search.Attr And faDirectory) = 0) And
            (Length(Search.Name) > Length(LanguageFilePrefix) + Length(LanguageFileExtension)) And
            (Not SameText(Search.Name, EnglishLanguageFile)) Then
            Files.Add(Search.Name);
        Until FindNextUTF8(Search) <> 0;
      Finally
        FindCloseUTF8(Search);
      End;
    End;

    SetLength(fLanguageFiles, Files.Count + 1);
    fLanguageFiles[0] := Directory + EnglishLanguageFile;
    ComboBox1.Items.BeginUpdate;
    Try
      ComboBox1.Items.Clear;
      ComboBox1.Items.Add('English');
      For i := 0 To Files.Count - 1 Do Begin
        Code := Copy(ChangeFileExt(Files[i], ''), Length(LanguageFilePrefix) + 1, MaxInt);
        If SameText(Code, 'de') Then
          DisplayName := 'Deutsch'
        Else
          DisplayName := Code;
        fLanguageFiles[i + 1] := Directory + Files[i];
        ComboBox1.Items.Add(DisplayName);
      End;
    Finally
      ComboBox1.Items.EndUpdate;
    End;
    ComboBox1.ItemIndex := -1;
    For i := 0 To High(fLanguageFiles) Do Begin
      If CompareFilenames(fLanguageFiles[i], ActiveLanguage) = 0 Then Begin
        ComboBox1.ItemIndex := i;
        Break;
      End;
    End;
  Finally
    Files.Free;
  End;
End;

Function TForm8.SelectedLanguageFile: String;
Begin
  If ComboBox1.ItemIndex < 0 Then
    Result := ''
  Else
    Result := fLanguageFiles[ComboBox1.ItemIndex];
End;

Procedure TForm8.Button10Click(Sender: TObject);
Var
  pw: String;
Begin
  pw := PasswordBox('', R_ServerPassword);
  If trim(pw) = '' Then exit;
  If Login(edit6.text, edit7.text, ClientID, fuser, pw) Then Begin
    ShowMessage(Format(RF_LoginSucceeded, [fUser]));
  End
  Else Begin
    ShowMessage(Format(RF_LoginAsFailed, [fUser]));
  End;
  logout;
End;

Procedure TForm8.Button11Click(Sender: TObject);
Var
  OldPW, NewPW: String;
Begin
  OldPW := PasswordBox(R_OldPassword, R_EnterOldPassword);
  If OldPW = '' Then exit;
  NewPW := PasswordBox(R_NewPassword, R_EnterNewPassword);
  If NewPW = '' Then exit;
  If OldPW = NewPW Then Begin
    ShowMessage(R_NoChange);
    exit;
  End;
  If trim(NewPW) = '' Then Begin
    ShowMessage(R_WhitespacePassword);
    exit;
  End;
  If Login(Edit6.text, edit7.text, ClientID, fuser, OldPW) Then Begin
    If SetPassword(NewPW) Then Begin
      ShowMessage(R_ServerPasswordChanged);
    End
    Else Begin
      ShowMessage(R_ServerPasswordChangeFailed);
    End;
  End
  Else Begin
    ShowMessage(R_LoginFailed);
  End;
  Logout;
End;

End.

