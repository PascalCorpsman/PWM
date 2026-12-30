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
Unit Unit6;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, upwm;

Type

  { TForm6 }

  TForm6 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    RadioButton1: TRadioButton;
    RadioButton2: TRadioButton;
    Procedure Button2Click(Sender: TObject);
    Procedure Edit2Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormShow(Sender: TObject);
  private

  public
    fDatabase: TPWM;

  End;

Var
  Form6: TForm6;

Implementation

{$R *.lfm}

Uses LCLType, ulanguage;

{ TForm6 }

Procedure TForm6.FormCreate(Sender: TObject);
Begin
  caption := 'Create user';
  Constraints.MinWidth := Width;
  Constraints.MaxWidth := Width;
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
End;

Procedure TForm6.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If key = VK_ESCAPE Then button1.Click;
End;

Procedure TForm6.FormShow(Sender: TObject);
Begin
  SenderFormWhereMouseIs(self);
  Edit1.SetFocus;
  ActiveDefaultControl := Nil; // GTK2 hält sonst den Knopf mit dem der Dialog zuletzt beendet wurde für den Default Knopf
End;

Procedure TForm6.Edit2Change(Sender: TObject);
Begin
  Label3.Caption := Format(RF_EnterNewUserPassword, [Edit2.Text]);
End;

Procedure TForm6.Button2Click(Sender: TObject);
Var
  ur: UInt8;
  pw2: String;
Begin
  If RadioButton1.Checked Then Begin
    ur := urNoRights;
  End
  Else Begin
    ur := urAdminRights;
  End;
  pw2 := PasswordBox(R_PasswordVerification, Format(RF_RepeatUserPassword, [Edit2.Text]));
  If pw2 = Edit3.Text Then Begin
    If fDatabase.addUser(Edit1.Text, Edit2.Text, edit3.text, ur) Then Begin
      modalresult := mrOK;
    End
    Else Begin
      showmessage(fDatabase.LastError);
    End;
  End
  Else Begin
    ShowMessage(R_PasswordVerificationFailed);
  End;
End;

End.

