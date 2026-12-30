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
Unit Unit4;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, upwm;

Type

  { TForm4 }

  TForm4 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    ComboBox1: TComboBox;
    Edit1: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Procedure Button3MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure Button3MouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure Edit1KeyPress(Sender: TObject; Var Key: char);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormShow(Sender: TObject);
  private

  public
    (*
     * Fragt das Passwort ab, bei Abbruch ist result.Password leer
     * aHint = Meldung die im Dialog angezeigt wird, z.B. weil das letzte Passwort falsch war
     *)
    Function Execute(aCaption, aHint: String; Const Users: TStrings; UserToPreselect: String; EnableUserSelection: Boolean): TUser;
  End;

Var
  Form4: TForm4;

Implementation

Uses LCLType, math, ulanguage;

{$R *.lfm}

{ TForm4 }

Procedure TForm4.FormCreate(Sender: TObject);
Begin
  Constraints.MinWidth := Width;
  Constraints.MaxWidth := Width;
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
End;

Procedure TForm4.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If key = VK_ESCAPE Then Button2.Click;
End;

Procedure TForm4.FormShow(Sender: TObject);
Begin
  SenderFormWhereMouseIs(self);
End;

Function TForm4.Execute(aCaption, aHint: String; Const Users: TStrings;
  UserToPreselect: String; EnableUserSelection: Boolean): TUser;
Begin
  result.UserName := '';
  result.Password := '';
  caption := aCaption;
  ComboBox1.Items.Assign(Users);
  ComboBox1.ItemIndex := max(0, Users.IndexOf(UserToPreselect));
  ComboBox1.Enabled := EnableUserSelection And (Users.Count > 1);
  Repeat
    label3.Caption := aHint;
    Edit1.Text := ''; // Es darf nie eine frühere Eingabe übrig bleiben
    Edit1.PasswordChar := '*';
    ActiveControl := Edit1;
    If ShowModal <> mrOK Then break;
    If Edit1.Text <> '' Then Begin
      result.UserName := Users[ComboBox1.ItemIndex];
      result.Password := Edit1.Text;
    End;
    aHint := R_NoPasswordSet;
  Until result.Password <> '';
  Edit1.Text := '';
End;

Procedure TForm4.Edit1KeyPress(Sender: TObject; Var Key: char);
Begin
  If key = #13 Then Begin
    key := #0;
    Button1.Click;
  End;
End;

Procedure TForm4.Button3MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Begin
  edit1.PasswordChar := #0;
End;

Procedure TForm4.Button3MouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Begin
  edit1.PasswordChar := '*';
End;

End.

