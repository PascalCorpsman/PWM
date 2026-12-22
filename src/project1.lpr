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
Program project1;

{$MODE objfpc}{$H+}

Uses
{$IFDEF UNIX}{$IFDEF UseCThreads}
  cthreads,
{$ENDIF}{$ENDIF}
  Interfaces, // this includes the LCL widgetset
  SysUtils, LazUTF8, Forms, Dialogs, Unit1, Unit2, Unit3, unit4, unit5, unit6, unit7, Unit8,
  ulanguage;

{$R *.res}

Const
  LanguageOption = '--language=';

Var
  i: Integer;
  Argument, LanguageFile: String;
  EditEnglish: Boolean;

Begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.CreateForm(TForm1, Form1);
  Application.CreateForm(TForm2, Form2);
  Application.CreateForm(TForm3, Form3);
  Application.CreateForm(TForm4, Form4);
  Application.CreateForm(TForm5, Form5);
  Application.CreateForm(TForm6, Form6);
  Application.CreateForm(TForm7, Form7);
  Application.CreateForm(TForm8, Form8);
  For i := 1 To ParamCount Do Begin
    Argument := ParamStrUTF8(i);
    If SameText(Argument, '-lazarus') Or SameText(Argument, '-lazarus-ide') Then
      EditEnglish := True
    Else If Copy(Argument, 1, Length(LanguageOption)) = LanguageOption Then Begin
      LanguageFile := Copy(Argument, Length(LanguageOption) + 1, MaxInt);
      If Trim(LanguageFile) = '' Then Begin
        ShowMessage(R_LanguageFileRequired);
        Halt(1);
      End;
    End;
  End;
  Form1.InitializeLanguage(LanguageFile, EditEnglish);
  Application.Run;
End.

