(******************************************************************************)
(* PWM                                                             ??.??.???? *)
(*                                                                            *)
(* Version     : 0.24                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : a simple multiuser Password manager                          *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: none                                                         *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 = Merge Databases                                       *)
(*               0.03 = Bessere Fehlermeldungen                               *)
(*                      Erkennen, wenn Dateiversion zu neu                    *)
(*                      Gui-Gimicks eingebaut                                 *)
(*               0.04 = Besserer Vergleich beim Merge                         *)
(*               0.05 = Speicher an dem Passwörter Abliegen, vor dem Freigeben*)
(*                      mit * überschreiben                                   *)
(*               0.06 = Copy Username spinnt manchmal                         *)
(*               0.07 = im Mergedialog haben diverse Visualisierungen nicht   *)
(*                      gestimmt                                              *)
(*                      Username und Description für "Überschreiben" Heuristik*)
(*               0.08 = Anzeigen PWM + Datenbankname in Application.Title     *)
(*               0.09 = 2. Abfrage beim Beenden ohne Speichern                *)
(*                      Fix Anchoring im Add Dialog                           *)
(*               0.10 = Automatisches anwählen eines Datensatzes nach dem     *)
(*                      Erstellen / Merge                                     *)
(*                      einführen MultiUser System                            *)
(*               0.11 = User können nun ihre eigenen Passwörter ändern        *)
(*                      Eine Fehlerhaft geöffnete Datenbank kann nicht mehr   *)
(*                      Editiert werden.                                      *)
(*               0.12 = Sonderzeichen Editierbar gemacht                      *)
(*                      Option "nur uppercase" für Passwort generator         *)
(*               0.13 = Add Option "Copy URL"                                 *)
(*               0.14 = Password Verification when adding new users           *)
(*               0.15 = Fix, non Admin user was not able to edit his own      *)
(*                      dataset when editing right after creation             *)
(*                      Fix, Beim Editieren eines Datensatzes wurden die Daten*)
(*                      in der Liste im Hauptformular nicht Aktualisiert      *)
(*               0.16 = Retry password entry when PW is invalid.              *)
(*               0.17 = Add "unhide" Password Button on startup dialog        *)
(*               0.18 = Add "unhide" Passwort to single user DB prompt        *)
(*               0.19 = ADD show password length in "ADD" dialog              *)
(*               0.20 = Show app on screen where the mouse is located         *)
(*               0.21 = Alphabetical sort in user management menu             *)
(*                      Show user in user manager list                        *)
(*               0.22 = Add Preferences                                       *)
(*                      Add Option ignore irritating symbols                  *)
(*                      Add Option autosize result window                     *)
(*               0.23 = Add Icons to Menu                                     *)
(*                      Add support for fileserver                            *)
(*               0.24 = Add, close on ESC                                     *)
(*                      FIX, gui glitch in merge database dialog              *)
(*                      Addm ulanguage.pas support                            *)
(*                                                                            *)
(******************************************************************************)
(*  Silk icon set 1.3 used                                                    *)
(*  ----------------------                                                    *)
(*  Mark James                                                                *)
(*   https://peacocksoftware.com/silk                                         *)
(******************************************************************************)
(*  This work is licensed under a                                             *)
(*  Creative Commons Attribution 2.5 License.                                 *)
(*  [ http://creativecommons.org/licenses/by/2.5/ ]                           *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  IniPropStorage, Menus, Grids, ComCtrls, upwm, UniqueInstance;

Const
  PWM_Version = '0.24';
  LanguageFilePrefix = 'pwm_';
  LanguageFileExtension = '.lang';
  EnglishLanguageFile = LanguageFilePrefix + 'en' + LanguageFileExtension;
  LanguageFileMask = LanguageFilePrefix + '*' + LanguageFileExtension;

  IndexPassword = 0;
  IndexUrl = 1;
  IndexDescription = 2;
  IndexUserName = 3;

Type

  TResult = (rOK, rCancel, rIgnore);

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    ImageList1: TImageList;
    IniPropStorage1: TIniPropStorage;
    Label1: TLabel;
    MainMenu1: TMainMenu;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem13: TMenuItem;
    MenuItem14: TMenuItem;
    MenuItem15: TMenuItem;
    MenuItem16: TMenuItem;
    MenuItem17: TMenuItem;
    MenuItem18: TMenuItem;
    MenuItem19: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    OpenDialog1: TOpenDialog;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    Separator1: TMenuItem;
    StatusBar1: TStatusBar;
    StringGrid1: TStringGrid;
    UniqueInstance1: TUniqueInstance;
    Procedure Button1Click(Sender: TObject);
    Procedure Edit1KeyPress(Sender: TObject; Var Key: char);
    Procedure FormClose(Sender: TObject; Var CloseAction: TCloseAction);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem10Click(Sender: TObject);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem14Click(Sender: TObject);
    Procedure MenuItem16Click(Sender: TObject);
    Procedure MenuItem17Click(Sender: TObject);
    Procedure MenuItem18Click(Sender: TObject);
    Procedure MenuItem19Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem7Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure StringGrid1ButtonClick(Sender: TObject; aCol, aRow: Integer);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure UniqueInstance1OtherInstance(Sender: TObject;
      ParamCount: Integer; Const Parameters: Array Of String);
  private
    fUser: String;
    fDataBase: TPWM;
    fLoadedDataSets: TDataSetArray;
    fDatabaseFilename: String; // Die Datei aus der fDataBase geladen wurde

    (*
     * Prüft ob die Datenbank gespeichert ist
     * rOK = Alles Gut, so wie es sein soll
     * rCancel = Der User hat nicht gespeichert, will seine Aktuelle Aktion abbrechen
     * rIgnore = Der User hat nicht gespeichert, will mit seiner Aktuellen Aktion fortfahren -> Datenverlust
     *
     * MSG = Frage die dem User beim Feststellen des "Nicht gespeichert" angezeigt wird.
     *       Ja = Speichern, Nein = rIgnore, Abbrechen = rCancel
     *)
    Function SecureDBIsSaved(Msg: String): TResult;
    Function SaveDatabase(Const Filename: String): Boolean;

    Procedure ClearLoadedDataSets();
    Procedure ResetDatabaseView();
    Function HasDataSetRow(Row: Integer): Boolean;
    Function SelectedDataSet(): Integer; // Index in fLoadedDataSets der markierten Zeile, -1 wenn keine markiert ist
    Procedure LoadDataSets();
    Procedure RefreshDataSetButtons();
    Procedure RefreshStatusBar();
    Procedure SetDatabase(Const NewDataBase: TPWM; Const Filename: String); // Ersetzt die aktuelle Datenbank durch NewDataBase
    Procedure SetDatabaseFilename(Const Filename: String);
    Procedure RefreshDatabaseCaption();
    Procedure ApplyLanguage(Const Filename: String);
    Procedure MergeDataBase(Const DatabaseFilename: String; Const DatabaseName: String = '');
  public
    Procedure InitializeLanguage(Const Filename: String; EditEnglish: Boolean);
    Function PromptPassword(Const Database: String; UserToPreselect: String; aHint: String = ''; DatabaseName: String = ''): TUser;
    Procedure OpenDatabase(Filename: String);
  End;

Var
  Form1: TForm1;
  Form1ShowOnce: boolean = true;

Implementation

{$R *.lfm}

Uses LazFileUtils, LCLType, Clipbrd, lclintf, math, ulanguage
  , unit2 // Add / Compare dataset
  , unit3 // Merge DB Dialog
  , unit4 // MultiUser Password Prompt
  , unit5 // User Management
  // , unit6 Add User Dialog
  // , unit7 Password change dialog
  , unit8 // Options Dialog
  , usslconnector
  ;

{ TForm1 }

Procedure TForm1.MenuItem10Click(Sender: TObject);
Begin
  ShowMessage(Format(RF_About, [PWM_Version]));
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  Application.Title := 'PWM';
  caption := R_NoDatabaseLoaded;
  Edit1.Text := '';
  fDataBase := TPWM.Create();
  StringGrid1.RowCount := 1;
End;

Procedure TForm1.InitializeLanguage(Const Filename: String; EditEnglish: Boolean);
Var
  SavedLanguage, LanguagePath: String;
Begin
  Language.AddIgnoredIdentifier('Form1.Caption');
  Language.AddIgnoredIdentifier('Form2.Caption');
  Language.AddIgnoredIdentifier('Form2.Label11.Caption');
  Language.AddIgnoredIdentifier('Form2.ToggleBox1.Caption');
  Language.AddIgnoredIdentifier('Form3.StringGrid1.Column[5]');
  Language.AddIgnoredIdentifier('Form3.StringGrid1.Column[6]');
  Language.AddIgnoredIdentifier('Form4.Caption');
  Language.AddIgnoredIdentifier('Form4.Button3.Caption');
  Language.AddIgnoredIdentifier('Form4.ComboBox1.Items');
  Language.AddIgnoredIdentifier('Form4.Label3.Caption');
  Language.AddIgnoredIdentifier('Form5.Label3.Caption');
  Language.AddIgnoredIdentifier('Form5.CheckListBox1.Items');
  Language.AddIgnoredIdentifier('Form6.Label1.Caption');
  Language.AddIgnoredIdentifier('Form6.Label3.Caption');
  Language.AddIgnoredIdentifier('Form7.Button3.Caption');
  Language.AddIgnoredIdentifier('Form7.Button4.Caption');
  Language.AddIgnoredIdentifier('Form7.Button5.Caption');
  Language.AddIgnoredIdentifier('Form8.ComboBox1.Items');

  If EditEnglish Then Begin
    Language.AskNameChanges := True;
    Language.DeleteUnusedItems := True;
    Try
      ApplyLanguage(ExtractFilePath(Application.ExeName) + EnglishLanguageFile);
    Finally
      Language.AskNameChanges := False;
      Language.DeleteUnusedItems := False;
    End;
  End
  Else If Filename <> '' Then Begin
    ApplyLanguage(ExpandFileNameUTF8(Filename));
  End
  Else Begin
    SavedLanguage := IniPropStorage1.ReadString('Language', EnglishLanguageFile);
    If (SavedLanguage <> ExtractFileName(SavedLanguage)) Or
      (Not SameText(Copy(SavedLanguage, 1, Length(LanguageFilePrefix)), LanguageFilePrefix)) Or
      (Not SameText(ExtractFileExt(SavedLanguage), LanguageFileExtension)) Then Begin
      ShowMessage(Format(RF_LanguageUnavailable, [SavedLanguage]));
      Exit;
    End;
    LanguagePath := ExtractFilePath(Application.ExeName) + SavedLanguage;
    If FileExistsUTF8(LanguagePath) Then
      ApplyLanguage(LanguagePath)
    Else If Not SameText(SavedLanguage, EnglishLanguageFile) Then
      ShowMessage(Format(RF_LanguageUnavailable, [SavedLanguage]));
  End;
End;

Procedure TForm1.ApplyLanguage(Const Filename: String);
Var
  EnglishPath: String;
Begin
  If CompareFilenames(Filename, Language.CurrentLanguage) = 0 Then Exit;
  EnglishPath := ExtractFilePath(Application.ExeName) + EnglishLanguageFile;
  // Fill missing entries from English, not from the previously active translation.
  If CompareFilenames(Filename, EnglishPath) <> 0 Then
    Language.CurrentLanguage := EnglishPath;
  Language.CurrentLanguage := Filename;
  Form2.UpdateLanguage;
  RefreshDatabaseCaption();
  RefreshDataSetButtons();
  If StringGrid1.RowCount > StringGrid1.FixedRows Then
    StringGrid1.AutoSizeColumns;
  If StatusBar1.Panels[0].Text <> '' Then
    RefreshStatusBar();
End;

Procedure TForm1.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If key = VK_ESCAPE Then close;
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Begin
  // Merge Other Database into actual
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If OpenDialog1.Execute Then Begin
    MergeDataBase(OpenDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Begin
  // Copy Username
  If SelectedDataSet() <> -1 Then Begin
    Clipboard.AsText := fLoadedDataSets[SelectedDataSet()].UserName;
  End
  Else Begin
    ShowMessage(R_NothingSelected);
  End;
End;

Procedure TForm1.MenuItem14Click(Sender: TObject);
Var
  Filename: String;
Begin
  // User Management
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  form5.InitData(fDataBase);
  form5.ShowModal;
  Filename := Form5.RotatedDatabaseFilename;
  If Filename <> '' Then Begin
    SetDatabaseFilename(Filename);
    ShowMessage(R_RotationDone);
  End;
  If Length(fLoadedDataSets) > 0 Then
    Button1Click(Nil);
End;

Procedure TForm1.MenuItem16Click(Sender: TObject);
Begin
  // Copy URL
  If SelectedDataSet() <> -1 Then Begin
    Clipboard.AsText := fLoadedDataSets[SelectedDataSet()].PlattformURL;
  End
  Else Begin
    ShowMessage(R_NothingSelected);
  End;
End;

Procedure TForm1.MenuItem17Click(Sender: TObject);
Var
  LanguageDirectory, ActiveLanguage, LanguageFile: String;
Begin
  // Options
  form8.CheckBox1.Checked := IniPropStorage1.ReadBoolean('AdjustWidthAfterSearch', true);
  form8.Edit6.text := IniPropStorage1.ReadString('URL', 'https://127.0.0.1');
  form8.Edit7.text := IniPropStorage1.ReadString('PORT', '8444');
  form8.Init(fUser);
  LanguageDirectory := ExtractFilePath(Application.ExeName);
  ActiveLanguage := Language.CurrentLanguage;
  If ActiveLanguage = '' Then
    ActiveLanguage := LanguageDirectory + EnglishLanguageFile;
  Form8.LoadLanguages(LanguageDirectory, ActiveLanguage);
  If form8.ShowModal = mrOK Then Begin
    IniPropStorage1.WriteBoolean('AdjustWidthAfterSearch', form8.CheckBox1.Checked);
    IniPropStorage1.WriteString('URL', form8.Edit6.text);
    IniPropStorage1.WriteString('PORT', form8.Edit7.text);
    LanguageFile := Form8.SelectedLanguageFile;
    If (LanguageFile <> '') And (CompareFilenames(LanguageFile, ActiveLanguage) <> 0) Then Begin
      If FileExistsUTF8(LanguageFile) Or SameText(ExtractFileName(LanguageFile), EnglishLanguageFile) Then Begin
        ApplyLanguage(LanguageFile);
        IniPropStorage1.WriteString('Language', ExtractFileName(LanguageFile));
      End
      Else
        ShowMessage(Format(RF_LanguageUnavailable, [LanguageFile]));
    End;
  End;
End;

Procedure TForm1.MenuItem18Click(Sender: TObject);
Var
  pw, url, Port: String;
  m: TMemoryStream;
Begin
  // Upload Database to server
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If SecureDBIsSaved(R_UploadWithoutSave) = rCancel Then exit;
  If Not FileExists(fDatabaseFilename) Then Begin
    ShowMessage(Format(RF_FileNotFound, [fDatabaseFilename]));
    exit;
  End;
  pw := PasswordBox('', R_ServerPassword);
  If trim(pw) = '' Then exit;
  url := IniPropStorage1.ReadString('URL', 'https://127.0.0.1');
  Port := IniPropStorage1.ReadString('PORT', '8444');
  If Not Login(url, Port, ClientID, fUser, pw) Then Begin
    ShowMessage(Format(RF_LoginAsFailed, [fUser]));
    logout;
    exit;
  End;
  m := TMemoryStream.Create;
  m.LoadFromFile(fDatabaseFilename);
  If SendDB(m) Then Begin
    ShowMessage(R_Done);
  End
  Else Begin
    ShowMessage(R_UploadFailed);
  End;
  m.free;
  logout;
End;

Procedure TForm1.MenuItem19Click(Sender: TObject);
Var
  pw, url, Port: String;
  m: TMemoryStream;
  tmpdbname, dbname: String;
Begin
  // Merge Other Database into actual
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If SecureDBIsSaved(R_MergeWithoutSave) = rCancel Then Begin
    // rOK und rIgnore führen dazu dass es weiter geht ..
    exit;
  End;
  // Download DB From Server
  pw := PasswordBox('', R_ServerPassword);
  If trim(pw) = '' Then exit;
  url := IniPropStorage1.ReadString('URL', 'https://127.0.0.1');
  Port := IniPropStorage1.ReadString('PORT', '8444');
  If Not Login(url, Port, ClientID, fUser, pw) Then Begin
    ShowMessage(Format(RF_LoginAsFailed, [fUser]));
    logout;
    exit;
  End;
  m := RequestaDBAndDownloadIt(dbname);
  Logout;
  If Not assigned(m) Then Begin
    If dbname <> '' Then ShowMessage(R_DownloadFailed); // Bei '' hat der Benutzer abgebrochen, oder die Meldung schon bekommen
    exit;
  End;
  tmpdbname := GetTempFileName();
  Try
    m.SaveToFile(tmpdbname);
    MergeDataBase(tmpdbname, dbname);
  Finally
    m.free;
    DeleteFile(tmpdbname);
  End;
End;

Procedure TForm1.Edit1KeyPress(Sender: TObject; Var Key: char);
Begin
  If key = #13 Then Button1.Click;
End;

Procedure TForm1.FormClose(Sender: TObject; Var CloseAction: TCloseAction);
Begin
  fDataBase.free;
  fDataBase := Nil;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: boolean);
Begin
  If SecureDBIsSaved(R_CloseWithoutSave) = rCancel Then Begin
    CanClose := false;
    exit;
  End;
  ResetDatabaseView();
End;

Procedure TForm1.Button1Click(Sender: TObject);
Var
  s: String;
Begin
  // Search
  s := Edit1.Text;
  fLoadedDataSets := fDataBase.LocateDataSets(s);
  LoadDataSets();
End;

Procedure TForm1.FormShow(Sender: TObject);
Var
  s: String;
Begin
  If Form1ShowOnce Then Begin
    Form1ShowOnce := false;
    s := IniPropStorage1.ReadString('LastDatabase', '');
    If s <> '' Then Begin
      OpenDataBase(s);
    End;
    SenderFormWhereMouseIs(self);
  End;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Begin
  // Open Database
  If SecureDBIsSaved(R_OpenWithoutSave) = rCancel Then Begin
    exit;
  End;
  If OpenDialog1.Execute Then Begin
    OpenDataBase(OpenDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem3Click(Sender: TObject);
Var
  pw: TUser;
  aHint, Repeated: String;
  NewDataBase: TPWM;
Begin
  // New Database
  If SecureDBIsSaved(R_NewWithoutSave) = rCancel Then Begin
    exit;
  End;
  If SaveDialog1.Execute Then Begin
    If FileExists(SaveDialog1.FileName) Then Begin
      ShowMessage(R_FileAlreadyExists);
      exit;
    End;
    aHint := '';
    Repeat
      pw := PromptPassword(SaveDialog1.FileName, '', aHint);
      If pw.Password = '' Then exit;
      // Bei einem Tippfehler käme man nie wieder an die Daten, deshalb 2 mal abfragen
      Repeated := PasswordBox(R_PasswordVerification, Format(RF_RepeatUserPassword, [pw.UserName]));
      If Repeated = '' Then exit;
      aHint := R_NewPasswordsDiffer;
    Until Repeated = pw.Password;
    ClearAndFree(Repeated);
    NewDataBase := TPWM.Create();
    NewDataBase.Clear(pw.Password);
    NewDataBase.FlushData(); // Sonst kann man eine Leere Datenbank nicht speichern
    If NewDataBase.SaveToFile(SaveDialog1.FileName, pw) Then Begin
      SetDatabase(NewDataBase, SaveDialog1.FileName);
    End
    Else Begin
      ShowMessage(NewDataBase.LastError);
      NewDataBase.free;
    End;
    ClearAndFree(pw.Password);
  End;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Var
  d: TDataSet;
Begin
  // Add
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  d := GetEmptyDataSet();
  Repeat
    form2.Init(R_Add, d, false, false);
    If form2.Showmodal <> mrOK Then exit;
    d := form2.GetData();
    If fDataBase.AddDataSet(d, false) Then break;
    ShowMessage(fDataBase.LastError); // Nochmal mit den selben Daten, sonst sind die Eingaben verloren
  Until false;
  ClearLoadedDataSets();
  // Auswahl des gerade erstellten Datensatzes anzeigen
  setlength(fLoadedDataSets, 1);
  fLoadedDataSets[0] := d;
  LoadDataSets();
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Begin
  // Save
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If Not fDataBase.Modified Then Begin
    ShowMessage(R_NothingToSave);
    exit;
  End;
  If FileExists(fDatabaseFilename) Then Begin
    If SaveDatabase(fDatabaseFilename) Then ShowMessage(R_SaveDone);
  End
  Else Begin
    MenuItem7Click(Nil);
  End;
End;

Procedure TForm1.MenuItem7Click(Sender: TObject);
Begin
  // Save As
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If SaveDialog1.Execute Then Begin
    If FileExists(SaveDialog1.FileName) And (CompareFilenames(SaveDialog1.FileName, fDatabaseFilename) <> 0) Then Begin
      If ID_YES <> Application.MessageBox(PChar(Format(RF_OverwriteFile, [SaveDialog1.FileName])), PChar(R_Warning), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then exit;
    End;
    If SaveDatabase(SaveDialog1.FileName) Then Begin
      SetDatabaseFilename(SaveDialog1.FileName);
      ShowMessage(R_SaveDone);
    End;
  End;
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Begin
  Close;
End;

Procedure TForm1.StringGrid1ButtonClick(Sender: TObject; aCol, aRow: Integer);
Begin
  If Not HasDataSetRow(aRow) Then Exit;
  If acol = IndexPassword Then Begin // Copy PW to Clipboard
    Clipboard.AsText := fLoadedDataSets[aRow - 1].Password;
  End;
  If acol = IndexUrl Then Begin
    openurl(fLoadedDataSets[aRow - 1].PlattformURL);
  End;
End;

Procedure TForm1.StringGrid1DblClick(Sender: TObject);
Var
  d: TDataSet;
  i, index: integer;
Begin
  // Edit
  index := SelectedDataSet();
  If index <> -1 Then Begin
    form2.Init(R_Edit, fLoadedDataSets[index], true, false);
    Case form2.Showmodal Of
      mrOK: Begin
          d := form2.GetData();
          If fDataBase.OverwriteDataSet(d) Then Begin
            fLoadedDataSets[index] := d; // Im Puffer auch Aktualisieren
            StringGrid1.Cells[IndexDescription, index + 1] := d.Description;
            StringGrid1.Cells[IndexUserName, index + 1] := d.UserName;
          End
          Else Begin
            Showmessage(fDataBase.LastError);
          End;
        End;
      mrNo: Begin // Delete
          If fDataBase.DeleteDataSet(form2.GetData()) Then Begin
            ClearAndFree(fLoadedDataSets[index].Password);
            For i := index To high(fLoadedDataSets) - 1 Do Begin
              fLoadedDataSets[i] := fLoadedDataSets[i + 1];
            End;
            setlength(fLoadedDataSets, high(fLoadedDataSets));
            StringGrid1.DeleteRow(index + 1);
            RefreshStatusBar();
          End
          Else Begin
            showmessage(fDataBase.LastError);
          End;
        End;
    End;
  End;
End;

Procedure TForm1.UniqueInstance1OtherInstance(Sender: TObject;
  ParamCount: Integer; Const Parameters: Array Of String);
Begin
  // Die Andere instanz stirbt, wir bringen uns nach Vorne, dass der User das auch mitkriegt ;)
  Application.BringToFront;
End;

Function TForm1.SecureDBIsSaved(Msg: String): TResult;
Begin
  result := rOK;
  If fDataBase.Modified And fDataBase.Connected Then Begin
    Case Application.MessageBox(PChar(Msg), PChar(R_Warning), MB_YESNOCANCEL Or MB_ICONWARNING) Of
      ID_YES: Begin
          MenuItem6Click(Nil);
          If fDataBase.Modified Then result := rCancel; // Speichern abgebrochen oder fehlgeschlagen
        End;
      ID_NO: result := rIgnore;
    Else
      result := rCancel;
    End;
  End;
End;

Function TForm1.SaveDatabase(Const Filename: String): Boolean;
Var
  pw: TUser;
  users: TStringList;
  aHint: String;
Begin
  result := false;
  aHint := '';
  // Arbeiten mehrere Leute mit der selben Datei, dann überschreibt sonst der Letzte die Änderungen aller anderen
  If (CompareFilenames(Filename, fDatabaseFilename) = 0) And fDataBase.FileChanged(Filename) Then Begin
    If ID_YES <> Application.MessageBox(PChar(Format(RF_FileChanged, [Filename])), PChar(R_Warning), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then exit;
  End;
  // Gespeichert werden kann nur als der Benutzer der gerade angemeldet ist, egal welche Benutzer es in einer evtl. vorhandenen Datei gibt
  users := TStringList.Create;
  users.Add(fDataBase.AktualUser);
  Repeat
    pw := form4.Execute(Format(RF_SavePrompt, [ExtractFileNameOnly(Filename)]), aHint, users, '', false);
    If pw.Password = '' Then break; // Der Benutzer hat abgebrochen
    fDataBase.FlushData(); // Sicherstellen, das die DB auch wirklich gespeichert wird
    result := fDataBase.SaveToFile(Filename, pw);
    ClearAndFree(pw.Password);
    aHint := fDataBase.LastError;
    If (Not result) And (Not fDataBase.WrongPassword) Then Begin
      ShowMessage(fDataBase.LastError);
      break;
    End;
  Until result;
  users.free;
End;

Function TForm1.PromptPassword(Const Database: String; UserToPreselect: String;
  aHint: String; DatabaseName: String): TUser;
Var
  users: TStringList;
Begin
  result.Password := '';
  result.UserName := '';
  If DatabaseName = '' Then DatabaseName := ExtractFileNameOnly(Database);
  users := TPWM.GetUsersFromDatabase(Database);
  If users.Count = 0 Then Begin
    ShowMessage(Format(RF_NoDatabaseFile, [Database]));
  End
  Else Begin
    result := form4.Execute(Format(RF_PasswordPrompt, [DatabaseName]), aHint, users, UserToPreselect, true);
  End;
  users.free;
End;

Procedure TForm1.ClearLoadedDataSets;
Var
  i: Integer;
Begin
  For i := 0 To high(fLoadedDataSets) Do Begin
    ClearAndFree(fLoadedDataSets[i].Password);
  End;
  setlength(fLoadedDataSets, 0);
  StringGrid1.RowCount := 1;
End;

Function TForm1.SelectedDataSet: Integer;
Begin
  result := -1;
  If HasDataSetRow(StringGrid1.Row) Then result := StringGrid1.Row - 1;
End;

Procedure TForm1.ResetDatabaseView;
Begin
  If fUser <> '' Then
    Clipboard.Clear;
  fUser := '';
  Application.Title := 'PWM';
  ClearLoadedDataSets();
  RefreshStatusBar();
End;

Function TForm1.HasDataSetRow(Row: Integer): Boolean;
Begin
  Result := fDataBase.Connected And (Row > 0) And
    (Row <= Length(fLoadedDataSets)) And (Row < StringGrid1.RowCount);
End;

Procedure TForm1.LoadDataSets;
Var
  w, i, OSOffset: Integer;
Begin
  StringGrid1.RowCount := length(fLoadedDataSets) + 1;
  For i := 0 To high(fLoadedDataSets) Do Begin
    StringGrid1.Cells[IndexDescription, i + 1] := fLoadedDataSets[i].Description;
    StringGrid1.Cells[IndexUserName, i + 1] := fLoadedDataSets[i].UserName;
  End;
  RefreshDataSetButtons();
  StringGrid1.AutoSizeColumns;
  If IniPropStorage1.ReadBoolean('AdjustWidthAfterSearch', true) Then Begin
    w := 0;
    For i := 0 To StringGrid1.ColCount - 1 Do Begin
      w := w + StringGrid1.ColWidths[i];
    End;
{$IFDEF Windows}
    OSOffset := Scale96ToForm(5); // TODO: rauskriegen
{$ELSE}
    OSOffset := Scale96ToForm(5);
{$ENDIF}
    form1.Width := max(form1.Width, w + OSOffset);
  End;
  RefreshStatusBar();
End;

Procedure TForm1.RefreshDataSetButtons;
Var
  Row: Integer;
Begin
  For Row := StringGrid1.FixedRows To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[IndexPassword, Row] := R_Copy;
    StringGrid1.Cells[IndexUrl, Row] := R_Open;
  End;
End;

Procedure TForm1.RefreshStatusBar;
Begin
  StatusBar1.Panels[0].Text := Format(RF_EntryCount, [StringGrid1.RowCount - 1]);
End;

Procedure TForm1.SetDatabase(Const NewDataBase: TPWM; Const Filename: String);
Begin
  ResetDatabaseView(); // Die Einträge der alten Datenbank dürfen nicht mehr bearbeitet werden
  fDataBase.free;
  fDataBase := NewDataBase;
  fUser := fDataBase.AktualUser;
  SetDatabaseFilename(Filename);
End;

Procedure TForm1.SetDatabaseFilename(Const Filename: String);
Begin
  fDatabaseFilename := Filename;
  IniPropStorage1.WriteString('LastDatabase', Filename);
  Application.Title := 'PWM: ' + ExtractFileNameOnly(Filename);
  RefreshDatabaseCaption();
End;

Procedure TForm1.RefreshDatabaseCaption;
Begin
  If fDataBase.Connected Then
    Caption := Format(RF_ConnectedAs, [fUser, ExtractFileNameOnly(fDatabaseFilename)])
  Else
    Caption := R_NoDatabaseLoaded;
End;

Procedure TForm1.MergeDataBase(Const DatabaseFilename: String; Const DatabaseName: String);
Var
  i, c: Integer;
  msg, extended: String;
Begin
  If form3.Merge(DatabaseFilename, DatabaseName, fUser, fDataBase.LocateDataSets('')) = mrOK Then Begin
    msg := '';
    extended := '';
    setlength(fLoadedDataSets, length(Form3.DataSetsToAdd) + length(form3.DataSetsToOverwrite));
    c := 0;
    For i := 0 To high(Form3.DataSetsToAdd) Do Begin
      If fDataBase.AddDataSet(Form3.DataSetsToAdd[i], fDataBase.AktualUserRights = urAdminRights) Then Begin
        fLoadedDataSets[c] := Form3.DataSetsToAdd[i];
        c := c + 1;
      End
      Else Begin
        If fDataBase.LastError = '' Then Begin
          extended := extended + LineEnding + Form3.DataSetsToAdd[i].Description;
        End
        Else Begin
          msg := msg + LineEnding + fDataBase.LastError;
        End;
      End;
    End;
    setlength(Form3.DataSetsToAdd, 0);
    For i := 0 To high(form3.DataSetsToOverwrite) Do Begin
      If fDataBase.OverwriteDataSet(form3.DataSetsToOverwrite[i]) Then Begin
        fLoadedDataSets[c] := Form3.DataSetsToOverwrite[i];
        c := c + 1;
      End
      Else Begin
        msg := msg + LineEnding + fDataBase.LastError;
      End;
    End;
    setlength(Form3.DataSetsToOverwrite, 0);
    If extended <> '' Then Begin
      ShowMessage(Format(RF_MergeRightsExtended, [extended]));
    End;
    If msg <> '' Then Begin
      ShowMessage(trim(msg));
    End;
    If c <> length(fLoadedDataSets) Then Begin
      setlength(fLoadedDataSets, c);
    End;
    LoadDataSets();
  End;
End;

Procedure TForm1.OpenDatabase(Filename: String);
Var
  PW: TUser;
  aHint: String;
  NewDataBase: TPWM;
Begin
  If Not FileExists(Filename) Then exit;
  aHint := '';
  Repeat
    pw := PromptPassword(Filename, IniPropStorage1.ReadString('LastUser', ''), aHint);
    If pw.Password = '' Then exit;
    // Die Aktuelle Datenbank wird erst ersetzt, wenn die neue geladen ist
    NewDataBase := TPWM.Create();
    If NewDataBase.LoadFromFile(FileName, pw) Then Begin
      SetDatabase(NewDataBase, Filename);
      // Merken, welcher User sich als Letztes Angemeldet hatte
      IniPropStorage1.WriteString('LastUser', pw.UserName);
      aHint := '';
    End
    Else Begin
      aHint := NewDataBase.LastError;
      If Not NewDataBase.WrongPassword Then Begin
        ShowMessage(aHint);
        aHint := '';
      End;
      NewDataBase.free;
    End;
    ClearAndFree(pw.Password);
  Until aHint = '';
End;

End.

