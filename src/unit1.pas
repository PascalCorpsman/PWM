(******************************************************************************)
(* PWM                                                             ??.??.???? *)
(*                                                                            *)
(* Version     : 0.25                                                         *)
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
(*                      ADD, random numbers of the operating system for       *)
(*                           keys and passwords                               *)
(*                      FIX, a failed save destroyed the database             *)
(*                      FIX, wrong datasets were overwritten / deleted        *)
(*                      FIX, password generator, merge, file server,          *)
(*                           loading of damaged databases                     *)
(*                      ADD, warning if somebody else changed the file        *)
(*                      ADD, list all datasets, search while typing,          *)
(*                           context menu, shortcuts                          *)
(*                      ADD, clear clipboard after some seconds               *)
(*                      ADD, lock database (manually / without input)         *)
(*               0.25 =                                                       *)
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
  IniPropStorage, Menus, Grids, ComCtrls, ExtCtrls, LCLVersion, LMessages,
  upwm, UniqueInstance;

// The user input callback changed during Lazarus 5 development (4.99).
{$IF LCL_FULLVERSION >= 4990000}
{$DEFINE USER_INPUT_MESSAGE}
{$ENDIF}

Const
  PWM_Version = '0.25';
  LanguageFilePrefix = 'pwm_';
  LanguageFileExtension = '.lang';
  EnglishLanguageFile = LanguageFilePrefix + 'en' + LanguageFileExtension;
  LanguageFileMask = LanguageFilePrefix + '*' + LanguageFileExtension;

  IndexPassword = 0;
  IndexUrl = 1;
  IndexDescription = 2;
  IndexUserName = 3;

  DefaultClipboardTime = 30; // Sekunden bis kopierte Daten wieder aus der Zwischenablage gelöscht werden, 0 = nie
  DefaultLockTime = 10; // Minuten ohne Eingabe bis die Datenbank gesperrt wird, 0 = nie

Type

  TResult = (rOK, rCancel, rIgnore);

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    ImageList1: TImageList;
    IniPropStorage1: TIniPropStorage;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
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
    MenuItem20: TMenuItem;
    MenuItem21: TMenuItem;
    MenuItem22: TMenuItem;
    MenuItem23: TMenuItem;
    MenuItem24: TMenuItem;
    MenuItem25: TMenuItem;
    MenuItem26: TMenuItem;
    MenuItem27: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    OpenDialog1: TOpenDialog;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    StatusBar1: TStatusBar;
    StringGrid1: TStringGrid;
    Timer1: TTimer;
    UniqueInstance1: TUniqueInstance;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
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
    Procedure MenuItem20Click(Sender: TObject);
    Procedure MenuItem21Click(Sender: TObject);
    Procedure MenuItem22Click(Sender: TObject);
    Procedure MenuItem23Click(Sender: TObject);
    Procedure MenuItem26Click(Sender: TObject);
    Procedure MenuItem27Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem7Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure StringGrid1ButtonClick(Sender: TObject; aCol, aRow: Integer);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure StringGrid1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure Timer1Timer(Sender: TObject);
    Procedure UniqueInstance1OtherInstance(Sender: TObject;
      ParamCount: Integer; Const Parameters: Array Of String);
  private
    fUser: String;
    fDataBase: TPWM;
    fLoadedDataSets: TDataSetArray;
    fSearchText: String;
    fLiveSearch: Boolean;
    fDatabaseFilename: String; // Die Datei aus der fDataBase geladen wurde, oder nach dem Sperren wieder geladen wird

    fClipboardText: String; // Von PWM kopierter Text, '' wenn es nichts zu löschen gibt
    fClipboardName: String; // Bezeichnung des kopierten Textes
    fClipboardClearTime: TDateTime;
    fClipboardTime: Integer; // Einstellung, siehe DefaultClipboardTime

    fLockTime: Integer; // Einstellung, siehe DefaultLockTime
    fLastInput: TDateTime; // Zeitpunkt der letzten Tastatur / Maus Eingabe
    fLocked: Boolean; // fDataBase enthält noch ungespeicherte Änderungen, wird aber erst nach Eingabe des Passworts wieder angezeigt
    fHiddenControls: TFPList; // Während der Sperre versteckte Elemente der offenen Dialoge
    fLockPanels: TFPList; // Die statt dessen angezeigten Panels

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
    Procedure ResetDatabaseView(); // Entfernt alles was zur aktuellen Datenbank gehört aus Fenster und Zwischenablage
    Function HasDataSetRow(Row: Integer): Boolean;
    Function SelectedDataSet(): Integer; // Index in fLoadedDataSets der markierten Zeile, -1 wenn keine markiert ist
    Procedure ShowDataSet(Const DataSet: TDataSet); // Lädt die Liste neu und wählt DataSet aus
    Procedure EditDataSet();
    Procedure DeleteDataSet(DataSet: TDataSet);
    Procedure RefreshSearchResults();
    Procedure LoadDataSets();
    Procedure RefreshDataSetButtons();
    Procedure RefreshStatusBar();
    Procedure RefreshView(); // Liste oder Startseite anzeigen, je nachdem ob eine Datenbank geöffnet ist
    Procedure ShowInfo(Const aText: String); // Meldung in der Statuszeile

    Procedure LoadSecuritySettings();
    Procedure CopyToClipboard(Const aText, aName: String);
    Procedure ClearClipboard();

    Procedure UserInput(Sender: TObject; {$IFDEF USER_INPUT_MESSAGE}Var Msg: TLMessage{$ELSE}Msg: Cardinal{$ENDIF});
    Procedure LockDatabase();
    Function CancelPasswordPrompts(): Boolean;
    Procedure UnlockDatabase();
    Procedure RestoreDialogs();
    Procedure SetDatabase(Const NewDataBase: TPWM; Const Filename: String); // Ersetzt die aktuelle Datenbank durch NewDataBase
    Procedure SetDatabaseFilename(Const Filename: String);
    Procedure RefreshDatabaseCaption();
    Procedure ApplyLanguage(Const Filename: String);
    Procedure MergeDataBase(Const DatabaseFilename: String; Const DatabaseName: String = '');
  public
    Procedure InitializeLanguage(Const Filename: String; EditEnglish: Boolean);
    Function PromptPassword(Const Database: String; UserToPreselect: String; aHint: String = ''; DatabaseName: String = ''): TUser;
    Procedure OpenDatabase(Filename: String);
    Function MsgBox(Const Msg: String; Flags: Longint): Integer; // Wird die Datenbank während der Frage gesperrt, dann ist das Ergebnis immer ID_CANCEL
    Procedure HideDialogs(); // Versteckt während der Sperre den Inhalt der offenen Dialoge
  End;

Var
  Form1: TForm1;
  Form1ShowOnce: boolean = true;

Implementation

{$R *.lfm}

Uses LazFileUtils, LCLType, InterfaceBase, Clipbrd, lclintf, math, ulanguage
  , unit2 // Add / Compare dataset
  , unit3 // Merge DB Dialog
  , unit4 // MultiUser Password Prompt
  , unit5 // User Management
  , unit6 // Add User Dialog
  , unit7 // Password change dialog
  , unit8 // Options Dialog
  , usslconnector
  ;

{ TForm1 }

Procedure TForm1.MenuItem10Click(Sender: TObject);
Begin
  ShowMessage(Format(RF_About, [PWM_Version, UpperCase(GetLCLWidgetTypeName)]));
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  Application.Title := 'PWM';
  caption := R_NoDatabaseLoaded;
  fDataBase := TPWM.Create();
  StringGrid1.RowCount := 1;
  fHiddenControls := TFPList.Create;
  fLockPanels := TFPList.Create;
  LoadSecuritySettings();
  fLiveSearch := IniPropStorage1.ReadBoolean('LiveSearch', false);
  fLastInput := now;
  Application.AddOnUserInputHandler(@UserInput);
  RefreshView();
End;

Procedure TForm1.InitializeLanguage(Const Filename: String; EditEnglish: Boolean);
Var
  SavedLanguage, LanguagePath: String;
Begin
  Language.AddIgnoredIdentifier('Form1.Caption');
  Language.AddIgnoredIdentifier('Form1.Button2.Caption');
  Language.AddIgnoredIdentifier('Form1.Label2.Caption');
  Language.AddIgnoredIdentifier('Form1.Label3.Caption');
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
  RefreshView();
  RefreshSearchResults();
End;

Procedure TForm1.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If key = VK_ESCAPE Then Begin
    If (Edit1.Text <> '') Or (fSearchText <> '') Then Begin
      Edit1.Text := ''; // Erst die Suche zurück setzen, beim 2. mal schließen
      If fSearchText <> '' Then Button1Click(Nil);
    End
    Else Begin
      close;
    End;
  End;
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Begin
  // Merge Other Database into actual
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If OpenDialog1.Execute And (Not fLocked) Then Begin
    MergeDataBase(OpenDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Begin
  // Copy Username
  If SelectedDataSet() <> -1 Then Begin
    CopyToClipboard(fLoadedDataSets[SelectedDataSet()].UserName, R_Username);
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
    RefreshSearchResults();
End;

Procedure TForm1.MenuItem16Click(Sender: TObject);
Begin
  // Copy URL
  If SelectedDataSet() <> -1 Then Begin
    CopyToClipboard(fLoadedDataSets[SelectedDataSet()].PlattformURL, 'URL');
  End
  Else Begin
    ShowMessage(R_NothingSelected);
  End;
End;

Procedure TForm1.MenuItem17Click(Sender: TObject);
Var
  LanguageDirectory, ActiveLanguage, LanguageFile: String;
  ShowAllEntries: Boolean;
Begin
  // Options
  form8.CheckBox1.Checked := IniPropStorage1.ReadBoolean('AdjustWidthAfterSearch', true);
  ShowAllEntries := IniPropStorage1.ReadBoolean('ShowAllEntriesOnEmptySearch', false);
  Form8.ShowAllEntriesCheckBox.Checked := ShowAllEntries;
  Form8.LiveSearchCheckBox.Checked := fLiveSearch;
  form8.SpinEdit1.Value := fClipboardTime;
  form8.SpinEdit2.Value := fLockTime;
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
    IniPropStorage1.WriteInteger('ClipboardTime', form8.SpinEdit1.Value);
    IniPropStorage1.WriteInteger('LockTime', form8.SpinEdit2.Value);
    LoadSecuritySettings();
    IniPropStorage1.WriteString('URL', form8.Edit6.text);
    IniPropStorage1.WriteString('PORT', form8.Edit7.text);
    If ShowAllEntries <> Form8.ShowAllEntriesCheckBox.Checked Then
      IniPropStorage1.WriteBoolean('ShowAllEntriesOnEmptySearch', Form8.ShowAllEntriesCheckBox.Checked);
    fLiveSearch := Form8.LiveSearchCheckBox.Checked;
    IniPropStorage1.WriteBoolean('LiveSearch', fLiveSearch);
    If fLiveSearch And (Edit1.Text <> fSearchText) Then
      Edit1Change(Edit1)
    Else If (ShowAllEntries <> Form8.ShowAllEntriesCheckBox.Checked) And (Trim(fSearchText) = '') Then
      RefreshSearchResults();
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
    ShowInfo(R_UploadDone);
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

Procedure TForm1.MenuItem20Click(Sender: TObject);
Begin
  // Copy Password
  If SelectedDataSet() <> -1 Then Begin
    CopyToClipboard(fLoadedDataSets[SelectedDataSet()].Password, R_Password);
  End
  Else Begin
    ShowMessage(R_NothingSelected);
  End;
End;

Procedure TForm1.MenuItem21Click(Sender: TObject);
Var
  url: String;
Begin
  // Open URL
  If SelectedDataSet() = -1 Then Begin
    ShowMessage(R_NothingSelected);
    exit;
  End;
  url := trim(fLoadedDataSets[SelectedDataSet()].PlattformURL);
  If url = '' Then Begin
    ShowInfo(Format(RF_FieldIsEmpty, ['URL']));
    exit;
  End;
  If pos('://', url) = 0 Then url := 'https://' + url; // "www.example.org" wird sonst als Datei gesucht
  OpenURL(url);
End;

Procedure TForm1.MenuItem22Click(Sender: TObject);
Begin
  // Edit
  If SelectedDataSet() <> -1 Then Begin
    EditDataSet();
  End
  Else Begin
    ShowMessage(R_NothingSelected);
  End;
End;

Procedure TForm1.MenuItem23Click(Sender: TObject);
Begin
  // Delete
  If SelectedDataSet() <> -1 Then Begin
    DeleteDataSet(fLoadedDataSets[SelectedDataSet()]);
  End
  Else Begin
    ShowMessage(R_NothingSelected);
  End;
End;

Procedure TForm1.MenuItem26Click(Sender: TObject);
Begin
  // Lock
  LockDatabase();
End;

Procedure TForm1.MenuItem27Click(Sender: TObject);
Begin
  // Search
  If Not Edit1.CanFocus Then exit;
  Edit1.SetFocus;
  Edit1.SelectAll;
End;

Procedure TForm1.Edit1Change(Sender: TObject);
Begin
  If Not fLiveSearch Or (Edit1.Text = fSearchText) Then exit;
  Button1Click(Sender);
  If length(fLoadedDataSets) <> 0 Then StringGrid1.Row := StringGrid1.FixedRows;
End;

Procedure TForm1.Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If (key = VK_RETURN) And (Not fLiveSearch) Then
    Button1Click(Sender);
  If ((key = VK_RETURN) Or (key = VK_DOWN)) And (length(fLoadedDataSets) <> 0) Then Begin
    key := 0;
    StringGrid1.SetFocus;
  End;
End;

Procedure TForm1.FormClose(Sender: TObject; Var CloseAction: TCloseAction);
Begin
  If WindowState = wsNormal Then Begin
    IniPropStorage1.WriteInteger('Width', Width);
    IniPropStorage1.WriteInteger('Height', Height);
  End;
  Timer1.Enabled := false;
  Application.RemoveOnUserInputHandler(@UserInput);
  fDataBase.free;
  fDataBase := Nil;
  fHiddenControls.free;
  fLockPanels.free;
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
Begin
  fSearchText := Edit1.Text;
  RefreshSearchResults();
End;

Procedure TForm1.RefreshSearchResults;
Var
  index: Integer;
Begin
  If (Not fDataBase.Connected) Or fLocked Then exit;
  index := StringGrid1.Row;
  ClearLoadedDataSets();
  If (Trim(fSearchText) <> '') Or IniPropStorage1.ReadBoolean('ShowAllEntriesOnEmptySearch', false) Then Begin
    fLoadedDataSets := fDataBase.LocateDataSets(fSearchText);
    SortDataSets(fLoadedDataSets);
  End;
  LoadDataSets();
  If length(fLoadedDataSets) <> 0 Then StringGrid1.Row := max(1, min(index, length(fLoadedDataSets)));
  If fClipboardText = '' Then ShowInfo(''); // Eine alte Meldung wie "gespeichert" stimmt evtl. nicht mehr
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  // Unlock, bzw. die zuletzt genutzte Datenbank öffnen
  UnlockDatabase();
End;

Procedure TForm1.FormShow(Sender: TObject);
Var
  s: String;
Begin
  If Form1ShowOnce Then Begin
    Form1ShowOnce := false;
    Width := min(IniPropStorage1.ReadInteger('Width', Width), Screen.Width);
    Height := min(IniPropStorage1.ReadInteger('Height', Height), Screen.Height);
    SenderFormWhereMouseIs(self);
    s := IniPropStorage1.ReadString('LastDatabase', '');
    If s <> '' Then Begin
      If FileExists(s) Then Begin
        fDatabaseFilename := s; // Damit die Startseite sie anbietet, wenn die Anmeldung abgebrochen wird
        RefreshView();
        OpenDataBase(s);
      End
      Else Begin
        ShowInfo(Format(RF_FileNotFound, [s]));
      End;
    End;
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
  added: Boolean;
Begin
  // Add
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  d := GetEmptyDataSet();
  Repeat
    added := false;
    form2.Init(R_Add, d, false, false);
    If form2.Showmodal <> mrOK Then break;
    d := form2.GetData();
    added := fDataBase.AddDataSet(d, false);
    If Not added Then MsgBox(fDataBase.LastError, MB_OK Or MB_ICONWARNING); // Nochmal mit den selben Daten, sonst sind die Eingaben verloren
  Until added;
  form2.ClearData();
  If added Then ShowDataSet(d);
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Begin
  // Save
  If Not fDataBase.Connected Then Begin
    ShowMessage(R_NoValidDatabase);
    exit;
  End;
  If Not fDataBase.Modified Then Begin
    ShowInfo(R_NothingToSave);
    exit;
  End;
  If FileExists(fDatabaseFilename) Then Begin
    SaveDatabase(fDatabaseFilename);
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
      If ID_YES <> MsgBox(Format(RF_OverwriteFile, [SaveDialog1.FileName]), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then exit;
    End;
    If SaveDatabase(SaveDialog1.FileName) Then SetDatabaseFilename(SaveDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Begin
  Close;
End;

Procedure TForm1.StringGrid1ButtonClick(Sender: TObject; aCol, aRow: Integer);
Begin
  If Not HasDataSetRow(aRow) Then Exit;
  StringGrid1.Row := aRow;
  If acol = IndexPassword Then MenuItem20Click(Nil); // Copy PW to Clipboard
  If acol = IndexUrl Then MenuItem21Click(Nil);
End;

Procedure TForm1.StringGrid1DblClick(Sender: TObject);
Var
  p: TPoint;
Begin
  // Die Spaltenüberschriften und Knöpfe sollen nicht zum Bearbeiten führen
  p := StringGrid1.MouseToCell(StringGrid1.ScreenToClient(Mouse.CursorPos));
  If (p.x >= IndexDescription) And (p.y >= StringGrid1.FixedRows) Then EditDataSet();
End;

Procedure TForm1.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If (key = VK_RETURN) And (Shift = []) Then Begin
    key := 0;
    EditDataSet();
  End;
End;

Procedure TForm1.StringGrid1MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  p: TPoint;
Begin
  // Das Kontextmenü muss sich auf die Zeile unter der Maus beziehen
  If Button = mbRight Then Begin
    p := StringGrid1.MouseToCell(point(x, y));
    If p.y >= StringGrid1.FixedRows Then StringGrid1.Row := p.y;
  End;
End;

Procedure TForm1.EditDataSet;
Var
  d: TDataSet;
  index: Integer;
  edited: Boolean;
Begin
  // Edit
  index := SelectedDataSet();
  If index = -1 Then exit;
  d := fLoadedDataSets[index];
  form2.Init(R_Edit, d, true, false);
  index := form2.Showmodal;
  edited := form2.Changed();
  If index = mrOK Then d := form2.GetData();
  form2.ClearData();
  Case index Of
    mrOK: Begin
        If Not edited Then exit;
        If fDataBase.OverwriteDataSet(d) Then Begin
          ShowDataSet(d);
        End
        Else Begin
          Showmessage(fDataBase.LastError);
        End;
      End;
    mrNo: DeleteDataSet(d);
  End;
End;

Procedure TForm1.DeleteDataSet(DataSet: TDataSet);
Var
  s: String;
Begin
  s := DataSet.Description;
  If DataSet.UserName <> '' Then s := s + ' (' + DataSet.UserName + ')';
  If ID_YES <> MsgBox(Format(RF_DeleteDataSet, [trim(s)]), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then exit;
  If fDataBase.DeleteDataSet(DataSet) Then Begin
    RefreshSearchResults();
    ShowInfo(Format(RF_Deleted, [trim(s)]));
  End
  Else Begin
    showmessage(fDataBase.LastError);
  End;
End;

Procedure TForm1.ShowDataSet(Const DataSet: TDataSet);
Var
  i: Integer;
Begin
  Repeat
    RefreshSearchResults();
    For i := 0 To high(fLoadedDataSets) Do Begin
      If Compare(fLoadedDataSets[i], DataSet) = 2 Then Begin
        StringGrid1.Row := i + StringGrid1.FixedRows;
        exit;
      End;
    End;
    // Der Datensatz passt nicht zur aktuellen Suche
    If fSearchText = '' Then break;
    fSearchText := '';
    Edit1.Text := '';
  Until false;
End;

Procedure TForm1.UniqueInstance1OtherInstance(Sender: TObject;
  ParamCount: Integer; Const Parameters: Array Of String);
Begin
  // Die Andere instanz stirbt, wir bringen uns nach Vorne, dass der User das auch mitkriegt ;)
  Application.BringToFront;
End;

Function TForm1.MsgBox(Const Msg: String; Flags: Longint): Integer;
Var
  WasLocked: Boolean;
Begin
  WasLocked := fLocked;
  Application.ModalStarted; // Application.MessageBox macht das nicht, LockDatabase muss aber wissen dass noch eine Frage offen ist
  Try
    result := Application.MessageBox(PChar(Msg), PChar(R_Warning), Flags);
  Finally
    Application.ModalFinished;
  End;
  If fLocked And (Not WasLocked) Then result := ID_CANCEL;
End;

Function TForm1.SecureDBIsSaved(Msg: String): TResult;
Begin
  result := rOK;
  If fDataBase.Modified And fDataBase.Connected Then Begin
    Case MsgBox(Msg, MB_YESNOCANCEL Or MB_ICONWARNING) Of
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
    If ID_YES <> MsgBox(Format(RF_FileChanged, [Filename]), MB_YESNO Or MB_ICONWARNING Or MB_DEFBUTTON2) Then exit;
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
  RefreshDatabaseCaption();
  If result Then ShowInfo(R_SaveDone);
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
Begin
  ClearAndFree(fLoadedDataSets);
  StringGrid1.RowCount := 1;
End;

Function TForm1.SelectedDataSet: Integer;
Begin
  result := -1;
  If HasDataSetRow(StringGrid1.Row) Then result := StringGrid1.Row - 1;
End;

Procedure TForm1.ResetDatabaseView;
Var
  s: String;
  ds: TDataSetArray;
  i: Integer;
Begin
  // Den Zwischenspeicher wieder Löschen, auch wenn das Passwort im Bearbeiten Dialog von Hand kopiert wurde
  s := Clipboard.AsText;
  If s <> '' Then Begin
    ds := fDataBase.LocateDataSets('');
    For i := 0 To high(ds) Do Begin
      If ds[i].Password = s Then fClipboardText := s;
    End;
    ClearClipboard();
  End;
  fUser := '';
  Application.Title := 'PWM';
  fSearchText := '';
  Edit1.Text := '';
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
  // Ist die Beschreibung sehr lang, dann soll trotzdem noch der Benutzername zu sehen sein
  StringGrid1.ColWidths[IndexDescription] := min(StringGrid1.ColWidths[IndexDescription], Screen.Width Div 3);
  If IniPropStorage1.ReadBoolean('AdjustWidthAfterSearch', true) Then Begin
    // Die letzte Spalte füllt immer den Rest des Fensters, deshalb muss ihre Breite aus den Texten ermittelt werden
    w := 0;
    For i := 0 To high(fLoadedDataSets) Do Begin
      w := max(w, StringGrid1.Canvas.TextWidth(fLoadedDataSets[i].UserName));
    End;
    w := w + Scale96ToForm(16) + GetSystemMetrics(SM_CXVSCROLL);
    For i := 0 To IndexUserName - 1 Do Begin
      w := w + StringGrid1.ColWidths[i];
    End;
{$IFDEF Windows}
    OSOffset := Scale96ToForm(5); // TODO: rauskriegen
{$ELSE}
    OSOffset := Scale96ToForm(5);
{$ENDIF}
    form1.Width := max(form1.Width, min(w + OSOffset, Screen.Width));
  End;
  RefreshStatusBar();
  RefreshDatabaseCaption();
End;

Procedure TForm1.RefreshDataSetButtons;
Var
  Row: Integer;
Begin
  For Row := StringGrid1.FixedRows To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[IndexPassword, Row] := R_Copy;
    If trim(fLoadedDataSets[Row - StringGrid1.FixedRows].PlattformURL) <> '' Then
      StringGrid1.Cells[IndexUrl, Row] := R_Open
    Else
      StringGrid1.Cells[IndexUrl, Row] := '';
  End;
End;

Procedure TForm1.RefreshStatusBar;
Var
  cnt: Integer;
Begin
  If fDataBase.Connected And (Not fLocked) Then Begin
    cnt := length(fDataBase.LocateDataSets(''));
    If cnt = length(fLoadedDataSets) Then
      StatusBar1.Panels[0].Text := Format(RF_EntryCount, [cnt])
    Else
      StatusBar1.Panels[0].Text := Format(RF_EntryCountFiltered, [length(fLoadedDataSets), cnt]);
  End
  Else Begin
    StatusBar1.Panels[0].Text := '';
  End;
End;

Procedure TForm1.ShowInfo(Const aText: String);
Begin
  StatusBar1.Panels[1].Text := aText;
End;

Procedure TForm1.RefreshView;
Var
  opened: Boolean;
Begin
  opened := fDataBase.Connected And (Not fLocked);
  GroupBox1.Visible := opened;
  StringGrid1.Visible := opened;
  Panel1.Visible := Not opened;
  MenuItem4.Enabled := opened;
  MenuItem6.Enabled := opened;
  MenuItem7.Enabled := opened;
  MenuItem26.Enabled := opened;
  Button2.Visible := fDatabaseFilename <> '';
  Button2.Caption := Format(RF_Unlock, [ExtractFileNameOnly(fDatabaseFilename)]);
  Label2.Caption := R_NoDatabaseLoaded;
  Label3.Caption := R_StartHint;
  If fLocked And fDataBase.Modified Then Label3.Caption := R_LockedUnsaved;
  RefreshStatusBar();
  RefreshDatabaseCaption();
  If Not Visible Then exit;
  If opened Then
    ActiveControl := Edit1
  Else If Button2.Visible Then
    ActiveControl := Button2
  Else
    ActiveControl := Button4;
End;

Procedure TForm1.LoadSecuritySettings;
Begin
  fClipboardTime := IniPropStorage1.ReadInteger('ClipboardTime', DefaultClipboardTime);
  fLockTime := IniPropStorage1.ReadInteger('LockTime', DefaultLockTime);
End;

Procedure TForm1.CopyToClipboard(Const aText, aName: String);
Const
  // Damit bitten Passwortmanager Programme zur Verwaltung der Zwischenablage den Text nicht in ihren Verlauf aufzunehmen
{$IFDEF Windows}
  HintFormat = 'ExcludeClipboardContentFromMonitorProcessing';
{$ELSE}
  HintFormat = 'x-kde-passwordManagerHint';
{$ENDIF}
Var
  s: String;
Begin
  If aText = '' Then Begin
    ShowInfo(Format(RF_FieldIsEmpty, [aName]));
    exit;
  End;
  s := 'secret';
  Clipboard.AsText := aText;
  Clipboard.AddFormat(RegisterClipboardFormat(HintFormat), s[1], length(s));
  ClearAndFree(fClipboardText);
  If fClipboardTime > 0 Then Begin
    fClipboardText := aText;
    fClipboardName := aName;
    fClipboardClearTime := now + fClipboardTime / SecsPerDay;
    Timer1Timer(Nil);
  End
  Else Begin
    ShowInfo(Format(RF_Copied, [aName]));
  End;
End;

Procedure TForm1.ClearClipboard;
Begin
  If fClipboardText = '' Then exit;
  // Hat der Benutzer in der Zwischenzeit etwas anderes kopiert, dann bleibt das erhalten
  If Clipboard.AsText = fClipboardText Then Clipboard.AsText := '';
  ClearAndFree(fClipboardText);
End;

Procedure TForm1.Timer1Timer(Sender: TObject);
Var
  t: Integer;
Begin
  If fClipboardText <> '' Then Begin
    t := round((fClipboardClearTime - now) * SecsPerDay);
    If t > 0 Then Begin
      ShowInfo(Format(RF_CopiedCountdown, [fClipboardName, t]));
    End
    Else Begin
      ClearClipboard();
      ShowInfo(R_ClipboardCleared);
    End;
  End;
  // Solange gesperrt ist wird geprüft, ob die Datenbank inzwischen aus dem Speicher entfernt werden kann
  If fLocked Or ((fLockTime > 0) And (abs(now - fLastInput) * MinsPerDay >= fLockTime)) Then LockDatabase();
End;

Procedure TForm1.UserInput(Sender: TObject; {$IFDEF USER_INPUT_MESSAGE}Var Msg: TLMessage{$ELSE}Msg: Cardinal{$ENDIF});
Begin
  fLastInput := now;
End;

Procedure TForm1.LockDatabase;
Var
  unload: Boolean;
Begin
  If Not fDataBase.Connected Then exit;
  // Gibt es nichts zu verlieren, dann wird die Datenbank aus dem Speicher entfernt und beim Entsperren neu geladen
  unload := (Application.ModalLevel = 0) And (Not fDataBase.Modified) And FileExists(fDatabaseFilename);
  If fLocked And (Not unload) Then exit;
  If Not fLocked Then Begin
    If CancelPasswordPrompts() Then exit; // Der Timer sperrt danach
    fLocked := true; // Ab jetzt füllt die Suche die Liste nicht mehr
    ResetDatabaseView();
    HideDialogs();
    ShowInfo('');
  End;
  If unload Then Begin
    fDataBase.free;
    fDataBase := TPWM.Create();
    fLocked := false;
    RestoreDialogs(); // Sind alle schon geschlossen
  End;
  RefreshView();
  Label2.Caption := R_Locked;
End;

Function TForm1.CancelPasswordPrompts: Boolean;
Var
  i: Integer;
  f: TCustomForm;
Begin
  // Alle Dialoge die HideDialogs nicht kennt fragen nach einem Passwort oder einer Datenbank auf dem Server, was sie aufgerufen hat soll nicht weiter laufen
  result := false;
  For i := 0 To Screen.CustomFormCount - 1 Do Begin
    f := Screen.CustomForms[i];
    If (Not (fsModal In f.FormState)) Or (f = form2) Or (f = form3) Or (f = form5) Or (f = form6) Or (f = form7) Or (f = form8) Then continue;
    f.ModalResult := mrCancel;
    result := true;
  End;
End;

Procedure TForm1.UnlockDatabase;
Var
  pw: TUser;
  users: TStringList;
  aHint: String;
Begin
  If Not fLocked Then Begin
    OpenDatabase(fDatabaseFilename);
    exit;
  End;
  aHint := '';
  users := TStringList.Create;
  users.Add(fDataBase.AktualUser);
  Repeat
    pw := form4.Execute(Format(RF_PasswordPrompt, [ExtractFileNameOnly(fDatabaseFilename)]), aHint, users, '', false);
    If pw.Password = '' Then break;
    fLocked := Not fDataBase.CheckPassword(pw);
    ClearAndFree(pw.Password);
    aHint := R_InvalidPassword;
  Until Not fLocked;
  users.free;
  If Not fLocked Then Begin
    fUser := fDataBase.AktualUser;
    SetDatabaseFilename(fDatabaseFilename);
    RestoreDialogs();
    RefreshView();
    RefreshSearchResults();
  End;
End;

Procedure TForm1.HideDialogs;
Var
  dialogs: Array[0..5] Of TForm;
  i, j: Integer;
  p: TPanel;
  b: TButton;
  hidden: Boolean;
Begin
  If Not fLocked Then exit;
  // Ist noch ein Dialog offen, dann werden nur dessen Inhalte versteckt, damit keine Eingaben verloren gehen
  dialogs[0] := form2;
  dialogs[1] := form3;
  dialogs[2] := form5;
  dialogs[3] := form6;
  dialogs[4] := form7;
  dialogs[5] := form8;
  For i := 0 To high(dialogs) Do Begin
    hidden := Not dialogs[i].Visible;
    For j := 0 To fLockPanels.Count - 1 Do Begin
      If TPanel(fLockPanels[j]).Parent = dialogs[i] Then hidden := true;
    End;
    If hidden Then continue;
    For j := 0 To dialogs[i].ControlCount - 1 Do Begin
      If dialogs[i].Controls[j].Visible Then Begin
        fHiddenControls.Add(dialogs[i].Controls[j]);
        dialogs[i].Controls[j].Visible := false;
      End;
    End;
    p := TPanel.Create(self);
    p.Parent := dialogs[i];
    p.Align := alClient;
    p.Caption := '';
    b := TButton.Create(p);
    b.Parent := p;
    b.AutoSize := true;
    b.Caption := Button2.Caption;
    b.AnchorHorizontalCenterTo(p);
    b.AnchorVerticalCenterTo(p);
    b.OnClick := @Button2Click;
    fLockPanels.Add(p);
    dialogs[i].ActiveControl := b;
  End;
End;

Procedure TForm1.RestoreDialogs;
Var
  i: Integer;
Begin
  For i := 0 To fLockPanels.Count - 1 Do Begin
    TPanel(fLockPanels[i]).Visible := false;
    Application.ReleaseComponent(TPanel(fLockPanels[i])); // Der Knopf darauf wird evtl. gerade noch ausgeführt
  End;
  fLockPanels.Clear;
  For i := 0 To fHiddenControls.Count - 1 Do Begin
    TControl(fHiddenControls[i]).Visible := true;
  End;
  fHiddenControls.Clear;
End;

Procedure TForm1.SetDatabase(Const NewDataBase: TPWM; Const Filename: String);
Begin
  ResetDatabaseView(); // Die Einträge der alten Datenbank dürfen nicht mehr bearbeitet werden
  fDataBase.free;
  fDataBase := NewDataBase;
  fUser := fDataBase.AktualUser;
  fLocked := false;
  RestoreDialogs();
  SetDatabaseFilename(Filename);
  ShowInfo('');
  RefreshView();
  RefreshSearchResults();
End;

Procedure TForm1.SetDatabaseFilename(Const Filename: String);
Begin
  fDatabaseFilename := Filename;
  IniPropStorage1.WriteString('LastDatabase', Filename);
  Application.Title := 'PWM: ' + ExtractFileNameOnly(Filename);
  RefreshDatabaseCaption();
End;

Procedure TForm1.RefreshDatabaseCaption;
Var
  s: String;
Begin
  If fDataBase.Connected Then Begin
    s := Format(RF_ConnectedAs, [fDataBase.AktualUser, ExtractFileNameOnly(fDatabaseFilename)]);
    If fDataBase.Modified Then s := s + ' *';
  End
  Else Begin
    s := R_NoDatabaseLoaded;
  End;
  If Caption <> s Then Caption := s;
End;

Procedure TForm1.MergeDataBase(Const DatabaseFilename: String; Const DatabaseName: String);
Var
  i, added, overwritten: Integer;
  first: TDataSet; // Wird nach dem Zusammenführen ausgewählt
  msg, extended: String;
Begin
  If form3.Merge(DatabaseFilename, DatabaseName, fUser, fDataBase.LocateDataSets('')) = mrOK Then Begin
    msg := '';
    extended := '';
    added := 0;
    overwritten := 0;
    first := GetEmptyDataSet();
    For i := 0 To high(Form3.DataSetsToAdd) Do Begin
      If fDataBase.AddDataSet(Form3.DataSetsToAdd[i], fDataBase.AktualUserRights = urAdminRights) Then Begin
        If added = 0 Then first := Form3.DataSetsToAdd[i];
        added := added + 1;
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
        If (added = 0) And (overwritten = 0) Then first := Form3.DataSetsToOverwrite[i];
        overwritten := overwritten + 1;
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
    ShowDataSet(first);
    ShowInfo(Format(RF_MergeDone, [added, overwritten]));
  End;
End;

Procedure TForm1.OpenDatabase(Filename: String);
Var
  PW: TUser;
  aHint: String;
  NewDataBase: TPWM;
Begin
  If Not FileExists(Filename) Then Begin
    ShowMessage(Format(RF_FileNotFound, [Filename]));
    exit;
  End;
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

