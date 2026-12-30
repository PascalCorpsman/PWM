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
Unit upwm;

{$MODE objfpc}{$H+}

Interface

Uses
  Forms, Classes, SysUtils, udatabase, DCPblowfish, DCPrijndael, DCPsha256, DCPcrypt2;

Const

  (*
   * Client ID für Filechecker ssl Interface
   *)
  ClientID = 'PWM';

  (*
   * Every Database has this text stored, it is used to validate the decryption process
   * So its content don't care but need to be fix.
   *)
  MagicHeader = 'I am the magic header bytes, do not change me!';

  (*
   * Historie: 1 = Initialversion
   *           2 = + Email
   *           3 = + comment
   *           4 = Umstellen von Blowfish auf Rijndael
   *           5 = + UserManagement
   *)
  PWM_FileVersion: UInt32 = 5; // Increase, when file format is changed

  (*
   * Liste der Möglichen Aktionen                                  Recht das man mindestens haben muss um die Aktion aus zu führen
   * - Anlegen eines Datensatzes                                   []
   * - Löschen eines Datensatzes der auch anderen gehört           [AdminRights]
   * - Löschen eines Datensatzes der nur dem Benutzer gehört       []
   * - Überschreiben eines Datensatzes der auch anderen gehört     [AdminRights]
   * - Überschreiben eines Datensatzes der nur dem Benutzer gehört []
   * - User Anlegen                                                [AdminRights]
   * - User Löschen                                                [AdminRights]
   * - Eigenem Benutzer Rechte wegnehmen                           []
   * - Anderem Benutzer Rechte wegnehmen                           [AdminRights]
   * - Anderem Benutzer Rechte Erteilen                            []
   * - Eigenes Passwort ändern                                     []
   *)

  urNoRights = 0;
  urAdminRights = 255;

Type

  TUser = Record
    UserName: String;
    Password: String;
  End;

  TUserContent = Record
    Rights: uint8; // Die Berechtigung die der User in der DB hat
    MasterKey: String; // Schlüssel der Master Datenbank -- Achtung dieser wird nicht zur Laufzeit gespeichert immer nur zum ver und entschlüsseln
  End;

  TUserData = Record
    UserName: String; // Der UserName -> Die dürfen nicht doppelt sein !!
    Content: TUserContent;
    EncryptedContent: TMemoryStream; // Der Verschlüsselte Content
  End;

  TUserDataArray = Array Of TUserData;
  TRequestRotationPassword = Function(Const UserName: String;
    Out Password: String): Boolean Of Object;

  TDataSet = Object
  private
    // ---- Alles ab hier wird nicht gespeichert
    PrimaryKey: integer; // Wird von TWPM-Verwaltet
  public
    // ---- Alles ab hier wird gespeichert ----
    UserName: String;
    Password: String;
    PlattformURL: String;
    Email: String; // Die auf der Plattform Registrierte E-Mail Addresse
    Description: String;
    Comment: String;
    UserRights: Uint32; // BitKodiert die Rechte der User, 1 = User Darf den Datensatz Bearbeiten / Lesen, 0 = User ist nicht Berechtigt den Datensatz zu lesen
  End;

  TDataSetArray = Array Of TDataSet;

  { TPWM }

  TPWM = Class(specialize TDataBase < TDataSet > )
  private
    fConnected: Boolean;
    fUsers: TUserDataArray;
    fAuser: String; // Der Gerade eingelogte User
    fAUserRights: uint8; // Die Userrechte des gerade eingeloggten Users - Das ist Redundant zu fusers[faUser].content.Rights !!
    fmodified: Boolean; // True, wenn die Datenbank sich geändert hat.
    fFileVersion: UInt32; // Die File Version der Gerade geladnenen Datei, für die Callbacks rausgeführt

    fPrimaryKeyCount: integer; // Zur Unterscheidung aller Datensätze
    fWrongPassword: Boolean; // True, wenn das letzte Laden / Speichern am falschen Passwort gescheitert ist
    fFileSalt: UInt32; // Das Salz der geladenen Datei, ändert sich bei jedem Speichern

    Procedure WriteMagicHeader(Const Stream: TStream);
    Function ReadAndValidateMagicHeader(Const Stream: TStream): Boolean;

    Procedure SaveDataSetToStream(Const Data: TDataSet; Const Stream: TStream);
    Function LoadDataSetFromStream(Const Stream: TStream): TDataSet;
    Function OnDataEqual(Const A, B: TDataSet): Boolean;
    Function OnElementIsIn(Element: String; Const Data: TDataSet): Boolean;
    Procedure OnDataDeleteSet(Sender: TObject; Var Data: TDataSet);

    // Das Ist Absicht TPWM darf kein "einfaches" zugreifen auf Streams mehr haben
    Procedure SaveToStream(Const Stream: TStream) override;
    Function LoadFromStream(Const Stream: TStream): Boolean; override;
    Function LoadFromFileStream(Const fs: TStream; Const User: TUser): Boolean;
    Procedure ClearUsers();
    Class Function UserDataFromStream(Const Stream: TStream): TUserData;
    Procedure UserDataToStream(Const Stream: TStream; Data: TUserData);
    Procedure WriteEncryptedDatabase(Const Stream: TStream;
      Const Users: TUserDataArray; Const MasterKey: String);
    Function GetRandomKey(): String;
    Function EnCryptContent(PassPhrase: String; Const Content: TUserContent): TMemoryStream;
    Function DecryptContent(Const Stream: Tstream; PassPhrase: String): TUserContent;
    Function GetUserMask(): uint32;
  public
    Property AktualUser: String read fAuser;
    Property AktualUserRights: uint8 read fAUserRights;

    Property LastError: String read FLastError;
    Property WrongPassword: Boolean read fWrongPassword;

    Property Modified: Boolean read fmodified;
    Property Connected: Boolean read fConnected; // True, wenn die Datenbank erfolgreich geladen wurde.

    Constructor Create(); override;
    Destructor Destroy(); override;

    Function LocateDataSets(Element: String): TDataSetArray override; // Get all Datasets that contain Element

    Procedure Clear(AdminPW: String) reintroduce;
    Procedure FlushData(); // Will man eine DB-Laden und als etwas anderes Speichern ohne sie zu ändern, geht das nicht, damit es geht muss 1 mal Flush aufgerufen werden

    (*
     * Achtung, der Datensatz wird beim Add geändert (zumindest der Private Teil)
     * ExpandIfExisting: Gibt es den Datensatz schon, der Benutzer hatte aber keinen Zugriff darauf, dann bekommt er diesen (Inhalt bleibt)
     *                   => result = False, LastError = ''
     *)
    Function AddDataSet(Var DataSet: TDataSet; ExpandIfExisting: Boolean): Boolean reintroduce;
    Function DeleteDataSet(DataSet: TDataSet): Boolean override;
    Function OverwriteDataSet(DataSet: TDataSet): Boolean override;

    Function getUserList(): TStringlist; // Die Liste aller Aktuell in der Datenbank Registrierten Benutzer
    Function AddUser(ActualUserPassPhrase, NewUsername, NewUserPassPhrase: String; Rights: uint8): Boolean;
    Function DelUser(UserName: String; Force: Boolean): Boolean; // Wenn Force = True, dann werden die verweisten Datensätze einfach gelöscht

    Function getUsersFor(Const DataSet: TDataSet): TStringlist;
    Function RemoveUser(Const DataSet: TDataSet; User: String): Boolean;
    Procedure AddUser(Const DataSet: TDataSet; User: String);
    Function ChangePassword(Const User: TUser; NewPassword: String): Boolean;
    Function CheckPassword(Const User: TUser): Boolean; // True, wenn sich der Benutzer mit diesem Passwort anmelden kann
    Function RotateMasterKey(Const Filename: String;
      RequestPassword: TRequestRotationPassword): Boolean;

    Function SaveToFile(Const Filename: String; Const User: TUser): Boolean;
    Function LoadFromFile(Const Filename: String; Const User: TUser): Boolean;
    Function FileChanged(Const Filename: String): Boolean; // True, wenn die Datei seit dem Laden / Speichern von jemand anderem gespeichert wurde

    (*
     * Liest den Unverschlüsselten Header der registrierten Benutzernamen in der DB aus.
     * Eine leere Liste bedeutet, dass die Datei keine lesbare Datenbank ist.
     *)
    Class Function GetUsersFromDatabase(Const Filename: String): TStringList;
  End;

Function GetEmptyDataSet(): TDataSet;
Procedure ClearAndFree(Var Text: String);
Procedure ClearAndFree(Var Stream: TMemoryStream);
Procedure ClearAndFree(Var DataSets: TDataSetArray);
Function Compare(Const a, b: TDataSet): Integer;
Procedure SortDataSets(Var DataSets: TDataSetArray); // Alphabetisch nach Beschreibung und Benutzername
Procedure SenderFormWhereMouseIs(Const Form: TForm);

Implementation

Uses Controls, math, ulanguage, upwmcrypto, LazFileUtils, LazUTF8
{$IFDEF Windows}
  , Windows
{$ELSE}
  , BaseUnix
{$ENDIF}
  ;

{$IFDEF Windows}

Function ReplaceFileW(lpReplacedFileName, lpReplacementFileName, lpBackupFileName: PWideChar; dwReplaceFlags: UInt32; lpExclude, lpReserved: Pointer): LongBool; stdcall; external 'kernel32.dll';
{$ENDIF}

Procedure Nop;
Begin
  // Nichts nur zum setzen von Haltepunkten
End;

(*
 * 0 => Komplett unterschiedlich
 * 1 => Der UserName und Description sind Gleich
 * 2 => Alles ist Gleich
 *)

Function Compare(Const a, b: TDataSet): Integer;
Begin
  result := 0;
  If (trim(a.UserName) = trim(b.UserName)) And
    (trim(a.Description) = trim(b.Description)) Then result := 1;
  If (trim(a.UserName) = trim(b.UserName)) And
    (trim(a.Password) = trim(b.Password)) And
    (trim(a.PlattformURL) = trim(b.PlattformURL)) And
    (trim(a.Email) = trim(b.Email)) And
    (trim(a.Description) = trim(b.Description)) And
    (trim(a.Comment) = trim(b.Comment)) Then result := 2;
End;

Procedure SortDataSets(Var DataSets: TDataSetArray);

  Function CompareDataSets(Const a, b: TDataSet): PtrInt;
  Begin
    // WideCompareText sortiert auch Umlaute richtig ein
    result := WideCompareText(UTF8Decode(a.Description), UTF8Decode(b.Description));
    If result = 0 Then result := WideCompareText(UTF8Decode(a.UserName), UTF8Decode(b.UserName));
  End;

  Procedure Quick(li, re: integer);
  Var
    l, r: Integer;
    p, h: TDataSet;
  Begin
    If Li < Re Then Begin
      // Achtung, das Pivotelement darf nur einam vor den While schleifen ausgelesen werden, danach nicht mehr !!
      p := DataSets[Trunc((li + re) / 2)];
      l := Li;
      r := re;
      While l < r Do Begin
        While CompareDataSets(DataSets[l], p) < 0 Do
          inc(l);
        While CompareDataSets(DataSets[r], p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := DataSets[l];
          DataSets[l] := DataSets[r];
          DataSets[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;

Begin
  Quick(0, high(DataSets));
End;

Function PointInRect(p: Tpoint; r: Trect): boolean;
Begin
  result :=
    (p.x >= min(r.Left, r.Right)) And
    (p.x <= max(r.Left, r.Right)) And
    (p.y >= min(r.Top, r.Bottom)) And
    (p.y <= max(r.Top, r.Bottom));
End;

Procedure SenderFormWhereMouseIs(Const Form: TForm);
Var
  i: Integer;
Begin
  For i := 0 To screen.MonitorCount - 1 Do Begin
    If PointInRect(Mouse.CursorPos, Screen.Monitors[i].BoundsRect) Then Begin
      Form.Left := (Screen.Monitors[i].BoundsRect.Left + Screen.Monitors[i].BoundsRect.Right - form.Width) Div 2;
      Form.Top := (Screen.Monitors[i].BoundsRect.Top + Screen.Monitors[i].BoundsRect.Bottom - form.Height) Div 2;
      exit;
    End;
  End;
End;

Function GetEmptyDataSet(): TDataSet;
Begin
  result.PrimaryKey := -1; // Ungültig, bis der Datensatz in die Datenbank aufgenommen ist
  result.UserName := '';
  result.Password := '';
  result.PlattformURL := '';
  result.Email := '';
  result.Description := '';
  result.Comment := '';
  result.UserRights := 0;
End;

Procedure ClearAndFree(Var Text: String);
Var
  i: Integer;
Begin
  For i := 1 To length(Text) Do Begin
    Text[i] := '*';
  End;
  text := '';
End;

Procedure ClearAndFree(Var Stream: TMemoryStream);
Begin
  // Nur für Streams mit unverschlüsseltem Inhalt nötig
  If Stream.Size > 0 Then FillChar(Stream.Memory^, Stream.Size, 0);
  Stream.free;
  Stream := Nil;
End;

Procedure ClearAndFree(Var DataSets: TDataSetArray);
Var
  i: Integer;
Begin
  For i := 0 To high(DataSets) Do Begin
    ClearAndFree(DataSets[i].Password);
  End;
  setlength(DataSets, 0);
End;

{ TPWM }

Constructor TPWM.Create();
Begin
  Inherited Create();
  fConnected := false;
  OnSaveDataSetToStream := @SaveDataSetToStream;
  OnLoadDataSetFromStream := @LoadDataSetFromStream;
  OnDeleteDataSetEvent := @OnDataDeleteSet;
  ElementIsIn := @OnElementIsIn;
  DataEqual := @OnDataEqual;
  fFileVersion := 0;
  fmodified := false;
  fWrongPassword := false;
  fFileSalt := 0;
  fPrimaryKeyCount := 0;
  fUsers := Nil;
End;

Destructor TPWM.Destroy();
Begin
  ClearUsers();
  Inherited Destroy();
End;

Procedure TPWM.ClearUsers();
Var
  i: Integer;
Begin
  For i := 0 To high(fUsers) Do Begin
    fUsers[i].EncryptedContent.free;
  End;
  setlength(fUsers, 0);
End;

Function TPWM.LocateDataSets(Element: String): TDataSetArray;
Var
  uMask: uint32;
  tmp: TDataSetArray;
  c, i: integer;
Begin
  tmp := Inherited LocateDataSets(Element);
  result := Nil;
  setlength(result, length(tmp));
  // Die Ergebnisse nach den Userrechten Filtern
  uMask := GetUserMask();
  If uMask = 0 Then Begin
    setlength(result, 0);
    exit;
  End;
  c := 0;
  For i := 0 To high(tmp) Do Begin
    If (tmp[i].UserRights And uMask) = uMask Then Begin
      result[c] := tmp[i];
      inc(c);
    End;
  End;
  setlength(result, c);
End;

Procedure TPWM.Clear(AdminPW: String);
Var
  ct: TUserContent;
Begin
  Inherited Clear();
  fConnected := false;
  fmodified := false;
  fPrimaryKeyCount := 0;
  ClearUsers();
  fAUser := '';
  fAUserRights := urNoRights;
  If AdminPW = '' Then Exit;
  ct.MasterKey := GetRandomKey();
  setlength(fUsers, 1);
  fUsers[0].UserName := 'Admin';
  ct.Rights := urAdminRights;
  fUsers[0].EncryptedContent := EncryptContent(AdminPW, ct);
  fUsers[0].Content.Rights := urAdminRights;
  fAuser := 'Admin';
  fAUserRights := urAdminRights;
End;

Procedure TPWM.FlushData();
Begin
  fmodified := true;
End;

Function TPWM.AddDataSet(Var DataSet: TDataSet; ExpandIfExisting: Boolean): Boolean;
Var
  index, i: integer;
  uMask: UInt32;
Begin
  result := false;
  FLastError := '';
  // Da wir davon ausgehen, dass es den Datensatz nicht gibt darf hier nicht mit GetIndexof gearbeitet werden, denn das vergleicht die Primärschlüssel
  // index := GetIndexOfData(DataSet);
  index := -1;
  For i := 0 To high(fDataBase) Do Begin
    If Compare(fDataBase[i], DataSet) <> 0 Then Begin
      index := i;
      break;
    End;
  End;
  uMask := GetUserMask();
  If index = -1 Then Begin
    DataSet.UserRights := uMask; // Neu hinzugefügt Datensätze sind erst mal nur vom Aktuellen User einsehbar
    DataSet.PrimaryKey := fPrimaryKeyCount;
  End
  Else Begin
    If ExpandIfExisting And ((fDataBase[index].UserRights And uMask) = 0) Then Begin
      // Den Datensatz gibt es schon, der User hatte nur bisher keine Berechtigung darauf
      fDataBase[index].UserRights := fDataBase[index].UserRights Or uMask;
      DataSet.UserRights := fDataBase[index].UserRights;
      fmodified := true;
    End
    Else Begin
      If (fDataBase[index].UserRights And uMask) = uMask Then Begin
        flastError := Format(RF_DataSetExists, [DataSet.Description, DataSet.UserName]);
      End
      Else Begin
        flastError := Format(RF_DataSetExistsNoRights, [DataSet.Description, DataSet.UserName]);
      End;
    End;
    exit;
  End;
  Result := Inherited AddDataSet(DataSet);
  If result Then Begin
    fmodified := true;
    fPrimaryKeyCount := fPrimaryKeyCount + 1;
  End;
End;

Function TPWM.DeleteDataSet(DataSet: TDataSet): Boolean;
Var
  index: integer;
  uMask: UInt32;
Begin
  // Der User darf einen Datensatz nur Löschen, wenn er ihm alleine gehört, oder er Admin ist
  If fAUserRights <> urAdminRights Then Begin
    FLastError := '';
    result := false;
    index := GetIndexOfData(DataSet);
    uMask := GetUserMask();
    If Index <> -1 Then Begin
      If (fDataBase[index].UserRights <> uMask) Then Begin
        FLastError := Format(RF_DeletePermissionMissing, [dataset.Description]);
        exit;
      End;
    End;
  End;
  Result := Inherited DeleteDataSet(DataSet);
  If result Then Begin
    fmodified := true;
  End;
End;

Function TPWM.OverwriteDataSet(DataSet: TDataSet): Boolean;
Var
  index: integer;
  uMask: UInt32;
Begin
  result := false;
  index := GetIndexOfData(DataSet);
  If Index = -1 Then Begin
    FLastError := R_DataSetNotFound;
    exit;
  End;
  // Der User darf einen Datensatz nur Löschen, wenn er ihm alleine gehört, oder er Admin ist
  If fAUserRights <> urAdminRights Then Begin
    FLastError := '';
    uMask := GetUserMask();
    If (fDataBase[index].UserRights <> uMask) Then Begin
      FLastError := Format(RF_OverwritePermissionMissing, [dataset.Description]);
      exit;
    End;
  End;
  DataSet.UserRights := fDataBase[index].UserRights; // Beim Überschreiben, werden die alten Userrechte Übernommen, das RechteManagement wird ja separat gemacht
  Result := Inherited OverwriteDataSet(DataSet);
  If result Then Begin
    fmodified := true;
  End;
End;

Function TPWM.getUserList(): TStringlist;
Var
  i: Integer;
Begin
  result := TStringList.Create;
  For i := 0 To high(fUsers) Do Begin
    result.Add(fUsers[i].UserName);
  End;
End;

Function TPWM.AddUser(ActualUserPassPhrase, NewUsername,
  NewUserPassPhrase: String; Rights: uint8): Boolean;
Var
  fMasterKey: String;
  i: Integer;
  uMask, nMask: uint32;
  ct: TUserContent;
  NewContent: TMemoryStream;
Begin
  result := false;
  FLastError := '';
  If fAUserRights <> urAdminRights Then Begin
    FLastError := R_AddUsersPermissionMissing;
    exit;
  End;
  If length(fUsers) >= 32 Then Begin
    FLastError := R_UserLimitReached;
    exit;
  End;
  NewUsername := trim(NewUsername);
  If NewUsername = '' Then Begin
    FLastError := R_InvalidUsername;
    exit;
  End;
  NewUsername := trim(NewUsername);
  If NewUserPassPhrase = '' Then Begin
    FLastError := Format(RF_InvalidNewUserPassword, [NewUsername]);
    exit;
  End;
  fMasterKey := '';
  uMask := 0;
  For i := 0 To high(fUsers) Do Begin
    If UTF8LowerCase(fUsers[i].UserName) = UTF8LowerCase(NewUsername) Then Begin
      FLastError := Format(RF_UserAlreadyExists, [NewUsername]);
      exit;
    End;
    If fUsers[i].UserName = fAuser Then Begin
      uMask := 1 Shl i;
      ct := DecryptContent(fUsers[i].EncryptedContent, ActualUserPassPhrase);
      fMasterKey := ct.MasterKey;
      If fMasterKey = '' Then Begin
        FLastError := Format(RF_InvalidUserPassword, [fAuser]);
        exit;
      End;
    End;
  End;
  If fMasterKey = '' Then Begin // Das hier tritt nie auf !
    FLastError := Format(RF_UserNotFound, [fAuser]);
    exit;
  End;
  If umask = 0 Then Begin // Das hier tritt nie auf !
    FLastError := Format(RF_UserRightsNotFound, [fAuser]);
    exit;
  End;
  // Alles gültig, nun kann der neue User erzeugt werden
  ct.Rights := Rights;
  ct.MasterKey := fMasterKey;
  NewContent := EnCryptContent(NewUserPassPhrase, ct);
  nMask := 1 Shl length(fUsers);
  setlength(fUsers, high(fUsers) + 2);
  fUsers[high(fUsers)].UserName := NewUsername;
  fUsers[high(fUsers)].EncryptedContent := NewContent;
  fUsers[high(fUsers)].Content.Rights := Rights;
  // Der neu Angelegte User erbt die Zugriffsrechte des erstellenden Users
  For i := 0 To high(fDataBase) Do Begin
    If (fDataBase[i].UserRights And uMask) = uMask Then Begin
      fDataBase[i].UserRights := fDataBase[i].UserRights Or nMask;
    End;
  End;
  fmodified := true;
  result := true;
End;

Function TPWM.DelUser(UserName: String; Force: Boolean): Boolean;

(*
 * Shiftet alle Bits > Index um 1 nach Rechts, alle drunter bleiben unverändert
 * Dabei wird effektif das Bit Index gelöscht
 *)
  Function shrabove(index: integer; value: Uint32): uint32;
  Var
    lMask: uint32;
  Begin
    // Sichern der Bits < Index
    lMask := (1 Shl index) - 1;
    result := value And lMask;
    // Right Shift der Bits > Index
    value := value Shr 1;
    // Anpassen der Maske
    lmask := Not lMask;
    // Adden der Bits >= index
    result := result Or (lMask And value);
  End;

Var
  dIndex, i: Integer;
  dmask: UInt32;
Begin
  result := false;
  FLastError := '';
  If fAUserRights <> urAdminRights Then Begin
    FLastError := R_DeleteUsersPermissionMissing;
    exit;
  End;
  If UserName = fAuser Then Begin
    flasterror := R_DeleteOwnUser;
    exit;
  End;
  dMask := 0;
  dindex := -1;
  For i := 0 To high(fUsers) Do Begin
    If fUsers[i].UserName = UserName Then Begin
      dIndex := i;
      dMask := 1 Shl i;
      break;
    End;
  End;
  If dmask = 0 Then Begin
    FLastError := Format(RF_UserNotFound, [UserName]);
    exit;
  End;
  For i := 0 To high(fDataBase) Do Begin
    // Prüfen ob der User einen "verwaisten" datensatz hinterlassen würde !
    If (fDataBase[i].userRights And (Not dMask) = 0) And (Not Force) Then Begin
      FLastError := Format(RF_DataSetWouldBeInaccessible, [UserName, fDataBase[i].Description]);
      exit;
    End;
  End;
  // Der user Kann gelöscht werden
  // 1. Löschen des Users
  fUsers[dIndex].EncryptedContent.free;
  For i := dIndex To high(fUsers) - 1 Do Begin
    fUsers[i] := fUsers[i + 1];
  End;
  setlength(fUsers, high(fUsers));
  // 2. Verschieben aller Zugriffsrechte Masken
  For i := high(fDataBase) Downto 0 Do Begin
    fDataBase[i].userRights := shrabove(dIndex, fDataBase[i].userRights);
    // Der Datensatz kann danach nie wieder zugegriffen werden
    If fDataBase[i].userRights = 0 Then Begin
      // das geht, weil wir die i schleife Rückwärts laufen lassen ;)
      DeleteDataSet(fDataBase[i]);
    End;
  End;
  fmodified := true;
  result := true;
End;

Function TPWM.getUsersFor(Const DataSet: TDataSet): TStringlist;
Var
  i: Integer;
  index: UInt32; // Mit Integer wird der 32. Benutzer nie gefunden
Begin
  result := TStringList.Create;
  For i := 0 To high(fUsers) Do Begin
    index := 1 Shl i;
    If (dataset.UserRights And index = index) Then Begin
      result.Add(fUsers[i].UserName);
    End;
  End;
End;

Function TPWM.RemoveUser(Const DataSet: TDataSet; User: String): Boolean;
Var
  i: Integer;
  um: uint32;
Begin
  result := false;
  FLastError := '';
  // Ein User ohne Admin Rechte darf nur eigene Berechtigungen entfernen !
  If (fAUserRights <> urAdminRights) And (user <> fAuser) Then Begin
    exit;
  End;
  um := 0;
  For i := 0 To high(fUsers) Do Begin
    If fUsers[i].UserName = User Then Begin
      um := 1 Shl i;
    End;
  End;
  If um = 0 Then exit; // User nicht gefunden
  For i := 0 To high(fDataBase) Do Begin
    If fDataBase[i].PrimaryKey = DataSet.PrimaryKey Then Begin
      // Wenn Die Berechtigung gelöscht wird, muss mindestens 1 User Übrig Bleiben der Noch Zugriff auf den Datensatz hat.
      If (Not (um) And DataSet.UserRights = 0) Then Begin
        exit;
      End
      Else Begin
        fDataBase[i].UserRights := fDataBase[i].UserRights And Not um;
        fmodified := true;
      End;
      break;
    End;
  End;
  result := true;
End;

Procedure TPWM.AddUser(Const DataSet: TDataSet; User: String);
Var
  i: Integer;
  um: uint32;
Begin
  um := 0;
  For i := 0 To high(fUsers) Do Begin
    If fUsers[i].UserName = User Then Begin
      um := 1 Shl i;
    End;
  End;
  If um = 0 Then exit; // User nicht gefunden
  For i := 0 To high(fDataBase) Do Begin
    If fDataBase[i].PrimaryKey = DataSet.PrimaryKey Then Begin
      // Der User ist noch nicht Berechtigt auf diesen Datensatz
      If (um And DataSet.UserRights = 0) Then Begin
        fDataBase[i].UserRights := fDataBase[i].UserRights Or um;
        fmodified := true;
      End;
      break;
    End;
  End;
End;

Function TPWM.ChangePassword(Const User: TUser; NewPassword: String): Boolean;
Var
  ct: TUserContent;
  i: Integer;
  NewContent: TMemoryStream;
Begin
  result := false;
  FLastError := R_PasswordChangeUnknownError;
  For i := 0 To high(fUsers) Do Begin
    If fUsers[i].UserName = User.UserName Then Begin
      // Den alten UserContent hohlen
      ct := DecryptContent(fUsers[i].EncryptedContent, User.Password);
      If ct.MasterKey = '' Then Begin // Plausicheck
        FLastError := R_InvalidDatabasePassword;
        exit;
      End;
      // Den neuen Content erstellen
      NewContent := EnCryptContent(NewPassword, ct);
      fUsers[i].EncryptedContent.Free;
      fUsers[i].EncryptedContent := NewContent;
      ClearAndFree(ct.MasterKey);
      // Fertig ;)
      fmodified := true;
      result := true;
      FLastError := '';
      exit;
    End;
  End;
  FLastError := Format(RF_PasswordChangeUserNotFound, [user.UserName]);
End;

Function TPWM.CheckPassword(Const User: TUser): Boolean;
Var
  i: Integer;
Begin
  result := false;
  For i := 0 To high(fUsers) Do Begin
    If fUsers[i].UserName = User.UserName Then Begin
      result := DecryptContent(fUsers[i].EncryptedContent, User.Password).MasterKey <> '';
    End;
  End;
End;

Procedure TPWM.WriteEncryptedDatabase(Const Stream: TStream;
  Const Users: TUserDataArray; Const MasterKey: String);
Var
  Cipher: TDCP_rijndael;
  DataStream: TMemoryStream;
  Salt: UInt32;
  i: Integer;
  UserCount: UInt8;
  PayloadStart: Int64;
Begin
  Salt := 0;
  FillCryptoRandom(Salt, SizeOf(Salt));
  Stream.WriteBuffer(PWM_FileVersion, SizeOf(PWM_FileVersion));
  Stream.WriteBuffer(Salt, SizeOf(Salt));
  UserCount := Length(Users);
  Stream.WriteBuffer(UserCount, SizeOf(UserCount));
  For i := 0 To High(Users) Do
    UserDataToStream(Stream, Users[i]);

  DataStream := TMemoryStream.Create;
  Try
    WriteMagicHeader(DataStream);
    SaveToStream(DataStream);
    DataStream.Position := 0;
    PayloadStart := Stream.Position;
    Cipher := TDCP_rijndael.Create(Nil);
    Try
      Cipher.InitStr(IntToStr(Salt) + MasterKey + IntToStr(Salt), TDCP_sha256);
      Cipher.CipherMode := cmCBC;
      Cipher.EncryptStream(DataStream, Stream, DataStream.Size);
      If Stream.Position - PayloadStart <> DataStream.Size Then
        Raise EWriteError.Create(R_DatabaseWriteIncomplete);
    Finally
      Cipher.Free;
    End;
  Finally
    ClearAndFree(DataStream);
  End;
End;

Procedure SaveNewDatabaseFile(Const Filename: String; Const Data: TStream); forward;

(*
 * Ersetzt den Inhalt von Filename durch Data.
 *
 * Die Daten werden zuerst komplett in eine 2. Datei im selben Verzeichnis geschrieben, erst wenn das
 * geklappt hat ersetzt diese die alte Datei. So bleibt bei voller Platte, Absturz oder Netzwerkausfall
 * immer die alte Datenbank erhalten.
 *)

Procedure SaveDatabaseFile(Filename: String; Const Data: TMemoryStream);
Const
{$IFDEF Windows}
  AccessDenied = ERROR_ACCESS_DENIED;
{$ELSE}
  AccessDenied = ESysEACCES;
{$ENDIF}

  Procedure Flush(Const fs: TFileStream);
  Var
    Error: integer;
  Begin
    If Not FileFlush(fs.Handle) Then Begin
      Error := GetLastOSError;
      // 1 = ERROR_INVALID_FUNCTION, 22 = EINVAL -> Das Dateisystem kennt kein Flush, das ist kein Schreibfehler
      If (Error <> 1) And (Error <> 22) Then RaiseLastOSError(Error);
    End;
  End;

  Procedure WriteDirect(Mode: Word);
  Var
    fs: TFileStream;
    OldSize: Int64;
  Begin
    fs := TFileStream.Create(Filename, Mode);
    Try
      OldSize := fs.Size;
      If Data.Size > OldSize Then Begin
        // Alles was mehr Platz braucht zuerst, ist die Platte voll dann sind die alten Daten noch unverändert
        Try
          fs.Position := OldSize;
          fs.WriteBuffer((Data.Memory + OldSize)^, Data.Size - OldSize);
          Flush(fs);
        Except
          fs.Size := OldSize;
          Raise;
        End;
        fs.Position := 0;
      End;
      fs.WriteBuffer(Data.Memory^, math.min(OldSize, Data.Size));
      fs.Size := Data.Size;
      Flush(fs);
    Finally
      fs.Free;
    End;
  End;

  // Name, Zugriffsrechte .. gehen auf die neue Datei über, False wenn das nicht möglich ist
  Function ReplaceOldFile(Const TmpFilename: String): Boolean;
{$IFDEF Unix}
  Var
    old, new: stat;
{$ENDIF}
  Begin
{$IFDEF Windows}
    result := ReplaceFileW(PWideChar(UTF8Decode(Filename)), PWideChar(UTF8Decode(TmpFilename)), Nil, 0, Nil, Nil);
{$ELSE}
    result := false;
    // Nutzen mehrere Leute die selbe Datenbank, dann dürfen Gruppe und Rechte nicht verloren gehen
    If (fpstat(Filename, old) <> 0) Or (fpstat(TmpFilename, new) <> 0) Then exit;
    If (old.st_uid <> new.st_uid) Then exit;
    If (old.st_gid <> new.st_gid) And (fpchown(TmpFilename, old.st_uid, old.st_gid) <> 0) Then exit;
    If fpchmod(TmpFilename, old.st_mode And &777) <> 0 Then exit;
    result := RenameFileUTF8(TmpFilename, Filename);
{$ENDIF}
  End;

Var
  TmpFilename: String;
Begin
  If FileIsSymlink(Filename) Then Filename := GetPhysicalFilename(Filename, pfeOriginal);
  If Not FileExistsUTF8(Filename) Then Begin
    Try
      WriteDirect(fmCreate);
    Except
      On e: EFCreateError Do Raise;
      Else Begin
        DeleteFileUTF8(Filename);
        Raise;
      End;
    End;
    exit;
  End;
  If Not FileIsWritable(Filename) Then Begin
    Raise EWriteError.Create(R_FileIsReadOnly);
  End;
  TmpFilename := Format('%s.%.8x.tmp', [Filename, CryptoRandomIndex(MaxInt)]);
  Try
    SaveNewDatabaseFile(TmpFilename, Data);
  Except
    On e: EOSError Do Begin
      If e.ErrorCode <> AccessDenied Then Raise;
      // Im Verzeichnis dürfen keine Dateien angelegt werden, die Datenbank selbst ist aber beschreibbar
      WriteDirect(fmOpenReadWrite);
      exit;
    End;
  End;
  If ReplaceOldFile(TmpFilename) Then exit;
  // Scheitert ReplaceFileW, dann ist die alte Datei evtl. trotzdem schon weg (Fehler 1176, 1177) -> neu prüfen, sonst würde die Kopie gelöscht
  If FileExistsUTF8(Filename) Then Begin
    // Die Kopie wird erst gelöscht wenn auch die Datenbank komplett geschrieben ist
    Try
      WriteDirect(fmOpenReadWrite);
    Except
      On e: EFOpenError Do Begin // Die Datenbank ist noch unverändert
        DeleteFileUTF8(TmpFilename);
        Raise;
      End;
      On e: Exception Do Begin
        Raise EWriteError.Create(e.Message + LineEnding + Format(RF_CopyStoredAs, [TmpFilename]));
      End;
    End;
    DeleteFileUTF8(TmpFilename);
  End
  Else Begin
    If Not RenameFileUTF8(TmpFilename, Filename) Then Begin
      Raise EWriteError.Create(SysErrorMessage(GetLastOSError) + LineEnding + Format(RF_CopyStoredAs, [TmpFilename]));
    End;
  End;
End;

// Das Salz aus dem Header einer mit WriteEncryptedDatabase erzeugten Datei

Function SaltOf(Const Data: TMemoryStream): UInt32;
Begin
  result := 0;
  Data.Position := SizeOf(PWM_FileVersion);
  Data.ReadBuffer(result, SizeOf(result));
End;

Function TPWM.SaveToFile(Const Filename: String; Const User: TUser): Boolean;
Var
  fm: TMemoryStream;
  i: Integer;
  Users: TUserDataArray;
  NewWrapper: TMemoryStream;
  ct: TUserContent;
Begin
  FLastError := '';
  fWrongPassword := false;
  If Not fModified Then Exit(True);
  Result := False;
  If (User.UserName = '') Or (fAUser <> User.UserName) Then Begin
    FLastError := R_SaveInvalidUser;
    Exit;
  End;
  For i := 0 To High(fUsers) Do Begin
    If fUsers[i].UserName <> User.UserName Then Continue;
    ct := DecryptContent(fUsers[i].EncryptedContent, User.Password);
    If ct.MasterKey = '' Then Begin
      FLastError := R_InvalidPassword;
      fWrongPassword := true;
      Exit;
    End;
    Users := Copy(fUsers);
    NewWrapper := Nil;
    fm := TMemoryStream.Create;
    Try
      Try
        NewWrapper := EnCryptContent(User.Password, ct);
        Users[i].EncryptedContent := NewWrapper;
        WriteEncryptedDatabase(fm, Users, ct.MasterKey);
        SaveDatabaseFile(Filename, fm);
        fFileSalt := SaltOf(fm);
      Except
        On e: Exception Do Begin
          FLastError := Format(RF_SaveFailed, [Filename, e.Message]);
          Exit;
        End;
      End;
      fUsers[i].EncryptedContent.Free;
      fUsers[i].EncryptedContent := NewWrapper;
      NewWrapper := Nil;
    Finally
      fm.Free;
      NewWrapper.Free;
      ClearAndFree(ct.MasterKey);
    End;
    fModified := False;
    fConnected := True;
    Exit(True);
  End;
  FLastError := R_MasterKeyUnavailable;
End;

Procedure SaveNewDatabaseFile(Const Filename: String; Const Data: TStream);
Var
  Handle: THandle;
  Stream: THandleStream;
  Saved: Boolean;
Begin
{$IFDEF Windows}
  Handle := CreateFileW(PWideChar(UTF8Decode(Filename)), GENERIC_WRITE, 0, Nil,
    CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
{$ELSE}
  Handle := fpOpen(PChar(Filename), O_WRONLY Or O_CREAT Or O_EXCL, &600);
{$ENDIF}
  If Handle = feInvalidHandle Then
    RaiseLastOSError;
  Saved := False;
  Try
    Stream := THandleStream.Create(Handle);
    Try
      Data.Position := 0;
      Stream.CopyFrom(Data, Data.Size);
      If Stream.Position <> Data.Size Then
        Raise EWriteError.Create(R_DatabaseWriteIncomplete);
      If Not FileFlush(Handle) Then RaiseLastOSError;
      Saved := True;
    Finally
      Stream.Free;
    End;
  Finally
    FileClose(Handle);
    If Not Saved And Not DeleteFileUTF8(Filename) Then
      Raise EWriteError.CreateFmt(RF_IncompleteDatabaseNotRemoved, [Filename]);
  End;
End;

Function TPWM.RotateMasterKey(Const Filename: String;
  RequestPassword: TRequestRotationPassword): Boolean;
Var
  Users: TUserDataArray;
  ct: TUserContent;
  OldKey, NewKey, Password: String;
  i: Integer;
  Data: TMemoryStream;
Begin
  FLastError := '';
  Result := False;
  If Not fConnected Or (fAUserRights <> urAdminRights) Then Begin
    FLastError := R_RotationAdminRequired;
    Exit;
  End;
  If Length(fUsers) = 0 Then Begin
    FLastError := R_MasterKeyUnavailable;
    Exit;
  End;
  If FileExistsUTF8(Filename) Or DirectoryExistsUTF8(Filename) Then Begin
    FLastError := R_FileAlreadyExists;
    Exit;
  End;
  Users := Nil;
  SetLength(Users, Length(fUsers));
  Try
    NewKey := GetRandomKey();
    For i := 0 To High(fUsers) Do Begin
      Try
        If Not RequestPassword(fUsers[i].UserName, Password) Then Exit;
        ct := DecryptContent(fUsers[i].EncryptedContent, Password);
        If ct.MasterKey = '' Then Begin
          FLastError := Format(RF_InvalidUserPassword, [fUsers[i].UserName]);
          Exit;
        End;
        If i = 0 Then OldKey := ct.MasterKey;
        If ct.MasterKey <> OldKey Then Begin
          FLastError := R_DatabaseInvalid;
          Exit;
        End;
        Users[i].UserName := fUsers[i].UserName;
        Users[i].Content.Rights := ct.Rights;
        ct.MasterKey := NewKey;
        Users[i].EncryptedContent := EnCryptContent(Password, ct);
      Finally
        ClearAndFree(Password);
        ClearAndFree(ct.MasterKey);
      End;
    End;
    Data := TMemoryStream.Create;
    Try
      WriteEncryptedDatabase(Data, Users, NewKey);
      SaveNewDatabaseFile(Filename, Data);
      fFileSalt := SaltOf(Data);
    Finally
      Data.Free;
    End;
    For i := 0 To High(fUsers) Do
      fUsers[i].EncryptedContent.Free;
    fUsers := Users;
    Users := Nil;
    fFileVersion := PWM_FileVersion;
    fModified := False;
    Result := True;
  Finally
    For i := 0 To High(Users) Do
      Users[i].EncryptedContent.Free;
    ClearAndFree(OldKey);
    ClearAndFree(NewKey);
  End;
End;

Function TPWM.LoadFromFile(Const Filename: String; Const User: TUser): Boolean;
Var
  fs: TFileStream;
Begin
  result := false;
  FLastError := '';
  fWrongPassword := false;
  If Not FileExists(Filename) Then Begin
    FLastError := Format(RF_FileNotFound, [Filename]);
    exit;
  End;
  fs := Nil;
  Try
    Try
      fs := TFileStream.Create(Filename, fmOpenRead Or fmShareDenyNone);
      result := LoadFromFileStream(fs, User);
    Finally
      fs.free;
    End;
  Except
    // Abgeschnittene oder beschädigte Datei
    On e: EFOpenError Do FLastError := e.Message;
    On e: EPWMCryptoError Do FLastError := e.Message;
    On e: Exception Do FLastError := R_DatabaseInvalid;
  End;
  If Not result And Not fConnected Then Begin
    // Keine halb geladene Datenbank zurück lassen
    Inherited Clear();
    ClearUsers();
  End;
End;

Function TPWM.LoadFromFileStream(Const fs: TStream; Const User: TUser): Boolean;
Var
  DecrytpStream: TDCP_blockcipher;
  DataStream: TMemoryStream;
  fSalt: UInt32;
  c: Uint8;
  i: Integer;
  fMasterKey: String;
  ct: TUserContent;
Begin
  result := false;
  fFileVersion := PWM_FileVersion + 1;
  fs.read(fFileVersion, SizeOf(fFileVersion));
  If PWM_FileVersion < fFileVersion Then Begin // Die Geladene Datei ist neuer als die Programmversion => wir können das nicht laden
    FLastError := R_InvalidFileVersion;
    exit;
  End;
  fSalt := 0;
  fs.ReadBuffer(fSalt, SizeOf(fSalt));
  fMasterKey := '';
  fConnected := false; // Scheiter das Laden ab hier ist die Alte Datenbank nicht mehr gültig -> nicht mehr Connected
  ClearUsers();
  If fFileVersion >= 5 Then Begin
    c := 0;
    fs.ReadBuffer(c, sizeof(c));
    setlength(fUsers, c);
    For i := 0 To high(fUsers) Do Begin
      fUsers[i] := UserDataFromStream(fs);
      If (fUsers[i].UserName = User.UserName) Then Begin
        ct := DecryptContent(fUsers[i].EncryptedContent, User.Password);
        fMasterKey := ct.MasterKey;
        If fMasterKey = '' Then Begin // Plausicheck
          FLastError := R_InvalidPassword;
          fWrongPassword := true;
          exit;
        End;
        fUsers[i].Content.Rights := ct.Rights;
        fAUserRights := ct.Rights;
      End;
    End;
  End
  Else Begin
    // Wir Portieren eine Alte Datei hoch auf das neue Userformat
    // Das Alte format hat nur einen User dessen Passwort die Datenbank verschlüsselt hatte
    // das Neue Format ein Masterpasswort das mittels des UserPasswortes Verschlüsselt gespeichert ist
    // Dieser Code steht so auch in "Clear"
    setlength(fUsers, 1);
    fUsers[0].UserName := 'Admin';
    ct.Rights := urAdminRights;
    ct.MasterKey := GetRandomKey();
    fUsers[0].EncryptedContent := EnCryptContent(User.Password, ct);
    fUsers[0].Content.Rights := urAdminRights;
    fMasterKey := User.Password;
    fAUserRights := urAdminRights;
  End;
  If fMasterKey = '' Then Begin
    FLastError := Format(RF_UserNotFound, [User.UserName]);
    exit;
  End;

  If fFileVersion >= 4 Then Begin
    DecrytpStream := TDCP_rijndael.Create(Nil);
  End
  Else Begin
    DecrytpStream := TDCP_blowfish.Create(Nil);
  End;
  DataStream := TMemoryStream.Create;
  DecrytpStream.InitStr(inttostr(fSalt) + fMasterKey + inttostr(fSalt), TDCP_sha256);
  DecrytpStream.CipherMode := cmCBC; // Cipher-Block Chaining (CBC)
  DecrytpStream.DecryptStream(fs, DataStream, fs.Size - fs.Position);
  DecrytpStream.Burn;
  ClearAndFree(ct.MasterKey);
  ClearAndFree(fMasterKey);
  // Auslesen der Dateiversion der Datenbank
  DataStream.Seek(0, soBeginning);
  DecrytpStream.Free;
  If Not ReadAndValidateMagicHeader(DataStream) Then Begin
    FLastError := R_DecryptionFailed;
    fWrongPassword := fFileVersion < 5; // Hier wurde direkt mit dem Benutzerpasswort verschlüsselt
    ClearAndFree(DataStream);
    exit;
  End;
  Try
    result := LoadFromStream(DataStream);
  Finally
    ClearAndFree(DataStream);
  End;
  If Not result Then Begin
    FLastError := R_DatabaseInvalid;
    exit;
  End;
  fauser := User.UserName;
  fFileSalt := fSalt;
  fmodified := false;
  fConnected := true;
End;

Function TPWM.FileChanged(Const Filename: String): Boolean;
Var
  fs: TFileStream;
  Header: Array[0..1] Of UInt32; // Dateiversion, Salz
Begin
  result := false;
  Try
    fs := TFileStream.Create(Filename, fmOpenRead Or fmShareDenyNone);
  Except
    exit; // Es gibt nichts das überschrieben werden könnte, alles andere meldet das Speichern
  End;
  Header[1] := 0;
  result := (fs.Read(Header, SizeOf(Header)) <> SizeOf(Header)) Or (Header[1] <> fFileSalt);
  fs.free;
End;

Class Function TPWM.GetUsersFromDatabase(Const Filename: String): TStringList;
Var
  fs: TFileStream;
  c: uint8;
  FileVersion_: UInt32; // Die File Version der Gerade geladnenen Datei, für die Callbacks rausgeführt
  fSalt: UInt32;
  i: Integer;
  ud: TUserData;
Begin
  result := TStringList.Create;
  If Not FileExists(Filename) Then Begin
    result.add('Admin');
    exit;
  End;
  fs := Nil;
  Try
    fs := TFileStream.Create(Filename, fmOpenRead Or fmShareDenyNone);
    FileVersion_ := 0;
    fs.ReadBuffer(FileVersion_, SizeOf(FileVersion_));
    fSalt := 0;
    fs.ReadBuffer(fSalt, sizeof(fSalt)); // Überlesen des Salzes
    If FileVersion_ >= 5 Then Begin
      (*
       * Ab Dateiversion 5 gibt es Multiuser
       *)
      // Auslesen der "Userliste"
      c := 0;
      fs.ReadBuffer(c, sizeof(c));
      For i := 0 To c - 1 Do Begin
        ud := UserDataFromStream(fs);
        ud.EncryptedContent.free;
        result.Add(ud.UserName);
      End;
    End
    Else Begin
      result.add('Admin');
    End;
  Except
    result.Clear; // Das ist keine (vollständige) Datenbank, oder die Datei ist gerade nicht lesbar
  End;
  fs.free;
End;

Procedure TPWM.WriteMagicHeader(Const Stream: TStream);
Begin
  Stream.WriteAnsiString(MagicHeader);
End;

Function TPWM.ReadAndValidateMagicHeader(Const Stream: TStream): Boolean;
Var
  s: String;
Begin
  result := false;
  Try
    s := Stream.ReadAnsiString;
    If s <> MagicHeader Then Begin
      exit;
    End;
  Except
    exit;
  End;
  result := true;
End;

Procedure TPWM.SaveDataSetToStream(Const Data: TDataSet; Const Stream: TStream);
Begin
  stream.WriteAnsiString(data.UserName);
  stream.WriteAnsiString(data.Password);
  stream.WriteAnsiString(data.PlattformURL);
  stream.WriteAnsiString(data.Email);
  stream.WriteAnsiString(data.Comment);
  stream.WriteAnsiString(data.Description);
  stream.Write(data.UserRights, sizeof(data.UserRights));
End;

Function TPWM.LoadDataSetFromStream(Const Stream: TStream): TDataSet;
Begin
  result.UserName := stream.ReadAnsiString();
  result.Password := stream.ReadAnsiString();
  result.PlattformURL := stream.ReadAnsiString();
  If fFileVersion >= 2 Then Begin
    result.Email := stream.ReadAnsiString();
  End
  Else Begin
    result.Email := '';
  End;
  If fFileVersion >= 3 Then Begin
    result.Comment := stream.ReadAnsiString();
  End
  Else Begin
    result.Comment := '';
  End;
  result.Description := stream.ReadAnsiString();
  If fFileVersion >= 5 Then Begin
    result.UserRights := 0;
    stream.ReadBuffer(result.UserRights, sizeof(result.UserRights));
  End
  Else Begin
    // Initialisieren einer Datenbank die noch kein Multiuser hatte, es gibt nur
    // Admin und den Berechtigen wir hiermit
    result.UserRights := 1;
  End;
  result.PrimaryKey := fPrimaryKeyCount;
  fPrimaryKeyCount := fPrimaryKeyCount + 1;
End;

Function TPWM.OnDataEqual(Const A, B: TDataSet): Boolean;
Begin
  result := (a.PrimaryKey = b.PrimaryKey);
End;

Function TPWM.OnElementIsIn(Element: String; Const Data: TDataSet): Boolean;
Begin
  element := UTF8LowerCase(Element); // LowerCase kennt keine Umlaute
  result :=
    (pos(Element, UTF8LowerCase(Data.Description)) <> 0) Or
    (pos(Element, UTF8LowerCase(Data.Password)) <> 0) Or
    (pos(Element, UTF8LowerCase(Data.PlattformURL)) <> 0) Or
    (pos(Element, UTF8LowerCase(Data.UserName)) <> 0) Or
    (pos(Element, UTF8LowerCase(Data.Comment)) <> 0) Or
    (pos(Element, UTF8LowerCase(Data.Email)) <> 0)
    ;
End;

Procedure TPWM.OnDataDeleteSet(Sender: TObject; Var Data: TDataSet);
Begin
  // Den Speicherbereich des Passwortes expliziet überschreiben
  ClearAndFree(Data.Password);
End;

Procedure TPWM.SaveToStream(Const Stream: TStream);
Begin
  Inherited SaveToStream(Stream);
End;

Function TPWM.LoadFromStream(Const Stream: TStream): Boolean;
Begin
  result := Inherited LoadFromStream(Stream);
End;

Class Function TPWM.UserDataFromStream(Const Stream: TStream): TUserData;
Var
  len: uint32;
Begin
  result.UserName := Stream.ReadAnsiString;
  len := 0;
  stream.ReadBuffer(len, sizeof(len));
  If len > Stream.Size - Stream.Position Then Raise EReadError.Create(R_DatabaseInvalid);
  result.EncryptedContent := TMemoryStream.Create;
  If len > 0 Then result.EncryptedContent.CopyFrom(Stream, len); // CopyFrom(, 0) würde den ganzen Stream kopieren
End;

Procedure TPWM.UserDataToStream(Const Stream: TStream; Data: TUserData);
Var
  len: uint32;
Begin
  stream.WriteAnsiString(data.UserName);
  len := data.EncryptedContent.Size;
  stream.Write(len, sizeof(len));
  data.EncryptedContent.Seek(0, soBeginning);
  stream.CopyFrom(data.EncryptedContent, len);
End;

Function TPWM.GetRandomKey(): String;
Var
  Bytes: Array[0..511] Of Byte;
Begin
  FillCryptoRandom(Bytes, SizeOf(Bytes));
  SetLength(Result, SizeOf(Bytes) * 2);
  BinToHex(PChar(@Bytes[0]), PChar(Result), SizeOf(Bytes));
  FillChar(Bytes, SizeOf(Bytes), 0);
End;

Function TPWM.EnCryptContent(PassPhrase: String; Const Content: TUserContent
  ): TMemoryStream;
Var
  fSalt: UInt32;
  EncrytpStream: TDCP_rijndael;
  DataStream, Wrapper: TMemoryStream;
Begin
  fSalt := 0;
  FillCryptoRandom(fSalt, SizeOf(fSalt));
  DataStream := TMemoryStream.Create;
  Try
    WriteMagicHeader(DataStream);
    DataStream.WriteBuffer(Content.Rights, SizeOf(Content.Rights));
    DataStream.WriteAnsiString(Content.MasterKey);
    DataStream.Position := 0;
    Wrapper := TMemoryStream.Create;
    Try
      Wrapper.WriteBuffer(fSalt, SizeOf(fSalt));
      EncrytpStream := TDCP_rijndael.Create(Nil);
      Try
        EncrytpStream.InitStr(IntToStr(fSalt) + PassPhrase + IntToStr(fSalt), TDCP_sha256);
        EncrytpStream.CipherMode := cmCBC;
        EncrytpStream.EncryptStream(DataStream, Wrapper, DataStream.Size);
        If Wrapper.Size - SizeOf(fSalt) <> DataStream.Size Then
          Raise EWriteError.Create(R_DatabaseWriteIncomplete);
      Finally
        EncrytpStream.Free;
      End;
      Result := Wrapper;
      Wrapper := Nil;
    Finally
      Wrapper.Free;
    End;
  Finally
    ClearAndFree(DataStream);
  End;
End;

Function TPWM.DecryptContent(Const Stream: Tstream; PassPhrase: String
  ): TUserContent;
Var
  fSalt: UInt32;
  DecrytpStream: TDCP_blockcipher;
  m: TMemoryStream;
Begin
  Result.MasterKey := '';
  Result.Rights := urNoRights;
  Stream.Position := 0;
  If Stream.Read(fSalt, SizeOf(fSalt)) <> SizeOf(fSalt) Then Exit;
  m := TMemoryStream.Create;
  Try
    DecrytpStream := TDCP_rijndael.Create(Nil);
    Try
      DecrytpStream.InitStr(IntToStr(fSalt) + PassPhrase + IntToStr(fSalt), TDCP_sha256);
      DecrytpStream.CipherMode := cmCBC;
      DecrytpStream.DecryptStream(Stream, m, Stream.Size - Stream.Position);
      DecrytpStream.Burn;
    Finally
      DecrytpStream.Free;
    End;
    m.Position := 0;
    If Not ReadAndValidateMagicHeader(m) Then Exit;
    m.ReadBuffer(Result.Rights, SizeOf(Result.Rights));
    Result.MasterKey := m.ReadAnsiString;
  Finally
    ClearAndFree(m);
  End;
End;

Function TPWM.GetUserMask(): uint32;
Var
  i: Integer;
Begin
  result := 0;
  For i := 0 To high(fUsers) Do Begin
    If fAuser = fUsers[i].UserName Then Begin
      result := 1 Shl i;
    End;
  End;
End;

End.

