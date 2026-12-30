Unit upwmcrypto;

{$mode objfpc}{$H+}

Interface

Uses SysUtils;

Type
  EPWMCryptoError = Class(Exception);

Procedure FillCryptoRandom(Var Buffer; Count: SizeUInt);
Function CryptoRandomIndex(Count: UInt32): UInt32;

Implementation

Uses ulanguage
{$IFDEF Linux}
  , BaseUnix
{$ENDIF}
  ;

{$IF Defined(Windows)}
Const
  BCRYPT_USE_SYSTEM_PREFERRED_RNG = $00000002;

Function BCryptGenRandom(Algorithm, Buffer: Pointer; Count, Flags: UInt32): Int32;
  stdcall; external 'bcrypt.dll' name 'BCryptGenRandom';
{$ELSEIF Defined(Linux)}
Function GetRandom(Buffer: Pointer; Count: SizeUInt; Flags: UInt32): SizeInt;
  cdecl; external 'c' name 'getrandom';
Function LibcErrno: PLongInt;
  cdecl; external 'c' name '__errno_location';
{$ELSE}
  {$ERROR No OS cryptographic random source configured for this platform}
{$ENDIF}

Procedure FillCryptoRandom(Var Buffer; Count: SizeUInt);
Var
  Dest: PByte;
  Chunk: UInt32;
{$IFDEF Windows}
  Status: Int32;
{$ELSE}
  ReadCount: SizeInt;
  ErrorCode: LongInt;
{$ENDIF}
Begin
  Dest := @Buffer;
  While Count > 0 Do Begin
    // Linux guarantees complete reads of up to 256 bytes once the RNG is initialized.
    If Count > 256 Then Chunk := 256
    Else Chunk := Count;
{$IFDEF Windows}
    Status := BCryptGenRandom(Nil, Dest, Chunk, BCRYPT_USE_SYSTEM_PREFERRED_RNG);
    If Status < 0 Then
      Raise EPWMCryptoError.CreateFmt(RF_CryptoRandomFailed, ['0x' + IntToHex(UInt32(Status), 8)]);
{$ELSE}
    ReadCount := GetRandom(Dest, Chunk, 0);
    If ReadCount < 0 Then Begin
      ErrorCode := LibcErrno^;
      If ErrorCode = ESysEINTR Then Continue;
      Raise EPWMCryptoError.CreateFmt(RF_CryptoRandomFailed,
        [IntToStr(ErrorCode) + ': ' + SysErrorMessage(ErrorCode)]);
    End;
    If ReadCount = 0 Then
      Raise EPWMCryptoError.Create(R_CryptoRandomEmpty);
    Chunk := ReadCount;
{$ENDIF}
    Inc(Dest, Chunk);
    Dec(Count, Chunk);
  End;
End;

Function CryptoRandomIndex(Count: UInt32): UInt32;
Var
  Sample, RejectBelow: UInt32;
Begin
  If Count = 0 Then
    Raise EPWMCryptoError.Create(R_NoPasswordCharacters);
  // Discard the incomplete group so each remainder is equally likely.
  RejectBelow := (QWord(1) Shl 32) Mod Count;
  Sample := 0;
  Repeat
    FillCryptoRandom(Sample, SizeOf(Sample));
  Until Sample >= RejectBelow;
  Result := Sample Mod Count;
End;

End.
