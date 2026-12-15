{ Software P-256 installation key for the Pascal sample (Windows CNG/BCrypt), the same
  as sample/sample_key.c in the Windows archive. Created once and saved as
  <state>\key.blob; a shipping app keeps its key in a CNG key storage provider or TPM. }
unit sample_key;

{$IFDEF FPC}{$MODE DELPHI}{$PACKRECORDS C}{$ENDIF}

interface

uses esdk;

{ Opens <state>\key.blob, or creates it on the first run, and fills key. The SDK owns
  key.ctx after a successful esdk_initialize; otherwise call key.release(key.ctx). }
function SampleKeyOpen(const StateDir: UnicodeString; out key: esdk_key_v1): Boolean;

implementation

uses
  {$IFDEF FPC}Windows{$ELSE}Winapi.Windows{$ENDIF};

type
  NTSTATUS = Int32;
  BCRYPT_HANDLE = Pointer;
  TSampleKey = record
    sha, ec, key: BCRYPT_HANDLE;
    lock: TRTLCriticalSection;
  end;
  PSampleKey = ^TSampleKey;

const
  BCRYPT_DLL = 'bcrypt.dll';
  ECC_HEADER = 8;   { BCRYPT_ECCKEY_BLOB: dwMagic, cbKey }
  SPKI_PREFIX: array[0..26] of Byte = ($30, $59, $30, $13, $06, $07, $2A, $86, $48, $CE,
    $3D, $02, $01, $06, $08, $2A, $86, $48, $CE, $3D, $03, $01, $07, $03, $42, $00, $04);

function BCryptOpenAlgorithmProvider(out alg: BCRYPT_HANDLE; id, impl: PWideChar;
  flags: ULONG): NTSTATUS; stdcall; external BCRYPT_DLL;
function BCryptCloseAlgorithmProvider(alg: BCRYPT_HANDLE; flags: ULONG): NTSTATUS;
  stdcall; external BCRYPT_DLL;
function BCryptGenerateKeyPair(alg: BCRYPT_HANDLE; out key: BCRYPT_HANDLE; bits,
  flags: ULONG): NTSTATUS; stdcall; external BCRYPT_DLL;
function BCryptFinalizeKeyPair(key: BCRYPT_HANDLE; flags: ULONG): NTSTATUS; stdcall;
  external BCRYPT_DLL;
function BCryptExportKey(key, exportKey: BCRYPT_HANDLE; blobType: PWideChar; output: PByte;
  capacity: ULONG; out written: ULONG; flags: ULONG): NTSTATUS; stdcall; external BCRYPT_DLL;
function BCryptImportKeyPair(alg, importKey: BCRYPT_HANDLE; blobType: PWideChar;
  out key: BCRYPT_HANDLE; input: PByte; len: ULONG; flags: ULONG): NTSTATUS; stdcall;
  external BCRYPT_DLL;
function BCryptHash(alg: BCRYPT_HANDLE; secret: PByte; secretLen: ULONG; input: PByte;
  inputLen: ULONG; output: PByte; outputLen: ULONG): NTSTATUS; stdcall; external BCRYPT_DLL;
function BCryptSignHash(key: BCRYPT_HANDLE; padding: Pointer; hash: PByte; hashLen: ULONG;
  output: PByte; capacity: ULONG; out written: ULONG; flags: ULONG): NTSTATUS; stdcall;
  external BCRYPT_DLL;
function BCryptDestroyKey(key: BCRYPT_HANDLE): NTSTATUS; stdcall; external BCRYPT_DLL;

{ DER SPKI: fixed P-256 prefix, then X and Y. }
function Spki(ctx: Pointer; output: PByte; capacity: csize_t; actual: Pcsize_t): esdk_result; cdecl;
var blob: array[0..ECC_HEADER + 63] of Byte; n: ULONG;
begin
  if (BCryptExportKey(PSampleKey(ctx)^.key, nil, 'ECCPUBLICBLOB', @blob[0], SizeOf(blob), n, 0) <> 0)
    or (n <> SizeOf(blob)) then Exit(ESDK_UNAVAILABLE);
  if capacity < 91 then Exit(ESDK_SDK_ERROR);
  Move(SPKI_PREFIX[0], output^, 27);
  Move(blob[ECC_HEADER], (output + 27)^, 64);
  actual^ := 91;
  Result := ESDK_OK;
end;

{ 32-byte big-endian integer to DER INTEGER; a leading 0x00 keeps it positive. }
function DerInt(output: PByte; v: PByte): Integer;
var i, pad, n: Integer;
begin
  i := 0;
  while (i < 31) and (v[i] = 0) do Inc(i);
  pad := v[i] shr 7;
  n := 32 - i;
  output[0] := $02; output[1] := pad + n; output[2] := 0;
  Move(v[i], output[2 + pad], n);
  Result := 2 + pad + n;
end;

{ ECDSA/SHA-256 over the original bytes, returned as DER SEQUENCE (r, s). }
function Sign(ctx: Pointer; msg: PByte; len: csize_t; output: PByte; capacity: csize_t;
  actual: Pcsize_t): esdk_result; cdecl;
var k: PSampleKey; digest: array[0..31] of Byte; rs: array[0..63] of Byte;
  der: array[0..71] of Byte; n: ULONG; st: NTSTATUS; body: Integer;
begin
  k := ctx; n := 0;
  if len > High(ULONG) then Exit(ESDK_INVALID_INPUT);
  EnterCriticalSection(k^.lock);   { the SDK may call from worker threads }
  try
    st := BCryptHash(k^.sha, nil, 0, msg, ULONG(len), @digest[0], SizeOf(digest));
    if st = 0 then st := BCryptSignHash(k^.key, nil, @digest[0], SizeOf(digest), @rs[0], SizeOf(rs), n, 0);
  finally
    LeaveCriticalSection(k^.lock);
  end;
  if (st <> 0) or (n <> SizeOf(rs)) then Exit(ESDK_UNAVAILABLE);
  body := DerInt(@der[2], @rs[0]);
  body := body + DerInt(@der[2 + body], @rs[32]);
  der[0] := $30; der[1] := body;
  if csize_t(body + 2) > capacity then Exit(ESDK_SDK_ERROR);
  Move(der[0], output^, body + 2);
  actual^ := body + 2;
  Result := ESDK_OK;
end;

function Level(ctx: Pointer): esdk_security; cdecl;
begin
  Result := ESDK_SOFTWARE;
end;

procedure Release(ctx: Pointer); cdecl;
var k: PSampleKey;
begin
  k := ctx;
  if k^.key <> nil then BCryptDestroyKey(k^.key);
  if k^.ec <> nil then BCryptCloseAlgorithmProvider(k^.ec, 0);
  if k^.sha <> nil then BCryptCloseAlgorithmProvider(k^.sha, 0);
  DeleteCriticalSection(k^.lock);
  Dispose(k);
end;

{ First run only: generate the key pair and save its private blob. }
function CreateKey(k: PSampleKey; const Path: UnicodeString): Boolean;
var blob: array[0..ECC_HEADER + 95] of Byte; n, written: DWORD; f: THandle;
begin
  Result := (BCryptGenerateKeyPair(k^.ec, k^.key, 256, 0) = 0)
    and (BCryptFinalizeKeyPair(k^.key, 0) = 0)
    and (BCryptExportKey(k^.key, nil, 'ECCPRIVATEBLOB', @blob[0], SizeOf(blob), n, 0) = 0);
  if Result then
  begin
    f := CreateFileW(PWideChar(Path), GENERIC_WRITE, 0, nil, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
    Result := (f <> INVALID_HANDLE_VALUE) and WriteFile(f, blob[0], n, written, nil) and (written = n);
    if f <> INVALID_HANDLE_VALUE then
    begin
      Result := CloseHandle(f) and Result;
      if not Result then DeleteFileW(PWideChar(Path));   { never leave a partial key }
    end;
  end;
  FillChar(blob, SizeOf(blob), 0);
end;

function SampleKeyOpen(const StateDir: UnicodeString; out key: esdk_key_v1): Boolean;
var k: PSampleKey; path: UnicodeString; blob: array[0..ECC_HEADER + 95] of Byte;
  n: DWORD; f: THandle; error: DWORD;
begin
  New(k);
  FillChar(k^, SizeOf(k^), 0);
  InitializeCriticalSection(k^.lock);
  path := StateDir + '\key.blob';
  Result := (BCryptOpenAlgorithmProvider(k^.sha, 'SHA256', nil, 0) = 0)
    and (BCryptOpenAlgorithmProvider(k^.ec, 'ECDSA_P256', nil, 0) = 0);
  if Result then
  begin
    f := CreateFileW(PWideChar(path), GENERIC_READ, FILE_SHARE_READ, nil, OPEN_EXISTING,
      FILE_ATTRIBUTE_NORMAL, 0);
    error := GetLastError;
    if f <> INVALID_HANDLE_VALUE then
    begin
      { The installation identity is the key: load it, never recreate it. }
      n := 0;
      Result := ReadFile(f, blob[0], SizeOf(blob), n, nil)
        and (BCryptImportKeyPair(k^.ec, nil, 'ECCPRIVATEBLOB', k^.key, @blob[0], n, 0) = 0);
      CloseHandle(f);
      FillChar(blob, SizeOf(blob), 0);
    end
    else
      Result := (error = ERROR_FILE_NOT_FOUND) and CreateKey(k, path);   { first run only }
  end;
  if not Result then
  begin
    Release(k);
    Exit;
  end;
  key.abi_version := 1;
  key.ctx := k;
  key.public_key_spki := Spki;
  key.sign_message := Sign;
  key.security_level := Level;
  key.release := Release;
end;

end.
