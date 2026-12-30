{ Pascal binding for include/esdk.h, the SDK C ABI v1.
  Free Pascal 3.2+ and Delphi (64-bit). Records follow the C layout of esdk.h;
  C enums are 32-bit integers. Every function is cdecl. }
unit esdk;

{$IFDEF FPC}{$MODE DELPHI}{$PACKRECORDS C}{$ELSE}{$ALIGN 8}{$ENDIF}
{$IF Defined(FPC) and not Defined(MSWINDOWS)}{$LINKLIB esdk_native}{$ENDIF}

interface

const
{$IF Defined(MSWINDOWS)}
  ESDK_LIB = 'esdk_native.dll';
{$ELSEIF Defined(FPC)}
  ESDK_LIB = 'esdk_native';   { Free Pascal links -lesdk_native (.dylib or .so) }
{$ELSEIF Defined(MACOS)}
  ESDK_LIB = 'libesdk_native.dylib';
{$ELSE}
  ESDK_LIB = 'libesdk_native.so';
{$ENDIF}

  { esdk_result }
  ESDK_OK = 0;
  ESDK_INVALID_INPUT = 1;
  ESDK_SDK_ERROR = 2;
  ESDK_BUFFER_TOO_SMALL = 3;
  ESDK_NO_EVENT = 4;
  ESDK_UNAVAILABLE = 5;

  { esdk_security }
  ESDK_SOFTWARE = 0;
  ESDK_OS_PROTECTED = 1;
  ESDK_HARDWARE_BACKED = 2;

  ESDK_JSON_MAX = 65536; { JSON outputs, NUL included }

type
  esdk_result = Int32;
  esdk_security = Int32;
  csize_t = NativeUInt;
  Pcsize_t = ^csize_t;
  Pesdk_sdk = type Pointer; { opaque handle }

  { Installation key callbacks: may run on SDK worker threads; must not raise. }
  esdk_public_key_spki_fn = function(ctx: Pointer; output: PByte; capacity: csize_t;
    actual: Pcsize_t): esdk_result; cdecl;
  esdk_sign_message_fn = function(ctx: Pointer; msg: PByte; len: csize_t; output: PByte;
    capacity: csize_t; actual: Pcsize_t): esdk_result; cdecl;
  esdk_security_level_fn = function(ctx: Pointer): esdk_security; cdecl;
  esdk_release_fn = procedure(ctx: Pointer); cdecl;

  esdk_key_v1 = record
    abi_version: UInt32; { 1 }
    ctx: Pointer;
    public_key_spki: esdk_public_key_spki_fn;
    sign_message: esdk_sign_message_fn;
    security_level: esdk_security_level_fn;
    release: esdk_release_fn;
  end;
  Pesdk_key_v1 = ^esdk_key_v1;

  esdk_dns_v1 = record
    address: array[0..15] of Byte; { network byte order; IPv4 uses the first 4 }
    scope_id: UInt32;              { IPv6 interface scope, 0 for IPv4 }
    port: UInt16;                  { must be 53 }
    family: Byte;                  { 4 or 6 }
  end;

  esdk_network_v1 = record
    available: Byte;
    has_identity: Byte;
    identity: array[0..31] of Byte;
    dns_count: csize_t;
    dns: array[0..15] of esdk_dns_v1;
  end;
  Pesdk_network_v1 = ^esdk_network_v1;

  esdk_host_v1 = record
    foreground: Byte;
    host_background: Byte;
    os_background: Byte;
    runtime_background: Byte;
  end;
  Pesdk_host_v1 = ^esdk_host_v1;

TFuncEsdkInitialize = function {esdk_initialize}(key: Pesdk_key_v1; state_dir: PByte; state_dir_len: csize_t;
  partner_token: PByte; partner_token_len: csize_t; out sdk: Pesdk_sdk): esdk_result;
  cdecl; {external ESDK_LIB;}
TFuncEsdkStart = function {esdk_start}(sdk: Pesdk_sdk): esdk_result; cdecl; {external ESDK_LIB;}
TFuncEsdkStop = function {esdk_stop}(sdk: Pesdk_sdk): esdk_result; cdecl; {external ESDK_LIB;}
TFuncEsdkHostUpdate = function {esdk_host_update}(sdk: Pesdk_sdk; host: Pesdk_host_v1): esdk_result;
  cdecl; {external ESDK_LIB;}
TFuncEsdkNetworkUpdate = function {esdk_network_update}(sdk: Pesdk_sdk; network: Pesdk_network_v1): esdk_result;
  cdecl; {external ESDK_LIB;}
TFuncEsdkStatusJson = function {esdk_status_json}(sdk: Pesdk_sdk; output: PByte; capacity: csize_t;
  required: Pcsize_t): esdk_result; cdecl; {external ESDK_LIB;}
TFuncEsdkStatsJson = function {esdk_stats_json}(sdk: Pesdk_sdk; output: PByte; capacity: csize_t;
  required: Pcsize_t): esdk_result; cdecl; {external ESDK_LIB;}
TFuncEsdkEventsNext = function {esdk_events_next}(sdk: Pesdk_sdk; output: PByte; capacity: csize_t;
  required: Pcsize_t): esdk_result; cdecl; {external ESDK_LIB;}
TFuncEsdkDestroy = function {esdk_destroy}(sdk: Pesdk_sdk): esdk_result; cdecl; {external ESDK_LIB;}

{ Name of a result code, e.g. 'ESDK_INVALID_INPUT'. }
function esdk_result_name(r: esdk_result): string;

implementation

function esdk_result_name(r: esdk_result): string;
const
  Names: array[ESDK_OK..ESDK_UNAVAILABLE] of string = ('ESDK_OK', 'ESDK_INVALID_INPUT',
    'ESDK_SDK_ERROR', 'ESDK_BUFFER_TOO_SMALL', 'ESDK_NO_EVENT', 'ESDK_UNAVAILABLE');
begin
  if (r >= ESDK_OK) and (r <= ESDK_UNAVAILABLE) then Result := Names[r] else Result := '?';
end;

{var
  dll: TLibHandle = nil;

initialization;
  dll = LoadLibrary(ESDK_LIB);

finalization;
  FreeLibrary(ESDK_LIB);}

end.
