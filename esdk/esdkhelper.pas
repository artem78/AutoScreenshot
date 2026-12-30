unit EsdkHelper;

{ SDK reference integration in Pascal for Windows (Free Pascal 3.2+ or Delphi, 64-bit).
  Every call your app makes, in order: key -> esdk_initialize -> esdk_network_update ->
  esdk_start -> poll status and events -> Ctrl-C -> esdk_stop -> esdk_destroy.
  Usage: esdk_sample.exe <PARTNER_APP_ID> [seconds]   (without seconds: until Ctrl-C)
  State dir: %LOCALAPPDATA%\SdkSamplePascal (default per-user permissions). }
//program esdk_sample;

{$IFDEF FPC}{$MODE DELPHI}{$PACKRECORDS C}{$ENDIF}
//{$APPTYPE CONSOLE}


interface

uses esdk;

function Network(sdk: Pesdk_sdk): Boolean;
function IsPlatformSupportedByEsdk: boolean;
function IsEsdkDllLoaded: boolean;

// functions from esdk
var
  esdk_initialize:  TFuncEsdkInitialize = nil;
  esdk_start:       TFuncEsdkStart      = nil;
  esdk_stop:        TFuncEsdkStop       = nil;
  esdk_host_update: TFuncEsdkHostUpdate = nil;
  esdk_network_update: TFuncEsdkNetworkUpdate = nil;
  esdk_status_json: TFuncEsdkStatusJson = nil;
  esdk_stats_json:  TFuncEsdkStatsJson  = nil;
  esdk_events_next: TFuncEsdkEventsNext = nil;
  esdk_destroy:     TFuncEsdkDestroy    = nil;


implementation

uses
  {$IFDEF FPC}Windows, SysUtils{$ELSE}Winapi.Windows, System.SysUtils{$ENDIF},
  {esdk,} sample_key, LazLoggerBase

    {$IfDef Windows}
  ,Win32Proc
  {$endif}
  ,dynlibs
  ;

var
  EsdkLibHandle: TLibHandle = dynlibs.NilHandle;

type
  PIP_ADDR_STRING = ^IP_ADDR_STRING;
  IP_ADDR_STRING = record
    Next: PIP_ADDR_STRING;
    IpAddress, IpMask: array[0..15] of AnsiChar;
    Context: DWORD;
  end;
  FIXED_INFO = record
    HostName, DomainName: array[0..131] of AnsiChar;
    CurrentDnsServer: PIP_ADDR_STRING;
    DnsServerList: IP_ADDR_STRING;
    NodeType: UINT;
    ScopeId: array[0..259] of AnsiChar;
    EnableRouting, EnableProxy, EnableDns: UINT;
  end;
  PFIXED_INFO = ^FIXED_INFO;

function GetNetworkParams(info: PFIXED_INFO; var size: ULONG): DWORD; stdcall;
  external 'iphlpapi.dll';

var
  Stopping: LongInt = 0;
  Buf: array[0..ESDK_JSON_MAX - 1] of Byte;

function OnCtrl(ctrlType: DWORD): BOOL; stdcall;
begin
  InterlockedExchange(Stopping, 1);
  Result := True;
end;

{ Prints the call's result; True when it failed. }
function Check(const call: string; r: esdk_result): Boolean;
begin
  Result := r <> ESDK_OK;
  if Result then DebugLn({ErrOutput,} call, ' failed: ', esdk_result_name(r), ' (', inttostr(r), ')')
  else DebugLn(call, ': OK');
end;

{ Dotted IPv4 text into 4 bytes in network order. }
function ParseIPv4(const s: AnsiString; output: PByte): Boolean;
var part, count, i, value: Integer;
begin
  part := 0; count := 0; value := 0;
  for i := 1 to Length(s) + 1 do
    if (i <= Length(s)) and (s[i] in ['0'..'9']) then
    begin
      value := value * 10 + Ord(s[i]) - Ord('0');
      Inc(count);
      if (count > 3) or (value > 255) then Exit(False);
    end
    else if (count > 0) and (part < 4) and ((i > Length(s)) or (s[i] = '.')) then
    begin
      output[part] := value;
      Inc(part); count := 0; value := 0;
    end
    else Exit(False);
  Result := part = 4;
end;

{ Reports the OS DNS servers; the SDK uses no other DNS. GetNetworkParams lists IPv4
  servers; an app with IPv6 DNS uses GetAdaptersAddresses as in sample/esdk_sample.c,
  and calls this again whenever the network changes (NotifyIpInterfaceChange). }
function Network(sdk: Pesdk_sdk): Boolean;
var net: esdk_network_v1; size: ULONG; info: PFIXED_INFO; server: PIP_ADDR_STRING;
begin
  FillChar(net, SizeOf(net), 0);
  size := 0;
  if GetNetworkParams(nil, size) = ERROR_BUFFER_OVERFLOW then
  begin
    GetMem(info, size);
    try
      if GetNetworkParams(info, size) = NO_ERROR then
      begin
        server := @info^.DnsServerList;
        while (server <> nil) and (net.dns_count < 16) do
        begin
          if ParseIPv4(PAnsiChar(@server^.IpAddress[0]), @net.dns[net.dns_count].address[0]) then
          begin
            net.dns[net.dns_count].family := 4;
            net.dns[net.dns_count].port := 53;
            Inc(net.dns_count);
          end;
          server := server^.Next;
        end;
      end;
    finally
      FreeMem(info);
    end;
  end;
  net.available := Ord(net.dns_count > 0);   { no resolver = no usable network }
  DebugLn('network: ', inttostr(net.dns_count), ' DNS server(s)');
  Result := Check('esdk_network_update', esdk_network_update(sdk, @net));
end;

function IsPlatformSupportedByEsdk: boolean;
begin
  // пока только windows10 64bit и выше
  {$If defined(Windows) and defined(CPU64)}
  exit(WindowsVersion >= wv10);
  {$else}
  exit(false);
  {$endif};
end;

function IsEsdkDllLoaded: boolean;
begin
  result := EsdkLibHandle <> dynlibs.NilHandle;
end;

procedure Report(sdk: Pesdk_sdk);
var need: csize_t;
begin
  if esdk_status_json(sdk, @Buf[0], SizeOf(Buf), @need) = ESDK_OK then
    DebugLn('status: ', PAnsiChar(@Buf[0]));
  while esdk_events_next(sdk, @Buf[0], SizeOf(Buf), @need) = ESDK_OK do
    DebugLn('event: ', PAnsiChar(@Buf[0]));
  Flush(Output);
end;

{ %LOCALAPPDATA%\SdkSamplePascal, created with the default per-user permissions. }
function StateDir: UnicodeString;
var n: DWORD;
begin
  SetLength(Result, MAX_PATH);
  n := GetEnvironmentVariableW('LOCALAPPDATA', PWideChar(Result), MAX_PATH);
  if (n = 0) or (n >= MAX_PATH) then Exit('');
  SetLength(Result, n);
  Result := Result + '\SdkSamplePascal';
  if not CreateDirectoryW(PWideChar(Result), nil) and (GetLastError <> ERROR_ALREADY_EXISTS) then
    Result := '';
end;

(*var
  token, state: UTF8String;
  dir: UnicodeString;
  key: esdk_key_v1;
  sdk: Pesdk_sdk;
  failed: Boolean;
  seconds, waited: Integer;
begin
  SetConsoleOutputCP(CP_UTF8);
  {$IFDEF FPC}SetTextCodePage(Output, CP_UTF8);{$ENDIF}   { print UTF8String as UTF-8 }
  if ParamCount >= 1 then token := UTF8String(ParamStr(1))
  else token := UTF8String(GetEnvironmentVariable('PARTNER_APP_ID'));
  if token = '' then
  begin
    DebugLn(ErrOutput, 'usage: esdk_sample <PARTNER_APP_ID> [seconds]');
    Halt(2);
  end;
  seconds := StrToIntDef(ParamStr(2), 0);
  dir := StateDir;
  if dir = '' then
  begin
    DebugLn(ErrOutput, 'state dir: cannot create it');
    Halt(1);
  end;
  state := UTF8Encode(dir);   { the SDK takes the path as UTF-8 bytes }
  DebugLn('esdk_sample: state dir ', state);
  if not SampleKeyOpen(dir, key) then
  begin
    DebugLn(ErrOutput, 'installation key: BCrypt failed');
    Halt(1);
  end;
  if Check('esdk_initialize', esdk_initialize(@key, PByte(PAnsiChar(state)), Length(state),
    PByte(PAnsiChar(token)), Length(token), sdk)) then
  begin
    key.release(key.ctx);   { on failure the key context is still yours }
    Halt(1);
  end;
  SetConsoleCtrlHandler(@OnCtrl, True);
  failed := Network(sdk) or Check('esdk_start', esdk_start(sdk));   { start after consent }
  waited := 0;
  while not failed and (Stopping = 0) and ((seconds = 0) or (waited < seconds)) do
  begin
    Report(sdk);
    Sleep(2000);
    Inc(waited, 2);
  end;
  failed := Check('esdk_stop', esdk_stop(sdk)) or failed;
  Report(sdk);
  if Check('esdk_destroy', esdk_destroy(sdk)) or failed then ExitCode := 1;   { releases the key }
  *)

initialization
  if not IsPlatformSupportedByEsdk then
  begin
    DebugLn('WARN: This platform not supported by ESDK!');
    exit;
  end;

  // Получаем дескриптор библиотеки, которая будет использоваться
  EsdkLibHandle := LoadLibrary({PChar(}ESDK_LIB{)});

  // Проверяем успешность загрузки DLL
  if EsdkLibHandle <> dynlibs.NilHandle then
    begin
      // Назначаем адрес вызова подпрограммы переменной funStringBack
      // 'funStringBack' из DLL DLLTest.dll
  //      Pointer(funStringBack) := GetProcAddress(LibHandle, 'funStringBack');
      {Pointer(}esdk_initialize{)}  := GetProcAddress(EsdkLibHandle, 'esdk_initialize');
      {Pointer(}esdk_start{)}       := GetProcAddress(EsdkLibHandle, 'esdk_start');
      {Pointer(}esdk_stop{)}        := GetProcAddress(EsdkLibHandle, 'esdk_stop');
      {Pointer(}esdk_host_update{)} := GetProcAddress(EsdkLibHandle, 'esdk_host_update');
      {Pointer(}esdk_network_update{)} := GetProcAddress(EsdkLibHandle, 'esdk_network_update');
      {Pointer(}esdk_status_json{)} := GetProcAddress(EsdkLibHandle, 'esdk_status_json');
      {Pointer(}esdk_stats_json{)}  := GetProcAddress(EsdkLibHandle, 'esdk_stats_json');
      {Pointer(}esdk_events_next{)} := GetProcAddress(EsdkLibHandle, 'esdk_events_next');
      {Pointer(}esdk_destroy{)}     := GetProcAddress(EsdkLibHandle, 'esdk_destroy');


      // Проверяет, был ли возвращен действительный адрес
  {       if @funStringBack <> nil then
        Result := funStringBack('hello world');}
      if (@esdk_initialize = nil) or (@esdk_start = nil) or (@esdk_stop = nil)
          or (@esdk_host_update = nil) or (@esdk_network_update = nil)
          or (@esdk_status_json = nil) or (@esdk_stats_json = nil)
          or (@esdk_events_next = nil) or (@esdk_destroy = nil) then
      begin // что-то пошло не так...
        esdk_initialize := nil;
        esdk_start      := nil;
        esdk_stop       := nil;
        esdk_host_update:= nil;
        esdk_network_update := nil;
        esdk_status_json:= nil;
        esdk_stats_json := nil;
        esdk_events_next:= nil;
        esdk_destroy    := nil;
        FreeLibrary(EsdkLibHandle);
        EsdkLibHandle:=dynlibs.NilHandle;
      end;
    end;

  DebugLn('EsdkLibHandle = ', dbgs(EsdkLibHandle));

finalization;
  if EsdkLibHandle <> dynlibs.NilHandle then
  begin
    esdk_initialize := nil;
    esdk_start      := nil;
    esdk_stop       := nil;
    esdk_host_update:= nil;
    esdk_network_update := nil;
    esdk_status_json:= nil;
    esdk_stats_json := nil;
    esdk_events_next:= nil;
    esdk_destroy    := nil;
    FreeLibrary(EsdkLibHandle);
    EsdkLibHandle:=dynlibs.NilHandle;
  end;
end.

