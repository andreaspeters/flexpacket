unit utypes;

{$mode ObjFPC}{$H+}
{$UNITPATH filetransfer}

interface

uses
  Classes, SysUtils, Buttons, StdCtrls, Graphics, Process, ExtCtrls,
  uCmdBox, uCmdBoxCustom, StrUtils, ufileprotocol;
  
Const
  MAX_CHANNEL = 10;

  ESC = #27;
  FLEXPACKET_VERSION = '0.8.1';
  KISS_TYPE_STANDARD = 'standard';
  KISS_TYPE_RMNC = 'rmnc';
  KISS_TYPE_TNC2 = 'tnc2';
  KISS_TYPE_PAKRATT232 = 'pakratt232';
  KISS_TYPE_KANTRONICS_VHF = 'kantronics_vhf';
  KISS_TYPE_KANTRONICS_HF = 'kantronics_hf';

type
  TDataQueueProc = procedure(const Channel: Byte; const Data: TBytes;
    const AppendCR: Boolean) of object;
  THostmodeCommandProc = procedure(const Channel, Code: Byte;
    const Command: String) of object;
  TUploadState = (usIdle, usWaitForOK, usSend, usDone, usAbort);

  TUpload = record
    Protocol: TFileTransferProtocol;
    Enabled: Boolean;
    Accepted: Boolean;
    State: TUploadState;
    FileName: String;
    BytesSent: Int64;
    Data: TBytes;
    ProgressActive: Boolean;
  end;

  TMessageHeader = record
    FromCall: String;
    ToCall: String;
    FromCall2: String;
    ToCall2: String;
    DateStr: String;
    TimeStr: String;
    Lines: Integer;
    Bytes: Integer;
    BID: String;
    MID: String;
    ReadBy: String;
    Subject: String;
    MType: Char;
  end;

  TDownload = record
    Protocol: TFileTransferProtocol;
    Enabled: Boolean;
    FileSize: Integer;
    BlockSize: Integer;
    FileCRC: Integer;
    BytesReceived: Int64;
    FileName: String;         // if it's a mail then a hash value, if it's autobin then the real filename)
    TempFileName: String;     // part0000.tmp
    Go7FileName: String;      // the go7 filename (test.p01..test.p0n)
    PartNumber: Integer;
    TotalParts: Integer;
    FileDateTime: TDateTime;
    TransferStartTick: QWord;
    AutoBin: Boolean;
    ProgressActive: Boolean;
    Mail: Boolean;
    Go7: Boolean;
    Lines: Integer;           // line of mail body (without header)
    LinesHeader: Integer;     // how many lines has the header
    Header: String;
  end;

  TConnectInfo = record
    OpenBCM: Boolean;
    LinBPQ: Boolean;
  end;

  TFPConfig = record
    Channel: array[0..MAX_CHANNEL] of TCmdBoxCustom;
    PTx: array[0..MAX_CHANNEL] of TPanel;         // memo to send data
    MTx: array[0..MAX_CHANNEL] of TMemo;          // memo to send data
    Connected: array[0..MAX_CHANNEL] of Boolean;  // channel is connected
    LocalConnection: array[0..MAX_CHANNEL] of Boolean;
    Download: array[0..MAX_CHANNEL] of TDownload; // channel is in download state.
    Upload: array[0..MAX_CHANNEL] of TUpload;     // channel is in upload state.
    IsCommand: array[0..MAX_CHANNEL] of Boolean;  // is in command mode
    IsConvers: array[0..MAX_CHANNEL] of Boolean;  // is in convers mode
    BayCom: array[0..MAX_CHANNEL] of String;      // channel baycom string
    DestCallsign: array[0..MAX_CHANNEL] of TStrings ;// destination callsign
    ConnectInfo: array[0..MAX_CHANNEL] of TConnectInfo;
    TxStatusPending: array[0..MAX_CHANNEL] of Boolean;
    TxStatusLastRequest: array[0..MAX_CHANNEL] of QWord;
    TxDataQueue: array[0..MAX_CHANNEL] of TBytes;
    TxDataHasSent: array[0..MAX_CHANNEL] of Boolean;
    QueueData: TDataQueueProc;
    HostmodeCommand: THostmodeCommandProc;
    MaxChannels: Byte;
    ComPort: string;
    ComSpeed: integer;
    ComBits: Byte;
    ComParity: String;
    ComStopBit: Byte;
    Executable7Plus: String;
    ExecutableAPRSMap: String;
    ExecutableForms: String;
    ExecutableTFKISS: String;
    Directory7Plus: String;
    DirectoryAutoBin: String;
    DirectoryMail: String;
    TNCInit: String;
    EnableTNC: Boolean;
    ExtendedHostmode: Boolean;
    HostmodeCompany: String;
    HostmodeModel: String;
    HostmodeMode: String;
    HostmodeSubmode: String;
    HostmodeType: String;  // New field for host mode protocol type
    EnableAGW: Boolean;
    EnableKISS: Boolean;
    KISSUseBluetooth: Boolean;
    KISSComPort: String;
    KISSComSpeed: Integer;
    KISSType: String;
    KISSBluetoothMac: String;
    KISSBluetoothName: String;
    KISSPipe: String;
    Callsign: string;
    TerminalBGColor: TColor;
    TerminalFontSize: Integer;
    TerminalFontColor: TColor;
    TerminalFontName: String;
    TerminalHeight: Integer;
    TerminalToolbarBig: Boolean;
    TerminalSignature: String;
    TerminalChannelScrollbar: Boolean;
    RemoteSignature: String;
    MainHeight: Integer;
    MainWidth: Integer;
    MainX: Integer;
    MainY: Integer;
    AGWServer: String;
    AGWServerPort: Integer;
    AGWServerUsername: String;
    AGWServerPassword: String;
    AGWVersionMinor: Integer;
    AGWVersionMajor: Integer;
    MailHeight: Integer;
    MailWidth: Integer;
    MailX: Integer;
    MailY: Integer;
    MailFontBold: Boolean;
    ConversBGColor: TColor;
    ConversFontColor: TColor;
    ConversX: Integer;
    ConversY: Integer;
    ConversFontSize: Integer;
    ConversFontName: String;
  end;

  TBChannel = array[0..MAX_CHANNEL] of TBitBtn;
  TLChannel = array[0..MAX_CHANNEL] of TLabel;
  TStatusLine = array[0..MAX_CHANNEL] of String;
  PTFPConfig = ^TFPConfig;

procedure BeginConfigurationChange;
procedure ApplyConfiguration;
procedure RestartApplication;
function IsValidIPAddress(const IP: string): Boolean;
function Min(a, b: Double): Double; overload;
function Min(A, B: Integer): Integer; overload;
function IsSupportedKISSSpeed(const Speed: Integer): Boolean;
function BytesToRawString(const Buffer: TBytes): String;
function LoadFileAsRawByteString(const FileName: String): RawByteString;
function RemoveNonPrintable(const S: AnsiString): AnsiString;
function RemoveANSICodes(const S: AnsiString): AnsiString;
function ColorToANSI(Color: TColor; IsBackground: Boolean = False): AnsiString;
function ColorText(Msg: AnsiString; TC: TColor; IsBackground: Boolean): AnsiString;
function NormalizeString(Data: AnsiString): AnsiString;
function TransferProgress(const Protocol, Direction, FileName: String;
  const Complete, Total: Int64; const FirstUpdate: Boolean): AnsiString;

implementation

uses
  umain;

procedure BeginConfigurationChange;
begin
  if Assigned(FMain) then
    FMain.BeginConfigurationChange;
end;

procedure ApplyConfiguration;
begin
  if Assigned(FMain) then
    FMain.ApplyConfiguration;
end;

function IsSupportedKISSSpeed(const Speed: Integer): Boolean;
begin
  case Speed of
    150, 300, 600, 1200, 2400, 4800, 9600, 19200, 38400, 57600, 115200:
      Result := True;
  else
    Result := False;
  end;
end;

function IsValidIPAddress(const IP: string): Boolean;
var
  Parts: TStringArray;
  PartValue, I: Integer;
begin
  Result := False;

  Parts := IP.Split(['.']);

  if Length(Parts) <> 4 then
    Exit;

  for I := 0 to High(Parts) do
  begin
    if not TryStrToInt(Parts[I], PartValue) then
      Exit;

    if (PartValue < 0) or (PartValue > 255) then
      Exit;
  end;

  Result := True;
end;

procedure RestartApplication;
var
  Process: TProcess;
begin
  Process := TProcess.Create(nil);
  try
    Process.Executable := ParamStr(0);
    Process.Options := [poNoConsole, poDetached];
    Process.Execute;
  finally
    Process.Free;
  end;
  FMain.close;
end;


function Min(A, B: Integer): Integer; overload;
begin
  if A < B then
    Result := A
  else
    Result := B;
end;

function Min(A, B: Double): Double; overload;
begin
  if A < B then
    Result := A
  else
    Result := B;
end;

function BytesToRawString(const Buffer: TBytes): String;
var
  i: Integer;
begin
  SetLength(Result, Length(Buffer));
  for i := 0 to High(Buffer) do
    Result[i + 1] := AnsiChar(Buffer[i]);
end;

function LoadFileAsRawByteString(const FileName: String): RawByteString;
var Stream: TFileStream;
    Buffer: RawByteString;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Buffer, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Buffer[1], Stream.Size);
  finally
    Stream.Free;
  end;
  Result := Buffer;
end;

function RemoveNonPrintable(const S: AnsiString): String;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to Length(S) do
    if S[i] in [#32..#255] then  // Behalte nur druckbare ASCII-
      Result := Result + S[i];
end;

function RemoveANSICodes(const S: AnsiString): String;
var
  i, Len: Integer;
  Buf: String;
  InEscSeq: Boolean;
begin
  SetLength(Buf, Length(S));
  Len := 0;
  InEscSeq := False;

  for i := 1 to Length(S) do
  begin
    if not InEscSeq then
    begin
      if S[i] = #27 then      // ESC beginnt eine ANSI-Sequenz
        InEscSeq := True
      else
      begin
        Inc(Len);
        Buf[Len] := S[i];
      end;
    end
    else
    begin
      if (S[i] >= '@') and (S[i] <= '~') then
        InEscSeq := False;
      // alle Zeichen der Sequenz werden übersprungen
    end;
  end;

  SetLength(Buf, Len);
  Result := Buf;
end;

function ColorToANSI(Color: TColor; IsBackground: Boolean = False): AnsiString;
begin
  case Color of
    clBlack:    Result := IfThen(IsBackground, '40', '30');
    clMaroon:   Result := IfThen(IsBackground, '41', '31');
    clGreen:    Result := IfThen(IsBackground, '42', '32');
    clOlive:    Result := IfThen(IsBackground, '43', '33');
    clNavy:     Result := IfThen(IsBackground, '44', '34');
    clPurple:   Result := IfThen(IsBackground, '45', '35');
    clTeal:     Result := IfThen(IsBackground, '46', '36');
    clSilver:   Result := IfThen(IsBackground, '47', '37');
    clGray:     Result := IfThen(IsBackground, '100', '90');
    clRed:      Result := IfThen(IsBackground, '101', '91');
    clLime:     Result := IfThen(IsBackground, '102', '92');
    clYellow:   Result := IfThen(IsBackground, '103', '93');
    clBlue:     Result := IfThen(IsBackground, '104', '94');
    clFuchsia:  Result := IfThen(IsBackground, '105', '95');
    clAqua:     Result := IfThen(IsBackground, '106', '96');
    clWhite:    Result := IfThen(IsBackground, '107', '97');
  else
    Result := IfThen(IsBackground, '49', '39'); // Default terminal color
  end;

  Result := ESC+'['+Result+'m';
end;


function ColorText(Msg: AnsiString; TC: TColor; IsBackground: Boolean): AnsiString;
begin
  Result := ColorToANSI(TC, IsBackground) + Msg + ESC+'[0m';
end;

function NormalizeString(Data: AnsiString): AnsiString;
begin
  // Normalize > CRLF (#13#10)
  Data   := StringReplace(Data, #13#10, #10, [rfReplaceAll]); // CRLF -> LF
  Data   := StringReplace(Data, #13, #10, [rfReplaceAll]);    // CR -> LF
  Result := StringReplace(Data, #10, #13#10, [rfReplaceAll]); // LF -> CRLF
end;

function TransferProgress(const Protocol, Direction, FileName: String;
  const Complete, Total: Int64; const FirstUpdate: Boolean): AnsiString;
const
  ScaleWidth = 51;
var
  Filled, Percent, I: Integer;
  Scale, Bar: AnsiString;
begin
  if Total <= 0 then
    Exit('');
  Filled := (Complete * ScaleWidth) div Total;
  if Filled < 0 then Filled := 0;
  if Filled > ScaleWidth then Filled := ScaleWidth;
  Percent := (Complete * 100) div Total;
  if Percent > 100 then Percent := 100;
  Scale := '0....1....2....3....4....5....6....7....8....9....100 %';
  Bar := '[';
  for I := 1 to ScaleWidth do
    if I <= Filled then
      Bar := Bar + AnsiChar(#219)
    else
      Bar := Bar + AnsiChar(#176);
  Bar := Bar + ']';
  if FirstUpdate then
    Result := #27'[s'
  else
    Result := #27'[u';
  Result := Result + #27'[96m*** ' + Protocol + ' ' + Direction + ' (' +
    FormatDateTime('hh:nn:ss', Now) + ') ***'#27'[0m'#13#10 +
    #27'[96m' + 'Filename: ' + FileName + #13#10 +
    'File size: ' + IntToStr(Total) + ' bytes'#13#10 + Scale +
    ' (' + IntToStr(Percent) + '%)'#13#10 + Bar + #27'[0m';
end;

end.

