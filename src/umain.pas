unit UMain;

{$mode objfpc}{$H+}
{$UNITPATH filetransfer}
interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Menus, ComCtrls,
  StdCtrls, Buttons, ExtCtrls, ActnList, LazSerial, uCmdBoxCustom, uCmdBox,
  uhostmode, umycallsign, utnc, utypes, uinfo, uterminalsettings, Base64,
  uresize, uini, uaddressbook, uagwpeclient, uagw, ufileupload,
  System.UITypes, uextendedhostmode,
  LCLIntf, RegExpr, Process, upipes, LCLType, LMessages, PairSplitter,
  ukissmode, ukiss, MD5, ulistmails, LConvEncoding, ueditor, uconvers, uanalyze,
  UniqueInstance, ucommands, umheard, ufileprotocol, uyapp, uyappc, udidadit;

type


  { TFMain }

  TFMain = class(TForm)
    actAGWSettings: TAction;
    actInitTNC: TAction;
    actEnableTNC: TAction;
    actEnableTFKISS: TAction;
    actEnableAGW: TAction;
    actGet7Plus: TAction;
    actGetAPRSMap: TAction;
    actGetTFKISS: TAction;
    actInfo: TAction;
    actGetBayComPassword: TAction;
    actCmdSendEscape: TAction;
    actCmdSendReturn: TAction;
    actDonate: TAction;
    actHamradiotech: TAction;
    actBymeacoffee: TAction;
    actEditor: TAction;
    actExtendedHostmode: TAction;
    actOpenAnalyze: TAction;
    actOpenMHeard: TAction;
    actSetMusic: TAction;
    actYoutube: TAction;
    actKofi: TAction;
    actSetExternalMode: TAction;
    actOpenAddressbook: TAction;
    actOpenFileUpload: TAction;
    actOpen7Plus: TAction;
    actMainShowHide: TAction;
    actOpenConvers: TAction;
    actQuickConnect: TAction;
    actListMails: TAction;
    actToggleIconSize: TAction;
    actTerminalSettings: TAction;
    actSetCallSign: TAction;
    actTFKISSSettings: TAction;
    actTNCSettings: TAction;
    actFileRestart: TAction;
    actFileExit: TAction;
    ActionList1: TActionList;
    AOpenAddressbook: TAction;
    ALShortCuts: TActionList;
    ILImagesBig: TImageList;
    ILImagesSmall: TImageList;
    Image2: TImage;
    ILApplicationIcons: TImageList;
    MainMenuItemFile: TMenuItem;
    MainMenuItemSettings: TMenuItem;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem13: TMenuItem;
    MenuItem14: TMenuItem;
    MenuItem15: TMenuItem;
    MenuItem17: TMenuItem;
    MenuItem18: TMenuItem;
    MenuItem19: TMenuItem;
    MenuItem20: TMenuItem;
    MenuItem21: TMenuItem;
    MenuItem22: TMenuItem;
    MenuItem23: TMenuItem;
    MenuItem24: TMenuItem;
    miSetExternalMode: TMenuItem;
    miQuickConnect: TMenuItem;
    MenuItem16: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    MIToolbarSize: TMenuItem;
    MIKissSettings: TMenuItem;
    MIGetTFKISS: TMenuItem;
    MIEnableKISS: TMenuItem;
    MIGetAPRSMap: TMenuItem;
    MIExitButton: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MIExit: TMenuItem;
    MIShowHide: TMenuItem;
    MIGet7Plus: TMenuItem;
    MIAGWSettings: TMenuItem;
    MIEnableTNC: TMenuItem;
    MIEnableAGW: TMenuItem;
    MITNC: TMenuItem;
    MISettings: TMenuItem;
    MMainMenu: TMainMenu;
    ODFileUpload: TOpenDialog;
    pmCmdBox: TPopupMenu;
    PSChannelSplitter: TPairSplitter;
    PSSChannel: TPairSplitterSide;
    PSSMTx: TPairSplitterSide;
    PMTrayIcon: TPopupMenu;
    SBStatus: TStatusBar;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator5: TMenuItem;
    Separator6: TMenuItem;
    TBMap: TToolButton;
    TMain: TTimer;
    ToolBar1: TToolBar;
    TBAdressbook: TToolButton;
    TBFormular: TToolButton;
    TBFileUpload: TToolButton;
    TB7Plus: TToolButton;
    TBPassword: TToolButton;
    TBMessages: TToolButton;
    TBEditor: TToolButton;
    ToolButton1: TToolButton;
    TrayIcon: TTrayIcon;
    UniqueInstance1: TUniqueInstance;
    procedure actBymeacoffeeExecute(Sender: TObject);
    procedure actCmdSendEscapeExecute(Sender: TObject);
    procedure actCmdSendReturnExecute(Sender: TObject);
    procedure actDonateExecute(Sender: TObject);
    procedure actEditorExecute(Sender: TObject);
    procedure actExtendedHostmodeExecute(Sender: TObject);
    procedure actFileExitExecute(Sender: TObject);
    procedure actGetBayComPasswordExecute(Sender: TObject);
    procedure actHamradiotechExecute(Sender: TObject);
    procedure actKofiExecute(Sender: TObject);
    procedure actMainShowHideExecute(Sender: TObject);
    procedure actListMailsExecute(Sender: TObject);
    procedure actOpenAnalyzeExecute(Sender: TObject);
    procedure actOpenConversExecute(Sender: TObject);
    procedure actSetExternalModeExecute(Sender: TObject);
    procedure actSetMusicExecute(Sender: TObject);
    procedure actToggleIconSizeExecute(Sender: TObject);
    procedure actYoutubeExecute(Sender: TObject);
    procedure ShowHeard(Sender: TObject);
    procedure FMainInit(Sender: TObject);
    procedure BtnReInitTNCOnClick(Sender: TObject);
    procedure FormChangeBounds(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormDestroy(Sender: TObject);
    procedure FormHide(Sender: TObject);
    procedure FormPaint(Sender: TObject);
    procedure EnableTNCClick(Sender: TObject);
    procedure EnableAGWClick(Sender: TObject);
    procedure EnableKISSClick(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure MIGetAPRSMapClick(Sender: TObject);
    procedure MIGetTFKISSClick(Sender: TObject);
    procedure MIKissSettingsClick(Sender: TObject);
    procedure MIShowHideClick(Sender: TObject);
    procedure MIGet7PlusClick(Sender: TObject);
    procedure MIAGWSettingsClick(Sender: TObject);
    procedure MovePairSplitter(Sender: TObject);
    procedure OpenTerminalSettings(Sender: TObject);
    procedure ResizeForm(Sender: TObject);
    procedure actFileRestartExecute(Sender: TObject);
    procedure ShowInfo(Sender: TObject);
    procedure OpenTNCSettings(Sender: TObject);
    procedure OpenMyCallsign(Sender: TObject);
    procedure SendCommand(Sender: TObject; var Key: char);
    procedure act7PlusClick(Sender: TObject);
    procedure actOpenAdressbookClick(Sender: TObject);
    procedure actFileUploadClick(Sender: TObject);
    procedure actQuickConnectExecute(Sender: TObject);
    procedure TBMapClick(Sender: TObject);
    procedure TMainTimer(Sender: TObject);
    procedure SetChannelButtonLabel(channel: byte; LabCap: string);
    procedure HostmodeThreadTerminated(Sender: TObject);
    procedure AGWThreadTerminated(Sender: TObject);
    procedure ChangeCommandMode(Sender: TObject; var Key: word; Shift: TShiftState);
    procedure GetBayCom(const Channel: byte; const Data: string);
    procedure StoreMail(const Channel: byte; const Data: ansistring);

  private
    ChannelPartial: array[0..MAX_CHANNEL] of ansistring;
    AutoBinControlPartial: array[0..MAX_CHANNEL] of ansistring;
    ChannelLastData: array[0..MAX_CHANNEL] of QWord;
    ChannelButtonColor: array[0..MAX_CHANNEL] of TColor;

    FInternalCommands: TInternalCommands;
    FPreviousMaxChannels: Byte;
    procedure StopConnectionThreads;
    procedure StartConnectionThreads;
    procedure ApplyRuntimeSettings;
    procedure ShowChannelMemo(const channel: byte);
    procedure ShowMTxMemo(const channel: byte);
    procedure ShowPTxPanel(const channel: byte);
    procedure SetChannelButtonBold(const Channel: byte);
    procedure SetIncomingChannelColor(const Channel: byte);
    procedure ResetChannelButtonColor(const Channel: byte);
    procedure BBChannelClick(Sender: TObject);
    procedure UploadFile(Sender: TObject);
    procedure GetStatus(const Channel: byte);
    procedure GetAutoBin(const Channel: byte; const Data: string);
    procedure GetAPRSMessage(const Data: string);
    procedure CheckConnected(const Channel: byte; const Data: string);
    procedure CheckDisconnected(const Channel: byte; const Data: string);
    procedure StoreInternalMessage(const Channel: byte; const Data: string);
    procedure SetIconSize(const big: boolean);
    procedure CheckBBSType(const Channel: byte; const Data: ansistring);
    procedure ForwardDataToPipe(const Data: string; Channel: byte);
    procedure ReadDataFromPipe;
    function ReadChannelBuffer(const Channel: byte): string;
    function ReadDataBuffer(const Channel: byte): TBytes;
    function CanSendData(const Channel: byte): Boolean;
    procedure RequestDataStatus(const Channel: byte);
    procedure QueueData(const Channel: byte; const Data: TBytes;
      const AppendCR: Boolean = False);
    procedure FlushDataQueue(const Channel: byte);
    procedure ResetDataTransmission(const Channel: byte);
    procedure AbortDataTransmission(const Channel: byte);
    procedure SendTerminalData(const Channel: byte; const Data: RawByteString);
    procedure TerminalInput(Sender: TObject; const Data: RawByteString);
  public
    CurrentChannel: byte;
    IsClosing: boolean;
    ProgressBar: TProgressBar;
    Debug: boolean;
    procedure SendByteCommand(const Channel, Code: byte; const Data: TBytes);
    procedure SendStringCommand(const Channel, Code: byte; const Command: string);
    procedure ConnectExecute(const Callsign: string; const Channel: byte);
    procedure BeginConfigurationChange;
    procedure ApplyConfiguration;
    procedure AddTextToMemo(const Channel: byte; const Data: ansistring);
    procedure SendTransportString(const Channel, Code: byte; const Data: String);
    function IsShortcut(var Message: TLMKey): boolean; override;
  end;

var
  FMain: TFMain;
  Hostmode: THostmode;
  KISSmode: TKissmode;
  AGWClient: TAGWPEClient;
  FPConfig: TFPConfig;
  HomeDir: string;
  OrigWidth, OrigHeight, OrigMTxHeight: integer;
  BBChannel: TBChannel;
  LMChannel: TLChannel;
  APRSHeader: string;
  ExternalMode, FResize: boolean;
  Pipe: TReadPipeThread;

implementation

{$R *.lfm}


{ TFMain }

{
  SetChannelButtonBold

  Change the Button caption to Bold.
}
procedure TFMain.SetChannelButtonBold(const channel: byte);
var
  i, x: byte;
  Btn: TBitBtn;
begin
  for i := 0 to FPConfig.MaxChannels do
  begin
    Btn := TBitBtn(Self.FindComponent('BBChannel' + IntToStr(i)));
    if Assigned(Btn) then
    begin
      for x := 0 to SBStatus.Panels.Count - 1 do
        SBStatus.Panels[x].Text := '';
      Btn.Font.Style := [];
      if i = channel then
      begin
        Btn.Font.Style := [fsBold];
      end;
    end;
  end;

  SBStatus.Panels[0].Text := 'Channel: ' + IntToStr(channel);
end;

{
  ShowMTxMemo

  Hide all channel TX memos except the one of the current channel
}
procedure TFMain.ShowMTxMemo(const channel: byte);
var
  i: byte;
begin
  for i := 0 to FPConfig.MaxChannels do
    if not FPConfig.IsConvers[i] then
      FPConfig.MTx[i].Visible := False;

  FPConfig.MTx[channel].Visible := True;

  if Assigned(FPConfig.MTx[channel]) and FPConfig.MTx[channel].CanSetFocus then
    FPConfig.MTx[channel].SetFocus;
end;

{
  ShowPTxPanel

  Hide all tx pannels (the red line as indication of sending command) except
  the one of the current channel
}
procedure TFMain.ShowPTxPanel(const channel: byte);
var
  i: byte;
begin
  for i := 0 to FPConfig.MaxChannels do
    if not FPConfig.IsConvers[i] then
      FPConfig.PTx[i].Visible := False;

  FPConfig.PTx[channel].Visible := True;
end;

{
  ShowChannelMemo

  Hide all RX memos except the one of the current channel
}
procedure TFMain.ShowChannelMemo(const channel: byte);
var
  i: byte;
begin
  for i := 0 to FPConfig.MaxChannels do
    if not FPConfig.IsConvers[i] then
      FPConfig.Channel[i].Visible := False;

  FPConfig.Channel[channel].Visible := True;
end;

{
  FMainInit

  Initialize Controls, Records and Threads.
}
procedure TFMain.FMainInit(Sender: TObject);
var
  i: byte;
  FontSize, nextBtnLeft: integer;

begin
  Debug := False;
  FResize := False;
  FInternalCommands := TInternalCommands.Create;

  if ParamCount > 0 then
    if ParamStr(1) = '-d' then
      Debug := True;

  Self.Width := 1137;
  Self.Height := 716;

  // fix wayland
  OrigWidth := Self.Width;
  OrigHeight := Self.Height;

  IsClosing := False;

  LoadConfigFromFile(@FPConfig);

  FontSize := 11;
  if FPConfig.TerminalFontSize > 0 then
    FontSize := FPConfig.TerminalFontSize;

  MIToolbarSize.Checked := FPConfig.TerminalToolbarBig;
  SetIconSize(MIToolbarSize.Checked);

  if (FPConfig.MainWidth > 0) and (FPConfig.MainHeight > 0) and
    (FPConfig.TerminalHeight > 0) then
  begin
    Self.Width := FPConfig.MainWidth;
    Self.Height := FPConfig.MainHeight;
    OrigWidth := Self.Width;
    OrigHeight := Self.Height;
    PSChannelSplitter.Position := FPConfig.TerminalHeight;
  end;

  // init channel RX
  // 0 is monitoring channel
  // Create all channels so MaxChannels can be changed at runtime.
  for i := 0 to MAX_CHANNEL do
  begin
    FPConfig.Channel[i] := TCmdBoxCustom.Create(Self);
    FPConfig.Channel[i].Parent := PSSChannel;
    FPConfig.Channel[i].ApplyAnsiBBSDefaults;
    FPConfig.Channel[i].AnsiBBSFontSize := FontSize;
    FPConfig.Channel[i].Left := 4;
    FPConfig.Channel[i].Width := PSChannelSplitter.Width;
    FPConfig.Channel[i].Font.Color := FPConfig.TerminalFontColor;
    FPConfig.Channel[i].BackGroundColor := FPConfig.TerminalBGColor;
    FPConfig.Channel[i].TextBackground(FPConfig.TerminalBGColor);
    FPConfig.Channel[i].TextColor(FPConfig.TerminalFontColor);
    FPConfig.Channel[i].Visible := False;
    FPConfig.Channel[i].Enabled := True;
    FPConfig.Channel[i].InputSelBackGround := clRed;
    FPConfig.Channel[i].Align := alClient;
    FPConfig.Channel[i].PopupMenu := pmCmdBox;
    FPConfig.Channel[i].OnTerminalInput := @TerminalInput;

    FPConfig.Connected[i] := False;
    FPConfig.LocalConnection[i] := False;
    FPConfig.Download[i] := FFileUpload.Default;
    FPConfig.IsConvers[i] := False;
  end;

  // change some parameters only for the monitor
  FPConfig.Channel[0].Font.Color := clGreen;
  FPConfig.Channel[0].Font.Size := Fontsize - 2;
  FPConfig.Channel[0].TextBackground(clWhite);
  FPConfig.Channel[0].TextColor(clGreen);
  FPConfig.Channel[0].BackGroundColor := clWhite;

  // init MTx TX
  // 0 is monitoring channel
  // MaxChannel is Convers Channel (only visible in convers window)
  for i := 0 to MAX_CHANNEL do
  begin
    FPConfig.MTx[i] := TMemo.Create(Self);
    FPConfig.MTx[i].Parent := PSSMTx;
    FPConfig.MTx[i].Left := 4;
    FPConfig.MTx[i].Top := 5;
    FPConfig.MTx[i].Width := PSChannelSplitter.Width;
    FPConfig.MTx[i].Height := PSSMTx.Height - 10;
    FPConfig.MTx[i].Font.Color := clBlack;
    FPConfig.MTx[i].Font.Pitch := fpFixed;
    FPConfig.MTx[i].Font.Name := 'Courier New';
    FPConfig.MTx[i].Font.Size := FontSize - 1;
    FPConfig.MTx[i].Color := clDefault;
    FPConfig.MTx[i].Text := '';
    FPConfig.MTx[i].Visible := False;
    FPConfig.MTx[i].ScrollBars := ssAutoVertical;
    FPConfig.MTx[i].Anchors := [akLeft, akRight, akTop];
    FPConfig.MTx[i].Align := alClient;
    FPConfig.MTx[i].OnKeyPress := @SendCommand;
  end;

  // init PTx Statusbar
  for i := 0 to MAX_CHANNEL do
  begin
    FPConfig.PTx[i] := TPanel.Create(Self);
    FPConfig.PTx[i].Parent := PSSMTx;
    FPConfig.PTx[i].Left := 4;
    FPConfig.PTx[i].Top := 0;
    FPConfig.PTx[i].Width := PSChannelSplitter.Width;
    FPConfig.PTx[i].Height := 2;
    FPConfig.PTx[i].Color := clDefault;
    FPConfig.PTx[i].Visible := False;
    FPConfig.PTx[i].BevelOuter := bvNone;
    FPConfig.PTx[i].BevelInner := bvRaised;
    FPConfig.PTx[i].BevelColor := clForm;
    FPConfig.PTx[i].Anchors := [akLeft, akRight, akTop];

    FPConfig.IsCommand[i] := False;
  end;

  actEnableTNC.Checked := FPConfig.EnableTNC;
  actEnableAGW.Checked := FPConfig.EnableAGW;
  actEnableTFKISS.Checked := FPConfig.EnableKISS;



  if Length(FPConfig.Callsign) > 0 then
    FMain.Caption := FMain.Caption + ' - ' + FPConfig.Callsign;

  Hostmode := nil;
  KISSmode := nil;
  AGWClient := nil;

  if FPConfig.EnableTNC then
  begin
    if Length(FPConfig.ComPort) <= 0 then
      ShowMessage('Please configure the TNC Com Port');
  end;

  if FPConfig.EnableAGW then
  begin
    FPConfig.MaxChannels := 1;
    TBFileUpload.Enabled := False;
  end;

  StartConnectionThreads;

  // init Channel Buttons and labels
  nextBtnLeft := 0;
  for i := 0 to MAX_CHANNEL do
  begin
    BBChannel[i] := TBitBtn.Create(Self);
    BBChannel[i].Parent := FMain;
    BBChannel[i].Left := 4 + nextBtnLeft;
    BBChannel[i].Top := Toolbar1.Top + Toolbar1.Height + 10;
    BBChannel[i].Height := 48;
    BBChannel[i].Width := 56;
    BBChannel[i].Caption := '&' + IntToStr(i);
    BBChannel[i].onClick := @BBChannelClick;
    BBChannel[i].Name := 'BBChannel' + IntToStr(i);
    BBChannel[i].Visible := i <= FPConfig.MaxChannels;
    ChannelButtonColor[i] := BBChannel[i].Color;

    nextBtnLeft := nextBtnLeft + BBChannel[i].Width + 5;

    LMChannel[i] := TLabel.Create(Self);
    LMChannel[i].Parent := FMain;
    LMChannel[i].Top := BBChannel[i].Top + BBChannel[i].Height + 10;
    LMChannel[i].Width := 56;
    LMChannel[i].Font.Size := 8;
    LMChannel[i].Font.Style := [fsBold];
    LMChannel[i].Name := 'LMonitor' + IntToStr(i);
    LMChannel[i].Anchors := [akLeft, akTop];
    LMChannel[i].Visible := i <= FPConfig.MaxChannels;
    SetChannelButtonLabel(i, 'Disc');
  end;

  SetChannelButtonLabel(0, 'Monitor');

  // by default show channel 0
  BBChannel[0].Click;

  TMain.Enabled := True; // Enable Read Buffer Timer

  // Save size and possition of all elements to make window resize possible
  SetLength(ControlInfoList, 0);

  StoreOriginalSizes(Self);
  FFileUpload.SetConfig(@FPConfig);
  FPConfig.QueueData := @QueueData;

  Pipe := TReadPipeThread.Create;
  Pipe.WritePipeName := 'flexpacketwritepipe';
  Pipe.ReadPipeName := 'flexpacketreadpipe';
end;

{
  FileExitExecute

  Action procedure for the Exit button in the Main Menu.
}
procedure TFMain.actFileExitExecute(Sender: TObject);
begin
  Close;
end;

procedure TFMain.actDonateExecute(Sender: TObject);
begin
  if not OpenURL('https://www.paypal.com/donate/?hosted_button_id=ZDB5ZSNJNK9XQ') then
    ShowMessage('Could not open URL: https://www.paypal.com/donate/?hosted_button_id=ZDB5ZSNJNK9XQ');
end;

procedure TFMain.actEditorExecute(Sender: TObject);
begin
  TFEditor.SetConfig(@FPConfig);
  if TFEditor.Showing then
    TFEditor.Hide
  else
    TFEditor.Show;
end;

procedure TFMain.actExtendedHostmodeExecute(Sender: TObject);
begin
  TFExtendedHostmode.SetConfig(@FPConfig);
  TFExtendedHostmode.Show;
end;

procedure TFMain.actCmdSendEscapeExecute(Sender: TObject);
begin
  SendStringCommand(CurrentChannel, 0, #27);
end;

procedure TFMain.actBymeacoffeeExecute(Sender: TObject);
begin
  if not OpenURL('https://buymeacoffee.com/hamradiotech') then
    ShowMessage('Could not open URL: https://buymeacoffee.com/hamradiotech');
end;

procedure TFMain.actKofiExecute(Sender: TObject);
begin
  if not OpenURL('https://ko-fi.com/andreaspeters') then
    ShowMessage('Could not open URL: https://ko-fi.com/andreaspeters');
end;

procedure TFMain.actCmdSendReturnExecute(Sender: TObject);
begin
  SendStringCommand(CurrentChannel, 0, #13);
end;

{
  ChangeCommandMode

  Will switch between command and info mode.
}
procedure TFMain.ChangeCommandMode(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if ActiveControl is TCmdBoxCustom then
    Exit;

  if key = VK_Escape then
  begin
    if FPConfig.IsCommand[CurrentChannel] then
    begin
      FPConfig.IsCommand[CurrentChannel] := False;
      FPConfig.PTx[CurrentChannel].BevelColor := clForm;
    end
    else
    begin
      FPConfig.IsCommand[CurrentChannel] := True;
      FPConfig.PTx[CurrentChannel].BevelColor := clRed;
      FPConfig.MTx[CurrentChannel].SetFocus;
    end;
  end;
end;

function TFMain.IsShortcut(var Message: TLMKey): boolean;
begin
  if ActiveControl is TCmdBoxCustom then
    Exit(False);
  Result := inherited IsShortcut(Message);
end;

procedure TFMain.HostmodeThreadTerminated(Sender: TObject);
begin
  Hostmode := THostmode.Create(@FPConfig);
end;

procedure TFMain.AGWThreadTerminated(Sender: TObject);
begin
  AGWClient := TAGWPEClient.Create(@FPConfig);
end;

{
  BBChannelClick

  If the user clicked the channel button, we have to change pannels and button style
}
procedure TFMain.BBChannelClick(Sender: TObject);
var
  btn: TBitBtn;
begin
  if Sender is TBitBtn then
  begin
    btn := TBitBtn(Sender);
    CurrentChannel := StrToInt(btn.Caption);
    ShowChannelMemo(CurrentChannel);
    ShowMTxMemo(CurrentChannel);
    ShowPTxPanel(CurrentChannel);
    SetChannelButtonBold(CurrentChannel);
    SBStatus.Visible := True;
  end;
end;

{
  BtnReInitTNCOnClick

  Reinitialize TNC
}
procedure TFMain.BtnReInitTNCOnClick(Sender: TObject);
begin
  if FPConfig.EnableTNC then
  begin
    Hostmode.Terminate;
    Hostmode.WaitFor;
    Hostmode.Free;
    Hostmode := THostmode.Create(@FPConfig);
    Hostmode.Start;
  end;
end;

procedure TFMain.FormChangeBounds(Sender: TObject);
begin
  if (TFConvers.WindowState <> wsMinimized) and TFConvers.Visible then
  begin
    if Abs(TFConvers.Left - (FMain.Left + FMain.Width)) <= 100 then
    begin
      // Docken
      TFConvers.Left := FMain.Left + FMain.Width + 1;
      TFConvers.Top := FMain.Top;
    end;
  end;
end;

procedure TFMain.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  if not isClosing then
  begin
    FPConfig.MainX := FMain.Left;
    FPConfig.MainY := FMain.Top;

    SaveConfigToFile(@FPConfig);
  end;

  if actSetExternalMode.Enabled then
  begin
    try
      Pipe.ClosePipe('flexpacketreadpipe');
      Pipe.ClosePipe('flexpacketwritepipe');
    except
    end;
  end;

  StopConnectionThreads;

  if Assigned(Pipe) then
  begin
    Pipe.Terminate;
    if Pipe.Suspended then
      Pipe.Start;
    Pipe.WaitFor;
    Pipe.Free;
    Pipe := nil;
  end;

  IsClosing := True;
end;

procedure TFMain.FormDestroy(Sender: TObject);
begin
  Close;
  FreeAndNil(FInternalCommands);
end;

{
  StopConnectionThreads

  Stop every active connection worker before shared configuration is changed.
}
procedure TFMain.StopConnectionThreads;
begin
  TMain.Enabled := False;

  if Assigned(Hostmode) then
  begin
    FPConfig.HostmodeCommand := nil;
    Hostmode.Terminate;
    Hostmode.WaitFor;
    FreeAndNil(Hostmode);
  end;

  if Assigned(KISSmode) then
  begin
    KISSmode.Terminate;
    KISSmode.WaitFor;
    FreeAndNil(KISSmode);
  end;

  if Assigned(AGWClient) then
  begin
    AGWClient.Terminate;
    AGWClient.Disconnect;
    AGWClient.WaitFor;
    FreeAndNil(AGWClient);
  end;
end;

procedure TFMain.StartConnectionThreads;
begin
  StopConnectionThreads();
  if FPConfig.EnableKISS then
  begin
    KISSmode := TKISSmode.Create(@FPConfig);
    KISSmode.Start;
  end;

  if FPConfig.EnableTNC then
  begin
    Hostmode := THostmode.Create(@FPConfig);
    FPConfig.HostmodeCommand := @Hostmode.SendStringCommand;
    Hostmode.Start;
  end;

  if FPConfig.EnableAGW then
  begin
    AGWClient := TAGWPEClient.Create(@FPConfig);
    AGWClient.Start;
  end;
end;

procedure TFMain.ApplyRuntimeSettings;
var
  i, FontSize: Integer;
  NewMaxChannels: Byte;
begin
  if (FPreviousMaxChannels <> FPConfig.MaxChannels) and
    Assigned(TFConvers) and TFConvers.Visible then
  begin
    // FormClose uses MaxChannels to detach its channel controls.
    NewMaxChannels := FPConfig.MaxChannels;
    FPConfig.MaxChannels := FPreviousMaxChannels;
    try
      TFConvers.Close;
    finally
      FPConfig.MaxChannels := NewMaxChannels;
    end;
  end;

  FontSize := 11;
  if FPConfig.TerminalFontSize > 0 then
    FontSize := FPConfig.TerminalFontSize;

  Caption := Application.Title;
  if FPConfig.Callsign <> '' then
    Caption := Caption + ' - ' + FPConfig.Callsign;

  actEnableTNC.Checked := FPConfig.EnableTNC;
  actEnableTFKISS.Checked := FPConfig.EnableKISS;
  actEnableAGW.Checked := FPConfig.EnableAGW;
  TBFileUpload.Enabled := not FPConfig.EnableAGW;

  for i := 0 to MAX_CHANNEL do
  begin
    BBChannel[i].Visible := i <= FPConfig.MaxChannels;
    LMChannel[i].Visible := i <= FPConfig.MaxChannels;

    FPConfig.Channel[i].AnsiBBSFontSize := FontSize;
    FPConfig.Channel[i].Font.Color := FPConfig.TerminalFontColor;
    FPConfig.Channel[i].BackGroundColor := FPConfig.TerminalBGColor;
    FPConfig.Channel[i].TextBackground(FPConfig.TerminalBGColor);
    FPConfig.Channel[i].TextColor(FPConfig.TerminalFontColor);

    FPConfig.MTx[i].Font.Size := FontSize - 1;
  end;

  // Keep the monitor's intentionally distinct appearance.
  FPConfig.Channel[0].Font.Color := clGreen;
  FPConfig.Channel[0].Font.Size := FontSize - 2;
  FPConfig.Channel[0].TextBackground(clWhite);
  FPConfig.Channel[0].TextColor(clGreen);
  FPConfig.Channel[0].BackGroundColor := clWhite;

  if Assigned(TFConvers) and TFConvers.Visible then
    TFConvers.ApplyAppearance;

  if CurrentChannel > FPConfig.MaxChannels then
    BBChannel[0].Click;
end;

procedure TFMain.BeginConfigurationChange;
begin
  FPreviousMaxChannels := FPConfig.MaxChannels;
  StopConnectionThreads;
end;

procedure TFMain.ApplyConfiguration;
begin
  try
    SaveConfigToFile(@FPConfig);
  finally
    try
      ApplyRuntimeSettings;
      StartConnectionThreads;
    finally
      TMain.Enabled := True;
    end;
  end;
end;


procedure TFMain.FormHide(Sender: TObject);
begin
  if not IsClosing then
  begin
    FPConfig.MainX := FMain.Left;
    FPConfig.MainY := FMain.Top;

    FPConfig.MailX := FListMails.Left;
    FPConfig.MailY := FListMails.Top;

    FPConfig.ConversX := TFConvers.Left;
    FPConfig.ConversY := TFConvers.Top;
  end;
end;

{
  FormPaint

  because of a strange behaviore we have to recalculate the position
  of the label after Form repaint
}
procedure TFMain.FormPaint(Sender: TObject);
var
  i: byte;
  Lab: TLabel;
  Btn: TBitBtn;
  TextWidth: integer;
begin

  for i := 0 to FPConfig.MaxChannels do
  begin
    Lab := TLabel(Self.FindComponent('LMonitor' + IntToStr(i)));
    Btn := TBitBtn(Self.FindComponent('BBChannel' + IntToStr(i)));

    if (Assigned(Btn)) and (Assigned(Lab)) then
    begin
      TextWidth := Lab.Canvas.TextWidth(Lab.Caption);
      Lab.Left := Btn.Left + (Btn.Width - TextWidth) div 2;
    end;
  end;
end;

{
  EnableTNCClick

  Set FlexPacket into Hostmode for HW TNC's
}
procedure TFMain.EnableTNCClick(Sender: TObject);
begin
  BeginConfigurationChange;
  FPConfig.EnableKISS := False;
  FPConfig.EnableAGW := False;
  FPConfig.EnableTNC := True;
  TBFileUpload.Enabled := True;
  FPConfig.MaxChannels := 4;
  ApplyConfiguration;
end;

{
  EnableAGWClick

  Set FlexPacket into the AGW Mode
}
procedure TFMain.EnableAGWClick(Sender: TObject);
begin
  BeginConfigurationChange;
  FPConfig.EnableTNC := False;
  FPConfig.EnableKISS := False;
  FPConfig.EnableAGW := True;
  FPConfig.MaxChannels := 1;
  TBFileUpload.Enabled := False;
  ApplyConfiguration;
end;

procedure TFMain.EnableKISSClick(Sender: TObject);
begin
  BeginConfigurationChange;
  FPConfig.EnableTNC := False;
  FPConfig.EnableAGW := False;
  FPConfig.EnableKISS := True;
  FPConfig.MaxChannels := 4;
  ApplyConfiguration;
end;

procedure TFMain.FormShow(Sender: TObject);
var
  Callsigns: TStringList;
  i: integer;
  Item: TMenuItem;
begin
  if (FPConfig.MainX > 0) and (FPConfig.MainY > 0) then
  begin
    Left := FPConfig.MainX;
    Top := FPConfig.MainY;
  end;

  if (FPConfig.ConversX > 0) and (FPConfig.ConversY > 0) then
  begin
    TFConvers.Left := FPConfig.ConversX;
    TFConvers.Top := FPConfig.ConversY;
  end;

  if (FPConfig.MailX > 0) and (FPConfig.MailY > 0) then
  begin
    FListMails.Left := FPConfig.ConversX;
    FListMails.Top := FPConfig.ConversY;
  end;

  // Add Quickconnect to tray icon
  miQuickConnect.Clear;
  Callsigns := TFAdressbook.GetAllCallsigns('');

  for i := 0 to Callsigns.Count - 1 do
  begin
    Item := TMenuItem.Create(miQuickConnect);
    Item.Caption := Callsigns[i];
    Item.OnClick := @actQuickConnectExecute;
    miQuickConnect.Add(Item);
  end;

  // Progressbar for mail reading and downloading
  if not Assigned(ProgressBar) then
  begin
    ProgressBar := TProgressBar.Create(Self);
    ProgressBar.Parent := SBStatus;
    ProgressBar.Height := SBStatus.Height - 4;
    ProgressBar.Top := 3;
    ProgressBar.Width := Round(SBStatus.Panels[5].Width * 0.5);
    ProgressBar.Left := FMain.Width - SBStatus.Panels[5].Width - ProgressBar.Width + 10;
    ProgressBar.Smooth := True;
    ProgressBar.Position := 0;
    ProgressBar.Visible := False;
  end;

  actToggleIconSize.Checked := FPConfig.TerminalToolbarBig;

  if PSChannelSplitter.Position > PSChannelSplitter.Height then
    PSChannelSplitter.Position := PSChannelSplitter.Height div 2;

  if PSChannelSplitter.Position < 0 then
    PSChannelSplitter.Position := PSChannelSplitter.Height div 2;
end;



{
  ShowHideClick

  Try Icon Menu to show and hide the PR Window
}
procedure TFMain.MIShowHideClick(Sender: TObject);
begin
  if FMain.WindowState = wsMinimized then
  begin
    FMain.WindowState := wsNormal;
    FMain.Show;
  end
  else
  begin
    FMain.WindowState := wsMinimized;
    FMain.Hide;
  end;
end;

{
  MIGetAPRSMapClick

  Open then URL where the user can download APRS Map
}
procedure TFMain.MIGetAPRSMapClick(Sender: TObject);
begin
  if not OpenURL('https://github.com/andreaspeters/aprsmap') then
    ShowMessage('Could not open URL: https://github.com/andreaspeters/aprsmap');
end;

{
  MIGetTFKISSClick

  Open then URL where the user can download TFKISS
}
procedure TFMain.MIGetTFKISSClick(Sender: TObject);
begin
  if not OpenURL('https://github.com/andreaspeters/tfkiss') then
    ShowMessage('Could not open URL: https://github.com/andreaspeters/tfkiss');
end;

{
  MIGet7PlusClick

  Open then URL where the user can download 7plus
}
procedure TFMain.MIGet7PlusClick(Sender: TObject);
begin
  if not OpenURL('https://github.com/andreaspeters/7plus-gui') then
    ShowMessage('Could not open URL: https://github.com/andreaspeters/7plus-gui');
end;

{
  MIKissSettingsClick

  Open the TFKISS Settings Window
}
procedure TFMain.MIKissSettingsClick(Sender: TObject);
begin
  FKiss.SetConfig(@FPConfig);
  FKiss.Show;
end;

{
  MIAGWSettingsClick

  Open the AGW Settings Window
}
procedure TFMain.MIAGWSettingsClick(Sender: TObject);
begin
  FAGW.SetConfig(@FPConfig);
  FAGW.Show;
end;

{
  MovePairSplitter

  Save the new PairSplitter Position and change the MTx and PTx Size.
}
procedure TFMain.MovePairSplitter(Sender: TObject);
begin
  if not FResize and (PSChannelSplitter.Position <> OrigMTxHeight) then
  begin
    FPConfig.TerminalHeight := PSChannelSplitter.Position;
    OrigMTxHeight := PSChannelSplitter.Height - PSChannelSplitter.Position;
  end;
end;

{
  OpenTerminalSettings

  Action function to open the Terminal Settings.
}
procedure TFMain.OpenTerminalSettings(Sender: TObject);
begin
  TFTerminalSettings.SetConfig(@FPConfig);
  TFTerminalSettings.Show;
end;

{
  ResizeForm

  This procedure will calculate the current scale factor for the resize
  procedure in uresize.pas. It's used to resize all lazarus controll at a
  form.
}
procedure TFMain.ResizeForm(Sender: TObject);
begin
  FResize := True;
  try
    FPConfig.MainWidth := Width;
    FPConfig.MainHeight := Height;

    PSChannelSplitter.Position := PSChannelSplitter.Height - OrigMTxHeight;

    ProgressBar.Width := Round(FMain.Width * 0.08);
    ProgressBar.Left := FMain.Width - SBStatus.Panels[5].Width - ProgressBar.Width + 30;
  finally
    FResize := False;
  end;
end;

{
  actFileRestart

  Action procedure for the actFileRestart button in the Main Menu.
}
procedure TFMain.actFileRestartExecute(Sender: TObject);
begin
  SaveConfigToFile(@FPConfig);
  RestartApplication;
end;


procedure TFMain.ShowInfo(Sender: TObject);
begin
  TFInfo.Show;
end;

{
  OpenTNCSettings

  Action procedure to open the TNC settings.
}
procedure TFMain.OpenTNCSettings(Sender: TObject);
begin
  TFTNC.SetConfig(@FPConfig);
  TFTNC.Show;
end;

{
  OpenMyCallsign

  Action procedure to open the callsign settings.
}
procedure TFMain.OpenMyCallsign(Sender: TObject);
begin
  TFMyCallsign.SetConfig(@FPConfig);
  TFMyCallsign.Show;
end;

{
  SendCommand

  Action procedure for the TX Memo. If user hit the ESC
  key the line will be send as Command and not Data.
  If the user hit ENTER the current Memo line will be send.
}
procedure TFMain.SendCommand(Sender: TObject; var Key: char);
var
  y, x: integer;
begin
  if key = #13 then
  begin
    y := CurrentChannel;
    x := FPConfig.MTx[CurrentChannel].CaretPos.Y; // current cursor position
    if Length(FPConfig.MTx[CurrentChannel].Lines[x]) > 0 then
    begin
      if FPConfig.IsCommand[CurrentChannel] then
        SendStringCommand(y, 1, FPConfig.MTx[CurrentChannel].Lines[x])
      else
        SendStringCommand(y, 0, FPConfig.MTx[CurrentChannel].Lines[x]);
    end;
    FPConfig.IsCommand[CurrentChannel] := False;
    FPConfig.PTx[CurrentChannel].BevelColor := clForm;
  end;
end;

procedure TFMain.act7PlusClick(Sender: TObject);
var run: TProcess;
begin
  if not FileExists(FPConfig.Executable7Plus) then
  begin
    ShowMessage('7Plus GUI not found.');
    Exit;
  end;

  run := TProcess.Create(nil);
  try
    run.Executable := FPConfig.Executable7Plus;
    run.CurrentDirectory := FPConfig.Directory7Plus;

    run.Options := [poNoConsole, poDetached];
    run.Execute;
  finally
    run.Free;
  end;
end;

{
  TBAdressbookClick

  Toolbarbutton to open the Addressbook. The the QuickConnect property for
  the quickconnect button.
}
procedure TFMain.actOpenAdressbookClick(Sender: TObject);
begin
  if TFAdressbook.Showing then
    TFAdressbook.Hide
  else
    TFAdressbook.Show;
end;

{
  UploadFile

  Get the AutoBin string (ufileupload.pas) and send it to the other
  PR client.
}
procedure TFMain.UploadFile(Sender: TObject);
var
  FileUpload: TFFileUpload;
  Frame: TBytes;
  Protocol: TFileTransferProtocol;
begin
  if CurrentChannel = 0 then
  begin
    ShowMessage('No fileupload at the monitoring channel.');
    Exit;
  end;

  FileUpload := TFFileUpload(Sender);
  if Assigned(FileUpload) then
  begin
    Protocol := TFileTransferProtocol(FileUpload.CBProtocol.ItemIndex);
    FPConfig.Upload[CurrentChannel].Protocol := Protocol;
    case Protocol of
      ftpAutoBin:
        begin
          if Length(FileUpload.AutoBin) = 0 then Exit;
          SendStringCommand(CurrentChannel, 0, FileUpload.AutoBin);
        end;
      ftpYAPP, ftpYAPPC:
        begin
          Frame := YAPPEncodeSimple(yappSI);
          FPConfig.QueueData(CurrentChannel, Frame, False);
        end;
      ftpDIDADIT:
        begin
          SendStringCommand(CurrentChannel, 0, #13#10'#DIDADIT#'#13#10);
          Frame := DIDADITEncode(ddInfo,
            TEncoding.UTF8.GetBytes('FILENAME=' + ExtractFileName(FileUpload.FileName) + #13 +
              'SIZE=' + IntToStr(Length(FileUpload.Buffer)) + #13 +
              'BLOCKSIZE=256'#13 + 'VERSION=0.9.1'#13));
          FPConfig.QueueData(CurrentChannel, Frame, False);
        end;
    end;
    FPConfig.Upload[CurrentChannel].Enabled := True;
    FPConfig.Upload[CurrentChannel].Accepted := False;
    FPConfig.Upload[CurrentChannel].State := usWaitForOK;
    FPConfig.Upload[CurrentChannel].FileName := FileUpload.FileName;
    FPConfig.Upload[CurrentChannel].BytesSent := 0;
    FPConfig.Upload[CurrentChannel].Data := Copy(FileUpload.Buffer, 0,
      Length(FileUpload.Buffer));
    FPConfig.Upload[CurrentChannel].ProgressActive := False;
    FPConfig.TxStatusPending[CurrentChannel] := False;
    FPConfig.TxStatusLastRequest[CurrentChannel] := 0;
  end;
end;

{
  TBFileUploadClick

  Toolbarbutton to show the File Upload Dialog and set the FileName.
}
procedure TFMain.actFileUploadClick(Sender: TObject);
begin
  if ODFileUpload.Execute then
  begin
    FFileUpload.OnUpload := @UploadFile;
    FFileUpload.Filename := ODFileUpload.FileName;
    if FFileUpload.Showing then
      FFileUpload.Hide
    else
      FFileUpload.Show;
  end;
end;

procedure TFMain.TBMapClick(Sender: TObject);
var
  run: TProcess;
begin
  // Set Monitoring Mode
  if FPConfig.EnableTNC or FPConfig.EnableKISS then
    SendStringCommand(0, 1, 'M USIC');

  actSetExternalMode.Checked := True;
  ExternalMode := True;
  miSetExternalMode.Checked := True;

  if not Pipe.IsPipeExisting('flexpacketwritepipe') then
    Pipe.CreatePipe('flexpacketwritepipe');
  if not Pipe.IsPipeExisting('flexpacketreadpipe') then
    Pipe.CreatePipe('flexpacketreadpipe');

  if Pipe.Suspended then
    Pipe.Start;

  run := TProcess.Create(nil);
  try
    if not FileExists(FPConfig.ExecutableAPRSMap) then
    begin
      ShowMessage('APRS Map Executable does not exist. Please configure under Teminal Settings.');
      Exit;
    end;

    run.Executable := FPConfig.ExecutableAPRSMap;
    run.Options := run.Options;
    run.Execute;
  finally
    run.Free;
  end;
end;


{
  TMainTimer

  Loop to get updates from TNC/AGW.
}
procedure TFMain.TMainTimer(Sender: TObject);
var
  i: integer;
  PreviousBytesSent: Int64;
  Data: ansistring;
  BinaryData: TBytes;
begin
  for i := 0 to FPConfig.MaxChannels do
  begin
    // handle status information
    GetStatus(i);

    if FPConfig.EnableKISS then
      if not KISSmode.Connected then
        Exit;

    if FPConfig.EnableTNC then
      if not Hostmode.Connected then
        Exit;

    if FPConfig.EnableAGW then
      if not AGWClient.Connected then
        Exit;

    // if upload is activated for this channel and the upload is not Go7
    // then download the file.
    if i > 0 then
    begin
      BinaryData := ReadDataBuffer(i);
      if FPConfig.Download[i].Enabled and FPConfig.Download[i].Autobin then
        FFileUpload.FileDownload(BinaryData, i);
    end;

    // Read data from channel buffer
    Data := ReadChannelBuffer(i);

    if (i = 0) and (Length(Data) > 0) then
    begin
      AnalyzerRecordMonitor(Data, FPConfig.Callsign);
      if Assigned(FMHeard) then
        FMHeard.AddMonitorData(Data);
    end;

    // pipe to external software
    if ExternalMode then
    begin
      ForwardDataToPipe(Data, i);
      ReadDataFromPipe;
    end;

    // Process AutoBin control replies before sending the next data block.
    if Length(Data) > 0 then
      GetAutoBin(i, Data);

    // Send payload only after GetAutoBin accepted the peer's #OK#.
    if (i > 0) and FPConfig.Upload[i].Enabled and
       (FPConfig.Upload[i].State = usSend) then
    begin
      if CanSendData(i) then
      begin
        PreviousBytesSent := FPConfig.Upload[i].BytesSent;
        if FPConfig.EnableKISS then
          KISSmode.SendFile(i)
        else if FPConfig.EnableTNC then
          Hostmode.SendFile(i);
        if FPConfig.Upload[i].BytesSent > PreviousBytesSent then
        begin
          RequestDataStatus(i);
        end;
      end
      else if FPConfig.Upload[i].BytesSent > 0 then
        RequestDataStatus(i);
    end;

    FlushDataQueue(i);

    if Length(Data) <= 0 then
      Continue;

    if i > 0 then
    begin
      // Check Connection State
      CheckConnected(i, Data);
      CheckDisconnected(i, Data);

      CheckBBSType(i, Data);

      // Check if BayCom Password string was send
      GetBayCom(i, Data);

      // Check it's a mail
      StoreMail(i, Data);

      if (FPConfig.Download[i].Enabled) and (FPConfig.Download[i].Mail) then
        FFileUpload.FileDownload(Data, i);
    end;

    // handle aprs messages. APRS Messages can only be at the Monitoring Channel.
    //    if i = 0 then
    //      GetAPRSMessage(Data);

    // colorize text if channel is in convers mode
    if FPConfig.IsConvers[i] then
      Data := TFConvers.Convers(Data);

    if Length(Data) > 0 then
    begin
      AddTextToMemo(i, Data);
      FInternalCommands.HandleRemoteCommand(i, Data);
    end;
  end;
end;


{
  SetChannelButtonLabel

  This function will set the caption of the channel button labels. The caption
  will be centered under the buttons.
}
procedure TFMain.ShowHeard(Sender: TObject);
begin
  if Assigned(FMHeard) then
    FMHeard.Show;
end;

procedure TFMain.SetChannelButtonLabel(channel: byte; LabCap: string);
var
  i: byte;
  Lab: TLabel;
  Btn: TBitBtn;
  TextWidth: integer;
begin
  for i := 0 to FPConfig.MaxChannels do
  begin
    if FPConfig.IsConvers[i] then
      LabCap := 'Convers';

    if i = channel then
    begin
      Lab := TLabel(Self.FindComponent('LMonitor' + IntToStr(i)));
      Btn := TBitBtn(Self.FindComponent('BBChannel' + IntToStr(i)));

      if (Assigned(Btn)) and (Assigned(Lab)) then
      begin
        Lab.Caption := LabCap;
        TextWidth := Lab.Canvas.TextWidth(Lab.Caption);
        Lab.Left := Btn.Left + (Btn.Width - TextWidth) div 2;
      end;
    end;
  end;
end;

procedure TFMain.SetIncomingChannelColor(const Channel: byte);
var
  Btn: TBitBtn;
begin
  Btn := TBitBtn(Self.FindComponent('BBChannel' + IntToStr(Channel)));
  if Assigned(Btn) then
    Btn.Color := RGBToColor(255, 224, 224);
end;

procedure TFMain.ResetChannelButtonColor(const Channel: byte);
var
  Btn: TBitBtn;
begin
  Btn := TBitBtn(Self.FindComponent('BBChannel' + IntToStr(Channel)));
  if Assigned(Btn) then
    Btn.Color := ChannelButtonColor[Channel];
end;

{
  AddTextToMemo

  Replace basic ANSI Codes into TColor, and display it at the "Memo".
}
procedure TFMain.AddTextToMemo(const Channel: byte; const Data: ansistring);
var
  Memo: TCmdBoxCustom;
  Line: string;
begin
  Memo := FPConfig.Channel[Channel];

  Line := StringReplace(Data, #13#10, #10, [rfReplaceAll]);  // Windows → Unix
  Line := StringReplace(Line, #13, #10, [rfReplaceAll]);     // Mac Classic → Unix
  Line := StringReplace(Line, #10, #13#10, [rfReplaceAll]);  // Unix → systemabhängig

  Memo.Write(Line);
end;

{
  SendByteCommand

  Send "Data" as array of Byte into "Channel". "Code" will define if it's data
  or command for the TNC.
  Bye transfer is not supported in AGW.
}
procedure TFMain.SendByteCommand(const Channel, Code: byte; const Data: TBytes);
begin
  if Code = 0 then
  begin
    QueueData(Channel, Data);
    Exit;
  end;
  if FPConfig.EnableKISS then
    KISSmode.SendByteCommand(Channel, Code, Data);
  if (FPConfig.EnableTNC) and (Length(Data) > 0) then
    Hostmode.SendByteCommand(Channel, Code, Data);
end;

{
  SendStringCommand

  Send "Command" as String into "Channel". "Code" will define if it's data or
  a command for the TNC.
  In AGW Mode, Channel can only be 0.
}
procedure TFMain.SendStringCommand(const Channel, Code: byte; const Command: string);
var
  cmd: string;
begin
  cmd := Command;
  if Code = 1 then
  begin
    cmd := UpperCase(Command);
    if SameText(Copy(cmd, 1, 2), 'C ') then
      FPConfig.LocalConnection[Channel] := True;
    if SameText(Copy(cmd, 1, 1), 'D') then
      FPConfig.LocalConnection[Channel] := False;
  end;

  case Code of
    1: AddTextToMemo(Channel, #27'[96m' + cmd + #13#10#27'[0m');
    0: AddTextToMemo(Channel, #27'[32m' + cmd + #13#10#27'[0m');
  end;

  SendTransportString(Channel, Code, cmd);
end;

procedure TFMain.SendTransportString(const Channel, Code: byte;
  const Data: String);
begin
  if Data = '' then
    Exit;

  if Code = 0 then
  begin
    QueueData(Channel, TEncoding.UTF8.GetBytes(UTF8Decode(Data)), True);
    Exit;
  end;

  if FPConfig.EnableKISS then
    KISSmode.SendStringCommand(Channel, Code, Data);
  if FPConfig.EnableTNC then
    Hostmode.SendStringCommand(Channel, Code, Data);
  if FPConfig.EnableAGW then
    AGWClient.SendStringCommand(0, Code, Data);
end;

procedure TFMain.SendTerminalData(const Channel: byte;
  const Data: RawByteString);
var
  Bytes: TBytes;
begin
  if Length(Data) = 0 then
    Exit;

  SetLength(Bytes, Length(Data));
  Move(Data[1], Bytes[0], Length(Data));

  QueueData(Channel, Bytes);
  if FPConfig.EnableAGW then
    AGWClient.SendStringCommand(0, 0, Data, False);
end;

procedure TFMain.TerminalInput(Sender: TObject; const Data: RawByteString);
var
  Channel: byte;
begin
  for Channel := 0 to FPConfig.MaxChannels do
    if Sender = FPConfig.Channel[Channel] then
    begin
      SendTerminalData(Channel, Data);
      Exit;
    end;
end;

{
  ReadChannelBuffer

  Return the String of "Channel". These Buffer will hold all AX25 ASCII data
  that we want to display.
}
function TFMain.ReadChannelBuffer(const Channel: byte): ansistring;
var
  Data, Line: ansistring;
  p: integer;
  NowTick: QWord;
begin
  Result := '';
  Data := '';
  Line := '';

  if FPConfig.EnableKISS then
  begin
    Data := KISSmode.ChannelBuffer[Channel];
    KISSmode.ChannelBuffer[Channel] := '';
  end
  else if FPConfig.EnableTNC then
  begin
    Data := Hostmode.ChannelBuffer[Channel];
    Hostmode.ChannelBuffer[Channel] := '';
  end
  else if FPConfig.EnableAGW then
  begin
    Data := AGWClient.ChannelBuffer[Channel];
    AGWClient.ChannelBuffer[Channel] := '';
  end;

  NowTick := GetTickCount64;

  if Data <> '' then
  begin
    Data := NormalizeString(Data);
    ChannelPartial[Channel] := ChannelPartial[Channel] + Data;
    ChannelLastData[Channel] := NowTick;
  end;

  // CRLF
  while True do
  begin
    p := Pos(#13#10, ChannelPartial[Channel]);
    if p = 0 then
      Break;

    Line := Copy(ChannelPartial[Channel], 1, p - 1);
    Delete(ChannelPartial[Channel], 1, p + 1);

    Result := Result + Line + #13#10;
  end;

  // KISS can deliver control words without a trailing CR. Do not wait for
  // the general five-second partial-line fallback before handling them.
  if (Result = '') and (Trim(ChannelPartial[Channel]) = '#OK#') then
  begin
    Result := ChannelPartial[Channel];
    ChannelPartial[Channel] := '';
  end
  else if (Result = '') and (Trim(ChannelPartial[Channel]) = '#ABORT#') then
  begin
    Result := ChannelPartial[Channel];
    ChannelPartial[Channel] := '';
  end
  else if (Result = '') and (Pos('#BIN#', UpperCase(Trim(ChannelPartial[Channel]))) = 1) and
          (Pos('?#', ChannelPartial[Channel]) > 0) then
  begin
    Result := ChannelPartial[Channel];
    ChannelPartial[Channel] := '';
  end;

  // Fallback: Partial after 'n Seconds without CRLF
  if (ChannelPartial[Channel] <> '') and
    (NowTick - ChannelLastData[Channel] >= 5000) then
  begin
    Result := Result + ChannelPartial[Channel];
    ChannelPartial[Channel] := '';
  end;
end;

function TFMain.CanSendData(const Channel: byte): Boolean;
var
  Status: TStatusLine;
begin
  Result := False;
  // Monitor channel 0 is stateless: it has no transmit-window status and
  // must not wait for G/L polling before accepting another data frame.
  if Channel = 0 then
    Exit(True);

  if FPConfig.TxStatusPending[Channel] then
    Exit;

  if not FPConfig.TxDataHasSent[Channel] then
    Exit(True);

  if FPConfig.EnableTNC then
    Status := Hostmode.ChannelStatus[Channel]
  else if FPConfig.EnableKISS then
    Status := KISSmode.ChannelStatus[Channel]
  else
    Exit;

  Result := (StrToIntDef(Trim(Status[2]), -1) = 0) and
    (StrToIntDef(Trim(Status[3]), -1) = 0) and
    (StrToIntDef(Trim(Status[4]), -1) = 0);
end;

procedure TFMain.RequestDataStatus(const Channel: byte);
var
  NowTick: QWord;
begin
  // Channel 0 does not support transmit-status polling.
  if Channel = 0 then
    Exit;

  if FPConfig.TxStatusPending[Channel] then
    Exit;
  NowTick := GetTickCount64;
  if (NowTick - FPConfig.TxStatusLastRequest[Channel]) < 250 then
    Exit;
  FPConfig.TxStatusLastRequest[Channel] := NowTick;
  FPConfig.TxStatusPending[Channel] := True;
  if FPConfig.EnableKISS then
    KISSmode.SendL
  else if FPConfig.EnableTNC then
    Hostmode.SendL;
end;

procedure TFMain.QueueData(const Channel: byte; const Data: TBytes;
  const AppendCR: Boolean);
var
  Offset: Integer;
  QueuedData: TBytes;
begin
  if (Length(Data) = 0) or (Channel > FPConfig.MaxChannels) then
    Exit;
  QueuedData := Data;
  if AppendCR then
  begin
    SetLength(QueuedData, Length(QueuedData) + 1);
    QueuedData[High(QueuedData)] := 13;
  end;
  Offset := Length(FPConfig.TxDataQueue[Channel]);
  SetLength(FPConfig.TxDataQueue[Channel], Offset + Length(QueuedData));
  Move(QueuedData[0], FPConfig.TxDataQueue[Channel][Offset], Length(QueuedData));
  FlushDataQueue(Channel);
end;

procedure TFMain.ResetDataTransmission(const Channel: byte);
begin
  if FPConfig.Upload[Channel].ProgressActive and
     Assigned(FPConfig.Channel[Channel]) then
    FPConfig.Channel[Channel].Write(#27'[u'#27'[2K');
  SetLength(FPConfig.TxDataQueue[Channel], 0);
  FPConfig.TxDataHasSent[Channel] := False;
  FPConfig.TxStatusPending[Channel] := False;
  FPConfig.TxStatusLastRequest[Channel] := 0;
  FPConfig.Upload[Channel].ProgressActive := False;
end;

procedure TFMain.AbortDataTransmission(const Channel: byte);
begin
  ResetDataTransmission(Channel);
  FPConfig.Upload[Channel].Enabled := False;
  FPConfig.Upload[Channel].Accepted := False;
  FPConfig.Upload[Channel].State := usAbort;
  SetLength(FPConfig.Upload[Channel].Data, 0);
  FPConfig.Upload[Channel].BytesSent := 0;
end;

procedure TFMain.FlushDataQueue(const Channel: byte);
const
  MaxDataSize = 32;
var
  Data: TBytes;
  Count: Integer;
begin
  if Length(FPConfig.TxDataQueue[Channel]) = 0 then
    Exit;
  if not CanSendData(Channel) then
  begin
    RequestDataStatus(Channel);
    Exit;
  end;

  Count := Length(FPConfig.TxDataQueue[Channel]);
  if Count > MaxDataSize then
    Count := MaxDataSize;
  SetLength(Data, Count);
  Move(FPConfig.TxDataQueue[Channel][0], Data[0], Count);
  if FPConfig.EnableKISS then
    KISSmode.SendByteCommand(Channel, 0, Data, False)
  else if FPConfig.EnableTNC then
    Hostmode.SendByteCommand(Channel, 0, Data, False);
  Delete(FPConfig.TxDataQueue[Channel], 0, Count);
  FPConfig.TxDataHasSent[Channel] := True;
  if Channel > 0 then
    RequestDataStatus(Channel);
end;

{
  ReadDataBuffer

  Return the Byte Buffer of "Channel" as Byte Array. These is only important
  for fileuploads.
}
function TFMain.ReadDataBuffer(const Channel: byte): TBytes;
begin
  Result := TBytes.Create;
  SetLength(Result, 0);
  if FPConfig.EnableTNC then
  begin
    Result := Hostmode.ChannelByteData[Channel];
    SetLength(Hostmode.ChannelByteData[Channel], 0);
  end;
  if FPConfig.EnableKISS then
  begin
    Result := KISSmode.ChannelByteData[Channel];
    SetLength(KISSmode.ChannelByteData[Channel], 0);
  end;
end;

{
  GetAutoBin

  Check if "Data" in "Channel" is an AutoBin message. If it's so, prepare
  downloading or uploading.
}
function IsYAPPTransferHeader(const Frame: TBytes): Boolean;
var
  PayloadLength, I, FirstNul, SecondNul: Integer;
begin
  Result := False;
  if (Length(Frame) < 4) or (Frame[0] <> YAPP_SOH) then
    Exit;
  PayloadLength := Frame[1];
  if Length(Frame) <> PayloadLength + 2 then
    Exit;

  FirstNul := -1;
  for I := 2 to Length(Frame) - 1 do
    if Frame[I] = 0 then
    begin
      FirstNul := I;
      Break;
    end;
  if (FirstNul <= 2) or (FirstNul >= Length(Frame) - 1) then
    Exit;

  SecondNul := -1;
  for I := FirstNul + 1 to Length(Frame) - 1 do
    if Frame[I] = 0 then
    begin
      SecondNul := I;
      Break;
    end;
  if (SecondNul <= FirstNul + 1) or (SecondNul <> Length(Frame) - 1) then
    Exit;

  for I := FirstNul + 1 to SecondNul - 1 do
    if not (Frame[I] in [Ord('0')..Ord('9')]) then
      Exit;
  Result := True;
end;

function IsDIDADITFrame(const Frame: TBytes; out Raw: TBytes): Boolean;
begin
  Result := (Length(Frame) >= 2) and
    (Frame[0] = DIDADIT_FEND) and
    (Frame[Length(Frame) - 1] = DIDADIT_FEND);
  if not Result then
  begin
    SetLength(Raw, 0);
    Exit;
  end;
  Raw := DIDADITUnstuff(Frame);
  Result := Length(Raw) >= 3;
end;

procedure TFMain.GetAutoBin(const Channel: byte; const Data: string);
var
  AutoBin: TStrings;
  ParsedData: String;
  FileSize, FileCRC: Integer;
  RawData: TBytes;
  YAPPReply: TYAPPDecoded;
  DType: TDIDADITType;
  DData: TBytes;
  Stream: TFileStream;
  HeaderText: String;
  Sep: Integer;
  Written: Integer;
  InfoLines: TStringList;
  InfoLine: String;
  InfoPos: Integer;
  DIDADITRaw: TBytes;
  DIDADITFrame: Boolean;
  HasDIDADITFileName: Boolean;
  HasDIDADITSize: Boolean;
begin
  if (Length(Data) = 0) or (Channel = 0) then
    Exit;

  if not Assigned(FFileUpload) then
    Exit;

  SetLength(RawData, Length(Data));
  if Length(Data) > 0 then Move(Data[1], RawData[0], Length(Data));
  DIDADITFrame := IsDIDADITFrame(RawData, DIDADITRaw);

  if (Length(RawData) > 0) and
     (IsYAPPTransferHeader(RawData) or
      (FPConfig.Download[Channel].Enabled and
       (FPConfig.Download[Channel].Protocol in [ftpYAPP, ftpYAPPC]) and
       (RawData[0] in [YAPP_STX, YAPP_ETX, YAPP_EOT])) or
      (DIDADITFrame and
       ((Length(DIDADITRaw) > 0) and
        ((DIDADITRaw[0] = Ord(ddInfo)) or
         (FPConfig.Download[Channel].Enabled and
          (FPConfig.Download[Channel].Protocol = ftpDIDADIT)))))) and
     (not FPConfig.Upload[Channel].Enabled) then
  begin
    if RawData[0] in [YAPP_SOH, YAPP_STX, YAPP_ETX, YAPP_EOT] then
    begin
      YAPPReply := YAPPDecode(RawData);
      case YAPPReply.PacketType of
        yappHD:
          begin
            Sep := 0; while (Sep < Length(YAPPReply.Payload)) and
              (YAPPReply.Payload[Sep] <> 0) do Inc(Sep);
            HeaderText := BytesToRawString(YAPPReply.Payload);
            if Sep < Length(YAPPReply.Payload) then
            begin
              FPConfig.Download[Channel] := FFileUpload.Default;
              FPConfig.Download[Channel].Protocol := ftpYAPP;
              FPConfig.Download[Channel].FileName := Copy(HeaderText, 1, Sep);
              FPConfig.Download[Channel].FileSize := StrToIntDef(
                Copy(HeaderText, Sep + 2, MaxInt), 0);
              FPConfig.Download[Channel].TempFileName :=
                GetTempFileName(FPConfig.DirectoryAutoBin, 'yapp');
              FPConfig.Download[Channel].Enabled := True;
              SendByteCommand(Channel, 0, YAPPEncodeAck(1));
            end;
          end;
        yappDT:
          if FPConfig.Download[Channel].Enabled then
          begin
            if (FPConfig.Download[Channel].Protocol = ftpYAPP) and
               (Length(RawData) = RawData[1] + 3) then
            begin
              if not YAPPCVerify(YAPPReply.Payload, RawData[Length(RawData)-1]) then
              begin
                SendByteCommand(Channel, 0, YAPPEncodeAbort(nil));
                FPConfig.Download[Channel].Enabled := False;
                Exit;
              end;
              FPConfig.Download[Channel].Protocol := ftpYAPPC;
            end;
            Stream := TFileStream.Create(FPConfig.Download[Channel].TempFileName,
              fmOpenReadWrite or fmCreate);
            try
              Stream.Position := FPConfig.Download[Channel].BytesReceived;
              if Length(YAPPReply.Payload) > 0 then
                Stream.WriteBuffer(YAPPReply.Payload[0], Length(YAPPReply.Payload));
              Inc(FPConfig.Download[Channel].BytesReceived,
                Length(YAPPReply.Payload));
            finally
              Stream.Free;
            end;
          end;
        yappEF: SendByteCommand(Channel, 0, YAPPEncodeAck(3));
        yappET: begin
          SendByteCommand(Channel, 0, YAPPEncodeAck(4));
          if Length(FPConfig.Download[Channel].FileName) > 0 then
            RenameFile(FPConfig.Download[Channel].TempFileName,
              FPConfig.DirectoryAutoBin + DirectorySeparator +
              ExtractFileName(FPConfig.Download[Channel].FileName));
          FPConfig.Download[Channel].Enabled := False;
        end;
      end;
    end
    else if DIDADITDecode(RawData, DType, DData) then
    begin
      if DType = ddInfo then
      begin
        InfoLines := TStringList.Create;
        try
          InfoLines.Text := BytesToRawString(DData);
          HasDIDADITFileName := False;
          HasDIDADITSize := False;
          FPConfig.Download[Channel] := FFileUpload.Default;
          FPConfig.Download[Channel].Protocol := ftpDIDADIT;
          for InfoLine in InfoLines do
          begin
            InfoPos := Pos('=', InfoLine);
            if InfoPos > 0 then
              case UpperCase(Copy(InfoLine, 1, InfoPos - 1)) of
                'FILENAME': FPConfig.Download[Channel].FileName :=
                  Copy(InfoLine, InfoPos + 1, MaxInt);
                'SIZE': FPConfig.Download[Channel].FileSize :=
                  StrToIntDef(Copy(InfoLine, InfoPos + 1, MaxInt), 0);
              end;
          end;
          HasDIDADITFileName := FPConfig.Download[Channel].FileName <> '';
          HasDIDADITSize := InfoLines.IndexOfName('SIZE') >= 0;
          if HasDIDADITFileName and HasDIDADITSize then
          begin
            FPConfig.Download[Channel].TempFileName :=
              GetTempFileName(FPConfig.DirectoryAutoBin, 'dida');
            FPConfig.Download[Channel].Enabled := True;
            SendByteCommand(Channel, 0, DIDADITEncode(ddStart, nil));
          end;
        finally
          InfoLines.Free;
        end;
      end
      else if DType = ddData then
      begin
        if not FPConfig.Download[Channel].Enabled then
        begin
          FPConfig.Download[Channel] := FFileUpload.Default;
          FPConfig.Download[Channel].Protocol := ftpDIDADIT;
          FPConfig.Download[Channel].TempFileName :=
            GetTempFileName(FPConfig.DirectoryAutoBin, 'dida');
          FPConfig.Download[Channel].Enabled := True;
        end;
        if Length(DData) >= 6 then
        begin
          Written := (DData[4] shl 8) or DData[5];
          Stream := TFileStream.Create(FPConfig.Download[Channel].TempFileName,
            fmOpenReadWrite or fmCreate);
          try
            Stream.Position := (DData[0] shl 24) or (DData[1] shl 16) or
              (DData[2] shl 8) or DData[3];
            if (FPConfig.Download[Channel].FileSize > 0) and
               (Stream.Position + Written > FPConfig.Download[Channel].FileSize) then
              Written := FPConfig.Download[Channel].FileSize - Stream.Position;
            if Written > 0 then Stream.WriteBuffer(DData[6], Written);
          finally
            Stream.Free;
          end;
        end;
      end
      else if DType = ddFin then
      begin
        if (FPConfig.Download[Channel].FileSize > 0) and
           (FPConfig.Download[Channel].BytesReceived <
            FPConfig.Download[Channel].FileSize) then
        begin
          SetLength(DData, 6);
          DData[0] := (FPConfig.Download[Channel].BytesReceived shr 24) and $FF;
          DData[1] := (FPConfig.Download[Channel].BytesReceived shr 16) and $FF;
          DData[2] := (FPConfig.Download[Channel].BytesReceived shr 8) and $FF;
          DData[3] := FPConfig.Download[Channel].BytesReceived and $FF;
          DData[4] := ((FPConfig.Download[Channel].FileSize -
            FPConfig.Download[Channel].BytesReceived) shr 8) and $FF;
          DData[5] := (FPConfig.Download[Channel].FileSize -
            FPConfig.Download[Channel].BytesReceived) and $FF;
          SendByteCommand(Channel, 0, DIDADITEncode(ddReq, DData));
        end
        else
        begin
          SendByteCommand(Channel, 0, DIDADITEncode(ddFinAck, nil));
          if Length(FPConfig.Download[Channel].FileName) > 0 then
            RenameFile(FPConfig.Download[Channel].TempFileName,
              FPConfig.DirectoryAutoBin + DirectorySeparator +
              ExtractFileName(FPConfig.Download[Channel].FileName));
          FPConfig.Download[Channel].Enabled := False;
        end;
      end;
    end;
    Exit;
  end;

  if FPConfig.Upload[Channel].Enabled and
     (FPConfig.Upload[Channel].Protocol <> ftpAutoBin) then
  begin

    if FPConfig.Upload[Channel].Protocol in [ftpYAPP, ftpYAPPC] then
    begin
      YAPPReply := YAPPDecode(RawData);
      if YAPPReply.PacketType in [yappRR, yappRF, yappRT] then
      begin
        FPConfig.Upload[Channel].Accepted := True;
        FPConfig.Upload[Channel].State := usSend;
      end
      else if YAPPReply.PacketType = yappCN then
        AbortDataTransmission(Channel);
    end
    else if (FPConfig.Upload[Channel].Protocol = ftpDIDADIT) and
            DIDADITDecode(RawData, DType, DData) and
            (DType = ddStart) then
    begin
      FPConfig.Upload[Channel].Accepted := True;
      FPConfig.Upload[Channel].State := usSend;
    end;
    if (FPConfig.Upload[Channel].Protocol = ftpDIDADIT) and
       DIDADITDecode(RawData, DType, DData) and (DType = ddReq) and
       (Length(DData) >= 6) then
    begin
      FPConfig.Upload[Channel].BytesSent :=
        (DData[0] shl 24) or (DData[1] shl 16) or
        (DData[2] shl 8) or DData[3];
      FPConfig.Upload[Channel].Accepted := True;
      FPConfig.Upload[Channel].State := usSend;
    end;
    if (FPConfig.Upload[Channel].Protocol = ftpDIDADIT) and
       DIDADITDecode(RawData, DType, DData) and (DType = ddFinAck) then
      AbortDataTransmission(Channel);
    Exit;
  end;

  if FPConfig.Upload[Channel].Enabled and
     ((Pos('REJ', UpperCase(Data)) > 0) or
      (Pos('RNR', UpperCase(Data)) > 0)) then
  begin
    AbortDataTransmission(Channel);
    Exit;
  end;

  if (AutoBinControlPartial[Channel] = '') and
     (Copy(Trim(RemoveANSICodes(Data)), 1, 1) <> '#') then
    Exit;

  ParsedData := RemoveANSICodes(AutoBinControlPartial[Channel] + Data);
  if Pos(#13, ParsedData) > 0 then
  begin
    AutoBinControlPartial[Channel] :=
      Copy(ParsedData, Pos(#13, ParsedData) + 1, MaxInt);
    ParsedData := Copy(ParsedData, 1, Pos(#13, ParsedData) - 1);
  end
  else if (Trim(ParsedData) <> '#OK#') and
          (Trim(ParsedData) <> '#ABORT#') and
          ((Pos('#BIN#', UpperCase(ParsedData)) = 1) and
           (Pos('?#', ParsedData) = 0)) then
  begin
    AutoBinControlPartial[Channel] := ParsedData;
    Exit;
  end
  else
    AutoBinControlPartial[Channel] := '';

  // A link-level reject/not-ready response must stop AutoBin immediately.
  // It is handled before the next timer-driven payload block is queued.
  if FPConfig.Upload[Channel].Enabled and
     ((Pos('REJ', UpperCase(ParsedData)) > 0) or
      (Pos('RNR', UpperCase(ParsedData)) > 0)) then
  begin
    {$IFDEF AUTOBIN_TRACE}
    writeln('AutoBin CH ', Channel, ' link flow-control error: ', ParsedData);
    {$ENDIF}
    AbortDataTransmission(Channel);
    Exit;
  end;

  // Check if the message is an AutoBin command
  AutoBin := FFileUpload.IsAutobin(Trim(ParsedData));
  case AutoBin[0] of
    'BIN': // Someone want to send a file to me
    begin
      if (AutoBin.Count < 5) or
         (AutoBin[4] = '') or
         (not TryStrToInt(AutoBin[1], FileSize)) or
         (not TryStrToInt(AutoBin[2], FileCRC)) or
         (FileSize < 0) or (FileCRC < 0) or (FileCRC > $FFFF) then
      begin
        SendStringCommand(Channel, 0, '#ABORT#');
        Exit;
      end;
      if MessageDlg('Do you want to accept the file upload ' + AutoBin[4] + ' ?',
        mtConfirmation, [mbYes, mbNo], 0) = mrYes then
      begin
        SendStringCommand(Channel, 0, '#OK#');
        FPConfig.Download[Channel].Enabled := True;
        FPConfig.Download[Channel].FileSize := FileSize;
        FPConfig.Download[Channel].FileCRC := FileCRC;
        FPConfig.Download[Channel].FileName := ExtractFileName(AutoBin[4]);
        FPConfig.Download[Channel].TempFileName :=
          GetTempFileName(FPConfig.DirectoryAutoBin, 'part');
        FPConfig.Download[Channel].TransferStartTick := GetTickCount64;

        FPConfig.Download[Channel].AutoBin := True;
      end
      else
        SendStringCommand(Channel, 0, '#ABORT#');
    end;
    'OK': // Got OK, we can send the file
    begin
      if FPConfig.Upload[Channel].Enabled then
      begin
        FPConfig.Upload[Channel].Accepted := True;
        FPConfig.Upload[Channel].State := usSend;
        {$IFDEF AUTOBIN_TRACE}
        writeln('AutoBin CH ', Channel, ' accepted');
        {$ENDIF}
      end;
    end;
    'ABORT':
    begin
      FPConfig.Upload[Channel].Enabled := False;
      FPConfig.Upload[Channel].Accepted := False;
      FPConfig.Upload[Channel].State := usAbort;
      SetLength(FPConfig.Upload[Channel].Data, 0);
      FPConfig.Upload[Channel].BytesSent := 0;
    end;
  end;
end;

procedure TFMain.CheckBBSType(const Channel: byte; const Data: ansistring);
begin
  if FPConfig.ConnectInfo[Channel].OpenBCM or FPConfig.ConnectInfo[Channel].LinBPQ then
    Exit;

  if (Pos('OpenBCM V', Data) > 0) then
  begin
    FPConfig.ConnectInfo[Channel].OpenBCM := True;
    SBStatus.Panels[6].Text := 'BCM';
  end;

  if (Pos('[BPQ', Data) > 0) then
  begin
    FPConfig.ConnectInfo[Channel].LinBPQ := True;
    SBStatus.Panels[6].Text := 'BPQ';
  end;

end;

{
  StripMailANSI

  RemoveANSICodes() in utypes ends the sequence at the '[' of a CSI sequence,
  leaving e.g. '34m' in front of the callsign. Strip CSI sequences properly so
  the regex group 1 stays the real callsign.
}
function StripMailANSI(const S: ansistring): ansistring;
var
  i: Integer;
  InEsc, AfterBracket: Boolean;
begin
  Result := '';
  InEsc := False;
  AfterBracket := False;
  for i := 1 to Length(S) do
  begin
    if S[i] = #27 then
    begin
      InEsc := True;
      AfterBracket := False;
    end
    else if InEsc then
    begin
      if AfterBracket then
      begin
        if (S[i] >= '@') and (S[i] <= '~') then InEsc := False;
      end
      else if S[i] = '[' then
        AfterBracket := True
      else if (S[i] >= '@') and (S[i] <= '~') then
        InEsc := False;
    end
    else
      Result := Result + S[i];
  end;
end;

{
  MailHeaderInData

  Search every line of the drained chunk for a mail header. RemoveNonPrintable()
  removes CR/LF as well, so an anchored regex on the cleaned whole chunk can
  only ever match a header at position 1. The next mail usually starts after
  trailing lines of the previous mail or a BBS prompt, i.e. inside the chunk.
}
function MailHeaderInData(const Data: ansistring; Regex: TRegExpr): Boolean;
var
  LineStart, LineEnd: Integer;
  LineText: ansistring;
begin
  Result := False;
  LineStart := 1;
  while LineStart <= Length(Data) do
  begin
    LineEnd := LineStart;
    while (LineEnd <= Length(Data)) and (Data[LineEnd] <> #13) and
          (Data[LineEnd] <> #10) do
      Inc(LineEnd);

    LineText := RemoveNonPrintable(StripMailANSI(
      Copy(Data, LineStart, LineEnd - LineStart)));
    if Regex.Exec(LineText) then
      Exit(True);

    LineStart := LineEnd;
    while (LineStart <= Length(Data)) and
          ((Data[LineStart] = #13) or (Data[LineStart] = #10)) do
      Inc(LineStart);
  end;
end;

{
  StoreMail

  Check if "Data" in "Channel" is a mail message. If it's so, store it
  for later reading
}
procedure TFMain.StoreMail(const Channel: byte; const Data: ansistring);
var
  Regex: TRegExpr;
  AText, FName: ansistring;
begin
  if (Length(Data) = 0) or (Channel = 0) then
    Exit;

  AText := RemoveNonPrintable(Data);

  // For OpenBCM BBS

  // DB0APK > DC6AP    01.11.25 00:00z 26 Lines 1114 Bytes #999 (0) @ DB0APK.#SLH.DE
  // MID : 1BZDB0APK001
  // Read: DC6AP
  // Subj: Monthly sysinfo from DB0APK
  // Path: DB0APK
  // Sent: 251101/0000z @:DB0APK.#SLH.DEU.EU [OpenBCM] obcm?????
  // From: DB0APK @ DB0APK.#SLH.DEU.EU
  // To:   DC6AP @ DB0APK.#SLH.DEU.EU
  // X-Info: This message was generated automatically
  if FPConfig.ConnectInfo[Channel].OpenBCM then
  begin
    Regex := TRegExpr.Create;
    Regex.Expression :=
      '^(\S+).*>.*(\S+).*(\d{2}\.\d{2}\.\d{2}) (\d{2}:\d{2}z) (\d+) Lines (\d+) Bytes.*';
    Regex.ModifierI := True;

    // Do not match against RemoveNonPrintable(Data): that removes CR/LF, so
    // the '^' anchor would only ever see a header at position 1 of the chunk.
    if MailHeaderInData(Data, Regex) then
    begin
      // if the download is already enabled, then the prev download
      // has lesser lines as the header said. maybe the file is unfinished.
      // We move that one and start the new download.
      // The User can clean it up in the mail overview.
      if FPConfig.Download[Channel].Enabled then
      begin
        FName := FPConfig.DirectoryMail + DirectorySeparator +
          FPConfig.Download[Channel].FileName;
        RenameFile(FPConfig.Download[Channel].TempFileName, FName);
      end;

      FPConfig.Download[Channel] := FFileUpload.Default;
      FPConfig.Download[Channel].Enabled := True;
      FPConfig.Download[Channel].Mail := True;
      FPConfig.Download[Channel].FileSize := StrToInt(Regex.Match[6]);
      FPConfig.Download[Channel].Lines := StrToInt(Regex.Match[5]);
      FPConfig.Download[Channel].TempFileName :=
        GetTempFileName(FPConfig.DirectoryMail, 'part');
      FPConfig.Download[Channel].FileName :=
        md5print(md5string(Regex.Match[1] + Regex.Match[2] +
        Regex.Match[3] + Regex.Match[4] + Regex.Match[5] +
        Regex.Match[6] + TimeToStr(Now)));
    end;
    Exit;
  end;

  // For LinBPQ BBS

  // From: MM0UHR@MM0UHR.MM0UHR.#77.GBR.EURO
  // To: ALL
  // Type/Status: B$
  // Date/Time: 05-Nov 15:41Z
  // Bid: 9920_MM0UHR
  // Title: Brandmeister TG 235419 Packet Net - 2025-11-04

  // Body: 2893
  if FPConfig.ConnectInfo[Channel].LinBPQ then
  begin
    if Pos('From:', AText) > 0 then
    begin
      // if the download is already enabled, then the prev download
      // has lesser lines as the header said. maybe the file is unfinished.
      // We move that one and start the new download.
      // The User can clean it up in the mail overview.
      if FPConfig.Download[Channel].Enabled then
      begin
        FName := FPConfig.DirectoryMail + DirectorySeparator +
          FPConfig.Download[Channel].FileName;
        RenameFile(FPConfig.Download[Channel].TempFileName, FName);
      end;

      FPConfig.Download[Channel] := FFileUpload.Default;
      FPConfig.Download[Channel].Enabled := True;
      FPConfig.Download[Channel].Mail := True;
      FPConfig.Download[Channel].FileSize := 10000; // temp filesize
      FPConfig.Download[Channel].TempFileName :=
        GetTempFileName(FPConfig.DirectoryMail, 'part');
      FPConfig.Download[Channel].FileName :=
        md5print(md5string(TimeToStr(Now)));
    end;

    Regex := TRegExpr.Create;
    Regex.Expression := 'Body: (\d*)';
    Regex.ModifierI := True;

    if Regex.Exec(Data) then
      FPConfig.Download[Channel].FileSize := StrToInt(Regex.Match[1]);

  end;
end;

{
  ForwardDataToPipe

  Forward Data to a pipe for external use
}
procedure TFMain.ForwardDataToPipe(const Data: string; Channel: byte);
var
  msg: string;
begin
  if (Length(Data) <= 0) then
    Exit;

  // Channel Nr in FP | Message as Base64
  msg := Format('%d|%s', [Channel, EncodeStringBase64(Data)]);
  Pipe.WriteToPipe(msg);
end;

{
  ReadDataFromPipe

  Read Data from pipe to channel
}
procedure TFMain.ReadDataFromPipe;
var
  msg: TStringArray;
  tmp, Data: string;
  Command: boolean;
  Channel: integer;
begin
  tmp := Pipe.ReadPipeData;

  if Length(tmp) <= 0 then
    Exit;

  Pipe.ReadPipeData := '';
  Command := False;
  Data := '';
  msg := tmp.Split('|');

  // Channel Nr in FP | Command (0|1) | Message as Base64
  if Length(msg) = 3 then
  begin
    try
      Channel := StrToInt(msg[0]);
      Command := StrToBool(msg[1]);
      Data := DecodeStringBase64(msg[2]);

      if (Length(Data) <= 0) then
        Exit;

      if Command then
        SendStringCommand(Channel, 1, Data)
      else
        SendStringCommand(Channel, 0, Data)
    except
      on E: Exception do
      begin
        {$IFDEF UNIX}
        writeln('ReadDataFromPipe Error: ', E.Message);
        {$ENDIF}
      end;
    end;
  end;
end;

{
  GetAPRSMessage

  Check if "Data" is an APRS Message. If it so, then split it to get the information.
}
procedure TFMain.GetAPRSMessage(const Data: string);
var
  Regex: TRegExpr;
  APRSMsg: string;
begin
  if (Length(Data) = 0) then
    Exit;

  Regex := TRegExpr.Create;
  try
    if FPConfig.EnableAGW then
    begin
      Regex.Expression :=
        '^.*?Fm\s(\S+)\sTo\s(\S+)\s(?:Via\s(\S+))? <UI pid=F0.*(?:\[(\d{2}:\d{2}:\d{2})\]){1}(.*)';
      Regex.ModifierI := False;
      if Regex.Exec(Data) then
        if Regex.SubExprMatchCount >= 5 then
        begin
          APRSMsg := Regex.Match[1] + '|' + Regex.Match[2] + '|' + Regex.Match[3] + '|' +
            Regex.Match[5];
          APRSMsg := StringReplace(APRSMsg, #13, ' ', [rfReplaceAll]);
          Pipe.WriteToPipe(APRSMsg);
        end;
    end;

    if FPConfig.EnableTNC or FPConfig.EnableKISS then
    begin
      Regex.Expression :=
        '^.*?fm\s(\S+)\sto\s(\S+)\s(?:via\s(.*))? ctl UI(?:(\S){1})? pid F0?';
      Regex.ModifierI := False;
      if Regex.Exec(Data) then
        if Regex.SubExprMatchCount >= 3 then
          APRSHeader := Regex.Match[1] + '|' + Regex.Match[2] + '|' + Regex.Match[3];

      Regex.Expression := '^([!=\/@;#*)_:>]{1})(.*)$';
      Regex.ModifierI := False;
      if Regex.Exec(Data) then
      begin
        APRSMsg := APRSHeader + '|' + Data;
        APRSMsg := StringReplace(APRSMsg, #13, ' ', [rfReplaceAll]);
        Pipe.WriteToPipe(APRSMsg);
        APRSHeader := '';
      end;
    end;

  finally
    Regex.Free;
  end;
end;

procedure TFMain.actGetBayComPasswordExecute(Sender: TObject);
var
  Callsign, Pass, Password: string;
  i: integer;
begin
  Pass := FPConfig.BayCom[CurrentChannel];

  if Length(Pass) > 0 then
  begin
    if not Assigned(FPConfig.DestCallsign[CurrentChannel]) or
      (FPConfig.DestCallsign[CurrentChannel].Count <= 0) then
      Exit;
    i := FPConfig.DestCallsign[CurrentChannel].Count;
    Callsign := FPConfig.DestCallsign[CurrentChannel][i - 1];
    Password := TFAdressbook.GetPassword(Callsign, Pass);
    if Length(Password) > 0 then
    begin
      FPConfig.MTx[CurrentChannel].Lines.Add(Password);
      SendStringCommand(CurrentChannel, 0, Password);
    end;
  end;

end;

procedure TFMain.actHamradiotechExecute(Sender: TObject);
begin
  if not OpenURL('https://www.hamradiotech.de') then
    ShowMessage('Could not open URL: https://www.hamradiotech.de');
end;

{
  ShowHideClick

  Try Icon Menu to show and hide the PR Window
}
procedure TFMain.actMainShowHideExecute(Sender: TObject);
begin
  if FMain.WindowState = wsMinimized then
  begin
    FMain.WindowState := wsNormal;
    FMain.Show;
  end
  else
  begin
    FPConfig.MainX := FMain.Left;
    FPConfig.MainY := FMain.Top;
    FMain.WindowState := wsMinimized;
    FMain.Hide;
  end;
end;

procedure TFMain.actListMailsExecute(Sender: TObject);
begin
  FListMails.SetConfig(@FPConfig);
  if FListMails.Showing then
  begin
    FPConfig.MailX := FListMails.Left;
    FPConfig.MailY := FListMails.Top;
    FListMails.Hide;
  end
  else
    FListMails.Show;
end;

procedure TFMain.actOpenAnalyzeExecute(Sender: TObject);
begin
  if Assigned(FAnalyze) then
    FAnalyze.Show;
end;

procedure TFMain.actOpenConversExecute(Sender: TObject);
begin
  TFConvers.SetConfig(@FPConfig);
  if TFConvers.Showing then
  begin
    FPConfig.ConversX := TFConvers.Left;
    FPConfig.ConversY := TFConvers.Top;
    TFConvers.Hide;
  end
  else
    TFConvers.Show;
end;

procedure TFMain.actSetExternalModeExecute(Sender: TObject);
begin
  // Set Monitoring Mode
  if FPConfig.EnableTNC or FPConfig.EnableKISS then
    SendStringCommand(0, 1, 'M USIC');
  if actSetExternalMode.Checked then
  begin
    actSetExternalMode.Checked := False;
    Pipe.ClosePipe('flexpacketwritepipe');
    Pipe.ClosePipe('flexpacketreadpipe');
    Pipe.Terminate;
    if Pipe.Suspended then
      Pipe.Start;
    Pipe.WaitFor;
    Pipe.Free;
    Pipe := nil;
  end
  else
  begin
    actSetExternalMode.Checked := True;
    if not Assigned(Pipe) then
    begin
      Pipe := TReadPipeThread.Create;
      Pipe.WritePipeName := 'flexpacketwritepipe';
      Pipe.ReadPipeName := 'flexpacketreadpipe';
    end;
    if not Pipe.IsPipeExisting('flexpacketwritepipe') then
      Pipe.CreatePipe('flexpacketwritepipe');

    if not Pipe.IsPipeExisting('flexpacketreadpipe') then
      Pipe.CreatePipe('flexpacketreadpipe');
    if Pipe.Suspended then
      Pipe.Start;
  end;

  ExternalMode := actSetExternalMode.Checked;
end;

procedure TFMain.actSetMusicExecute(Sender: TObject);
begin
  if actSetMusic.Checked then
  begin
    actSetMusic.Checked := False;
    SendStringCommand(0, 1, 'M N')
  end
  else
  begin
    actSetMusic.Checked := True;
    SendStringCommand(0, 1, 'M USIC');
  end;
end;

procedure TFMain.actQuickConnectExecute(Sender: TObject);
var
  Callsign: string;
  i, Channel: byte;
  btn: TMenuItem;
begin
  Channel := 1;

  // search next free channel if the current channel is 0
  for i := 1 to FPConfig.MaxChannels do
    if not FPConfig.Connected[i] then
    begin
      Channel := i;
      break;
    end;

  if Sender is TMenuItem then
  begin
    btn := TMenuItem(Sender);
    Callsign := btn.Caption;
  end
  else
    Callsign := TFAdressbook.GetCallsign;

  if SameText(TFAdressbook.GetType(Callsign), 'Convers') then
  begin
    Channel := FPConfig.MaxChannels;
    if Assigned(TFConvers) then
    begin
      TFConvers.SetConfig(@FPConfig);
      TFConvers.Show;
    end;
  end;

  // The C command below is a locally initiated connection.
  if Length(Callsign) > 0 then
  begin
    ResetDataTransmission(Channel);
    if FPConfig.EnableTNC or FPConfig.EnableKISS then
      SendStringCommand(Channel, 1, 'C ' + Callsign);
    if FPConfig.EnableAGW then
      SendStringCommand(Channel, 1, 'c ' + Callsign);
  end;
  TFAdressbook.Close;
end;

procedure TFMain.ConnectExecute(const Callsign: string; const Channel: byte);
begin
  if Channel = 0 then
    Exit;

  ResetDataTransmission(Channel);

  if Length(Callsign) > 0 then
  begin
    if FPConfig.EnableTNC or FPConfig.EnableKISS then
      SendStringCommand(Channel, 1, 'C ' + Callsign);
    if FPConfig.EnableAGW then
      SendStringCommand(Channel, 1, 'c ' + Callsign);
  end;
end;

procedure TFMain.actToggleIconSizeExecute(Sender: TObject);
begin
  if actToggleIconSize.Checked then
    actToggleIconSize.Checked := False
  else
    actToggleIconSize.Checked := True;

  FPConfig.TerminalToolbarBig := actToggleIconSize.Checked;

  SetIconSize(MIToolbarSize.Checked);
  ResizeForm(Sender);
end;

procedure TFMain.actYoutubeExecute(Sender: TObject);
begin
  if not OpenURL('https://www.youtube.com/@DC6AP') then
    ShowMessage('Could not open URL: https://www.youtube.com/@DC6AP');
end;

procedure TFMain.SetIconSize(const big: boolean);
var
  i: integer;
  Ctrl: TControl;
begin
  if big then
  begin
    Toolbar1.Height := 47;
    Toolbar1.ImagesWidth := 45;
    Toolbar1.Images := ILImagesBig;
    for i := 0 to Toolbar1.ControlCount - 1 do
    begin
      Ctrl := Toolbar1.Controls[i];

      if Ctrl is TToolButton then
      begin
        Ctrl.Width := 45;
        Ctrl.Height := 45;
      end;
    end;
  end
  else
  begin
    Toolbar1.Images := ILImagesSmall;
    Toolbar1.Height := 26;
    Toolbar1.ImagesWidth := 18;
    for i := 0 to Toolbar1.ControlCount - 1 do
    begin
      Ctrl := Toolbar1.Controls[i];

      if Ctrl is TToolButton then
      begin
        Ctrl.Width := 26;
        Ctrl.Height := 26;
      end;
    end;
  end;
end;

procedure TFMain.GetBayCom(const Channel: byte; const Data: string);
var
  Regex: TRegExpr;
begin
  if (Length(Data) = 0) then
    Exit;

  Regex := TRegExpr.Create;
  try
    Regex.Expression := '^.*(\d{1} \d{1} \d{1} \d{1} \d{1})';
    Regex.ModifierI := False;
    if Regex.Exec(Data) then
      FPConfig.BayCom[Channel] := Regex.Match[1];
  finally
    Regex.Free;
  end;
end;

procedure TFMain.StoreInternalMessage(const Channel: byte; const Data: string);
var
  MessageFile, RemoteCall, MessageId: string;
  MessageLines: TStringList;
begin
  if (Data = '') or (Channel > FPConfig.MaxChannels) then
    Exit;

  RemoteCall := '';
  if Assigned(FPConfig.DestCallsign[Channel]) and
    (FPConfig.DestCallsign[Channel].Count > 0) then
    RemoteCall := Trim(FPConfig.DestCallsign[Channel][
      FPConfig.DestCallsign[Channel].Count - 1]);
  if RemoteCall = '' then
    RemoteCall := 'UNKNOWN';

  if FPConfig.DirectoryMail = '' then
    Exit;
  if not ForceDirectories(FPConfig.DirectoryMail) and
    not DirectoryExists(FPConfig.DirectoryMail) then
    Exit;

  MessageFile := GetTempFileName(FPConfig.DirectoryMail, 'message');
  MessageId := ExtractFileName(MessageFile);
  MessageLines := TStringList.Create;
  try
    MessageLines.Add('From: ' + RemoteCall);
    MessageLines.Add('To: ' + FPConfig.Callsign);
    MessageLines.Add('MID : ' + MessageId);
    MessageLines.Add('Subj: Message from ' + RemoteCall);
    MessageLines.Add('Date/Time: ' + FormatDateTime('dd.mm.yy hh:nn', Now) + 'z');
    MessageLines.Add('');
    MessageLines.Add(Data);
    MessageLines.SaveToFile(MessageFile);
    if Assigned(FListMails) then
    begin
      FListMails.ListFilesToGrid;
      FListMails.SortGridByDate;
    end;
  finally
    MessageLines.Free;
  end;
end;

{
  CheckConnected

  Check if the Data string of the Channel is a connection message.
  If it so, add the Callsign to the DestCallsign list.
}
procedure TFMain.CheckConnected(const Channel: byte; const Data: string);
var
  Regex: TRegExpr;
begin
  if (Length(Data) = 0) then
    Exit;

  Regex := TRegExpr.Create;
  try
    Regex.Expression := '^.*\bConnected\b (to|fm) (?:[A-Z]{0,7}\\:)?([A-Z0-9]{1,7}-[0-9]{1,2}).*';
    Regex.ModifierI := True;
    if Regex.Exec(Data) then
    begin
      if not Assigned(FPConfig.DestCallsign[Channel]) then
        FPConfig.DestCallsign[Channel] := TStringList.Create;

      FPConfig.Connected[Channel] := True;
      SetChannelButtonLabel(Channel, Trim(Regex.Match[2]));
      FPConfig.DestCallsign[Channel].Add(Trim(Regex.Match[2]));

      if not FPConfig.LocalConnection[Channel] then
      begin
        SetIncomingChannelColor(Channel);
        if FPConfig.RemoteSignature <> '' then
          SendTransportString(Channel, 0, FInternalCommands.ExpandRemoteSignature(Channel));
      end;
    end;
  finally
    Regex.Free;
  end;
end;

{
  CheckDisconnected

  Check if the Data string of the Channel is a disconnection message.
  If it so, remove the last Callsign of DestCallsign.
}
procedure TFMain.CheckDisconnected(const Channel: byte; const Data: string);
var
  Regex: TRegExpr;
  i: integer;
begin
  if (Length(Data) = 0) then
    Exit;

  if not Assigned(FPConfig.DestCallsign[Channel]) then
  begin
    FPConfig.Connected[Channel] := False;
    ResetChannelButtonColor(Channel);
    Exit;
  end;

  Regex := TRegExpr.Create;
  try
    Regex.Expression :=
      '^.*Disconnected from (?:[A-Z]{0,7}\:)?([A-Z0-9]{1,7}-[0-9]{1,2}).*';
    Regex.ModifierI := True;
    if Regex.Exec(Data) then
    begin
      AbortDataTransmission(Channel);
      // delete the last one
      i := FPConfig.DestCallsign[Channel].Count;
      if i <= 0 then
        FPConfig.Connected[i] := False;

      if (i - 1) > 0 then
      begin
        SetChannelButtonLabel(Channel, Trim(FPConfig.DestCallsign[Channel][i - 2]));
        FPConfig.DestCallsign[Channel].Delete(i - 1);
        FPConfig.ConnectInfo[Channel] := Default(TConnectInfo);
        if FPConfig.DestCallsign[Channel].Count <= 0 then
          FPConfig.Connected[Channel] := False;
        SBStatus.Panels[6].Text := '';
      end;
      FPConfig.LocalConnection[Channel] := False;
      ResetChannelButtonColor(Channel);
    end;
  finally
    Regex.Free;
  end;
end;

procedure TFMain.GetStatus(const Channel: byte);
var
  Status: TStatusLine;
begin
  // 0 = Number of link status messages not yet displayed)
  // 1 = Number of receive frames not yet displayed
  // 2 = Number of send frames not yet transmitted
  // 3 = Number of transmitted frames not yet acknowledged
  // 4 = Number of tries on current operation
  // 5 = Link state
  // 6 = Status Text (CONNECTED, DISCONNECTED, etc
  // 7 = The CALL of the other station
  // 8 = call of the digipeater
  // 9 = Free Status Text

  Status := Default(TStatusLine);

  SBStatus.DoubleBuffered := True;

  if FPConfig.EnableTNC or FPConfig.EnableKISS then
  begin
    if FPConfig.EnableTNC then
      Status := Hostmode.ChannelStatus[Channel]
    else
      Status := KISSmode.ChannelStatus[Channel];

    if Channel = CurrentChannel then
      SBStatus.Panels[1].Text := Status[9];

    if (Channel = CurrentChannel) and not (Channel = 0) then
    begin
      SBStatus.Panels[2].Text := 'UnDisp: ' + Status[0];
      SBStatus.Panels[3].Text := 'UnSent: ' + Status[2];
      SBStatus.Panels[4].Text := 'UnAck: ' + Status[3];
      SBStatus.Panels[5].Text := 'Retry: ' + Status[4];
    end;

    try
      if Length(Status[5]) > 0 then
        if not FPConfig.Connected[Channel] and (StrToInt(Status[5]) > 0) then
        begin
          FPConfig.Connected[Channel] := True;
          SetChannelButtonLabel(Channel, 'Connect');
        end;
    except
    end;
  end;

  if FPConfig.EnableAGW then
    Status := AGWClient.ChannelStatus[Channel];

  AnalyzerRecordStatus(Channel, StrToIntDef(Trim(Status[4]), 0),
    StrToIntDef(Trim(Status[3]), 0), Status[6]);

  if (Status[6] = 'DISCONNECTED') or (Status[5] = Chr(0)) or
    (Status[6] = 'LINK FAILURE') then
  begin
    AbortDataTransmission(Channel);
    SetChannelButtonLabel(Channel, 'Disc');
    FPConfig.Connected[Channel] := False;
    ResetChannelButtonColor(Channel);
    // Unset BBS Type
    FPConfig.ConnectInfo[Channel].OpenBCM := False;
    FPConfig.ConnectInfo[Channel].LinBPQ := False;
    SBStatus.Panels[6].Text := '';
  end;
end;


end.
