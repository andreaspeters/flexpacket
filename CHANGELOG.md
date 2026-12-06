# Changelog

## master

- CHANGE: user external 7plus gui to create 7plus files.
- FIX: [mail] automail download progressbar now supports also multimail download (r 1-10).

## v0.9.0

- ADD: [rf] send an automatic welcome message with the FlexPacket version and
  station callsign after a station connects.
- ADD: [commands] remote stations can use `//MESSAGE <text>` to leave a
  message for the station operator. The message is stored and shown in the
  offline mail list.
- ADD: [commands] document `//MESSAGE` in the internal command help output.
- ADD: [kiss] selectable TFKISS type in the FlexPacket settings form:
  Standard KISS, RMNC-KISS, TNC2/TheFirmware and AEA PAKRATT/PK-232.
- ADD: [kiss] automatically select the matching TFKISS parameters (`-k 1`,
  `-x` or `--pakratt232`) and persist the selection in the FlexPacket
  configuration.
- ADD: [kiss] PAKRATT/PK-232 selection automatically uses the serial
  transport at 9600 baud.
- ADD: [kiss] support for bluetooth devices.
- CHANGE: enable scrollbar in channels for usability.
- CHANGE: make settings form sizeable for lower screen resolutions.
- ADD: Better support for ANSI Chars.
- ADD: [kiss] support for serial devices.
- CHANGE: all configuration changes do not need a restart anymore
- ADD: [commands] internal `//HELP` and `//RTT` commands.
- ADD: [commands] `//E //RT $TOKEN` replies for RTT requests from other
  FlexPacket stations, including a compatibility fallback for stations without
  RTT echo support.
- FIX: [hostmode] if tnc is already in hostmode, Flexpacket will not try so set it.
- ADD: [experimental] filetransfere protocol YAPP, YAPPC, DIDADIT
- ADD: [mheard] Show heard stations (view->Open MHeard)
- ADD: improve ANSI terminal
- ADD: MHeard Window
- ADD: Analyze Channel Window
- ADD: Support for "SCS PTC" TNC's and there ExtendedMode
- ADD: [kiss] Support for "Kantronics KAM AllMode"

## v0.8.1

- ADD: Wayland support
- ADD: Dock Convers window at the Main Window.
- CHANGE: special aprsmap pipe mechanism to the PR-Modem pipes of FP.
- FIX: freeze when trying to save tfkiss settings. Thanks to Hestela to open that issue. #5
- ADD: [tnc] check comport to fix timeout.
- ADD: missing mail directory.
- FIX: [kiss] wrong charactes.
- FIX: missing sid > 9 on channel buttons.
- FIX: [hostmode] wrong stopbits for RS232. Thanks to Dirk (DL1RMT) to find that issue. #8

## v0.8.0

- FIX: Set focus to TX memo after changing channel. #2
- ADD: Current Callsign into main window title. #3
- ADD: [kiss] Configure max amount of channels.
- FIX: [hostmode] finish thread befor close.
- ADD: [editor] Editor to write multiline messages.
- FIX: [editor] Close editor after press "send" button.
- ADD: [mail] Print Mails.
- CHANGE: [mail] Add toolbar with mail functions.
- ADD: [mail] Button to set/unset mail font to bold.
- FIX: [mail] Remove ANSI Codes from mail.
- FIX: [mail] Missing lines in mails for offline reading.
- FIX: [editor] Send correkt CRLF.
- DEL: [editor] Remove shortcut from SEND Button.
- ADD: [convers] Seperate window for convers.
- ADD: [convers, main] Remember window position.
- ADD: [tray] Button to show convers window.
- FIX: [mail] Read header in offline mails.
- ADD: [mail] Offline mail support for LinBPQ.
- ADD: Progressbar to show the state of message/file download.
- ADD: BBS Type in statusbar.
- ADD: [convers] Support for Uronode convers (untestet)
- ADD: [convers] Automaticly reconnect after disconnect during timeout.
- ADD: External software can use FP as PR-Modem via pipes.
- FIX: Search free channel for QuickConnect.

## v0.7.0

- ADD: Mail type into mail list window. Mail type is 'M' for mails
			 and 'B' for bulletins.
- ADD: Addressbook item type "Convers"
- ADD: Donation menu item under Help
- FIX: [mail] exception if date is unvalid.
- FIX: [agw] application crash.
- FIX: [kiss] APRS frames check.

## v0.6.0

- FIX: NO CMD Output
- CHANGE: Since the new Terminal Box does not support Copy 'n Paste, I
          had to change the BayCom password usage. Please take a look into then
          Readme file.
- ADD: Autostore Mails for later reading (Details under How To User).
- CHANGE: The BayCom password will be sent automatically after pressing the button.
- CHANGE: QuickConnect will select the next disconnected channel.
- FIX: Download mails.
- ADD: Basic Support for LinBPQ BBS to store Mails and list them. (untested)
- FIX: [tray] Exit Button
- FIX: listmail does not show subject of private mails.
- FIX: QuickConnect choose next free channel.
- ADD: TNC Status Message into StatusBar.
- CHANGE: Bring more stability into TNC Init process.
- ADD: Copy'n Paste content of the terminal window.
- ADD: Save mail reader window size.


## v0.5.0

- ADD: Configuration for FlexPacket Forms (fp-forms).
- CHANGE: Application Icons.
- CHANGE: Replace Memo with CmdBox for have a better ANSI
          Support.

## v0.4.0

- ADD: TFKISS Support. More Details in the README.
- FIX: create default config if no config file exist.
- FIX: tnc parity error.
- FIX: Select TFKISS Socket file Dialog.
- CHANGE: Save config befor restart Software.
- FIX: Some ansi collor issues.
- ADD: Shortcut to close the addressbook (ESC).
- FIX: Window height has increased automatically.
- FIX: AGW missing Monitor and APRS Data.
- FIX: CRC for FileUpload/Download.

## v0.3.0

- ADD: Restart menu item to restart the application.
- ADD: Shortcuts! More details in the README.
- FIX: Save configuration also during Software Error.
- ADD: Restore the current window size after restart.
- ADD: Terminal and Command Window are resizable.


## v0.2.1

- FIX: Connect string with UZ7HO Soundmodem.

## v0.2.0

- FIX: Quickconnect in AGW mode.
- FIX: Exception during close in agw mode.
- CHANGE: Change into Command Mode from every where not only from the 
  CMF (Command Memo Field).
- ADD: Delete Item from Addressbook.  

## v0.1.1

- CHANGE: check tnc/agw state before send command.
- CHANGE: improve thread handling.
- FIX-WINDOWS: named pipes to send data to APRSMap.
