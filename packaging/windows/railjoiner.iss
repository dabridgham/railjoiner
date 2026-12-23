; Railjoiner's Windows installer, for Inno Setup 6.3 or later.
;
;   make installer        (in MSYS2's UCRT64 shell, after make app)
;
; windows.mk passes the version from VERSION as AppVersion, and writes
; build/railjoiner-VERSION-setup.exe. Paths here are from this file's folder.
;
; Installed for all users by default (Program Files, asking for an
; administrator), or by choice for the person alone (their own
; AppData\Local\Programs, asking nothing). Unsigned: Windows' SmartScreen
; warns on first run, passed by More info, then Run anyway.
;
; Settings (%APPDATA%\Railjoiner) and WebView2's own folder
; (%APPDATA%\railjoiner.exe) are each person's, and stay when it is removed.

#ifndef AppVersion
  #error Build with make installer, which gives AppVersion from VERSION
#endif

[Setup]
; Never change AppId: it is how a newer installer finds the one installed.
AppId={{978E8BCB-458B-4C5E-8DD1-2FEBC1E1F33B}
AppName=Railjoiner
AppVersion={#AppVersion}
AppVerName=Railjoiner {#AppVersion}
AppPublisher=David Bridgham
AppCopyright=Copyright (c) 2026 David Bridgham, MIT License
VersionInfoVersion={#AppVersion}
DefaultDirName={autopf}\Railjoiner
DisableProgramGroupPage=yes
DisableDirPage=auto
PrivilegesRequired=admin
PrivilegesRequiredOverridesAllowed=dialog
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
; The manifest's UTF-8 paths need Windows 10 1903.
MinVersion=10.0.18362
ChangesAssociations=yes
CloseApplications=yes
SetupIconFile=..\..\app\railjoiner.ico
UninstallDisplayIcon={app}\railjoiner.exe
UninstallDisplayName=Railjoiner
WizardStyle=modern
Compression=lzma2/max
SolidCompression=yes
OutputDir=..\..\build
OutputBaseFilename=railjoiner-{#AppVersion}-setup

[Tasks]
Name: desktopicon; Description: "Put Railjoiner on the desktop"; Flags: unchecked

[Files]
Source: "..\..\build\railjoiner.exe"; DestDir: "{app}"; Flags: ignoreversion
Source: "..\..\LICENSE"; DestDir: "{app}"; DestName: "LICENSE.txt"
Source: "..\..\third_party\chicken\LICENSE"; DestDir: "{app}\licences"; DestName: "CHICKEN.txt"
Source: "..\..\third_party\webview\LICENSE"; DestDir: "{app}\licences"; DestName: "webview.txt"
Source: "..\..\third_party\mingw-w64\COPYING.MinGW-w64-runtime.txt"; DestDir: "{app}\licences"; DestName: "MinGW-w64-runtime.txt"
Source: "..\..\third_party\mingw-w64\winpthreads-COPYING"; DestDir: "{app}\licences"; DestName: "winpthreads.txt"

[Icons]
Name: "{autoprograms}\Railjoiner"; Filename: "{app}\railjoiner.exe"
Name: "{autodesktop}\Railjoiner"; Filename: "{app}\railjoiner.exe"; Tasks: desktopicon

; Railjoiner's own files open in it. HKA is the machine's classes when
; installed for all users, the person's when for them alone. Each extension
; is Railjoiner's and opens in it, and Open with lists it too; removing
; Railjoiner takes them away. Windows may still ask the first time.
[Registry]
; Each extension before its OpenWithProgids: uninstalling goes in reverse,
; so the subkey goes first and the extension's key is then empty.
Root: HKA; Subkey: "Software\Classes\.rjm"; ValueType: string; ValueName: ""; ValueData: "Railjoiner.Module"; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjl"; ValueType: string; ValueName: ""; ValueData: "Railjoiner.Layout"; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjv"; ValueType: string; ValueName: ""; ValueData: "Railjoiner.Venue"; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjp"; ValueType: string; ValueName: ""; ValueData: "Railjoiner.Parts"; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjm\OpenWithProgids"; ValueType: string; ValueName: "Railjoiner.Module"; ValueData: ""; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjl\OpenWithProgids"; ValueType: string; ValueName: "Railjoiner.Layout"; ValueData: ""; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjv\OpenWithProgids"; ValueType: string; ValueName: "Railjoiner.Venue"; ValueData: ""; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\.rjp\OpenWithProgids"; ValueType: string; ValueName: "Railjoiner.Parts"; ValueData: ""; Flags: uninsdeletevalue uninsdeletekeyifempty
Root: HKA; Subkey: "Software\Classes\Railjoiner.Module"; ValueType: string; ValueName: ""; ValueData: "Railjoiner module"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Railjoiner.Module\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\railjoiner.exe,0"
Root: HKA; Subkey: "Software\Classes\Railjoiner.Module\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\railjoiner.exe"" ""%1"""
Root: HKA; Subkey: "Software\Classes\Railjoiner.Layout"; ValueType: string; ValueName: ""; ValueData: "Railjoiner layout"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Railjoiner.Layout\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\railjoiner.exe,0"
Root: HKA; Subkey: "Software\Classes\Railjoiner.Layout\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\railjoiner.exe"" ""%1"""
Root: HKA; Subkey: "Software\Classes\Railjoiner.Venue"; ValueType: string; ValueName: ""; ValueData: "Railjoiner venue"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Railjoiner.Venue\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\railjoiner.exe,0"
Root: HKA; Subkey: "Software\Classes\Railjoiner.Venue\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\railjoiner.exe"" ""%1"""
Root: HKA; Subkey: "Software\Classes\Railjoiner.Parts"; ValueType: string; ValueName: ""; ValueData: "Railjoiner parts file"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Railjoiner.Parts\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\railjoiner.exe,0"
Root: HKA; Subkey: "Software\Classes\Railjoiner.Parts\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\railjoiner.exe"" ""%1"""
; So Open with lists it by name.
Root: HKA; Subkey: "Software\Classes\Applications\railjoiner.exe"; ValueType: string; ValueName: "FriendlyAppName"; ValueData: "Railjoiner"; Flags: uninsdeletekey

[Run]
Filename: "{app}\railjoiner.exe"; Description: "Start Railjoiner"; Flags: nowait postinstall skipifsilent

[Code]
// The window is drawn by Microsoft's WebView2, part of Windows 11 and
// installed with Edge on most Windows 10. Where it is missing, say so
// before installing, rather than leave a window that never opens.
const
  WebView2Key = 'Microsoft\EdgeUpdate\Clients\{F3017226-FE2A-4295-8BDF-00C3A9A7E4C5}';

function HasWebView2: Boolean;
var
  V: String;
begin
  Result :=
    (RegQueryStringValue(HKLM, 'SOFTWARE\WOW6432Node\' + WebView2Key, 'pv', V) and (V <> '') and (V <> '0.0.0.0')) or
    (RegQueryStringValue(HKLM, 'SOFTWARE\' + WebView2Key, 'pv', V) and (V <> '') and (V <> '0.0.0.0')) or
    (RegQueryStringValue(HKCU, 'Software\' + WebView2Key, 'pv', V) and (V <> '') and (V <> '0.0.0.0'));
end;

function InitializeSetup: Boolean;
begin
  Result := True;
  if not HasWebView2 then
    Result := SuppressibleMsgBox('Railjoiner needs Microsoft Edge WebView2, which this computer does not seem to have. ' +
      'It comes with Windows 11, and Microsoft offers it as the "Evergreen Bootstrapper" at ' +
      'developer.microsoft.com/microsoft-edge/webview2.' + #13#10#13#10 +
      'Install Railjoiner anyway?', mbConfirmation, MB_YESNO, IDYES) = IDYES;
end;
