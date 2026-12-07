#define PayloadDir GetEnv('VP_SETUP_PAYLOAD')
#define OutputDir GetEnv('VP_SETUP_OUTPUT')
#define AppVersion GetEnv('VP_SETUP_VERSION')
#define SourceSha GetEnv('VP_SETUP_SOURCE_SHA')
#define JellyfinInstaller GetEnv('VP_SETUP_JELLYFIN')
#define JellyfinSha GetEnv('VP_SETUP_JELLYFIN_SHA')
#if PayloadDir == '' || OutputDir == '' || SourceSha == '' || JellyfinInstaller == ''
  #error Build this installer using deploy/windows/build-setup.ps1.
#endif

[Setup]
AppId={{3E93DE8B-A866-4A9C-BC13-6E5D52F21AE6}
AppName=Video Puller
AppVersion={#AppVersion}
AppVerName=Video Puller
AppPublisher=Video Puller
AppPublisherURL=https://github.com/lprior-repo/video-puller
DefaultDirName={localappdata}\VideoPuller
DefaultGroupName=Video Puller
PrivilegesRequired=lowest
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
MinVersion=10.0.17763
DisableWelcomePage=yes
DisableDirPage=yes
DisableProgramGroupPage=yes
WizardStyle=modern
WizardResizable=no
CloseApplications=no
RestartApplications=no
UninstallDisplayName=Video Puller
UninstallDisplayIcon={app}\VideoPuller.exe
OutputDir={#OutputDir}
OutputBaseFilename=VideoPuller-Setup
Compression=lzma2/fast
SolidCompression=no
VersionInfoVersion={#AppVersion}
VersionInfoDescription=Video Puller for Jellyfin
VersionInfoTextVersion={#SourceSha}

[Tasks]
Name: "startup"; Description: "Start Video Puller when I sign in"; GroupDescription: "Options:"; Flags: unchecked
Name: "jellyfin"; Description: "Install Jellyfin to play my downloads (recommended)"; Flags: checkedonce; Check: OfferJellyfin

[Files]
Source: "{#PayloadDir}\*"; DestDir: "{tmp}\payload"; Flags: dontcopy recursesubdirs createallsubdirs
Source: "{#JellyfinInstaller}"; DestDir: "{tmp}"; DestName: "Jellyfin-Setup.exe"; Flags: dontcopy
Source: "{#PayloadDir}\common.ps1"; DestDir: "{app}\setup"; Flags: ignoreversion
Source: "{#PayloadDir}\setup-action.ps1"; DestDir: "{app}\setup"; Flags: ignoreversion
Source: "{#PayloadDir}\uninstall.ps1"; DestDir: "{app}\setup"; Flags: ignoreversion

[Icons]
Name: "{userprograms}\Video Puller"; Filename: "{app}\VideoPuller.exe"; WorkingDir: "{app}"; Comment: "Your YouTube channels, ready for Jellyfin"

[Run]
Filename: "{app}\VideoPuller.exe"; Description: "Open Video Puller"; Flags: nowait postinstall skipifsilent

[Code]
var
  MediaPage: TInputDirWizardPage;
  InstallProgress: TOutputMarqueeProgressWizardPage;
  ExistingInstall: Boolean;
  BackendInstalled: Boolean;
  JellyfinMessage: String;

function QuoteArgument(const Value: String): String;
var
  I, Backslashes: Integer;
begin
  Result := '"';
  Backslashes := 0;
  for I := 1 to Length(Value) do begin
    if Value[I] = '\' then
      Backslashes := Backslashes + 1
    else begin
      if Value[I] = '"' then
        Result := Result + StringOfChar('\', Backslashes * 2 + 1) + '"'
      else
        Result := Result + StringOfChar('\', Backslashes) + Value[I];
      Backslashes := 0;
    end;
  end;
  Result := Result + StringOfChar('\', Backslashes * 2) + '"';
end;

function PowerShellPath: String;
begin
  Result := ExpandConstant('{sys}\WindowsPowerShell\v1.0\powershell.exe');
end;

function ActionArguments(const ScriptPath, Action, ResultPath, InstallRoot: String): String;
begin
  Result := '-NoLogo -NoProfile -NonInteractive -ExecutionPolicy Bypass -File ' +
    QuoteArgument(ScriptPath) + ' -Action ' + Action + ' -InstallRoot ' +
    QuoteArgument(InstallRoot) + ' -ResultPath ' + QuoteArgument(ResultPath);
end;

function JellyfinRegistered: Boolean;
begin
  Result := RegKeyExists(HKLM32, 'Software\Jellyfin\Server') or
    RegKeyExists(HKLM64, 'Software\Jellyfin\Server');
end;

function JellyfinInstalled: Boolean;
var
  Folder: String;
begin
  Result := False;
  if RegQueryStringValue(HKLM32, 'Software\Jellyfin\Server', 'InstallFolder', Folder) then
    Result := FileExists(AddBackslash(Folder) + 'jellyfin.exe');
  if not Result then
    if RegQueryStringValue(HKLM64, 'Software\Jellyfin\Server', 'InstallFolder', Folder) then
      Result := FileExists(AddBackslash(Folder) + 'jellyfin.exe');
end;

function OfferJellyfin: Boolean;
begin
  { The vendor's silent default creates a service. Always use its normal wizard. }
  Result := not WizardSilent and not JellyfinRegistered;
end;

procedure InitializeWizard;
var
  InfoPath, Parameters, Media: String;
  ResultCode: Integer;
begin
  ExtractTemporaryFiles('{tmp}\payload\common.ps1');
  ExtractTemporaryFiles('{tmp}\payload\setup-action.ps1');
  InfoPath := ExpandConstant('{tmp}\installation.ini');
  { The selected/default DirEdit is ready here. The app constant is initialized
    only after the wizard advances, so expanding it here raises a fatal modal. }
  Parameters := ActionArguments(ExpandConstant('{tmp}\payload\setup-action.ps1'),
    'inspect', InfoPath, WizardDirValue);
  if not Exec(PowerShellPath, Parameters, '', SW_HIDE, ewWaitUntilTerminated, ResultCode) then
    RaiseException('Windows could not read the installation settings. Please try again.');
  if ResultCode <> 0 then
    RaiseException(GetIniString('result', 'message', 'The existing settings could not be read.', InfoPath));
  ExistingInstall := GetIniInt('installation', 'installed', 0, 0, 1, InfoPath) = 1;
  Media := GetIniString('installation', 'media', '', InfoPath);
  if not ExistingInstall and (ExpandConstant('{param:MEDIADIR|}') <> '') then
    Media := ExpandConstant('{param:MEDIADIR|}');
  MediaPage := CreateInputDirPage(wpWelcome, 'Where should your videos go?',
    'Choose a folder with room for your YouTube downloads.',
    'Jellyfin will read the library folder inside this location. Your channels and download history are stored separately.',
    False, 'VideoPuller');
  MediaPage.Add('Video folder:');
  MediaPage.Values[0] := Media;
  InstallProgress := CreateOutputMarqueeProgressPage('Installing Video Puller',
    'Please keep this window open while your app is prepared.');
  if JellyfinRegistered then
    JellyfinMessage := 'Your existing Jellyfin installation will be kept.'
  else
    JellyfinMessage := 'Open Video Puller to add your channels and finish setting up Jellyfin.';
end;

function ShouldSkipPage(PageID: Integer): Boolean;
begin
  Result := (PageID = MediaPage.ID) and ExistingInstall;
end;

function NextButtonClick(CurPageID: Integer): Boolean;
begin
  Result := True;
  if (CurPageID = MediaPage.ID) and (Trim(MediaPage.Values[0]) = '') then begin
    MsgBox('Choose a folder for your videos.', mbError, MB_OK);
    Result := False;
  end;
end;

function UpdateReadyMemo(Space, NewLine, MemoUserInfoInfo, MemoDirInfo, MemoTypeInfo,
  MemoComponentsInfo, MemoGroupInfo, MemoTasksInfo: String): String;
begin
  Result := 'Video folder:' + NewLine + Space + MediaPage.Values[0] + NewLine + NewLine;
  if ExistingInstall then
    Result := Result + 'Your channels, history, settings, and downloaded videos will be kept.' + NewLine +
      'Video Puller will close during the update. Any downloads in progress will stop safely.' + NewLine + NewLine;
  Result := Result + MemoTasksInfo;
end;

function PrepareToInstall(var NeedsRestart: Boolean): String;
var
  Parameters, ResultPath, VendorInstaller: String;
  ResultCode: Integer;
  VendorStarted: Boolean;
begin
  Result := '';
  if BackendInstalled then exit;
  if WizardIsTaskSelected('jellyfin') and not JellyfinRegistered then begin
    if SuppressibleMsgBox('Jellyfin plays your downloaded videos on this PC and your other devices.' + #13#10#13#10 +
      'Its official installer will open next. Choose Basic Install for a normal desktop setup. Windows may ask for administrator approval.' + #13#10#13#10 +
      'Install Jellyfin now?', mbInformation, MB_YESNO, IDYES) = IDYES then begin
      ExtractTemporaryFiles('{tmp}\Jellyfin-Setup.exe');
      VendorInstaller := ExpandConstant('{tmp}\Jellyfin-Setup.exe');
      if CompareText(GetSHA256OfFile(VendorInstaller), '{#JellyfinSha}') <> 0 then begin
        Result := 'The Jellyfin installer failed its integrity check. Download Video Puller Setup again.';
        exit;
      end;
      VendorStarted := ShellExec('runas', VendorInstaller, '', '', SW_SHOWNORMAL, ewWaitUntilTerminated, ResultCode);
      if VendorStarted and (ResultCode = 0) and JellyfinInstalled then
        JellyfinMessage := 'Jellyfin is installed. Open Video Puller to add channels and finish the Jellyfin account and library setup.'
      else begin
        JellyfinMessage := 'Jellyfin was not installed. You can install it later from the setup guide in Video Puller.';
        if SuppressibleMsgBox('Jellyfin installation was cancelled or did not finish.' + #13#10#13#10 +
          'Continue installing Video Puller without Jellyfin?', mbConfirmation, MB_YESNO, IDNO) <> IDYES then begin
          Result := 'Jellyfin was not installed. You can retry, or cancel Video Puller Setup.';
          exit;
        end;
      end;
    end else
      JellyfinMessage := 'Jellyfin installation was skipped. You can install it later from the setup guide in Video Puller.';
  end;
  InstallProgress.SetText('Preparing the app and its bundled tools...', 'This can take a minute.');
  InstallProgress.Show;
  InstallProgress.Animate;
  try
  ExtractTemporaryFiles('{tmp}\payload\*');
  ResultPath := ExpandConstant('{tmp}\install-result.ini');
  Parameters := ActionArguments(ExpandConstant('{tmp}\payload\setup-action.ps1'),
    'install', ResultPath, ExpandConstant('{app}'));
  if not ExistingInstall then
    Parameters := Parameters + ' -MediaDirectory ' + QuoteArgument(MediaPage.Values[0]);
  if WizardIsTaskSelected('startup') then
    Parameters := Parameters + ' -LoginStartup enabled'
  else
    Parameters := Parameters + ' -LoginStartup disabled';
  Parameters := Parameters + ' -Port ' + QuoteArgument(ExpandConstant('{param:PORT|8080}')) +
    ' -MinFreeGB ' + QuoteArgument(ExpandConstant('{param:MINFREEGB|5}'));
  InstallProgress.SetText('Installing Video Puller...', 'Your existing videos, channels, and history will be kept.');
  if not Exec(PowerShellPath, Parameters, '', SW_HIDE, ewWaitUntilTerminated, ResultCode) then begin
    Result := 'Windows could not start the installer. Please try again.';
    exit;
  end;
  if ResultCode <> 0 then begin
    Result := GetIniString('result', 'message', 'Video Puller could not be installed. Please try again.', ResultPath);
    exit;
  end;
  BackendInstalled := True;
  finally
    InstallProgress.Hide;
  end;
end;

procedure CurPageChanged(CurPageID: Integer);
begin
  if CurPageID = wpFinished then
    WizardForm.FinishedLabel.Caption := 'Video Puller is ready.' + #13#10#13#10 + JellyfinMessage;
end;

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
var
  ResultPath, Parameters: String;
  ResultCode: Integer;
begin
  if CurUninstallStep = usUninstall then begin
    ResultPath := ExpandConstant('{tmp}\uninstall-result.ini');
    Parameters := ActionArguments(ExpandConstant('{app}\setup\setup-action.ps1'),
      'uninstall', ResultPath, ExpandConstant('{app}'));
    if not Exec(PowerShellPath, Parameters, '', SW_HIDE, ewWaitUntilTerminated, ResultCode) then
      RaiseException('Windows could not start removal. Your videos and settings have been kept.');
    if ResultCode <> 0 then
      RaiseException(GetIniString('result', 'message', 'Video Puller could not stop safely. Close its tray app and retry.', ResultPath));
  end;
end;
