[CmdletBinding()]
param(
    [string]$InstallRoot = (Join-Path $env:LOCALAPPDATA 'VideoPuller'),
    [string]$StateDirectory = '',
    [string]$MediaDirectory = (Join-Path ([Environment]::GetFolderPath('MyVideos')) 'VideoPuller'),
    [ValidateRange(1024,65535)][int]$Port = 8080,
    [ValidateRange(1,1048576)][int]$MinFreeGB = 5,
    [switch]$StartAtLogin,
    [ValidateSet('preserve','enabled','disabled')][string]$LoginStartup = 'preserve',
    [switch]$InstallVCRuntime
)
. (Join-Path $PSScriptRoot 'common.ps1')
Assert-VpWindows
$package = Test-VpPackage $PSScriptRoot
$redistributable = Join-Path $PSScriptRoot 'runtime\vc_redist.exe'
if (-not (Test-VpVisualCppRuntime $redistributable)) {
    if (-not $InstallVCRuntime) {
        throw 'The bundled Erlang runtime requires the Microsoft Visual C++ x64 Redistributable. Re-run with -InstallVCRuntime to launch the bundled Microsoft installer (UAC may request administrator approval).'
    }
    $signature = Get-AuthenticodeSignature -LiteralPath $redistributable
    if ($signature.Status -ne 'Valid' -or $signature.SignerCertificate.Subject -notmatch 'O=Microsoft Corporation') {
        throw 'The Microsoft runtime installer signature could not be validated; no installer was launched.'
    }
    $vc = Start-Process -FilePath $redistributable -ArgumentList @('/install','/passive','/norestart') -Verb RunAs -Wait -PassThru
    if ($vc.ExitCode -notin @(0,3010) -or -not (Test-VpVisualCppRuntime $redistributable)) {
        throw "Microsoft runtime installation did not finish successfully (exit $($vc.ExitCode))."
    }
    if ($vc.ExitCode -eq 3010) { throw 'Microsoft runtime installation requires a restart. Restart Windows, then run install.ps1 again.' }
}
$InstallRoot = Get-VpFullPath $InstallRoot
if ([string]::IsNullOrWhiteSpace($StateDirectory)) { $StateDirectory = Join-Path $InstallRoot 'state' }
$StateDirectory = Get-VpFullPath $StateDirectory
$MediaDirectory = Get-VpFullPath $MediaDirectory
$recordPath = Join-Path $InstallRoot 'installation.json'
if (Test-Path -LiteralPath $recordPath) {
    $old = Get-VpInstallation $InstallRoot
    $config = Get-VpConfig $old.config_path
    if (($PSBoundParameters.ContainsKey('StateDirectory') -and $StateDirectory -ne $config.state_directory) -or
        ($PSBoundParameters.ContainsKey('MediaDirectory') -and $MediaDirectory -ne $config.media_directory)) {
        throw 'An upgrade preserves existing storage paths. Migrate media/state separately before changing them.'
    }
    $StateDirectory = $config.state_directory
    $MediaDirectory = $config.media_directory
    $Port = $config.port
    $MinFreeGB = $config.min_free_gb
    $configPath = $old.config_path
} else {
    $configPath = Join-Path $StateDirectory 'windows-config.json'
    if (Test-Path -LiteralPath $configPath) { throw 'Existing state has no matching installation record; restore that record before reinstalling.' }
}
Assert-VpPaths $InstallRoot $StateDirectory $MediaDirectory
Set-VpPrivateDirectory $InstallRoot
Set-VpPrivateDirectory $StateDirectory
Set-VpPrivateDirectory (Join-Path $InstallRoot 'backups')
foreach ($directory in @($MediaDirectory, (Join-Path $MediaDirectory 'library'), (Join-Path $MediaDirectory 'downloads'),
    (Join-Path $MediaDirectory '.working'), (Join-Path $StateDirectory 'ytdl-sub'), (Join-Path $StateDirectory 'run'))) {
    [IO.Directory]::CreateDirectory($directory) | Out-Null
}
$launchLock = $null
try {
    $launchLock = [IO.File]::Open((Join-Path $StateDirectory 'run\launcher.lock'), 'OpenOrCreate', 'ReadWrite', 'None')
} catch { throw 'Stop Video Puller before installing an update. Existing files have been preserved.' }
try {
    $releases = Join-Path $InstallRoot 'releases'
    [IO.Directory]::CreateDirectory($releases) | Out-Null
    $releasePath = Join-Path $releases $package.release_id
    if (Test-Path -LiteralPath $releasePath) {
        $existing = Test-VpPackage $releasePath
        if ($existing.source_commit -ne $package.source_commit) { throw 'Release identity conflict.' }
    } else {
        $stage = Join-Path $releases ('.staging-' + [Guid]::NewGuid().ToString('N'))
        try {
            [IO.Directory]::CreateDirectory($stage) | Out-Null
            Get-ChildItem -LiteralPath $PSScriptRoot -Force | Copy-Item -Destination $stage -Recurse -Force
            Test-VpPackage $stage | Out-Null
            Move-Item -LiteralPath $stage -Destination $releasePath
        } finally { if (Test-Path -LiteralPath $stage) { Remove-Item -LiteralPath $stage -Recurse -Force } }
    }
    Invoke-VpChecked (Join-Path $releasePath 'runtime\bin\erl.exe') @('-noshell', '-eval', 'halt().')
    if (-not (Test-Path -LiteralPath $configPath)) {
        $bytes = New-Object byte[] 48
        $rng = [Security.Cryptography.RandomNumberGenerator]::Create()
        try { $rng.GetBytes($bytes) } finally { $rng.Dispose() }
        $config = [ordered]@{
            schema_version = 1
            install_root = $InstallRoot
            state_directory = $StateDirectory
            media_directory = $MediaDirectory
            port = $Port
            min_free_gb = $MinFreeGB
            subscription_backfill = $false
            jellyfin = [ordered]@{
                url = 'http://127.0.0.1:8096'
                api_key_file = ''; library_id = ''; user_id = ''; delete_watched = $false
            }
            secret_key = [Convert]::ToBase64String($bytes)
        }
        Write-VpJson $configPath $config
    }
    $channels = Join-Path $StateDirectory 'ytdl-sub\channels.txt'
    if (-not (Test-Path -LiteralPath $channels)) {
        Copy-Item -LiteralPath (Join-Path $releasePath 'channels.txt') -Destination $channels
    }
    Copy-Item -LiteralPath (Join-Path $releasePath 'VideoPuller.ps1') -Destination (Join-Path $InstallRoot 'VideoPuller.ps1') -Force
    Copy-Item -LiteralPath (Join-Path $releasePath 'tools\vp-desktop.exe') -Destination (Join-Path $InstallRoot 'VideoPuller.exe') -Force
    Write-VpJson $recordPath ([ordered]@{
        schema_version = 1; release_id = $package.release_id; source_commit = $package.source_commit
        config_path = $configPath; installed_utc = [DateTime]::UtcNow.ToString('o')
    })
    if ($StartAtLogin -or $LoginStartup -eq 'enabled') {
        $startup = [Environment]::GetFolderPath('Startup')
        $shortcutPath = Join-Path $startup 'Video Puller.lnk'
        if (Test-Path -LiteralPath $shortcutPath) {
            $previous = (New-Object -ComObject WScript.Shell).CreateShortcut($shortcutPath)
            if (-not (Test-VpOwnedShortcut $previous $InstallRoot)) {
                throw 'A different Video Puller startup shortcut already exists. Installation is complete; startup was not replaced.'
            }
        }
        $shortcut = (New-Object -ComObject WScript.Shell).CreateShortcut($shortcutPath)
        $shortcut.TargetPath = Join-Path $InstallRoot 'VideoPuller.exe'
        $shortcut.Arguments = '--background'
        $shortcut.IconLocation = (Join-Path $InstallRoot 'VideoPuller.exe') + ',0'
        $shortcut.WorkingDirectory = $InstallRoot
        $shortcut.WindowStyle = 7
        $shortcut.Description = 'Video Puller: local YouTube downloads for Jellyfin'
        $shortcut.Save()
    } elseif ($LoginStartup -eq 'disabled') {
        $shortcutPath = Join-Path ([Environment]::GetFolderPath('Startup')) 'Video Puller.lnk'
        if (Test-Path -LiteralPath $shortcutPath) {
            $shortcut = (New-Object -ComObject WScript.Shell).CreateShortcut($shortcutPath)
            if (Test-VpOwnedShortcut $shortcut $InstallRoot) { Remove-Item -LiteralPath $shortcutPath -Force }
        }
    }
    Write-Host "Installed $($package.release_id)"
    Write-Host "Open: $(Join-Path $InstallRoot 'VideoPuller.exe')"
    Write-Host "Settings: $configPath"
    Write-Host "Channels: $channels"
    Write-Host "Jellyfin Shows library: $(Join-Path $MediaDirectory 'library')"
    Write-Host 'Nothing is running yet. Follow WINDOWS.md to install Jellyfin and add your first channel.'
} finally { if ($null -ne $launchLock) { $launchLock.Dispose() } }
