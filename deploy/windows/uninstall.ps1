[CmdletBinding()]
param([string]$InstallRoot = (Join-Path $env:LOCALAPPDATA 'VideoPuller'))
. (Join-Path $PSScriptRoot 'common.ps1')
Assert-VpWindows
$InstallRoot = Get-VpFullPath $InstallRoot
$installation = Get-VpInstallation $InstallRoot
$config = Get-VpConfig $installation.config_path
Assert-VpPaths $InstallRoot $config.state_directory $config.media_directory
Stop-VpDesktop $InstallRoot
$release = Join-Path $InstallRoot ('releases\' + $installation.release_id)
& (Join-Path $release 'stop.ps1') -ConfigPath $installation.config_path
$lock = $null
$deadline = [DateTime]::UtcNow.AddSeconds(15)
do {
    try { $lock = [IO.File]::Open((Join-Path $config.state_directory 'run\launcher.lock'), 'OpenOrCreate', 'ReadWrite', 'None') }
    catch { if ([DateTime]::UtcNow -ge $deadline) { throw 'Launcher is still running; close it and retry uninstall.' }; Start-Sleep -Milliseconds 200 }
} while ($null -eq $lock)
try {
    $shortcutPath = Join-Path ([Environment]::GetFolderPath('Startup')) 'Video Puller.lnk'
    if (Test-Path -LiteralPath $shortcutPath) {
        $shortcut = (New-Object -ComObject WScript.Shell).CreateShortcut($shortcutPath)
        if (Test-VpOwnedShortcut $shortcut $InstallRoot) {
            Remove-Item -LiteralPath $shortcutPath -Force
        }
    }
    # Only the application's release tree is removed; state, archives and media survive.
    $releases = Join-Path $InstallRoot 'releases'
    if (Test-Path -LiteralPath $releases) { Remove-Item -LiteralPath $releases -Recurse -Force }
    Remove-Item -LiteralPath (Join-Path $InstallRoot 'VideoPuller.ps1') -Force -ErrorAction SilentlyContinue
    Remove-Item -LiteralPath (Join-Path $InstallRoot 'VideoPuller.exe') -Force -ErrorAction SilentlyContinue
    Write-Host 'Application binaries and its sign-in shortcut were removed.'
    Write-Host "Preserved state and installation record: $($config.state_directory)"
    Write-Host "Preserved media: $($config.media_directory)"
    Write-Host 'Jellyfin was not changed. Re-run install.ps1 with the same InstallRoot to reinstall.'
} finally { $lock.Dispose() }
