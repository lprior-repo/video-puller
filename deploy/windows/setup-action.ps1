[CmdletBinding()]
param(
    [Parameter(Mandatory)][ValidateSet('inspect','install','uninstall')][string]$Action,
    [Parameter(Mandatory)][string]$InstallRoot,
    [string]$MediaDirectory = '',
    [ValidateSet('enabled','disabled')][string]$LoginStartup = 'disabled',
    [ValidateRange(1024,65535)][int]$Port = 8080,
    [ValidateRange(1,1048576)][int]$MinFreeGB = 5,
    [Parameter(Mandatory)][string]$ResultPath
)
. (Join-Path $PSScriptRoot 'common.ps1')
$logPath = "$ResultPath.log"
try {
    Assert-VpWindows
    $InstallRoot = Get-VpFullPath $InstallRoot
    if ($Action -eq 'inspect') {
        $installed = Test-Path -LiteralPath (Join-Path $InstallRoot 'installation.json')
        $media = Join-Path ([Environment]::GetFolderPath('MyVideos')) 'VideoPuller'
        if ($installed) {
            $record = Get-VpInstallation $InstallRoot
            $config = Get-VpConfig $record.config_path
            $media = $config.media_directory
        }
        [IO.File]::WriteAllText($ResultPath, "[installation]`r`ninstalled=$([int]$installed)`r`nmedia=$media`r`n", [Text.Encoding]::Unicode)
        exit 0
    }
    if ($Action -eq 'install') {
        Stop-VpDesktop $InstallRoot
        $parameters = @{
            InstallRoot = $InstallRoot; LoginStartup = $LoginStartup
            Port = $Port; MinFreeGB = $MinFreeGB; InstallVCRuntime = $true
        }
        if (-not [string]::IsNullOrWhiteSpace($MediaDirectory)) { $parameters.MediaDirectory = $MediaDirectory }
        & (Join-Path $PSScriptRoot 'install.ps1') @parameters *> $logPath
    } else {
        & (Join-Path $PSScriptRoot 'uninstall.ps1') -InstallRoot $InstallRoot *> $logPath
    }
    [IO.File]::WriteAllText($ResultPath, '[result]' + "`r`nmessage=Completed`r`n", [Text.Encoding]::Unicode)
    exit 0
} catch {
    $message = $_.Exception.Message.Replace("`r", ' ').Replace("`n", ' ')
    [IO.File]::WriteAllText($ResultPath, "[result]`r`nmessage=$message`r`n", [Text.Encoding]::Unicode)
    $_ | Out-String | Add-Content -LiteralPath $logPath -Encoding UTF8
    exit 1
}
