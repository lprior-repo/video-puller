[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$ConfigPath)
. (Join-Path $PSScriptRoot 'common.ps1')
Assert-VpWindows
$config = Get-VpConfig $ConfigPath
$serverJobs = Join-Path $config.state_directory 'run\server'
if (Test-Path -LiteralPath $serverJobs) {
    Invoke-VpChecked (Join-Path $PSScriptRoot 'tools\vp-process.exe') @('stop-all', '--state', $serverJobs)
}
Write-Host 'Stopped Video Puller processes belonging to this installation.'
