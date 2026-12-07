[CmdletBinding()]
param([ValidateSet('run', 'stop')][string]$Command = 'run')
$ErrorActionPreference = 'Stop'
$installation = Get-Content -LiteralPath (Join-Path $PSScriptRoot 'installation.json') -Raw -Encoding UTF8 | ConvertFrom-Json
if ($installation.release_id -notmatch '^win-[0-9a-f]{12}$') { throw 'Invalid installation record.' }
$release = Join-Path $PSScriptRoot ('releases\' + $installation.release_id)
if ($Command -eq 'stop') {
    & (Join-Path $release 'stop.ps1') -ConfigPath $installation.config_path
} else {
    & (Join-Path $release 'run.ps1') -ConfigPath $installation.config_path
}
