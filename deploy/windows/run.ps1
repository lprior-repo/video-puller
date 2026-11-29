[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$ConfigPath)
. (Join-Path $PSScriptRoot 'common.ps1')
Assert-VpWindows
$config = Get-VpConfig $ConfigPath
$state = Get-VpFullPath $config.state_directory
$media = Get-VpFullPath $config.media_directory
Assert-VpPaths (Get-VpFullPath $config.install_root) $state $media
foreach ($directory in @($state, $media, (Join-Path $media 'library'), (Join-Path $media 'downloads'),
    (Join-Path $media '.working'), (Join-Path $state 'run'), (Join-Path $state 'logs'), (Join-Path $state '.cache'))) {
    [IO.Directory]::CreateDirectory($directory) | Out-Null
}
$lock = $null
try {
    $lock = [IO.File]::Open((Join-Path $state 'run\launcher.lock'), 'OpenOrCreate', 'ReadWrite', 'None')
} catch { throw 'Video Puller is already running for this state directory. Stop it before starting another instance.' }
try {
    # Never inherit account/session access or Erlang injection options from a developer shell.
    foreach ($name in @('YOUTUBE_COOKIE_FILE', 'YOUTUBE_SESSION_BROWSER', 'YOUTUBE_SESSION_PYTHON',
        'YOUTUBE_SESSION_HELPER', 'PLEX_TOKEN', 'PLEX_URL', 'PLEX_SERVER_URL', 'STORAGE_VOLUME',
        'STORAGE_VOLUME_UUID', 'ERL_FLAGS', 'ERL_AFLAGS', 'ERL_ZFLAGS', 'ERL_LIBS', 'ERL_ROOTDIR',
        'JELLYFIN_API_KEY', 'JELLYFIN_API_KEY_FILE', 'JELLYFIN_LIBRARY_ID', 'JELLYFIN_USER_ID', 'JELLYFIN_URL',
        'JELLYFIN_DELETE_WATCHED', 'ALLOWED_HOSTS')) {
        [Environment]::SetEnvironmentVariable($name, $null, 'Process')
    }
    $env:PATH = (Join-Path $PSScriptRoot 'runtime\bin') + ';' + (Join-Path $PSScriptRoot 'tools') + ';' + $env:PATH
    $env:DATA_DIR = $state
    $env:STATE_BACKUP_DIR = Join-Path $config.install_root 'backups'
    $env:DB_PATH = Join-Path $state 'video_eater.db'
    $env:LIBRARY_DIR = Join-Path $media 'library'
    $env:OUTPUT_DIR = Join-Path $media 'downloads'
    $env:WORK_DIR = Join-Path $media '.working'
    $env:STORAGE_CHECK_PATH = $media
    $env:MIN_FREE_GB = [string]$config.min_free_gb
    $env:HOST = '127.0.0.1'
    $env:PORT = [string]$config.port
    $env:MEDIA_SERVER = 'jellyfin'
    $env:JELLYFIN_DELETE_WATCHED = 'false'
    if ($config.PSObject.Properties.Name -contains 'jellyfin') {
        $env:JELLYFIN_URL = [string]$config.jellyfin.url
        if (-not [string]::IsNullOrWhiteSpace($config.jellyfin.api_key_file)) {
            $env:JELLYFIN_API_KEY_FILE = [string]$config.jellyfin.api_key_file
        }
        if (-not [string]::IsNullOrWhiteSpace($config.jellyfin.library_id)) {
            $env:JELLYFIN_LIBRARY_ID = [string]$config.jellyfin.library_id
        }
        if (-not [string]::IsNullOrWhiteSpace($config.jellyfin.user_id)) {
            $env:JELLYFIN_USER_ID = [string]$config.jellyfin.user_id
        }
        $env:JELLYFIN_DELETE_WATCHED = ([bool]$config.jellyfin.delete_watched).ToString().ToLowerInvariant()
    }
    $env:STATIC_DIR = Join-Path $PSScriptRoot 'shipment\video_puller\priv\static'
    $env:CHANNELS_TEMPLATE = Join-Path $PSScriptRoot 'channels.txt'
    $env:SECRET_KEY = $config.secret_key
    $env:SUBSCRIPTION_WORKERS = '1'
    $env:SUBSCRIPTION_DAYS = '0'
    $env:SUBSCRIPTION_SKIP_RESTRICTED = 'true'
    $env:PLEX_MANAGED_TRASH_CLEANUP = 'false'
    $env:MAX_CONCURRENCY = '1'
    $env:SUBSCRIPTION_BACKFILL = ([bool]$config.subscription_backfill).ToString().ToLowerInvariant()
    $env:CHANNEL_TIMEOUT_MINUTES = '10'
    $env:RECENT_VIDEOS = '5'
    $env:POLL_TIMEOUT_MINUTES = '60'
    $env:VIDEO_PULLER_PROCESS_HELPER = Join-Path $PSScriptRoot 'tools\vp-process.exe'
    $env:XDG_CACHE_HOME = Join-Path $state '.cache'
    $env:DENO_DIR = Join-Path $state '.cache\deno'
    $env:PYTHONUTF8 = '1'
    $env:PYTHONIOENCODING = 'utf-8'
    $env:ERL_CRASH_DUMP = Join-Path $state 'logs\erl_crash.dump'
    $env:ERL_CRASH_DUMP_SECONDS = '5'
    $serverJobs = Join-Path $state 'run\server'
    [IO.Directory]::CreateDirectory($serverJobs) | Out-Null
    Invoke-VpChecked $env:VIDEO_PULLER_PROCESS_HELPER @('reap', '--state', $serverJobs)
    $shell = Join-Path $env:WINDIR 'System32\WindowsPowerShell\v1.0\powershell.exe'
    $entrypoint = Join-Path $PSScriptRoot 'shipment\entrypoint.ps1'
    $shipmentHost = Join-Path $PSScriptRoot 'shipment-host.ps1'
    Write-Host "Video Puller: http://127.0.0.1:$($config.port)"
    Write-Host "Jellyfin Shows library: $env:LIBRARY_DIR"
    Write-Host 'Close this window or press Ctrl+C to stop. The separate Jellyfin server remains running.'
    Push-Location $state
    try {
        & $env:VIDEO_PULLER_PROCESS_HELPER run --owner $PID --state $serverJobs --no-stdin-monitor --quiet-ready -- `
            $shell -NoLogo -NoProfile -NonInteractive -ExecutionPolicy Bypass -File $shipmentHost -Entrypoint $entrypoint
        $code = $LASTEXITCODE
    } finally { Pop-Location }
    if ($code -ne 0) { throw "Video Puller stopped with exit code $code. See the console and $state\logs." }
} finally { if ($null -ne $lock) { $lock.Dispose() } }
