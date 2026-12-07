Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

function Assert-VpWindows {
    if ($env:OS -ne 'Windows_NT' -or -not [Environment]::Is64BitOperatingSystem) {
        throw 'This package requires 64-bit Windows 11.'
    }
    if ($PSVersionTable.PSVersion -lt [version]'5.1') {
        throw 'Windows PowerShell 5.1 or newer is required.'
    }
}

function Test-VpVisualCppRuntime([string]$Redistributable) {
    $info = [Diagnostics.FileVersionInfo]::GetVersionInfo($Redistributable)
    $minimum = [version]([regex]::Match($info.ProductVersion, '\d+\.\d+\.\d+(\.\d+)?').Value)
    $installed = Get-ItemProperty -LiteralPath 'HKLM:\SOFTWARE\Microsoft\VisualStudio\14.0\VC\Runtimes\x64' -ErrorAction SilentlyContinue
    if ($null -eq $installed -or $installed.Installed -ne 1) { return $false }
    return [version]($installed.Version.TrimStart('v')) -ge $minimum
}

function Write-VpJson([string]$Path, $Value) {
    $temporary = "$Path.$([Guid]::NewGuid().ToString('N')).tmp"
    try {
        [IO.File]::WriteAllText($temporary, ($Value | ConvertTo-Json -Depth 12), [Text.UTF8Encoding]::new($false))
        if (Test-Path -LiteralPath $Path) {
            # PowerShell coerces $null to an empty string for this CLR overload.
            # NullString preserves a real null backup path for atomic replacement.
            [IO.File]::Replace($temporary, $Path, [System.Management.Automation.Language.NullString]::Value)
        } else {
            [IO.File]::Move($temporary, $Path)
        }
    } finally {
        if (Test-Path -LiteralPath $temporary) { Remove-Item -LiteralPath $temporary -Force }
    }
}

function Stop-VpDesktop([string]$InstallRoot) {
    $desktop = Join-Path $InstallRoot 'VideoPuller.exe'
    if (-not (Test-Path -LiteralPath $desktop)) { return }
    $control = Start-Process -FilePath $desktop -ArgumentList '--quit' -PassThru
    try {
        if (-not $control.WaitForExit(60000)) {
            $control.Kill()
            throw 'Video Puller did not close in time. Close its tray app and retry.'
        }
        if ($control.ExitCode -ne 0) { throw 'Video Puller could not stop safely. Close its tray app and retry.' }
    } finally { $control.Dispose() }
    # Windows can retain the image briefly while the tray's final thread exits.
    $deadline = [DateTime]::UtcNow.AddSeconds(5)
    do {
        try {
            $image = [IO.File]::Open($desktop, 'Open', 'Read', 'None')
            $image.Dispose()
            return
        } catch {
            if ([DateTime]::UtcNow -ge $deadline) { throw 'Video Puller is still closing. Retry in a moment.' }
            Start-Sleep -Milliseconds 100
        }
    } while ($true)
}

function Test-VpOwnedShortcut($Shortcut, [string]$InstallRoot) {
    return $Shortcut.TargetPath.Equals((Join-Path $InstallRoot 'VideoPuller.exe'), [StringComparison]::OrdinalIgnoreCase) -or
        $Shortcut.Arguments.IndexOf((Join-Path $InstallRoot 'VideoPuller.ps1'), [StringComparison]::OrdinalIgnoreCase) -ge 0
}

function Get-VpFullPath([string]$Path) {
    if ([string]::IsNullOrWhiteSpace($Path) -or -not [IO.Path]::IsPathRooted($Path)) {
        throw "An absolute Windows path is required: $Path"
    }
    return [IO.Path]::GetFullPath($Path).TrimEnd('\', '/')
}

function Test-VpWithin([string]$Child, [string]$Parent) {
    return $Child.Equals($Parent, [StringComparison]::OrdinalIgnoreCase) -or
        $Child.StartsWith($Parent.TrimEnd('\', '/') + '\', [StringComparison]::OrdinalIgnoreCase)
}

function Assert-VpPaths([string]$InstallRoot, [string]$StateDirectory, [string]$MediaDirectory) {
    foreach ($path in @($InstallRoot, $StateDirectory, $MediaDirectory)) {
        if ([IO.Path]::GetPathRoot($path).TrimEnd('\') -eq $path.TrimEnd('\')) {
            throw 'Use an application subdirectory, not a drive root.'
        }
        if ((Test-Path -LiteralPath $path) -and ((Get-Item -LiteralPath $path).Attributes -band [IO.FileAttributes]::ReparsePoint)) {
            throw "The configured root cannot be a symlink or junction: $path"
        }
    }
    if ($StateDirectory.StartsWith('\\') -or $InstallRoot.StartsWith('\\')) {
        throw 'Application files and SQLite state must be on a local Windows disk.'
    }
    $drive = [IO.DriveInfo]::new([IO.Path]::GetPathRoot($StateDirectory))
    if ($drive.DriveType -ne [IO.DriveType]::Fixed) {
        throw 'SQLite state must be on a fixed local disk, separate from media.'
    }
    if ((Test-VpWithin $MediaDirectory $StateDirectory) -or (Test-VpWithin $StateDirectory $MediaDirectory) -or
        (Test-VpWithin $MediaDirectory $InstallRoot) -or (Test-VpWithin $InstallRoot $MediaDirectory)) {
        throw 'Media must be outside application and private state directories.'
    }
    if ((Test-VpWithin $StateDirectory (Join-Path $InstallRoot 'releases')) -or
        (Test-VpWithin $InstallRoot $StateDirectory)) {
        throw 'Private state cannot contain application files or live in a release directory.'
    }
    $backups = Join-Path $InstallRoot 'backups'
    if ((Test-VpWithin $StateDirectory $backups) -or (Test-VpWithin $backups $StateDirectory)) {
        throw 'Private state and its backup directory must be separate.'
    }
}

function Set-VpPrivateDirectory([string]$Path) {
    [IO.Directory]::CreateDirectory($Path) | Out-Null
    $acl = [Security.AccessControl.DirectorySecurity]::new()
    $user = [Security.Principal.WindowsIdentity]::GetCurrent().User
    $acl.SetOwner($user)
    $acl.SetAccessRuleProtection($true, $false)
    $inherit = [Security.AccessControl.InheritanceFlags]'ContainerInherit, ObjectInherit'
    foreach ($sid in @($user, [Security.Principal.SecurityIdentifier]::new('S-1-5-18'),
        [Security.Principal.SecurityIdentifier]::new('S-1-5-32-544'))) {
        $rule = [Security.AccessControl.FileSystemAccessRule]::new($sid, 'FullControl', $inherit, 'None', 'Allow')
        $acl.AddAccessRule($rule)
    }
    Set-Acl -LiteralPath $Path -AclObject $acl
}

function Test-VpPackage([string]$PackageDirectory) {
    $manifestPath = Join-Path $PackageDirectory 'package-manifest.json'
    $manifest = Get-Content -LiteralPath $manifestPath -Raw -Encoding UTF8 | ConvertFrom-Json
    if ($manifest.schema_version -ne 1 -or $manifest.platform -ne 'windows-x64' -or
        $manifest.release_id -notmatch '^win-[0-9a-f]{12}$') { throw 'Invalid Windows package manifest.' }
    $root = [IO.Path]::GetFullPath($PackageDirectory)
    $declared = [Collections.Generic.HashSet[string]]::new([StringComparer]::OrdinalIgnoreCase)
    foreach ($file in $manifest.files) {
        if ($file.path -match '(^[\/]|:|(^|[\/])\.\.([\/]|$))' -or $file.sha256 -notmatch '^[0-9a-f]{64}$') {
            throw 'Unsafe package manifest entry.'
        }
        $path = [IO.Path]::GetFullPath((Join-Path $root $file.path))
        if (-not (Test-VpWithin $path $root)) { throw 'Package entry escapes package directory.' }
        if (-not $declared.Add($path)) { throw 'Duplicate package manifest entry.' }
        if (-not (Test-Path -LiteralPath $path -PathType Leaf) -or
            (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash.ToLowerInvariant() -ne $file.sha256) {
            throw "Package verification failed: $($file.path)"
        }
    }
    foreach ($actual in (Get-ChildItem -LiteralPath $root -Recurse -File -Force)) {
        if ($actual.FullName -ne $manifestPath -and -not $declared.Contains($actual.FullName)) {
            throw "Unlisted package file: $($actual.FullName)"
        }
    }
    foreach ($required in @('run.ps1', 'common.ps1', 'shipment-host.ps1', 'shipment\entrypoint.ps1', 'runtime\bin\erl.exe', 'runtime\vc_redist.exe',
        'tools\ytdl-sub.exe', 'tools\yt-dlp.exe', 'tools\ffmpeg.exe', 'tools\ffprobe.exe',
        'tools\deno.exe', 'tools\vp-process.exe', 'tools\vp-desktop.exe', 'shipment\video_puller\priv\windows\vp-platform.exe')) {
        if (-not (Test-Path -LiteralPath (Join-Path $root $required) -PathType Leaf)) {
            throw "Incomplete Windows package: $required"
        }
    }
    return $manifest
}

function Get-VpInstallation([string]$InstallRoot) {
    $path = Join-Path $InstallRoot 'installation.json'
    $installation = Get-Content -LiteralPath $path -Raw -Encoding UTF8 | ConvertFrom-Json
    if ($installation.schema_version -ne 1 -or $installation.release_id -notmatch '^win-[0-9a-f]{12}$') {
        throw 'Invalid installation record.'
    }
    return $installation
}

function Get-VpConfig([string]$ConfigPath) {
    $config = Get-Content -LiteralPath $ConfigPath -Raw -Encoding UTF8 | ConvertFrom-Json
    if ($config.schema_version -ne 1 -or $config.port -lt 1024 -or $config.port -gt 65535 -or
        $config.min_free_gb -lt 1 -or $config.min_free_gb -gt 1048576 -or
        $config.subscription_backfill -isnot [bool] -or $config.secret_key.Length -lt 32) {
        throw 'Invalid configuration schema, port, or disk reserve.'
    }
    if (($config.PSObject.Properties.Name -contains 'jellyfin') -and $config.jellyfin.delete_watched -isnot [bool]) {
        throw 'jellyfin.delete_watched must be a JSON boolean, not a quoted string.'
    }
    return $config
}

function Invoke-VpChecked([string]$Executable, [string[]]$Arguments) {
    & $Executable @Arguments
    if ($LASTEXITCODE -ne 0) { throw "$Executable failed with exit code $LASTEXITCODE" }
}
