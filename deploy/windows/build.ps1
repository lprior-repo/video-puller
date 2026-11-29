[CmdletBinding()]
param(
    [string]$OutputDirectory = '',
    [string]$DownloadCache = (Join-Path $env:LOCALAPPDATA 'VideoPullerBuildCache'),
    [switch]$SkipArchive
)
. (Join-Path $PSScriptRoot 'common.ps1')
Assert-VpWindows
# Windows PowerShell 5.1 redraws download progress frequently enough to dominate
# large dependency downloads. Log bounded phase messages instead.
$script:ProgressPreference = 'SilentlyContinue'
$buildTimer = [Diagnostics.Stopwatch]::StartNew()
function Write-BuildPhase([string]$Message) {
    Write-Host ('[build +{0:n1}s] {1}' -f $buildTimer.Elapsed.TotalSeconds, $Message)
}
Write-BuildPhase 'Checking build toolchain and source identity'
$repo = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
if ([string]::IsNullOrEmpty($OutputDirectory)) { $OutputDirectory = Join-Path $repo 'dist\windows' }
$OutputDirectory = [IO.Path]::GetFullPath($OutputDirectory)
$packagePath = Join-Path $OutputDirectory 'video-puller-windows-x64'
if (Test-Path -LiteralPath $packagePath) { throw "Output already exists; choose a fresh OutputDirectory: $OutputDirectory" }
foreach ($tool in @('gleam', 'erl', 'rebar3', 'cl.exe', 'git')) { Get-Command $tool -ErrorAction Stop | Out-Null }
$csc = Join-Path $env:WINDIR 'Microsoft.NET\Framework64\v4.0.30319\csc.exe'
if (-not (Test-Path -LiteralPath $csc)) { throw 'The .NET Framework C# compiler is required.' }
$lock = Get-Content -LiteralPath (Join-Path $PSScriptRoot 'dependencies.lock.json') -Raw | ConvertFrom-Json
$toolchain = Get-Content -LiteralPath (Join-Path $repo 'mise.toml') -Raw
$gleamVersion = [regex]::Match($toolchain, '(?m)^gleam = "([^"]+)"').Groups[1].Value
$otpVersion = [regex]::Match($toolchain, '(?m)^erlang = "([^"]+)"').Groups[1].Value
if ($lock.artifacts.erlang.version -ne $otpVersion) { throw 'Update dependencies.lock.json together with the OTP pin in mise.toml.' }
if ((& gleam --version).Trim() -ne "gleam $gleamVersion") { throw "Build with Gleam $gleamVersion from mise.toml." }
$otpRoot = (& erl -noshell -eval 'io:put_chars(code:root_dir()), halt().' | Out-String).Trim()
if ($LASTEXITCODE -ne 0 -or -not (Test-Path -LiteralPath (Join-Path $otpRoot 'usr\include\erl_nif.h'))) {
    throw 'Cannot locate the Erlang development headers.'
}
$actualOtpFile = Get-ChildItem -LiteralPath (Join-Path $otpRoot 'releases') -Recurse -Filter OTP_VERSION | Select-Object -First 1
if ($null -eq $actualOtpFile -or (Get-Content -LiteralPath $actualOtpFile.FullName -Raw).Trim() -ne $otpVersion) {
    throw "Build with Erlang/OTP $otpVersion to match the bundled runtime."
}
$commit = (& git -C $repo rev-parse HEAD).Trim()
if ($LASTEXITCODE -ne 0 -or $commit -notmatch '^[0-9a-f]{40}$') { throw 'Cannot determine source commit.' }
$dirty = @(& git -C $repo status --porcelain --untracked-files=normal)
if ($dirty.Count -gt 0) { throw 'Build release packages from a clean committed checkout so their source identity is accurate.' }
$releaseId = 'win-' + $commit.Substring(0,12)
[IO.Directory]::CreateDirectory($OutputDirectory) | Out-Null
[IO.Directory]::CreateDirectory($DownloadCache) | Out-Null
$work = Join-Path $OutputDirectory ('.build-' + [Guid]::NewGuid().ToString('N'))
[IO.Directory]::CreateDirectory($work) | Out-Null
Add-Type -AssemblyName System.IO.Compression.FileSystem
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12

function Get-PinnedArtifact($Artifact) {
    if ($Artifact.sha256 -notmatch '^[0-9a-f]{64}$' -or $Artifact.url -notmatch '^https://github\.com/[^/]+/[^/]+/releases/download/[^/]+/[^/]+$' -or
        $Artifact.url -match '/(latest|nightly)/') { throw 'Dependency must have an immutable release URL and SHA-256.' }
    $filename = $Artifact.sha256.Substring(0,16) + '-' + ([Uri]$Artifact.url).Segments[-1]
    $destination = Join-Path $DownloadCache $filename
    if (Test-Path -LiteralPath $destination) {
        Write-BuildPhase "Verifying cached $filename"
        if ((Get-FileHash -LiteralPath $destination -Algorithm SHA256).Hash.ToLowerInvariant() -eq $Artifact.sha256) {
            Write-BuildPhase "Reusing SHA-256 verified $filename"
            return $destination
        }
        Remove-Item -LiteralPath $destination -Force
    }
    $temporary = "$destination.part"
    try {
        for ($attempt = 1; $attempt -le 3; $attempt++) {
            try {
                Write-BuildPhase "Downloading $filename (attempt $attempt of 3, timeout 300s)"
                Invoke-WebRequest -Uri $Artifact.url -OutFile $temporary -UseBasicParsing -TimeoutSec 300
                Write-BuildPhase ("Downloaded {0:n1} MiB; checking SHA-256 for {1}" -f ((Get-Item -LiteralPath $temporary).Length / 1MB), $filename)
                break
            } catch {
                Write-BuildPhase "Download attempt $attempt failed for $filename"
                if ($attempt -eq 3) { throw }
                Start-Sleep -Seconds (2 * $attempt)
            }
        }
        if ((Get-FileHash -LiteralPath $temporary -Algorithm SHA256).Hash.ToLowerInvariant() -ne $Artifact.sha256) {
            throw "SHA-256 mismatch for $($Artifact.url); no fallback download is permitted."
        }
        Move-Item -LiteralPath $temporary -Destination $destination
        Write-BuildPhase "Verified and cached $filename"
        return $destination
    } finally { if (Test-Path -LiteralPath $temporary) { Remove-Item -LiteralPath $temporary -Force } }
}

$originalRebar = $null
$esqliteConfig = $null
try {
    Push-Location $repo
    try {
        Write-BuildPhase 'Downloading Gleam dependencies and compiling native SQLite'
        Invoke-VpChecked 'gleam' @('deps', 'download')
        $esqlite = Join-Path $repo 'build\packages\esqlite'
        $esqliteConfig = Join-Path $esqlite 'rebar.config.script'
        $originalRebar = [IO.File]::ReadAllBytes($esqliteConfig)
        # esqlite 0.9.0's port_compiler hook emits Unix-only flags and a .so.
        # Compile its unchanged, Hex-verified source with x64 MSVC instead.
        $nifDir = Join-Path $esqlite 'priv'
        [IO.Directory]::CreateDirectory($nifDir) | Out-Null
        $nifPath = Join-Path $nifDir 'esqlite3_nif.dll'
        $defines = @('SQLITE_DQS=0', 'SQLITE_THREADSAFE=1', 'SQLITE_DEFAULT_MEMSTATUS=0',
            'SQLITE_DEFAULT_WAL_SYNCHRONOUS=1', 'SQLITE_LIKE_DOESNT_MATCH_BLOBS', 'SQLITE_MAX_EXPR_DEPTH=0',
            'SQLITE_OMIT_DEPRECATED', 'SQLITE_OMIT_PROGRESS_CALLBACK', 'SQLITE_USE_ALLOCA',
            'SQLITE_OMIT_AUTOINIT', 'SQLITE_USE_URI', 'SQLITE_ENABLE_FTS3', 'SQLITE_ENABLE_FTS3_PARENTHESIS',
            'SQLITE_ENABLE_FTS4', 'SQLITE_ENABLE_FTS5', 'SQLITE_ENABLE_MATH_FUNCTIONS',
            'SQLITE_ENABLE_JSON1', 'SQLITE_ENABLE_RTREE', 'SQLITE_ENABLE_GEOPOLY')
        $clArgs = @('/nologo', '/LD', '/MT', '/O2', '/std:c11', '/D_CRT_SECURE_NO_WARNINGS',
            ('/I' + (Join-Path $otpRoot 'usr\include')), ('/I' + (Join-Path $esqlite 'c_src\sqlite3')))
        $clArgs += @($defines | ForEach-Object { '/D' + $_ })
        $clArgs += @((Join-Path $esqlite 'c_src\esqlite3_nif.c'), (Join-Path $esqlite 'c_src\sqlite3\sqlite3.c'),
            '/link', ('/OUT:' + $nifPath))
        Push-Location $work
        try { Invoke-VpChecked 'cl.exe' $clArgs } finally { Pop-Location }
        [IO.File]::WriteAllText($esqliteConfig, '[{minimum_otp_vsn, "22.0"}, {erl_opts, [debug_info]}].', [Text.UTF8Encoding]::new($false))
        Write-BuildPhase 'Checking and exporting Erlang shipment'
        Invoke-VpChecked 'gleam' @('check')
        Invoke-VpChecked 'gleam' @('export', 'erlang-shipment')
    } finally {
        if ($null -ne $originalRebar) { [IO.File]::WriteAllBytes($esqliteConfig, $originalRebar) }
        Pop-Location
    }
    Write-BuildPhase 'Copying shipment and compiling Windows helpers'
    [IO.Directory]::CreateDirectory($packagePath) | Out-Null
    Copy-Item -LiteralPath (Join-Path $repo 'build\erlang-shipment') -Destination (Join-Path $packagePath 'shipment') -Recurse
    if (-not (Test-Path -LiteralPath (Join-Path $packagePath 'shipment\entrypoint.ps1'))) { throw 'Gleam did not export its Windows entrypoint.' }
    if (-not (Test-Path -LiteralPath (Join-Path $packagePath 'shipment\esqlite\priv\esqlite3_nif.dll'))) { throw 'The shipment is missing the Windows SQLite NIF.' }
    $toolsPath = Join-Path $packagePath 'tools'
    [IO.Directory]::CreateDirectory($toolsPath) | Out-Null
    Invoke-VpChecked $csc @('/nologo', '/optimize+', '/target:exe', '/platform:anycpu',
        ('/out:' + (Join-Path $toolsPath 'vp-process.exe')), (Join-Path $repo 'priv\windows\ProcessHost.cs'))
    Invoke-VpChecked $csc @('/nologo', '/optimize+', '/target:winexe', '/platform:anycpu',
        '/reference:System.Windows.Forms.dll', '/reference:System.Drawing.dll', '/reference:System.Web.Extensions.dll',
        ('/out:' + (Join-Path $toolsPath 'vp-desktop.exe')), (Join-Path $repo 'priv\windows\Desktop.cs'))
    $platformDir = Join-Path $packagePath 'shipment\video_puller\priv\windows'
    [IO.Directory]::CreateDirectory($platformDir) | Out-Null
    Invoke-VpChecked $csc @('/nologo', '/optimize+', '/target:exe', '/platform:anycpu',
        ('/out:' + (Join-Path $platformDir 'vp-platform.exe')), (Join-Path $repo 'priv\windows\Platform.cs'))
    $runtimeExtract = Join-Path $work 'otp'
    $runtimeArchive = Get-PinnedArtifact $lock.artifacts.erlang
    Write-BuildPhase 'Extracting pinned Erlang runtime'
    [IO.Compression.ZipFile]::ExtractToDirectory($runtimeArchive, $runtimeExtract)
    if (-not (Test-Path -LiteralPath (Join-Path $runtimeExtract 'bin\erl.exe')) -or
        -not (Test-Path -LiteralPath (Join-Path $runtimeExtract 'vc_redist.exe'))) { throw 'Unexpected OTP archive layout.' }
    Write-BuildPhase 'Copying and smoke-testing relocatable Erlang runtime'
    Copy-Item -LiteralPath $runtimeExtract -Destination (Join-Path $packagePath 'runtime') -Recurse
    $runtime = Join-Path $packagePath 'runtime'
    # OTP 28 discovers its runtime relative to erl.exe when no legacy erl.ini exists.
    Get-ChildItem -LiteralPath $runtime -Recurse -Filter erl.ini | Remove-Item -Force
    Invoke-VpChecked (Join-Path $runtime 'bin\erl.exe') @('-noshell', '-eval', 'halt().')
    Copy-Item -LiteralPath (Get-PinnedArtifact $lock.artifacts.ytdl_sub) -Destination (Join-Path $toolsPath 'ytdl-sub.exe')
    Copy-Item -LiteralPath (Get-PinnedArtifact $lock.artifacts.yt_dlp) -Destination (Join-Path $toolsPath 'yt-dlp.exe')
    $denoExtract = Join-Path $work 'deno'
    $denoArchive = Get-PinnedArtifact $lock.artifacts.deno
    Write-BuildPhase 'Extracting pinned Deno runtime'
    [IO.Compression.ZipFile]::ExtractToDirectory($denoArchive, $denoExtract)
    Copy-Item -LiteralPath (Join-Path $denoExtract 'deno.exe') -Destination $toolsPath
    $ffmpegExtract = Join-Path $work 'ffmpeg'
    $ffmpegArchive = Get-PinnedArtifact $lock.artifacts.ffmpeg
    Write-BuildPhase 'Extracting pinned FFmpeg tools'
    [IO.Compression.ZipFile]::ExtractToDirectory($ffmpegArchive, $ffmpegExtract)
    $ffmpeg = @(Get-ChildItem -LiteralPath $ffmpegExtract -Recurse -Filter ffmpeg.exe)
    if ($ffmpeg.Count -ne 1) { throw 'Unexpected FFmpeg archive layout.' }
    Copy-Item -LiteralPath $ffmpeg[0].FullName -Destination $toolsPath
    Copy-Item -LiteralPath (Join-Path $ffmpeg[0].Directory.FullName 'ffprobe.exe') -Destination $toolsPath
    $notices = Join-Path $packagePath 'third-party\ffmpeg'
    [IO.Directory]::CreateDirectory($notices) | Out-Null
    Get-ChildItem -LiteralPath $ffmpeg[0].Directory.Parent.FullName -Force |
        Where-Object { $_.Name -ne 'bin' } | Copy-Item -Destination $notices -Recurse
    Write-BuildPhase 'Copying launchers, documentation, and notices'
    foreach ($file in @('common.ps1','run.ps1','shipment-host.ps1','stop.ps1','install.ps1','uninstall.ps1','setup-action.ps1','VideoPuller.ps1','channels.txt','dependencies.lock.json')) {
        Copy-Item -LiteralPath (Join-Path $PSScriptRoot $file) -Destination $packagePath
    }
    Copy-Item -LiteralPath (Join-Path $repo 'docs\WINDOWS.md') -Destination (Join-Path $packagePath 'WINDOWS.md')
    foreach ($file in @('LICENSE', 'LICENSE.md', 'COPYING')) {
        if (Test-Path -LiteralPath (Join-Path $repo $file)) { Copy-Item -LiteralPath (Join-Path $repo $file) -Destination $packagePath }
    }
    Write-BuildPhase 'Hashing package files'
    $files = @(Get-ChildItem -LiteralPath $packagePath -Recurse -File | Sort-Object FullName | ForEach-Object {
        [ordered]@{ path = $_.FullName.Substring($packagePath.Length + 1).Replace('\','/');
            sha256 = (Get-FileHash -LiteralPath $_.FullName -Algorithm SHA256).Hash.ToLowerInvariant() }
    })
    Write-VpJson (Join-Path $packagePath 'package-manifest.json') ([ordered]@{
        schema_version = 1; platform = 'windows-x64'; release_id = $releaseId; source_commit = $commit
        gleam = $gleamVersion; erlang = $otpVersion; files = $files
    })
    Write-BuildPhase ("Verifying integrity manifest ({0} files)" -f $files.Count)
    Test-VpPackage $packagePath | Out-Null
    if (-not $SkipArchive) {
        $zip = Join-Path $OutputDirectory ($releaseId + '-windows-x64.zip')
        Write-BuildPhase 'Compressing package ZIP'
        [IO.Compression.ZipFile]::CreateFromDirectory($packagePath, $zip, [IO.Compression.CompressionLevel]::Optimal, $false)
        Write-BuildPhase ("Hashing package ZIP ({0:n1} MiB)" -f ((Get-Item -LiteralPath $zip).Length / 1MB))
        $hash = (Get-FileHash -LiteralPath $zip -Algorithm SHA256).Hash.ToLowerInvariant()
        [IO.File]::WriteAllText("$zip.sha256", "$hash  $([IO.Path]::GetFileName($zip))`n", [Text.UTF8Encoding]::new($false))
    }
    Write-BuildPhase "Built package: $packagePath"
} finally {
    if (Test-Path -LiteralPath $work) {
        Write-BuildPhase 'Removing temporary build files'
        Remove-Item -LiteralPath $work -Recurse -Force
    }
}
