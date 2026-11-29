[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$PackageDirectory,
    [Parameter(Mandatory)][string]$OutputDirectory,
    [string]$DownloadCache = (Join-Path $env:LOCALAPPDATA 'VideoPullerBuildCache')
)
. (Join-Path $PSScriptRoot 'common.ps1')
Assert-VpWindows
$script:ProgressPreference = 'SilentlyContinue'
$manifest = Test-VpPackage ([IO.Path]::GetFullPath($PackageDirectory))
$PackageDirectory = [IO.Path]::GetFullPath($PackageDirectory)
$OutputDirectory = [IO.Path]::GetFullPath($OutputDirectory)
$repo = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
$lock = Get-Content -LiteralPath (Join-Path $PSScriptRoot 'setup-dependencies.lock.json') -Raw | ConvertFrom-Json
$project = Get-Content -LiteralPath (Join-Path $repo 'gleam.toml') -Raw
$version = [regex]::Match($project, '(?m)^version = "([0-9]+\.[0-9]+\.[0-9]+)"').Groups[1].Value
if ([string]::IsNullOrWhiteSpace($version)) { throw 'Cannot determine the application version.' }
foreach ($directory in @($OutputDirectory, $DownloadCache)) { [IO.Directory]::CreateDirectory($directory) | Out-Null }
$work = Join-Path $OutputDirectory ('.setup-build-' + [Guid]::NewGuid().ToString('N'))
[IO.Directory]::CreateDirectory($work) | Out-Null
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12

function Get-SetupDependency($Artifact) {
    if ($Artifact.sha256 -notmatch '^[0-9a-f]{64}$' -or
        ($Artifact.url -notmatch '^https://github\.com/jrsoftware/issrc/releases/download/is-[0-9_]+/innosetup-[0-9.]+-x64\.exe$' -and
         $Artifact.url -notmatch '^https://repo\.jellyfin\.org/files/server/windows/stable/v[0-9.]+/amd64/jellyfin_[0-9.]+_windows-x64\.exe$')) {
        throw 'Setup dependencies require an official versioned URL and SHA-256.'
    }
    $filename = $Artifact.sha256.Substring(0,16) + '-' + ([Uri]$Artifact.url).Segments[-1]
    $destination = Join-Path $DownloadCache $filename
    if (Test-Path -LiteralPath $destination) {
        if ((Get-FileHash -LiteralPath $destination -Algorithm SHA256).Hash.ToLowerInvariant() -eq $Artifact.sha256) {
            Write-Host "Using verified setup dependency: $filename"
            return $destination
        }
        Remove-Item -LiteralPath $destination -Force
    }
    $temporary = "$destination.part"
    try {
        for ($attempt = 1; $attempt -le 3; $attempt++) {
            try {
                Write-Host "Downloading $filename (attempt $attempt of 3)"
                Invoke-WebRequest -Uri $Artifact.url -OutFile $temporary -UseBasicParsing -TimeoutSec 300
                break
            } catch { if ($attempt -eq 3) { throw }; Start-Sleep -Seconds (2 * $attempt) }
        }
        if ((Get-FileHash -LiteralPath $temporary -Algorithm SHA256).Hash.ToLowerInvariant() -ne $Artifact.sha256) {
            throw "Setup dependency checksum mismatch: $filename"
        }
        Move-Item -LiteralPath $temporary -Destination $destination
        return $destination
    } finally { if (Test-Path -LiteralPath $temporary) { Remove-Item -LiteralPath $temporary -Force } }
}

$environment = @{}
try {
    $compilerInstaller = Get-SetupDependency $lock.artifacts.inno_setup
    $signature = Get-AuthenticodeSignature -LiteralPath $compilerInstaller
    if ($signature.Status -ne 'Valid' -or $signature.SignerCertificate.Subject -notmatch 'Pyrsys') {
        throw 'The pinned Inno Setup compiler did not have the expected valid publisher signature.'
    }
    $compilerDirectory = Join-Path $work 'compiler'
    $compilerArguments = @('/VERYSILENT','/SUPPRESSMSGBOXES','/NORESTART','/SP-','/CURRENTUSER','/PORTABLE=1',
        ('/DIR="' + $compilerDirectory + '"'))
    $bootstrap = Start-Process -FilePath $compilerInstaller -ArgumentList $compilerArguments -PassThru
    try {
        if (-not $bootstrap.WaitForExit(120000)) { $bootstrap.Kill(); throw 'Inno Setup compiler installation timed out.' }
        if ($bootstrap.ExitCode -ne 0) { throw "Inno Setup compiler installation failed ($($bootstrap.ExitCode))." }
    } finally { $bootstrap.Dispose() }
    $compiler = Join-Path $compilerDirectory 'ISCC.exe'
    if (-not (Test-Path -LiteralPath $compiler)) { throw 'The portable compiler is missing ISCC.exe.' }
    # ISCC.exe's PE ProductVersion is 0.0.0.0; the compiler engine exposes its
    # actual release version through the documented --version command.
    $compilerVersion = (& $compiler '--version' | Out-String).Trim()
    if ($LASTEXITCODE -ne 0 -or $compilerVersion -ne $lock.artifacts.inno_setup.version) {
        throw "Unexpected Inno Setup compiler version: $compilerVersion"
    }
    $vendor = Get-SetupDependency $lock.artifacts.jellyfin
    $vendorDirectory = Join-Path $OutputDirectory 'setup-dependencies'
    [IO.Directory]::CreateDirectory($vendorDirectory) | Out-Null
    $vendorPath = Join-Path $vendorDirectory 'Jellyfin-Setup.exe'
    Copy-Item -LiteralPath $vendor -Destination $vendorPath -Force
    $values = @{
        VP_SETUP_PAYLOAD = $PackageDirectory; VP_SETUP_OUTPUT = $OutputDirectory
        VP_SETUP_VERSION = $version; VP_SETUP_SOURCE_SHA = $manifest.source_commit
        VP_SETUP_JELLYFIN = $vendorPath; VP_SETUP_JELLYFIN_SHA = $lock.artifacts.jellyfin.sha256
    }
    foreach ($name in $values.Keys) {
        $environment[$name] = [Environment]::GetEnvironmentVariable($name, 'Process')
        [Environment]::SetEnvironmentVariable($name, $values[$name], 'Process')
    }
    Write-Host 'Compiling the Windows setup wizard and bundled Jellyfin installer'
    Invoke-VpChecked $compiler @('/Qp', (Join-Path $PSScriptRoot 'setup.iss'))
    $setup = Join-Path $OutputDirectory 'VideoPuller-Setup.exe'
    if (-not (Test-Path -LiteralPath $setup)) { throw 'The compiler did not produce VideoPuller-Setup.exe.' }
    $hash = (Get-FileHash -LiteralPath $setup -Algorithm SHA256).Hash.ToLowerInvariant()
    [IO.File]::WriteAllText("$setup.sha256", "$hash  VideoPuller-Setup.exe`n", [Text.UTF8Encoding]::new($false))
    Write-VpJson (Join-Path $OutputDirectory 'setup-manifest.json') ([ordered]@{
        schema_version = 1; source_commit = $manifest.source_commit; sha256 = $hash
        jellyfin_version = $lock.artifacts.jellyfin.version; jellyfin_sha256 = $lock.artifacts.jellyfin.sha256
        compiler_version = $lock.artifacts.inno_setup.version
    })
    Write-Host "Built one-file installer: $setup"
} finally {
    foreach ($name in $environment.Keys) { [Environment]::SetEnvironmentVariable($name, $environment[$name], 'Process') }
    if (Test-Path -LiteralPath $work) { Remove-Item -LiteralPath $work -Recurse -Force }
}
