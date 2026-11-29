[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$Entrypoint)
$ErrorActionPreference = 'Stop'
try {
    # Invoke Gleam's generated launcher, and preserve the Erlang process exit status.
    & $Entrypoint run
    if ($null -eq $LASTEXITCODE) { exit 1 }
    exit $LASTEXITCODE
} catch {
    [Console]::Error.WriteLine($_.ToString())
    exit 1
}
