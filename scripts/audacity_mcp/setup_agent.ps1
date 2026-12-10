[CmdletBinding()]
param(
    [string]$InstallDirectory = (Join-Path $env:LOCALAPPDATA 'AudacityMCP'),
    [string]$ConfigPath = (Join-Path $env:APPDATA 'Code\User\mcp.json'),
    [switch]$ReplaceExistingServer
)

$ErrorActionPreference = 'Stop'

if (-not $env:LOCALAPPDATA -or -not $env:APPDATA) {
    throw 'LOCALAPPDATA and APPDATA must be set for the current Windows user.'
}

$pythonLauncher = Get-Command py -ErrorAction SilentlyContinue
if (-not $pythonLauncher) {
    throw 'Python 3.10 or later is required. Install Python and enable the Windows py launcher, then run this script again.'
}

$pythonVersionText = & $pythonLauncher.Source -3 -c 'import sys; print("%d.%d" % sys.version_info[:2])'
if ($LASTEXITCODE -ne 0 -or -not $pythonVersionText) {
    throw 'Could not find a Python 3 interpreter using the py launcher.'
}

try {
    $pythonVersion = [version]$pythonVersionText.Trim()
}
catch {
    throw "Could not parse Python version: $pythonVersionText"
}

if ($pythonVersion -lt [version]'3.10') {
    throw "Python 3.10 or later is required; found Python $pythonVersionText."
}

$packagePath = (Resolve-Path -LiteralPath $PSScriptRoot).Path
$jsoncParser = Join-Path $packagePath 'jsonc.py'
$InstallDirectory = [System.IO.Path]::GetFullPath($InstallDirectory)
$ConfigPath = [System.IO.Path]::GetFullPath($ConfigPath)
$serverCommand = Join-Path $InstallDirectory 'Scripts\audacity-mcp.exe'
$venvPython = Join-Path $InstallDirectory 'Scripts\python.exe'

$config = $null
$servers = $null
$existingServer = $null
$configExists = Test-Path -LiteralPath $ConfigPath -PathType Leaf

if ($configExists) {
    $configJson = & $pythonLauncher.Source -3 $jsoncParser $ConfigPath
    if ($LASTEXITCODE -ne 0) {
        throw "Could not read valid JSON or JSONC from '$ConfigPath'. The file was not changed."
    }

    try {
        $config = $configJson | ConvertFrom-Json
    }
    catch {
        throw "Could not parse the JSONC configuration from '$ConfigPath'. The file was not changed. $($_.Exception.Message)"
    }

    if ($null -eq $config -or $config -isnot [System.Management.Automation.PSCustomObject]) {
        throw "The MCP configuration at '$ConfigPath' must contain a JSON object. The file was not changed."
    }

    $serversProperty = $config.PSObject.Properties['servers']
    if ($null -eq $serversProperty) {
        $servers = [pscustomobject]@{}
        $config | Add-Member -MemberType NoteProperty -Name servers -Value $servers
    }
    else {
        $servers = $serversProperty.Value
        if ($null -eq $servers -or $servers -isnot [System.Management.Automation.PSCustomObject]) {
            throw "The 'servers' value in '$ConfigPath' must be a JSON object. The file was not changed."
        }
    }

    $audacityProperty = $servers.PSObject.Properties['audacity']
    if ($null -ne $audacityProperty) {
        $existingServer = $audacityProperty.Value
        $sameCommand = $null -ne $existingServer -and $existingServer.command -eq $serverCommand
        $sameTransport = $null -ne $existingServer -and $existingServer.type -eq 'stdio'

        if (-not ($sameCommand -and $sameTransport) -and -not $ReplaceExistingServer) {
            throw "An MCP server named 'audacity' already exists with a different configuration. Use -ReplaceExistingServer to replace it; the current file will be backed up."
        }
    }
}
else {
    $servers = [pscustomobject]@{}
    $config = [pscustomobject]@{ servers = $servers }
}

if (Test-Path -LiteralPath $InstallDirectory) {
    if (-not (Test-Path -LiteralPath $venvPython -PathType Leaf)) {
        throw "The install directory '$InstallDirectory' already exists but is not an Audacity MCP virtual environment. Choose another -InstallDirectory."
    }
}
else {
    & $pythonLauncher.Source -3 -m venv $InstallDirectory
    if ($LASTEXITCODE -ne 0) {
        throw "Creating the Python environment failed with exit code $LASTEXITCODE."
    }
}

& $venvPython -m pip install $packagePath
if ($LASTEXITCODE -ne 0) {
    throw "Installing the Audacity MCP server failed with exit code $LASTEXITCODE."
}

if (-not (Test-Path -LiteralPath $serverCommand -PathType Leaf)) {
    throw "The installation completed but the server executable was not found at '$serverCommand'."
}

if ($null -ne $existingServer -and $existingServer.command -eq $serverCommand -and $existingServer.type -eq 'stdio') {
    Write-Output "Audacity MCP is installed and already configured in '$ConfigPath'."
}
else {
    $serverConfig = [pscustomobject]@{
        type    = 'stdio'
        command = $serverCommand
        args    = @()
    }
    $servers | Add-Member -MemberType NoteProperty -Name audacity -Value $serverConfig -Force

    $configDirectory = Split-Path -Parent $ConfigPath
    if (-not (Test-Path -LiteralPath $configDirectory -PathType Container)) {
        New-Item -ItemType Directory -Path $configDirectory -Force | Out-Null
    }

    if ($configExists) {
        $backupPath = "$ConfigPath.bak-$(Get-Date -Format 'yyyyMMdd-HHmmss')-$PID"
        Copy-Item -LiteralPath $ConfigPath -Destination $backupPath
        Write-Output "Existing MCP configuration backed up to '$backupPath'."
    }

    $temporaryConfigPath = "$ConfigPath.tmp-$PID"
    try {
        $config | ConvertTo-Json -Depth 50 | Set-Content -LiteralPath $temporaryConfigPath -Encoding UTF8
        Move-Item -LiteralPath $temporaryConfigPath -Destination $ConfigPath -Force
    }
    finally {
        if (Test-Path -LiteralPath $temporaryConfigPath) {
            Remove-Item -LiteralPath $temporaryConfigPath -Force
        }
    }

    Write-Output "Audacity MCP is installed and configured in '$ConfigPath'."
}

Write-Output 'Restart VS Code to load the MCP server.'
Write-Output 'In Audacity, enable mod-script-pipe in Preferences > Modules and restart Audacity if you have not already done so.'
Write-Output 'The server defaults to file access within the current user home directory; review the README before expanding access.'
