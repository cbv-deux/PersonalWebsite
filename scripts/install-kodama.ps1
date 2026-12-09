[CmdletBinding()]
param()

$ErrorActionPreference = 'Stop'
$version = '1.4.0'
$archiveName = "kodama-v$version-x86_64-pc-windows-msvc.zip"
$expectedSha256 = '8f5ef99c7b8b0a13037ec3b840284781bb5ea733d14475a03354f5ebc59ca3f3'
$projectDirectory = Split-Path -Parent $PSScriptRoot
$installDirectory = Join-Path $projectDirectory ".tools\kodama-$version"
$executable = Join-Path $installDirectory 'kodama.exe'

function Assert-KodamaVersion {
    $actualVersion = & $executable --version
    if ($LASTEXITCODE -ne 0 -or $actualVersion -ne "kodama $version") {
        throw "Expected Kodama $version at $executable"
    }
}

if (Test-Path -LiteralPath $executable -PathType Leaf) {
    Assert-KodamaVersion
    Write-Output "Kodama $version is already installed at $executable"
    return
}

New-Item -ItemType Directory -Path $installDirectory -Force | Out-Null
$archivePath = Join-Path $installDirectory "$([guid]::NewGuid().ToString('N')).zip"
try {
    $url = "https://github.com/kodama-community/kodama/releases/download/v$version/$archiveName"
    Invoke-WebRequest -UseBasicParsing -Uri $url -OutFile $archivePath -TimeoutSec 60
    if ((Get-FileHash -LiteralPath $archivePath -Algorithm SHA256).Hash -ne $expectedSha256) {
        throw "SHA-256 verification failed for $archiveName"
    }
    Expand-Archive -LiteralPath $archivePath -DestinationPath $installDirectory
    Assert-KodamaVersion
    Write-Output "Installed Kodama $version at $executable"
} finally {
    if (Test-Path -LiteralPath $archivePath -PathType Leaf) {
        Remove-Item -LiteralPath $archivePath
    }
}
