# Same checks locally and on the Windows runner. Never read ROMs from the project root.
$ErrorActionPreference = 'Stop'
Push-Location $PSScriptRoot
try {
    ./build.ps1 -RomTests -ChipTests -HardwareTests -Package
    $files = Get-ChildItem -LiteralPath target/image/sc-snes -File -Recurse
    $unexpected = $files | Where-Object { $_.Extension -in '.sfc','.smc','.fig','.srm','.rtc','.rom','.state','.mp4' }
    if ($unexpected) { throw "Unexpected package content: $unexpected" }
    ./packaging/Test-Standalone.ps1
    ./packaging/Test-Standalone.ps1 -Rom target/rom-tests/gothicvania.sfc
} finally {
    Pop-Location
}
