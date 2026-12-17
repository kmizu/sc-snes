# Same checks locally and on the Windows runner. Never read ROMs from the project root.
$ErrorActionPreference = 'Stop'
Push-Location $PSScriptRoot
try {
    ./build.ps1 -RomTests -ChipTests -HardwareTests -Package
    $files = Get-ChildItem -LiteralPath target/image/sc-snes -File -Recurse
    $unexpected = $files | Where-Object { $_.Extension -in '.sfc','.smc','.fig','.st','.bs','.bsflash','.gb','.sgb','.gbc','.srm','.rtc','.rom','.state','.mp4' -or $_.Name -in 'stbios.bin','BS-X.bin' -or $_.Name -like 'BSX????-*.bin' }
    if ($unexpected) { throw "Unexpected package content: $unexpected" }
    ./packaging/Test-Standalone.ps1
    ./packaging/Test-Standalone.ps1 -Rom target/rom-tests/gothicvania.sfc
    ./packaging/Test-Standalone.ps1 -Turbo
    ./packaging/Test-Standalone.ps1 -Satellaview
    ./packaging/Test-Standalone.ps1 -SuperGameBoy
} finally {
    Pop-Location
}
