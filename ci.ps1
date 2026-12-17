# Same checks locally and on the Windows runner. Never read ROMs from the project root.
$ErrorActionPreference = 'Stop'
Push-Location $PSScriptRoot
try {
    ./build.ps1 -RomTests -ChipTests -HardwareTests -Package
    $files = Get-ChildItem -LiteralPath target/image/sc-snes -File -Recurse
    $unexpected = $files | Where-Object { $_.Extension -in '.sfc','.smc','.fig','.swc','.1','.2','.3','.4','.5','.6','.7','.8','.9','.st','.bs','.bsflash','.gb','.sgb','.gbc','.srm','.rtc','.rom','.state','.mp4' -or $_.Name -in 'stbios.bin','BS-X.bin' -or $_.Name -like 'BSX????-*.bin' }
    if ($unexpected) { throw "Unexpected package content: $unexpected" }
    ./packaging/Test-Standalone.ps1
    ./packaging/Test-Standalone.ps1 -Rom target/rom-tests/gothicvania.sfc
    # Exercise the packaged loader with two parts of a public game.
    $parts = Join-Path $PSScriptRoot 'target/rom-tests/split'
    New-Item -ItemType Directory -Force -Path $parts | Out-Null
    $game = [IO.File]::ReadAllBytes((Join-Path $PSScriptRoot 'target/rom-tests/gothicvania.sfc'))
    $half = [int]($game.Length / 2)
    [IO.File]::WriteAllBytes((Join-Path $parts 'gothicvania.1'), $game[0..($half-1)])
    [IO.File]::WriteAllBytes((Join-Path $parts 'gothicvania.2'), $game[$half..($game.Length-1)])
    ./packaging/Test-Standalone.ps1 -Rom (Join-Path $parts 'gothicvania.1')
    ./packaging/Test-Standalone.ps1 -Turbo
    ./packaging/Test-Standalone.ps1 -Satellaview
    ./packaging/Test-Standalone.ps1 -SuperGameBoy
    ./packaging/Test-Standalone.ps1 -Type2
    ./packaging/Test-Standalone.ps1 -Ipl
} finally {
    Pop-Location
}
