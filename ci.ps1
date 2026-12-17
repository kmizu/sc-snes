# Same checks locally and on the Windows runner. Never read ROMs from the project root.
$ErrorActionPreference = 'Stop'
Push-Location $PSScriptRoot
try {
    ./build.ps1 -RomTests -ChipTests -HardwareTests -Package
    $version = (Get-Content target/app-version.txt -Raw).Trim()
    $launcher = Get-Item dist/sc-snes.exe
    if ($launcher.VersionInfo.FileVersion -ne "$version.0") { throw "Launcher version mismatch" }
    if ((Get-Item target/image/sc-snes/sc-snes.exe).VersionInfo.FileVersion -ne $version) {
        throw 'Bundled application version mismatch'
    }
    $sha = (Get-FileHash $launcher.FullName -Algorithm SHA256).Hash.ToLowerInvariant()
    if ((Get-Content dist/sc-snes.exe.sha256 -Raw).Trim() -cne "$sha  sc-snes.exe") {
        throw 'Standalone checksum mismatch'
    }
    $files = Get-ChildItem -LiteralPath target/image/sc-snes -File -Recurse
    $unexpected = $files | Where-Object { $_.Extension -in '.sfc','.smc','.fig','.swc','.1','.2','.3','.4','.5','.6','.7','.8','.9','.st','.bs','.bsflash','.gb','.sgb','.gbc','.srm','.sav','.rtc','.rom','.state','.mp4' -or $_.Name -in 'stbios.bin','BS-X.bin' -or $_.Name -like 'BSX????-*.bin' }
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
