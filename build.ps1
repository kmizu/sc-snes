[CmdletBinding()]
param(
    [switch]$Package,
    [switch]$Run,
    [switch]$RomTests,
    [switch]$ChipTests,
    [switch]$HardwareTests,
    [string]$Rom
)
$ErrorActionPreference = 'Stop'
$originalJavaHome = $env:JAVA_HOME
Push-Location $PSScriptRoot
try {
    $jdk = $env:JAVA_HOME
    if (!$jdk -or !(Test-Path -LiteralPath "$jdk/bin/jpackage.exe")) {
        $settings = & java.exe -XshowSettings:properties -version 2>&1 | Out-String
        $jdk = [regex]::Match($settings,'java.home = ([^\r\n]+)').Groups[1].Value.Trim()
    }
    if (!(Test-Path -LiteralPath "$jdk/bin/jpackage.exe")) { throw "Set JAVA_HOME to a Windows x64 JDK 25." }
    $env:JAVA_HOME = $jdk
    $java = Join-Path $jdk 'bin/java.exe'
    $launcher = Join-Path $PSScriptRoot 'target/launcher.jar'
    New-Item -ItemType Directory -Path target -Force | Out-Null
    $launcherHash = 'F92A2095AC75008764FE3B2B793FFE624C4FBEF5BFD9B0022E4BC2DAF668C651'
    if (!(Test-Path -LiteralPath $launcher)) {
        $artifact = 'org/scala-sbt/sbt-launch/1.11.7/sbt-launch-1.11.7.jar'
        $partial = "$launcher.$PID.part"
        try {
            try {
                Invoke-WebRequest "https://repo.maven.apache.org/maven2/$artifact" -OutFile $partial -TimeoutSec 45
            } catch {
                Write-Warning "Maven Central download failed. Trying Google's Maven Central mirror."
                Invoke-WebRequest "https://maven-central.storage-download.googleapis.com/maven2/$artifact" -OutFile $partial -TimeoutSec 45
            }
            if ((Get-FileHash -LiteralPath $partial).Hash -ne $launcherHash) { throw "sbt launcher SHA-256 mismatch" }
            Move-Item -LiteralPath $partial -Destination $launcher
        } finally {
            if (Test-Path -LiteralPath $partial) { Remove-Item -LiteralPath $partial }
        }
    } elseif ((Get-FileHash -LiteralPath $launcher).Hash -ne $launcherHash) {
        throw "sbt launcher SHA-256 mismatch"
    }
    if ((Get-FileHash native/SDL2.dll).Hash -ne 'B37740A72A7A9706216DF9F0134894BB7A850B356FD149398C67D874CBCFACB4') { throw "SDL2 SHA-256 mismatch" }
    $tasks = @('test','stage')
    if ($RomTests) {
        $romdir = 'target/rom-tests'
        New-Item -ItemType Directory -Path $romdir -Force | Out-Null
        $tests = @{
            'tests.zip' = @('https://github.com/gilyon/snes-tests/releases/download/v1.4/snes-tests.zip','C3A39E15A9F3789FE143E54DFA035C988204576EAFACF97DF8FF3546A917C5E9')
            'gothicvania.sfc' = @('https://github.com/donth77/snes-homebrew/releases/download/v1.0.0/gothicvania.sfc','11D32045C69839309490676FE2DD46E3385806F79C8DAD279C2D1F4FFA6027DF')
            'srs.zip' = @('https://github.com/undisbeliever/space-rescue-squad/releases/download/game-jam-v1.1/Space.Rescue.Squad.Demo.v1.1.zip','5BCC8EC49E0686D04FAB5576ED5485F4204AB4DBF2CC0367B892F528DFE1F436')
        }
        foreach ($name in $tests.Keys) {
            $dest = Join-Path $romdir $name
            if (!(Test-Path $dest)) { Invoke-WebRequest $tests[$name][0] -OutFile $dest }
            if ((Get-FileHash $dest).Hash -ne $tests[$name][1]) { throw "$name SHA-256 mismatch" }
        }
        Expand-Archive "$romdir/tests.zip" -DestinationPath $romdir -Force
        $tasks += 'Test / runMain scsnes.RomChecks'
    }
    if ($ChipTests -or $HardwareTests) {
        $romdir = Join-Path $PSScriptRoot 'target/rom-tests'
        New-Item -ItemType Directory -Path "$romdir/gsu" -Force | Out-Null
        function Get-CheckedRomFile([string]$Url,[string]$Dest,[string]$Hash) {
            if (!(Test-Path -LiteralPath $Dest)) {
                Invoke-WebRequest -Uri $Url -OutFile $Dest -MaximumRetryCount 2
            }
            if ((Get-FileHash -LiteralPath $Dest).Hash -ne $Hash) { throw "SHA-256 mismatch: $Dest" }
        }
    }
    if ($HardwareTests) {
        Get-CheckedRomFile 'https://codeload.github.com/SingleStepTests/65816/zip/307c63f5673c8c6b861c52f71ddb89212a227480' 'target/65816.zip' 'A8B8630B03AE4A88766D3D715E47361EA51BD683EFC5C5AADCF9384A30BFDB15'
        $tasks += 'Test / runMain scsnes.CpuChecks'
        Get-CheckedRomFile 'https://codeload.github.com/SingleStepTests/spc700/zip/67d15f492b2740964abd4efd1229e0ec9c342228' 'target/spc700.zip' '46729B72547226768C5585C61FC6016D702A9D2B6F3D6E9C508FEEE8C5B358AD'
        $tasks += 'Test / runMain scsnes.SpcChecks'
        $path = Join-Path $romdir 'hardware'
        New-Item -ItemType Directory -Path $path -Force | Out-Null
        $base = 'https://raw.githubusercontent.com/bbbradsmith/SNES_stuff/3143bc8cf2b56dc28c6ffad7fe42fbc0eccb8f85'
        foreach ($line in Get-Content project/hardware.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$path/$(Split-Path -Leaf $relative)" $hash
        }
        Get-CheckedRomFile 'https://raw.githubusercontent.com/hendersa/BeagleSatellaviewTestRom/d3de8564e4c46db83116f7c2926ca61e42b90a77/prebuilt/BeagleSatellaTest.sfc' "$path/BeagleSatellaTest.sfc" '32336911151FD75F203F56705F58ADF6AE8AA89F29A058418F19495285BCF8C4'
        Get-CheckedRomFile 'https://raw.githubusercontent.com/Krokodyl/bsdemo-mpack/0ff55cce8f0ca0807bad3911b7fbf9d0dc84f9fe/bs-demo-mpack.bs' "$path/bs-demo-mpack.bs" 'DB601CF9527CEA82E416DAD17F017E0068F0418396F5463D6301FBA3307CF7CE'
        Get-CheckedRomFile 'https://code.novasquirrel.com/Maffi/TurboFileManager/releases/download/2026-06-22/turbo-file-manager.sfc' "$path/turbo-file-manager.sfc" '7D30999CBE925E86418FF2754A4C86C092382A847828607ADC6D987A40433794'
        $tasks += 'Test / runMain scsnes.TurboFileChecks'
        $tasks += 'Test / runMain scsnes.HardwareChecks'
        $path = Join-Path $romdir 'sgb'
        New-Item -ItemType Directory -Path $path -Force | Out-Null
        $base = 'https://raw.githubusercontent.com/retrio/gb-test-roms/c240dd7d700e5c0b00a7bbba52b53e4ee67b5f15'
        foreach ($line in Get-Content project/sgb.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$path/$($relative.Replace('/','-'))" $hash
        }
        Get-CheckedRomFile 'https://codeload.github.com/SingleStepTests/sm83/zip/f9c30210245dd691661db39f5ace022c465ecc2f' "$path/sm83.zip" '0A492D69B69CFF0D440C9F795A6528C9374A4B771465FBBF42606C98492AB2F2'
        Get-CheckedRomFile 'https://gekkio.fi/files/mooneye-test-suite/mts-20240926-1737-443f6e1/mts-20240926-1737-443f6e1.zip' "$path/mooneye.zip" '5CF50314CD3D42EC8F423B0A71B9AB6DBFAD2386D8D88F03687AF1B5B5BABA71'
        $tasks += 'Test / runMain scsnes.Sm83Checks'
        $tasks += 'Test / runMain scsnes.MooneyeChecks'
        Get-CheckedRomFile 'https://raw.githubusercontent.com/gbdev/database/d345ef2a03a97ede6977c7130e7055e065afa87d/entries/tobutobugirl/tobu.gb' "$path/tobu.gb" '5D3871CAE77DB2287807E8914FD21F76203E73AA3FEC20955489D45CB4571D8F'
        $gb = 'https://raw.githubusercontent.com/gbdev/database/d345ef2a03a97ede6977c7130e7055e065afa87d/entries'
        Get-CheckedRomFile "$gb/magic-screen/Magic%20Screen%20(Etch-A-Sketch)%20(SGB).gb" "$path/magic.gb" 'EE71AA1B7749BEA4CA409C0871409EA00DC8A5C42C933ED363CD3D3B5BFB6100'
        Get-CheckedRomFile "$gb/drludos_dmg-vs-super-game-boy/files/DMGvsSGB_jam.gb" "$path/dmg-vs-sgb.gb" '675FC1DD5CE442E99B16AD477D852CF8FC556EB1F24F4C872B2308F43F4C08D0'
        Get-CheckedRomFile "$gb/cloudscomputing__sgb-sou-trn-demo/sgb_mus.gb" "$path/sgb-music.gb" 'CA861C0A971AD6AA915654F97C0782C7290AF37B20B81F19AFF1BCB804A42B8C'
        $tasks += 'Test / runMain scsnes.SgbChecks'
        $path = Join-Path $romdir 'ppu'
        New-Item -ItemType Directory -Path $path -Force | Out-Null
        $base = 'https://raw.githubusercontent.com/rmstdope/snes-test-roms/17b401c2695b54f2dff35e0bca6995217181f100'
        foreach ($line in Get-Content project/ppu.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$path/$(Split-Path -Leaf $relative)" $hash
        }
        $tasks += 'Test / runMain scsnes.PpuChecks'
        $path = Join-Path $romdir 'raster'
        New-Item -ItemType Directory -Path $path -Force | Out-Null
        foreach ($line in Get-Content project/raster.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$path/$(Split-Path -Leaf $relative)" $hash
        }
        $tasks += 'Test / runMain scsnes.RasterChecks'
        $path = Join-Path $romdir 'timing'
        New-Item -ItemType Directory -Path $path -Force | Out-Null
        foreach ($line in Get-Content project/timing.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$path/$(Split-Path -Leaf $relative)" $hash
        }
        $tasks += 'Test / runMain scsnes.TimingChecks'
        $path = Join-Path $romdir 'spc'
        New-Item -ItemType Directory -Path $path -Force | Out-Null
        foreach ($line in Get-Content project/spc.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$path/$(Split-Path -Leaf $relative)" $hash
        }
        $tasks += 'Test / runMain scsnes.AudioChecks'
        $tasks += 'Test / runMain scsnes.UiProbe --layout=plain target/rom-tests/hardware/ctrltest_simple.sfc'
    }
    if ($ChipTests) {
        $base = 'https://raw.githubusercontent.com/PeterLemon/SNES/350b394e86ec5d62f600b5cbf64cdce3721bb6ef'
        foreach ($line in Get-Content project/gsu.sha256) {
            $hash,$relative = $line -split '  ',2
            Get-CheckedRomFile "$base/$relative" "$romdir/gsu/$(Split-Path -Leaf $relative)" $hash
        }
        Get-CheckedRomFile 'https://github.com/VitorVilela7/SnesSpeedTest/releases/download/v5.1/speed_test_v51.sfc' "$romdir/speed.sfc" '21C24E4B0EC2CB32EEBA25C5311AA39BD3228FC1327D2719C0B88671884C2541'
        Get-CheckedRomFile 'https://github.com/k0b3n4irb/opensnes/releases/download/v0.56.0/opensnes-examples_v0.56.0.zip' "$romdir/opensnes.zip" '55E80F99564387312703BFA400311BCFCB46BF533A4F00E7AAE54C16D2DED5B0'
        $examples = [IO.Compression.ZipFile]::OpenRead("$romdir/opensnes.zip")
        try {
            foreach ($file in 'superfx_3d.sfc','superfx_game_skeleton.sfc','sa1_starfield.sfc','dsp1_ground.sfc') {
                $entry = $examples.GetEntry("opensnes-examples_v0.56.0/examples/bin/$file")
                [IO.Compression.ZipFileExtensions]::ExtractToFile($entry, "$romdir/$file", $true)
            }
        } finally { $examples.Dispose() }
        $tasks += 'Test / runMain scsnes.ChipChecks'
    }
    if ($Package) { $tasks += 'Test / runMain scsnes.ExportIcons' }
    & $java --enable-native-access=ALL-UNNAMED -jar $launcher @tasks
    if ($LASTEXITCODE -ne 0) { throw 'sbt failed' }
    if ($Package) {
        $csc = Join-Path $env:WINDIR 'Microsoft.NET/Framework64/v4.0.30319/csc.exe'
        if (!(Test-Path -LiteralPath $csc)) { throw 'Windows .NET Framework 4.x compiler not found.' }
        New-Item -ItemType Directory -Path dist,target/image -Force | Out-Null
        $out = Join-Path $PSScriptRoot 'target/image'
        $app = Join-Path $out 'sc-snes'
        if (Test-Path -LiteralPath $app) {
            if ((Resolve-Path -LiteralPath $app).Path -ne "$PSScriptRoot\target\image\sc-snes" -or
                (Get-Item -LiteralPath target).LinkType -or
                (Get-Item -LiteralPath $app).LinkType -or (Get-Item -LiteralPath $out).LinkType -or
                !(Test-Path -LiteralPath "$app/app/sc-snes.cfg")) { throw "Unexpected package directory: $app" }
            Remove-Item -LiteralPath $app -Recurse -Force
        }
        $version = (Get-Content target/app-version.txt -Raw).Trim()
        if ($version -notmatch '^\d+\.\d+\.\d+$') { throw "Invalid application version: $version" }
        "[assembly: System.Reflection.AssemblyVersion(`"$version.0`")]" | Set-Content target/AppVersion.cs -Encoding ascii
        & "$jdk/bin/jpackage.exe" --type app-image --name sc-snes --app-version $version `
            --input target/app --icon assets/sc-snes.ico --main-jar sc-snes.jar --main-class scsnes.Main --dest $out `
            --java-options '--enable-native-access=ALL-UNNAMED' --java-options '-Dfile.encoding=UTF-8' `
            --add-modules 'java.base,java.desktop,java.prefs,java.logging,java.management,java.scripting,java.xml,jdk.charsets,jdk.unsupported,jdk.localedata'
        if ($LASTEXITCODE -ne 0) { throw 'jpackage failed' }
        Copy-Item README.md,THIRD-PARTY.md,COMPATIBILITY.md -Destination $app
        $payload = Join-Path $PSScriptRoot 'target/image.zip'
        if (Test-Path -LiteralPath $payload) { Remove-Item -LiteralPath $payload }
        [IO.Compression.ZipFile]::CreateFromDirectory($app, $payload)
        & $csc /nologo /target:winexe /platform:x64 /optimize+ /codepage:65001 `
            /reference:System.IO.Compression.dll /reference:System.IO.Compression.FileSystem.dll `
            /reference:System.Windows.Forms.dll /win32icon:assets\sc-snes.ico `
            "/resource:target\image.zip,sc-snes.zip" /out:target\sc-snes.exe packaging\Standalone.cs target\AppVersion.cs
        if ($LASTEXITCODE -ne 0) { throw 'Standalone launcher build failed' }
        Copy-Item -LiteralPath target/sc-snes.exe -Destination dist/sc-snes.exe -Force
        $digest = Get-FileHash dist/sc-snes.exe -Algorithm SHA256
        "$($digest.Hash.ToLowerInvariant())  sc-snes.exe" | Set-Content dist/sc-snes.exe.sha256 -Encoding ascii
        $digest | Format-List Path,Hash
    }
    if ($Run) {
        $argsForApp = @()
        if ($Rom) { $argsForApp += $Rom }
        & $java --enable-native-access=ALL-UNNAMED -cp 'target/app/*' scsnes.Main @argsForApp
        if ($LASTEXITCODE -ne 0) { throw 'sc-snes failed' }
    }
} finally {
    $env:JAVA_HOME = $originalJavaHome
    Pop-Location
}
