# Run from PowerShell 7 after build.ps1 -Package. Pass -Rom to test file opening too.
param([string]$Rom,[switch]$Turbo,[switch]$Satellaview,[switch]$SuperGameBoy,[switch]$Type2,[switch]$Ipl)
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$test = Join-Path $root ('target/standalone-test-' + [guid]::NewGuid().ToString('N').Substring(0,8))
$empty = Join-Path $test '単体 起動'
$temp = Join-Path $test 'tmp'
New-Item -ItemType Directory -Path $empty,$temp | Out-Null
$exe = Join-Path $empty 'sc-snes.exe'
Copy-Item -LiteralPath (Join-Path $root 'dist/sc-snes.exe') -Destination $exe
$previous = @{}
foreach ($name in 'Path','TEMP','TMP','JAVA_HOME','JAVA_TOOL_OPTIONS') {
    $previous[$name] = [Environment]::GetEnvironmentVariable($name)
}
try {
    $env:Path = "$env:WINDIR\System32;$env:WINDIR"
    $env:JAVA_HOME = $null
    $env:JAVA_TOOL_OPTIONS = $null
    $env:TMP = $env:TEMP = $temp
    $options = @{ FilePath = $exe; WorkingDirectory = $empty; PassThru = $true; WindowStyle = 'Hidden' }
    $file = 'sc-snes'
    if ($Turbo) {
        # Synthetic base jumps into slot A, which loops in place. The title
        # includes slot B only after both arguments reach the packaged player.
        function New-TurboImage([string]$Name,[int]$Size) {
            $bytes = [byte[]]::new($Size)
            [Text.Encoding]::ASCII.GetBytes('BANDAI SFC-ADX').CopyTo($bytes,0)
            [Text.Encoding]::ASCII.GetBytes($Name).CopyTo($bytes,16)
            $bytes[0x36] = $Size / 128KB
            return ,$bytes
        }
        $base = New-TurboImage 'SFC-ADX BACKUP' 256KB
        $base[0x7ffd] = 0x81
        ([byte[]](0x5c,0,0x81,0x20)).CopyTo($base,0x100)
        $a = New-TurboImage 'A' 512KB
        ([byte[]](0x80,0xfe)).CopyTo($a,0x100)
        $b = New-TurboImage 'B' 512KB
        [IO.File]::WriteAllBytes("$test/stbios.bin",$base)
        [IO.File]::WriteAllBytes("$test/slot A.st",$a)
        [IO.File]::WriteAllBytes("$test/slot B.st",$b)
        $file = 'slot A.st + slot B.st'
        $options.ArgumentList = '"'+$test+'/slot A.st" "'+$test+'/slot B.st"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/turbo -Dscsnes.saves=test-saves "-Dscsnes.firmware='+$test+'"'
    } elseif ($Satellaview) {
        # Synthetic BS-X base enters the memory pack at C0:0200. Only code
        # in that pack writes the signature to battery-backed memory.
        $base = [byte[]]::new(1MB)
        [Text.Encoding]::ASCII.GetBytes('Satellaview BS-X     ').CopyTo($base,0x7fc0)
        $base[0x7ffd] = 0x81
        ([byte[]](0x5c,0,2,0xc0)).CopyTo($base,0x100)
        $pack = [byte[]]::new(1MB)
        # Enable pack commands and writes, commit MCC, then lock sector 15.
        ([byte[]](
            0xa9,0x80,0x8f,0,0x50,0x0c,0x8f,0,0x50,0x0d,0x8f,0,0x50,0x0e,
            0xa9,0x77,0x8f,0,0,0xc0,0xa9,0xd0,0x8f,0,0,0xcf,
            0xa9,0x4d,0x8f,0,0x50,0x10,0xa9,0x50,0x8f,1,0x50,0x10,0x80,0xfe
        )).CopyTo($pack,0x200)
        [IO.File]::WriteAllBytes("$test/BS-X.bin",$base)
        $file = 'memory pack.bs'
        [IO.File]::WriteAllBytes("$test/$file",$pack)
        $options.ArgumentList = '"'+$test+'/'+$file+'"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/bs "-Dscsnes.saves='+$test+'/saves" "-Dscsnes.firmware='+$test+'"'
    } elseif ($SuperGameBoy) {
        # An MBC1 program enables battery RAM and stores four pad IDs. Only the
        # handheld CPU can write this memory, after the SNES host releases reset.
        $gb = [byte[]]::new(32KB)
        $gb[0x146] = 3
        $gb[0x147] = 3
        $gb[0x149] = 2
        $gb[0x14b] = 0x33
        ([byte[]](0xc3,0x50,1)).CopyTo($gb,0x100)
        # Send a four-player request through JOYP. Read and store all four
        # IDs, advancing the player on each rising P15 edge.
        $program = [Collections.Generic.List[byte]]::new()
        $program.AddRange([byte[]](0x3e,10,0xea,0,0))
        $packet = [byte[]]::new(16)
        $packet[0] = 0x89
        $packet[1] = 3
        for ($bit = -1; $bit -le 128; $bit++) {
            $pulse = if ($bit -eq -1) { 0 } elseif ($bit -lt 128 -and ($packet[$bit -shr 3] -band (1 -shl ($bit -band 7)))) { 16 } else { 32 }
            $program.AddRange([byte[]](0x3e,$pulse,0xe0,0,0x3e,48,0xe0,0))
        }
        for ($i = 0; $i -lt 4; $i++) {
            $program.AddRange([byte[]](0xf0,0,0xe6,15,0xea,$i,0xa0,0x3e,16,0xe0,0,0x3e,48,0xe0,0))
        }
        $program.AddRange([byte[]](0x18,0xfe))
        $program.CopyTo($gb,0x150)
        $file = 'handheld check.gb'
        [IO.File]::WriteAllBytes("$test/$file",$gb)
        $options.ArgumentList = '"'+$test+'/'+$file+'"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/sgb "-Dscsnes.saves='+$test+'/saves" "-Dscsnes.firmware='+$test+'"'
    } elseif ($Ipl) {
        # Only the entry at $FFD0 writes the signature to the APU port.
        $bootstrap = [byte[]]::new(64)
        $bootstrap[0] = 0xff
        ([byte[]](0x8f,0x5a,0xf4,0xff)).CopyTo($bootstrap,16)
        $bootstrap[62] = 0xd0
        $bootstrap[63] = 0xff
        [IO.File]::WriteAllBytes("$test/ipl.rom",$bootstrap)
        $image = [byte[]]::new(32KB)
        ([byte[]](0x20,2,5,3,1)).CopyTo($image,0x7fd5)
        $image[0x7ffd] = 0x80
        # Poll $2140 until the SPC700 responds, then persist the value.
        ([byte[]](0xad,0x40,0x21,0xc9,0x5a,0xd0,0xf9,0x8f,0,0,0x70,0x80,0xfe)).CopyTo($image,0)
        $file = 'external IPL.sfc'
        [IO.File]::WriteAllBytes("$test/$file",$image)
        $options.ArgumentList = '"'+$test+'/'+$file+'"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/ipl "-Dscsnes.saves='+$test+'/saves" "-Dscsnes.firmware='+$test+'"'
    } elseif ($Type2) {
        # The header and reset code stay in bank 0. Only a decoded image
        # lets LDA $82:8000 find the signature and STA $70:0000 save it.
        $linear = [byte[]]::new(1MB)
        # Increment a boot count in SRAM, then loop without further writes.
        ([byte[]](0xaf,0,0x80,0x82,0x8f,0,0,0x70,0xaf,1,0,0x70,0x1a,0x8f,1,0,0x70,0x80,0xfe)).CopyTo($linear,0)
        ([byte[]](0x20,2,10,3,1)).CopyTo($linear,0x7fd5)
        $linear[0x7ffd] = 0x80
        $linear[0x10000] = 0x6d
        $hash = [Convert]::ToHexString([Security.Cryptography.SHA256]::HashData($linear)).ToLowerInvariant()
        [IO.File]::WriteAllBytes("$test/linear.sfc",$linear)
        $linear[0x10000] = 0
        $linear[0x40000] = 0x6d
        $file = 'type 2.smc'
        [IO.File]::WriteAllBytes("$test/$file",$linear)
        $options.ArgumentList = '--layout=type2 "'+$test+'/'+$file+'"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/type2 "-Dscsnes.saves='+$test+'/saves"'
    } elseif ($Rom) {
        $file = Split-Path -Leaf $Rom
        $options.ArgumentList = '"' + (Resolve-Path -LiteralPath $Rom).Path + '"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/single -Dscsnes.saves=test-saves'
    }
    $runs = if ($Type2) { 2 } else { 1 }
    for ($boot = 1; $boot -le $runs; $boot++) {
        if ($boot -eq 2) {
            $file = 'linear.sfc'
            $options.ArgumentList = '"'+$test+'/'+$file+'"'
        }
        $watch = [Diagnostics.Stopwatch]::StartNew()
        $wrapper = Start-Process @options
        $window = $null
        while (!$wrapper.HasExited -and $watch.Elapsed.TotalSeconds -lt 60) {
            Start-Sleep -Milliseconds 200
            $window = Get-Process -Name sc-snes -ErrorAction SilentlyContinue |
                Where-Object { $_.Path -like "$temp\sc-snes-*\sc-snes.exe" -and
                    $_.MainWindowTitle -like $(if ($Rom -or $Turbo -or $Satellaview -or $SuperGameBoy -or $Type2 -or $Ipl) { "$file*sc-snes" } else { 'sc-snes' }) } |
                Select-Object -First 1
            if ($window) { break }
        }
        if (!$window) {
            $children = Get-Process -Name sc-snes -ErrorAction SilentlyContinue |
                Where-Object { $_.Path -like "$temp\sc-snes-*\sc-snes.exe" } |
                ForEach-Object { "pid=$($_.Id) title=[$($_.MainWindowTitle)] responding=$($_.Responding)" }
            $state = if ($wrapper.HasExited) { "exit code $($wrapper.ExitCode)" } else { 'still running' }
            throw "No matching window for [$file] after $($watch.ElapsedMilliseconds) ms. Launcher $state. Child processes [$children]"
        }
        Write-Output "$($window.MainWindowTitle) opened in $($watch.ElapsedMilliseconds) ms"
        Start-Sleep -Milliseconds 1100
        if ($SuperGameBoy -or $Type2 -or $Ipl) {
            # Wait for autosave even on cold CI runners, then check it after close.
            if ($SuperGameBoy -or $Ipl) { $hash = (Get-FileHash -LiteralPath "$test/$file").Hash.ToLowerInvariant() }
            $save = "$test/saves/$hash.srm"
            $deadline = $watch.Elapsed.TotalSeconds + 20
            while (!$wrapper.HasExited -and $watch.Elapsed.TotalSeconds -lt $deadline) {
                if (Test-Path -LiteralPath $save) {
                    if (!$Type2 -or [IO.File]::ReadAllBytes($save)[1] -eq $boot) { break }
                }
                Start-Sleep -Milliseconds 200
            }
        }
        $mods = $window.Modules | Where-Object { $_.ModuleName -in @('SDL2.dll','jvm.dll') }
        if ($mods.Count -ne 2 -or ($mods | Where-Object { $_.FileName -notlike "$temp\*" })) {
            throw 'Bundled Java / SDL not loaded'
        }
        # Hold a handle before WM_CLOSE so the child exit code remains available
        # even if the launcher reaps it immediately. Keep one shared 10 s deadline.
        $null = $window.Handle
        $closing = [Diagnostics.Stopwatch]::StartNew()
        if (!$window.Responding -or !$window.CloseMainWindow()) { throw "Player did not accept close for [$file]" }
        if (!$window.WaitForExit(10000)) {
            $window.Refresh()
            throw "Player timeout for [$file], pid=$($window.Id), title=[$($window.MainWindowTitle)], responding=$($window.Responding), launcher exited=$($wrapper.HasExited)"
        }
        $playerMs = $closing.ElapsedMilliseconds
        if ($window.ExitCode -ne 0) {
            throw "Player failed for [$file] after $playerMs ms, exit=$($window.ExitCode), runtime=$temp"
        }
        $remaining = [Math]::Max(0L,10000L-$playerMs)
        if (!$wrapper.WaitForExit([int]$remaining)) {
            $wrapper.Refresh()
            throw "Launcher timeout for [$file], title=[$($wrapper.MainWindowTitle)], player exited successfully in $playerMs ms, runtime=$temp"
        }
        if ($wrapper.ExitCode -ne 0) { throw "Launcher failed for [$file], exit=$($wrapper.ExitCode)" }
        Write-Output "Shutdown for [$file] took $($closing.ElapsedMilliseconds) ms including $playerMs ms for the player"
        if (Get-ChildItem -LiteralPath $temp -Filter 'sc-snes-*' -Force) { throw 'Unpacked runtime left behind' }
        if (@(Get-ChildItem -LiteralPath $empty -Force).Count -ne 1) { throw 'Companion files created' }
        if ($Satellaview) {
            $hash = (Get-FileHash -LiteralPath "$test/BS-X.bin").Hash.ToLowerInvariant()
            $saved = [IO.File]::ReadAllBytes("$test/saves/$hash.srm")
            if ($saved.Length -ne 32KB -or $saved[0] -ne 0x4d -or $saved[1] -ne 0x50) { throw 'BS-X pack did not write SRAM' }
            $packHash = (Get-FileHash -LiteralPath "$test/$file").Hash.ToLowerInvariant()
            $meta = [IO.File]::ReadAllBytes("$test/saves/$packHash.bsmeta")
            if ($meta.Length -ne 68 -or $meta[64] -ne 128 -or (Test-Path -LiteralPath "$test/saves/$packHash.bsflash")) {
                throw 'BS-X sector lock should change metadata only'
            }
            Write-Output 'OK: BS-X BIOS executed memory pack and persisted SRAM and sector lock'
        }
        if ($Ipl) {
            $saved = [IO.File]::ReadAllBytes($save)
            if ($saved.Length -ne 8KB -or $saved[0] -ne 0x5a) { throw 'Missing external IPL signature' }
            Write-Output 'OK: external IPL reset vector, APU port and CPU SRAM write'
        }
        if ($Type2) {
            $saved = [IO.File]::ReadAllBytes($save)
            if ($saved.Length -ne 8KB -or $saved[0] -ne 0x6d) { throw 'Type 2 bank or save identity incorrect' }
            if ($saved[1] -ne $boot) { throw "SRAM boot count $($saved[1]), expected $boot" }
            Write-Output "OK: Type 2 bank read and normalized SRAM identity, boot $boot"
        }
        if ($SuperGameBoy) {
            $saved = [IO.File]::ReadAllBytes($save)
            if ($saved.Length -ne 8KB -or ($saved[0..3] -join ',') -ne '15,14,13,12') { throw 'SGB controller IDs missing from SRAM' }
            Write-Output 'OK: Super Game Boy host started SM83 and persisted four JOYP IDs in MBC1 RAM'
        }
        Write-Output 'OK: bundled Java and SDL, clean shutdown, standalone EXE only'
    }
} finally {
    foreach ($key in $previous.Keys) { [Environment]::SetEnvironmentVariable($key,$previous[$key]) }
    if ($wrapper -and !$wrapper.HasExited) {
        $wrapper.Kill($true)
        [void]$wrapper.WaitForExit(5000)
    }
    # Windows may hold the copied executable briefly even after process exit.
    # Retry sharing/lock violations only. Other cleanup failures stay visible.
    for ($attempt = 0; Test-Path -LiteralPath $exe; $attempt++) {
        try {
            Remove-Item -LiteralPath $exe -ErrorAction Stop
            break
        } catch [System.IO.IOException] {
            if ($attempt -ge 20 -or ($_.Exception.HResult -band 65535) -notin 32,33) { throw }
            Start-Sleep -Milliseconds 100
        }
    }
}
