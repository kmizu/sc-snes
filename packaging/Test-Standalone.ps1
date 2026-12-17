# Run from PowerShell 7 after build.ps1 -Package. Pass -Rom to test file opening too.
param([string]$Rom,[switch]$Turbo,[switch]$Satellaview)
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
        ([byte[]](0xa9,0x4d,0x8f,0,0x50,0x10,0xa9,0x50,0x8f,1,0x50,0x10,0x80,0xfe)).CopyTo($pack,0x200)
        [IO.File]::WriteAllBytes("$test/BS-X.bin",$base)
        $file = 'memory pack.bs'
        [IO.File]::WriteAllBytes("$test/$file",$pack)
        $options.ArgumentList = '"'+$test+'/'+$file+'"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/bs "-Dscsnes.saves='+$test+'/saves" "-Dscsnes.firmware='+$test+'"'
    } elseif ($Rom) {
        $file = Split-Path -Leaf $Rom
        $options.ArgumentList = '"' + (Resolve-Path -LiteralPath $Rom).Path + '"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/single -Dscsnes.saves=test-saves'
    }
    $watch = [Diagnostics.Stopwatch]::StartNew()
    $wrapper = Start-Process @options
    $window = $null
    while (!$wrapper.HasExited -and $watch.Elapsed.TotalSeconds -lt 60) {
        Start-Sleep -Milliseconds 200
        $window = Get-Process -Name sc-snes -ErrorAction SilentlyContinue |
            Where-Object { $_.Path -like "$temp\sc-snes-*\sc-snes.exe" -and
                $_.MainWindowTitle -like $(if ($Rom -or $Turbo -or $Satellaview) { "$file*sc-snes" } else { 'sc-snes' }) } |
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
    $mods = $window.Modules | Where-Object { $_.ModuleName -in @('SDL2.dll','jvm.dll') }
    if ($mods.Count -ne 2 -or ($mods | Where-Object { $_.FileName -notlike "$temp\*" })) {
        throw 'Bundled Java / SDL not loaded'
    }
    if (!$window.Responding -or !$window.CloseMainWindow()) { throw 'Window did not respond' }
    if (!$wrapper.WaitForExit(10000) -or $wrapper.ExitCode -ne 0) { throw 'Launcher did not exit cleanly' }
    if (Get-ChildItem -LiteralPath $temp -Filter 'sc-snes-*' -Force) { throw 'Unpacked runtime left behind' }
    if (@(Get-ChildItem -LiteralPath $empty -Force).Count -ne 1) { throw 'Companion files created' }
    if ($Satellaview) {
        $hash = (Get-FileHash -LiteralPath "$test/BS-X.bin").Hash.ToLowerInvariant()
        $saved = [IO.File]::ReadAllBytes("$test/saves/$hash.srm")
        if ($saved.Length -ne 32KB -or $saved[0] -ne 0x4d -or $saved[1] -ne 0x50) { throw 'BS-X pack did not write SRAM' }
        Write-Output 'OK: BS-X BIOS executed memory pack and persisted SRAM'
    }
    Write-Output 'OK: bundled Java and SDL, clean shutdown, standalone EXE only'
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
