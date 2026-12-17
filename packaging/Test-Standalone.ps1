# Run from PowerShell 7 after build.ps1 -Package. Pass -Rom to test file opening too.
param([string]$Rom)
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
    if ($Rom) {
        $file = Split-Path -Leaf $Rom
        $options.ArgumentList = '"' + (Resolve-Path -LiteralPath $Rom).Path + '"'
        $env:JAVA_TOOL_OPTIONS = '-Dscsnes.prefs=sc-snes-tests/single -Dscsnes.saves=test-saves'
    }
    $watch = [Diagnostics.Stopwatch]::StartNew()
    $wrapper = Start-Process @options
    $window = $null
    while (!$wrapper.HasExited -and $watch.Elapsed.TotalSeconds -lt 25) {
        Start-Sleep -Milliseconds 200
        $window = Get-Process -Name sc-snes -ErrorAction SilentlyContinue |
            Where-Object { $_.Path -like "$temp\sc-snes-*\sc-snes.exe" -and
                $_.MainWindowTitle -like $(if ($Rom) { "$file*sc-snes" } else { 'sc-snes' }) } |
            Select-Object -First 1
        if ($window) { break }
    }
    if (!$window) { throw "No application window. Exit code: $($wrapper.ExitCode)" }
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
    Write-Output 'OK: bundled Java and SDL, clean shutdown, standalone EXE only'
} finally {
    foreach ($key in $previous.Keys) { [Environment]::SetEnvironmentVariable($key,$previous[$key]) }
    if ($wrapper -and !$wrapper.HasExited) { $wrapper.Kill($true) }
    if (Test-Path -LiteralPath $exe) { Remove-Item -LiteralPath $exe }
}
