#Requires -Version 7.0
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Seed,
    [Parameter(Mandatory)][string]$NativePrefix,
    [Parameter(Mandatory)][string]$Clang,
    [Parameter(Mandatory)][string]$Output
)
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot/windows-common.ps1"
$suite = 'bootstrap-windows-llvm'
$testCase = 'bootstrap/windows/portable-seed'
try {
    Assert-Release $IsWindows 'Use native Windows PowerShell 7'
    $root = (Resolve-Path "$PSScriptRoot/../..").Path
    $Seed = (Resolve-Path -LiteralPath $Seed).Path
    $NativePrefix = (Resolve-Path -LiteralPath $NativePrefix).Path
    $Clang = (Resolve-Path -LiteralPath $Clang).Path
    $Output = [IO.Path]::GetFullPath($Output)
    Assert-Release (!(Test-Path -LiteralPath $Output)) 'Use a fresh native bootstrap directory'
    $portable = Read-PortableLlvmSeed $Seed
    $manifest = $portable['manifest']
    $checksums = $portable['checksums']
    Write-ReleaseTestEvent $suite $testCase pass @{checksums=$checksums;manifest_format=$manifest['format'];libraries=$portable['libraries'].Count}
    $testCase = 'bootstrap/windows/native-seed'
    New-Item -ItemType Directory -Path "$Output/seed/bin" -Force | Out-Null
    New-Item -ItemType Directory -Path "$Output/seed/objects" -Force | Out-Null
    $env:MLF_NATIVE_PREFIX = $NativePrefix
    $env:MLF_CLANG = $Clang
    $env:MLF_GC_PREFIX = $NativePrefix
    $env:PATH = "$NativePrefix/bin;" + $env:PATH
    $compilerVersion = (& $Clang --version | Out-String)
    $irFlags = @()
    if ($compilerVersion -match 'clang version (\d+)' -and [int]$Matches[1] -lt 15) { $irFlags = @('-mllvm','-opaque-pointers') }
    $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-mno-incremental-linker-compatible',"-I$NativePrefix/include",'-c',"$root/runtime/mlf_runtime.c",'-o',"$Output/seed/runtime.o") "$Output/seed/runtime.log" $root
    $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"$root/runtime/mlf_windows_host.c",'-o',"$Output/seed/bin/mlf-host.exe") "$Output/seed/helper.log" $root
    $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"$root/runtime/mlf_build_runner.c",'-lpsapi','-o',"$Output/seed/bin/mlf-build-runner.exe") "$Output/seed/build-runner.log" $root
    $protocol = Invoke-ReleaseCommand "$Output/seed/bin/mlf-build-runner.exe" @('--protocol-version') "$Output/seed/build-runner-protocol.log" $root
    Assert-Release ($protocol.Trim() -eq '1') 'Unsupported build runner protocol'
    foreach ($file in @('libgmp-10.dll','libgc-1.dll','libwinpthread-1.dll')) { Copy-Item -LiteralPath "$NativePrefix/bin/$file" -Destination "$Output/seed/bin" }
    $libObjects = @{}
    foreach ($lib in $portable['libraries']) {
        $id = $lib['identity']
        $libIr = Join-Path $Seed 'libraries' "$id.ll"
        $libObj = "$Output/seed/objects/$id.o"
        $compileArgs = @('-O2','-Wno-override-module','-mno-incremental-linker-compatible','-c') + $irFlags + @($libIr,'-o',$libObj)
        $null = Invoke-ReleaseCommand $Clang $compileArgs "$Output/seed/objects/$id.compile.log" $root
        $libObjects[$lib['path']] = $libObj
    }
    foreach ($name in @('emlf','mlfpkg')) {
        $toolObj = "$Output/seed/objects/$name.o"
        $compileArgs = @('-O2','-Wno-override-module','-mno-incremental-linker-compatible','-c') + $irFlags + @("$Seed/$name.ll",'-o',$toolObj)
        $null = Invoke-ReleaseCommand $Clang $compileArgs "$Output/seed/$name-compile.log" $root
        $toolLibObjects = @()
        foreach ($libRel in $portable['tools'][$name]['libraries']) {
            $toolLibObjects += $libObjects[$libRel]
        }
        $arguments = @('-O2','-Wno-override-module','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp') + @($toolObj) + $toolLibObjects + @("$Output/seed/runtime.o","$NativePrefix/lib/libgc.dll.a","$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm','-Wl,--stack,268435456','-o',"$Output/seed/bin/$name.exe")
        $null = Invoke-ReleaseCommand $Clang $arguments "$Output/seed/$name-link.log" $root
    }
    Copy-Item -LiteralPath "$Seed/SHA256SUMS" -Destination "$Output/seed/LLVM-SHA256SUMS"
    Copy-Item -LiteralPath "$Seed/manifest.json" -Destination "$Output/seed/LLVM-MANIFEST.json"
    $compiler = "$Output/seed/bin/emlf.exe"
    $manager = "$Output/seed/bin/mlfpkg.exe"
    foreach ($tool in @($compiler, $manager)) {
        $identity = Invoke-ReleaseCommand $tool @('--implementation-identity') "$tool.identity.log" $root
        Assert-Release ($identity.Trim() -eq 'MLF/shared-haskell-v1 native-MLF') 'Portable LLVM produced an unexpected tool identity'
    }
    Write-ReleaseTestEvent $suite $testCase pass @{compiler_sha256=(Get-ReleaseHash $compiler);manager_sha256=(Get-ReleaseHash $manager)}
    $testCase = 'bootstrap/windows/native-manager'
    & "$PSScriptRoot/bootstrap-manager.ps1" -Compiler $compiler -Manager $manager -Clang $Clang -Output "$Output/manager-bootstrap"
    $manager = "$Output/manager-bootstrap/bin/mlfpkg.exe"
    Write-ReleaseTestEvent $suite $testCase pass @{manager_sha256=(Get-ReleaseHash $manager)}
    foreach ($stage in @('stage1','stage2')) {
        $testCase = "bootstrap/windows/$stage"
        Write-Host "Native Windows $stage"
        $arguments = @('--compiler',$compiler,'--clang',$Clang,'--manifest',"$root/mlf-package.json",'--runtime',"$root/runtime/mlf_runtime.c",'--timeout','21600','--locked','--build-dir',"$Output/$stage",'--cache-dir',"$Output/$stage/cache",'build')
        $null = Invoke-ReleaseCommand $manager $arguments "$Output/$stage.log" $root
        $producer = @{compiler_sha256=(Get-ReleaseHash $compiler);manager_sha256=(Get-ReleaseHash $manager)}
        $compiler = "$Output/$stage/bin/emlf.exe"
        $manager = "$Output/$stage/bin/mlfpkg.exe"
        Write-ReleaseTestEvent $suite $testCase pass @{producer=$producer;compiler_sha256=(Get-ReleaseHash $compiler);manager_sha256=(Get-ReleaseHash $manager);receipt="$Output/$stage/build-report.json"}
    }
    Write-Host "Native Windows candidate: $Output/stage2/bin"
} catch {
    Write-ReleaseTestEvent $suite $testCase fail $_.Exception.Message
    throw
}
