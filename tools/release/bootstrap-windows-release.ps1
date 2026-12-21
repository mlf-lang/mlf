#Requires -Version 7.0
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Seed,
    [Parameter(Mandatory)][string]$NativePrefix,
    [Parameter(Mandatory)][string]$Clang,
    [Parameter(Mandatory)][string]$Output,
    [ValidateSet('llvm','mlf-ncg')][string]$Backend = 'llvm',
    [string]$ExpectedCommit = '',
    [string]$ExpectedManifestSha256 = '',
    [string]$ExpectedProducerEmlfSha256 = '',
    [string]$ExpectedAttempt = '',
    [string]$ExpectedEmlfObjSha256 = '',
    [string]$ExpectedMlfpkgObjSha256 = ''
)
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot/windows-common.ps1"
if ($env:MLF_BACKEND -and $env:MLF_BACKEND -ne $Backend) {
    throw "Conflicting MLF_BACKEND=$($env:MLF_BACKEND) and -Backend=$Backend"
}
$suite = if ($env:MLF_TEST_SUITE -in @('bootstrap-windows-llvm','bootstrap-windows-ncg')) {
    $env:MLF_TEST_SUITE
} elseif ($Backend -eq 'mlf-ncg') {
    'bootstrap-windows-ncg'
} else {
    'bootstrap-windows-llvm'
}
$testCase = if ($Backend -eq 'mlf-ncg') { 'bootstrap/windows/cross-coff-seed' } else { 'bootstrap/windows/portable-seed' }
try {
    Assert-Release $IsWindows 'Use native Windows PowerShell 7'
    $root = (Resolve-Path "$PSScriptRoot/../..").Path
    $Seed = (Resolve-Path -LiteralPath $Seed).Path
    $NativePrefix = (Resolve-Path -LiteralPath $NativePrefix).Path
    $Clang = (Resolve-Path -LiteralPath $Clang).Path
    $Output = [IO.Path]::GetFullPath($Output)
    Assert-Release (!(Test-Path -LiteralPath $Output)) 'Use a fresh native bootstrap directory'
    $manifest = $null
    $checksums = $null
    $portable = $null
    if ($Backend -eq 'mlf-ncg') {
        $verifyArgs = @(
            '-B', "$PSScriptRoot/windows-cross-seed.py", 'verify', $Seed,
            '--expected-commit', $ExpectedCommit,
            '--expected-manifest-sha256', $ExpectedManifestSha256,
            '--expected-producer-emlf-sha256', $ExpectedProducerEmlfSha256,
            '--expected-attempt', $ExpectedAttempt,
            '--expected-emlf-obj-sha256', $ExpectedEmlfObjSha256,
            '--expected-mlfpkg-obj-sha256', $ExpectedMlfpkgObjSha256,
            '--repo-root', $root
        )
        $null = Invoke-ReleaseCommand 'python' $verifyArgs "$Output.seed-verify.log" $root
        $manifest = Read-ReleaseJson "$Seed/manifest.json"
        $checksums = @(Get-Content -LiteralPath "$Seed/SHA256SUMS" -Encoding utf8)
        Write-ReleaseTestEvent $suite $testCase pass @{manifest_format=$manifest['format'];manifest_sha256=$ExpectedManifestSha256;source_commit=$ExpectedCommit}
    } else {
        $portable = Read-PortableLlvmSeed $Seed
        $manifest = $portable['manifest']
        $checksums = $portable['checksums']
        Write-ReleaseTestEvent $suite $testCase pass @{checksums=$checksums;manifest_format=$manifest['format'];libraries=$portable['libraries'].Count}
    }
    $testCase = 'bootstrap/windows/native-seed'
    New-Item -ItemType Directory -Path "$Output/seed/bin" -Force | Out-Null
    New-Item -ItemType Directory -Path "$Output/seed/objects" -Force | Out-Null
    $env:MLF_NATIVE_PREFIX = $NativePrefix
    $env:MLF_CLANG = $Clang
    $env:PATH = "$NativePrefix/bin;" + $env:PATH
    $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-mno-incremental-linker-compatible',"-I$NativePrefix/include",'-c',"$root/runtime/mlf_runtime.c",'-o',"$Output/seed/runtime.o") "$Output/seed/runtime.log" $root
    $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"$root/runtime/mlf_windows_host.c",'-o',"$Output/seed/bin/mlf-host.exe") "$Output/seed/helper.log" $root
    $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"$root/runtime/mlf_build_runner.c",'-lpsapi','-o',"$Output/seed/bin/mlf-build-runner.exe") "$Output/seed/build-runner.log" $root
    $protocol = Invoke-ReleaseCommand "$Output/seed/bin/mlf-build-runner.exe" @('--protocol-version') "$Output/seed/build-runner-protocol.log" $root
    Assert-Release ($protocol.Trim() -eq '1') 'Unsupported build runner protocol'
    foreach ($file in @('libgmp-10.dll','libwinpthread-1.dll')) { Copy-Item -LiteralPath "$NativePrefix/bin/$file" -Destination "$Output/seed/bin" }
    if ($Backend -eq 'mlf-ncg') {
        $toolObjHashes = [ordered]@{}
        $toolExeHashes = [ordered]@{}
        foreach ($name in @('emlf','mlfpkg')) {
            $objPath = Join-Path $Seed "$name.obj"
            $toolObjHashes[$name] = Get-ReleaseHash $objPath
            $arguments = @('-O2','-fuse-ld=lld','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',$objPath,"$Output/seed/runtime.o","$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm','-Wl,--stack,268435456','-o',"$Output/seed/bin/$name.exe")
            $null = Invoke-ReleaseCommand $Clang $arguments "$Output/seed/$name-link.log" $root
            $toolExeHashes[$name] = Get-ReleaseHash "$Output/seed/bin/$name.exe"
        }
        Copy-Item -LiteralPath "$Seed/SHA256SUMS" -Destination "$Output/seed/COFF-SHA256SUMS"
        Copy-Item -LiteralPath "$Seed/manifest.json" -Destination "$Output/seed/COFF-MANIFEST.json"
        Write-ReleaseJson "$Output/seed/seed-provenance.json" @{
            format='mlf-windows-seed-provenance-v1'
            backend='mlf-ncg'
            source_commit=$ExpectedCommit
            manifest_sha256=$ExpectedManifestSha256
            producer_emlf_sha256=$ExpectedProducerEmlfSha256
            attempt=$ExpectedAttempt
            objects=$toolObjHashes
            executables=$toolExeHashes
            clang_sha256=(Get-ReleaseHash $Clang)
            runtime_sha256=(Get-ReleaseHash "$root/runtime/mlf_runtime.c")
            build_runner_sha256=(Get-ReleaseHash "$Output/seed/bin/mlf-build-runner.exe")
            build_runner_protocol=1
        }
    } else {
        $compilerVersion = (& $Clang --version | Out-String)
        $irFlags = @()
        if ($compilerVersion -match 'clang version (\d+)' -and [int]$Matches[1] -lt 15) { $irFlags = @('-mllvm','-opaque-pointers') }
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
            $arguments = @('-O2','-Wno-override-module','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp') + @($toolObj) + $toolLibObjects + @("$Output/seed/runtime.o","$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm','-Wl,--stack,268435456','-o',"$Output/seed/bin/$name.exe")
            $null = Invoke-ReleaseCommand $Clang $arguments "$Output/seed/$name-link.log" $root
        }
        Copy-Item -LiteralPath "$Seed/SHA256SUMS" -Destination "$Output/seed/LLVM-SHA256SUMS"
        Copy-Item -LiteralPath "$Seed/manifest.json" -Destination "$Output/seed/LLVM-MANIFEST.json"
    }
    $compiler = "$Output/seed/bin/emlf.exe"
    $manager = "$Output/seed/bin/mlfpkg.exe"
    foreach ($tool in @($compiler, $manager)) {
        $identity = Invoke-ReleaseCommand $tool @('--implementation-identity') "$tool.identity.log" $root
        Assert-Release ($identity.Trim() -eq 'MLF/shared-haskell-v1 native-MLF') 'Seed produced an unexpected tool identity'
    }
    Write-ReleaseTestEvent $suite $testCase pass @{compiler_sha256=(Get-ReleaseHash $compiler);manager_sha256=(Get-ReleaseHash $manager)}
    $testCase = 'bootstrap/windows/native-manager'
    & "$PSScriptRoot/bootstrap-manager.ps1" -Compiler $compiler -Manager $manager -Clang $Clang -Output "$Output/manager-bootstrap" -Backend $Backend
    $manager = "$Output/manager-bootstrap/bin/mlfpkg.exe"
    Write-ReleaseTestEvent $suite $testCase pass @{manager_sha256=(Get-ReleaseHash $manager)}
    $backendArgs = @()
    if ($Backend -eq 'mlf-ncg') { $backendArgs += '--backend=mlf-ncg' }
    foreach ($stage in @('stage1','stage2')) {
        $testCase = "bootstrap/windows/$stage"
        Write-Host "Native Windows $stage ($Backend)"
        $arguments = @('--compiler',$compiler,'--clang',$Clang,'--manifest',"$root/mlf-package.json",'--runtime',"$root/runtime/mlf_runtime.c",'--timeout','21600','--locked','--build-dir',"$Output/$stage",'--cache-dir',"$Output/$stage/cache") + $backendArgs + @('build','--target','emlf','--target','mlfpkg')
        $null = Invoke-ReleaseCommand $manager $arguments "$Output/$stage.log" $root
        $producer = @{compiler_sha256=(Get-ReleaseHash $compiler);manager_sha256=(Get-ReleaseHash $manager)}
        $compiler = "$Output/$stage/bin/emlf.exe"
        $manager = "$Output/$stage/bin/mlfpkg.exe"
        Write-ReleaseTestEvent $suite $testCase pass @{producer=$producer;compiler_sha256=(Get-ReleaseHash $compiler);manager_sha256=(Get-ReleaseHash $manager);receipt="$Output/$stage/build-report.json"}
    }
    if ($Backend -eq 'mlf-ncg') {
        $testCase = 'bootstrap/windows/pre-pack-audit'
        $auditArgs = @(
            '-B', "$PSScriptRoot/windows-cross-seed.py", 'audit-stages', $Output,
            '--seed', $Seed,
            '--expected-commit', $ExpectedCommit,
            '--expected-manifest-sha256', $ExpectedManifestSha256,
            '--expected-producer-emlf-sha256', $ExpectedProducerEmlfSha256,
            '--clang', $Clang,
            '--runtime', "$root/runtime/mlf_runtime.c",
            '--output', "$Output/bootstrap-audit.json"
        )
        $null = Invoke-ReleaseCommand 'python' $auditArgs "$Output/pre-pack-audit.log" $root
        Write-ReleaseTestEvent $suite $testCase pass @{audit="$Output/bootstrap-audit.json";audit_sha256=(Get-ReleaseHash "$Output/bootstrap-audit.json")}
    }
    Write-Host "Native Windows candidate: $Output/stage2/bin"
} catch {
    Write-ReleaseTestEvent $suite $testCase fail $_.Exception.Message
    throw
}
