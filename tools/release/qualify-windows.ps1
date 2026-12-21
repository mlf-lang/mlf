#Requires -Version 7.0
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Stage1,
    [Parameter(Mandatory)][string]$Stage2,
    [Parameter(Mandatory)][string]$NativePrefix,
    [Parameter(Mandatory)][string]$Clang,
    [Parameter(Mandatory)][string]$Output,
    [string]$Checker,
    [string]$Manifest,
    [ValidateSet('llvm','mlf-ncg')][string]$Backend = 'llvm',
    [string]$ExpectedAuditSha256 = ''
)
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot/windows-common.ps1"
Assert-Release $IsWindows 'Run qualification in native Windows PowerShell 7'
if ($env:MLF_BACKEND -and $env:MLF_BACKEND -ne $Backend) {
    throw "Conflicting MLF_BACKEND=$($env:MLF_BACKEND) and -Backend=$Backend"
}
$isNcg = $Backend -eq 'mlf-ncg'
$backendArgs = @()
if ($isNcg) { $backendArgs += '--backend=mlf-ncg' }
$root = (Resolve-Path "$PSScriptRoot/../..").Path
$Stage1 = (Resolve-Path -LiteralPath $Stage1).Path
$Stage2 = (Resolve-Path -LiteralPath $Stage2).Path
$NativePrefix = (Resolve-Path -LiteralPath $NativePrefix).Path
$Clang = (Resolve-Path -LiteralPath $Clang).Path
$Output = [IO.Path]::GetFullPath($Output)
Assert-Release (!(Test-Path -LiteralPath $Output)) 'Use a new qualification output directory'
New-Item -ItemType Directory -Path $Output,"$Output/temp" | Out-Null
$compiler = "$Stage2/bin/emlf.exe"
$manager = "$Stage2/bin/mlfpkg.exe"
$helper = "$Stage2/bin/mlf-host.exe"
$buildRunner = "$Stage2/bin/mlf-build-runner.exe"
$version = (Get-Content "$root/VERSION" -Raw).Trim()
$report = [ordered]@{
    schema_version=1; complete=$false; backend=$Backend; platform='windows-x64'; version=$version
    compiler_sha256=(Get-ReleaseHash $compiler); manager_sha256=(Get-ReleaseHash $manager)
    helper_sha256=(Get-ReleaseHash $helper); build_runner_sha256=(Get-ReleaseHash $buildRunner); build_runner_protocol=1; clang_sha256=(Get-ReleaseHash $Clang)
    sources=(Get-ReleaseSources $root); dependencies=[ordered]@{}; tests=[ordered]@{}; evidence=[ordered]@{}
}
$reportPath = "$Output/release-validation.json"
Write-ReleaseJson $reportPath $report
$suite = 'windows-release-qualification'
$testCase = 'release/windows/build-runner-protocol'
$saved = @{}
$variables = @('PATH','TEMP','TMP','CC','MLF_COMPILER','MLF_PACKAGE_MANAGER','MLF_NATIVE_PREFIX','MLF_WINDOWS_HOST','MLF_CLANG','MLF_BUILD_RUNNER','MLF_BUILD_REPORT')
foreach ($name in $variables) { $saved[$name] = [Environment]::GetEnvironmentVariable($name,'Process') }
try {
    $env:PATH = "$Stage2/bin;$NativePrefix/bin;$(Split-Path $Clang);" + $env:PATH
    $env:TEMP = "$Output/temp"; $env:TMP = $env:TEMP
    $env:MLF_COMPILER = $compiler; $env:MLF_PACKAGE_MANAGER = $manager
    $env:MLF_NATIVE_PREFIX = $NativePrefix
    $env:MLF_WINDOWS_HOST = $helper; $env:MLF_CLANG = $Clang
    $env:MLF_BUILD_RUNNER = $buildRunner; $env:MLF_BUILD_REPORT = $null
    $env:CC = $Clang
    $protocol = Invoke-ReleaseCommand $buildRunner @('--protocol-version') "$Output/build-runner-protocol.log" $root
    Assert-Release ($protocol.Trim() -eq '1') 'Unsupported build runner protocol'
    Write-ReleaseTestEvent $suite $testCase pass @{protocol=1}
    $auditPath = Join-Path (Split-Path -Parent $Stage1) 'bootstrap-audit.json'
    $audit = $null
    if ($isNcg) {
        Assert-Release (Test-Path -LiteralPath $auditPath -PathType Leaf) 'Missing pre-pack bootstrap-audit.json'
        if ($ExpectedAuditSha256) {
            Assert-Release ((Get-ReleaseHash $auditPath) -eq $ExpectedAuditSha256) 'bootstrap-audit.json digest mismatch'
        }
        $audit = Read-ReleaseJson $auditPath
        $headCommit = (& git -C $root rev-parse HEAD).Trim()
        Assert-Release ($LASTEXITCODE -eq 0 -and $headCommit -match '^[0-9a-f]{40}$') 'Cannot resolve checkout HEAD commit'
        Assert-Release ($audit.complete -eq $true -and $audit.backend -eq 'mlf-ncg' -and $audit.target -eq 'windows-x86_64' -and $audit.source_commit -eq $headCommit) 'Incomplete, wrong-backend, wrong-target, or wrong-source bootstrap-audit.json'
        Assert-Release (@($audit.stage1.libraries).Count -gt 0 -and @($audit.stage2.libraries).Count -gt 0 -and $audit.stage1.link_keys.emlf -and $audit.stage1.link_keys.mlfpkg -and $audit.stage2.link_keys.emlf -and $audit.stage2.link_keys.mlfpkg) 'bootstrap-audit.json missing library or link provenance'
        Copy-Item -LiteralPath $auditPath -Destination "$Output/bootstrap-audit.json"
        $report.bootstrap_audit_sha256 = Get-ReleaseHash "$Output/bootstrap-audit.json"
    }
    $builds = @()
    foreach ($directory in @($Stage1,$Stage2)) {
        $stage = if ($directory -eq $Stage1) { 'stage1' } else { 'stage2' }
        $testCase = "self-host/windows/$stage-provenance"
        $build = Read-ReleaseJson "$directory/build-report.json"
        Assert-Release ($build.complete -eq $true -and $build.implementation -eq 'MLF') "Incomplete native build: $directory"
        if ($isNcg) {
            Assert-Release ($build.toolchain.backend -eq 'mlf-ncg' -and !$build.toolchain.ContainsKey('ncg') -and !$build.toolchain.ContainsKey('backend-crates')) "Build is not pure mlf-ncg: $directory"
        } else {
            Assert-Release (($null -eq $build.toolchain.backend) -or ($build.toolchain.backend -eq 'llvm')) "Build backend mismatch: $directory"
        }
        Assert-Release ($build.toolchain.clang.sha256 -eq $report.clang_sha256) "Build used a different Clang: $directory"
        foreach ($package in $build.packages.packages) {
            $packageRoot = Join-Path $root $package.path
            Assert-Release ((Get-ReleaseHash "$packageRoot/mlf-package.json") -eq $package.manifest) "Build manifest changed: $packageRoot"
            foreach ($entry in $package.sources.GetEnumerator()) {
                Assert-Release ((Get-ReleaseHash (Join-Path $packageRoot $entry.Key)) -eq $entry.Value) "Build source changed: $packageRoot/$($entry.Key)"
            }
        }
        foreach ($entry in $build.toolchain.runtime.GetEnumerator()) {
            Assert-Release ((Get-ReleaseHash $entry.Key) -eq $entry.Value) "Build runtime changed: $($entry.Key)"
        }
        $outputs = [ordered]@{}
        foreach ($name in @('emlf','mlfpkg')) {
            $target = @($build.builds | Where-Object { $_.kind -eq "executable mlf-compiler:$name" })
            Assert-Release ($target.Count -eq 1 -and $target[0].key -match '^[0-9a-f]{64}$') "Missing unique native $name build: $directory"
            Assert-Release ($target[0].cached -eq $false) "Native $name build was reused: $directory"
            $cache = Join-Path "$directory/cache" $target[0].key
            $binary = Get-ReleaseHash "$directory/bin/$name.exe"
            Assert-Release ((Get-ReleaseHash "$cache/program.exe") -eq $binary) "Published $name differs from its native build artifact"
            if ($isNcg) {
                Assert-Release (!(Test-Path -LiteralPath "$cache/program.ll")) "Forbidden program.ll in mlf-ncg $stage/$name cache"
                $null = Invoke-ReleaseCommand 'python' @('-B',"$PSScriptRoot/windows-cross-seed.py",'check-coff',"$cache/program.o") "$Output/$stage-$name-coff.log" $root
                $outputs[$name] = @{object_sha256=(Get-ReleaseHash "$cache/program.o"); binary_sha256=$binary}
            } else {
                $outputs[$name] = @{llvm_sha256=(Get-ReleaseHash "$cache/program.ll"); binary_sha256=$binary}
            }
        }
        $builds += @{report=$build; outputs=$outputs}
        Write-ReleaseTestEvent $suite $testCase pass @{tools=$outputs;receipt="$directory/build-report.json"}
    }
    foreach ($name in @('emlf','mlfpkg')) {
        if ($isNcg) {
            $testCase = "self-host/windows/$name-object-fixed-point"
            Assert-Release ($builds[0].outputs[$name].object_sha256 -eq $builds[1].outputs[$name].object_sha256) "Native $name COFF64 object did not reach a fixed point"
            Assert-Release ($builds[0].outputs[$name].binary_sha256 -eq $builds[1].outputs[$name].binary_sha256) "Native $name PE executable did not reach a fixed point"
        } else {
            $testCase = "self-host/windows/$name-llvm-fixed-point"
            Assert-Release ($builds[0].outputs[$name].llvm_sha256 -eq $builds[1].outputs[$name].llvm_sha256) "Native $name LLVM did not reach a fixed point"
        }
        Write-ReleaseTestEvent $suite $testCase pass $builds[1].outputs[$name]
    }
    $testCase = 'self-host/windows/producer-chain'
    if ($isNcg) {
        $bootstrapRoot = Split-Path -Parent $Stage1
        $seedProv = Read-ReleaseJson "$bootstrapRoot/seed/seed-provenance.json"
        $mgrProv = Read-ReleaseJson "$bootstrapRoot/manager-bootstrap/bootstrap.json"
        Assert-Release ($seedProv.backend -eq 'mlf-ncg' -and $mgrProv.backend -eq 'mlf-ncg') 'Seed or manager bootstrap backend is not mlf-ncg'
        Assert-Release ($mgrProv.compiler_sha256 -eq $seedProv.executables.emlf -and $mgrProv.seed_manager_sha256 -eq $seedProv.executables.mlfpkg) 'Manager bootstrap did not consume seed tools'
        Assert-Release ($builds[0].report.toolchain.compiler.sha256 -eq $seedProv.executables.emlf -and $builds[0].report.toolchain.manager.sha256 -eq $mgrProv.manager_sha256) 'Stage1 did not consume seed compiler and fresh manager'
    }
    if ($isNcg) {
        foreach ($name in @('emlf','mlfpkg')) {
            Assert-Release ($audit.stage1[$name].object_sha256 -eq $builds[0].outputs[$name].object_sha256 -and $audit.stage1[$name].binary_sha256 -eq $builds[0].outputs[$name].binary_sha256) "bootstrap-audit.json stage1 $name mismatch with restored files"
            Assert-Release ($audit.stage2[$name].object_sha256 -eq $builds[1].outputs[$name].object_sha256 -and $audit.stage2[$name].binary_sha256 -eq $builds[1].outputs[$name].binary_sha256) "bootstrap-audit.json stage2 $name mismatch with restored files"
            Assert-Release ($audit.fixed_point[$name].object_sha256 -eq $builds[1].outputs[$name].object_sha256 -and $audit.fixed_point[$name].binary_sha256 -eq $builds[1].outputs[$name].binary_sha256) "bootstrap-audit.json fixed_point $name mismatch with restored files"
        }
        $report.bootstrap_audit_summary = [ordered]@{
            source_commit=$audit.source_commit
            target=$audit.target
            backend=$audit.backend
            stage1_libraries=@($audit.stage1.libraries).Count
            stage2_libraries=@($audit.stage2.libraries).Count
            stage1_link_keys=$audit.stage1.link_keys
            stage2_link_keys=$audit.stage2.link_keys
            fixed_point=$audit.fixed_point
        }
    }
    Assert-Release ($builds[1].report.toolchain.compiler.sha256 -eq $builds[0].outputs.emlf.binary_sha256) 'Second native build did not use the first compiler'
    Assert-Release ($builds[1].report.toolchain.manager.sha256 -eq $builds[0].outputs.mlfpkg.binary_sha256) 'Second native build did not use the first manager'
    Copy-Item -LiteralPath "$Stage1/build-report.json" -Destination "$Output/stage1-build-report.json"
    Copy-Item -LiteralPath "$Stage2/build-report.json" -Destination "$Output/stage2-build-report.json"
    $fixedPoint = @{complete=$true; backend=$Backend; stages=2; reused_candidate_build=$false; tools=@{emlf=$builds[1].outputs.emlf;mlfpkg=$builds[1].outputs.mlfpkg}}
    Write-ReleaseJson "$Output/fixed-point.json" $fixedPoint
    $report.tests.fixed_point = $fixedPoint
    Write-ReleaseTestEvent $suite $testCase pass @{receipt="$Output/fixed-point.json"}
    foreach ($name in @('emlf','mlfpkg')) {
        $testCase = "release/windows/$name-version"
        $text = Invoke-ReleaseCommand "$Stage2/bin/$name.exe" @('--version') "$Output/$name-version.log" $Output
        Assert-Release ($text.Trim() -eq "$name $version") "Embedded $name version does not match VERSION"
        Write-ReleaseTestEvent $suite $testCase pass @{version=$version;log="$Output/$name-version.log"}
    }
    $testCase = 'release/windows/runtime-evidence'
    Write-Output 'Windows qualification: compact-GC runtime regressions'
    & python -B "$PSScriptRoot/../testing/run.py" windows-runtime --report "$Output/runtime-framework.json" -- -NativePrefix $NativePrefix -Clang $Clang -HostHelper $helper -Output "$Output/runtime"
    Assert-Release ($LASTEXITCODE -eq 0) 'Windows runtime adapter failed'
    $runtime = Read-ReleaseJson "$Output/runtime/runtime-verification.json"
    Copy-Item -LiteralPath "$Output/runtime/runtime-verification.json" -Destination "$Output/runtime-verification.json"
    foreach ($file in (Get-ChildItem "$Output/runtime/*.log")) { Copy-Item -LiteralPath $file.FullName -Destination "$Output/runtime-$($file.Name)" }
    Assert-Release ($runtime.complete -eq $true -and $runtime.helper_sha256 -eq $report.helper_sha256) 'Runtime regressions did not use the qualified filesystem helper'
    $report.tests.runtime = $runtime
    Write-ReleaseTestEvent $suite $testCase pass @{receipt="$Output/runtime-verification.json"}
    $testCase = 'release/windows/package-evidence'
    Write-Output "Windows qualification ($Backend): build the test-owned compiler campaign runner"
    $null = Invoke-ReleaseCommand $manager (@('--manifest',"$root/mlf-package.json",'--compiler',$compiler,'--clang',$Clang,'--runtime',"$root/runtime/mlf_runtime.c",'--build-dir',"$Output/campaign-build") + $backendArgs + @('--timeout','21600','--locked','build','--target','compiler-tests')) "$Output/campaign-build.log" $root
    $runner = "$Output/campaign-build/bin/compiler-tests.exe"
    $runnerHash = Get-ReleaseHash $runner
    $report.runner_sha256 = $runnerHash
    Write-Output 'Windows qualification: native 22 resolver checks and 29 package integration cases'
    $null = Invoke-ReleaseCommand $runner (@('packages','--manager',$manager,'--compiler',$compiler,'--build-dir',"$Output/packages") + $backendArgs) "$Output/package-integration.log" $root -IsolateTestEvents
    $integration = Read-ReleaseJson "$Output/packages/verification.json"
    if ($isNcg) {
        Assert-Release ($integration.backend -eq 'mlf-ncg') 'Package qualification backend is not mlf-ncg'
    } else {
        Assert-Release (($null -eq $integration.backend) -or ($integration.backend -eq 'llvm')) 'Package qualification backend mismatch'
    }
    Assert-Release ($integration.complete -eq $true -and $integration.implementation -eq 'MLF' -and $integration.compiler_sha256 -eq $report.compiler_sha256 -and $integration.manager_sha256 -eq $report.manager_sha256 -and $integration.runner_sha256 -eq $runnerHash) 'Native package qualification failed or tested different tools'
    Assert-Release ($integration.suites.packages.coverage -contains '22 package resolver tests passed' -and $integration.suites.packages.coverage -contains '29 package integration cases passed') 'Native package coverage changed'
    Assert-Release ($integration.suites.packages.coverage -contains '1 target dependency integration test passed') 'Target dependency qualification missing'
    Assert-Release ($integration.build_runner_sha256 -eq $report.build_runner_sha256 -and $integration.suites.'build-runner'.coverage -contains '22 native build runner tests passed') 'Native build runner lifecycle qualification missing'
    Copy-Item -LiteralPath "$Output/packages/build-runner.log" -Destination "$Output/build-runner.log"
    $report.tests.target_dependencies = @{passed=1;compiler_sha256=$report.compiler_sha256;manager_sha256=$report.manager_sha256}
    $report.tests.build_runner = @{passed=22;sha256=$report.build_runner_sha256;protocol=1}
    $inventoryHash = Get-ReleaseHash "$root/tests/golden/unit-inventory.json"
    $coverageHash = Get-ReleaseHash "$Output/packages/packages.coverage.jsonl"
    Assert-Release ($integration.suites.packages.coverage_inventory_sha256 -eq $inventoryHash -and $integration.suites.packages.coverage_report_sha256 -eq $coverageHash) 'Native package completion evidence changed'
    Copy-Item -LiteralPath "$Output/packages/verification.json" -Destination "$Output/package-integration.json"
    Copy-Item -LiteralPath "$Output/packages/packages.log" -Destination "$Output/packages-primary.log"
    Copy-Item -LiteralPath "$Output/packages/packages.coverage.jsonl" -Destination "$Output/packages.coverage.jsonl"
    Copy-Item -LiteralPath "$root/tests/golden/unit-inventory.json" -Destination "$Output/unit-inventory.json"
    $report.tests.resolver = @{passed=22;manager_sha256=$report.manager_sha256;runner_sha256=$runnerHash;implementation='MLF'}
    $report.tests.integration = @{passed=29;runner_backend=$Backend;nested_package_backend='llvm';compiler_sha256=$report.compiler_sha256;manager_sha256=$report.manager_sha256;runner_sha256=$runnerHash;coverage_report_sha256=$coverageHash;coverage_inventory_sha256=$inventoryHash;implementation='MLF'}
    Write-ReleaseTestEvent $suite $testCase pass @{receipt="$Output/package-integration.json"}
    $testCase = 'release/windows/parity-evidence'
    Assert-Release (!$Checker -and !$Manifest) 'Native parity builds and verifies its own independent checker and corpus'
    Write-Output 'Windows qualification: native 7,086 parity cases and 160 interpreter/native runtime executions'
    $null = Invoke-ReleaseCommand $runner (@('parity','--manager',$manager,'--compiler',$compiler,'--build-dir',"$Output/parity") + $backendArgs) "$Output/parity.log" $root -IsolateTestEvents
    $parity = Read-ReleaseJson "$Output/parity/verification.json"
    if ($isNcg) {
        Assert-Release ($parity.backend -eq 'mlf-ncg') 'Parity qualification backend is not mlf-ncg'
    } else {
        Assert-Release (($null -eq $parity.backend) -or ($parity.backend -eq 'llvm')) 'Parity qualification backend mismatch'
    }
    Assert-Release ($parity.complete -eq $true -and $parity.implementation -eq 'MLF' -and $parity.compiler_sha256 -eq $report.compiler_sha256 -and $parity.manager_sha256 -eq $report.manager_sha256 -and $parity.runner_sha256 -eq $runnerHash -and $parity.parity.cases -eq 7086 -and $parity.parity.source_compilations -eq 7075 -and $parity.parity.shared_source_cases -eq 11 -and $parity.parity.runtime_executions -eq 160) 'Native compiler parity qualification failed or coverage changed'
    Copy-Item -LiteralPath "$Output/parity/verification.json" -Destination "$Output/parity-verification.json"
    $report.tests.parity = $parity.parity
    $report.tests.parity.backend = $Backend
    $report.tests.parity.compiler_sha256 = $parity.compiler_sha256
    $report.tests.parity.runner_sha256 = $runnerHash
    Write-ReleaseTestEvent $suite $testCase pass @{receipt="$Output/parity-verification.json"}
    $testCase = 'release/windows/final-provenance'
    foreach ($path in (Get-ChildItem "$NativePrefix/include","$NativePrefix/lib" -Recurse -File)) {
        $relative = [IO.Path]::GetRelativePath($NativePrefix,$path.FullName).Replace('\','/')
        $report.dependencies[$relative] = Get-ReleaseHash $path.FullName
    }
    foreach ($name in @('libgmp-10.dll','libwinpthread-1.dll','pkg-config.exe','libpkgconf-8.dll')) {
        $report.dependencies["bin/$name"] = Get-ReleaseHash "$NativePrefix/bin/$name"
    }
    $imports = [ordered]@{}
    foreach ($file in @($compiler,$manager,$helper,$buildRunner,$runner,"$NativePrefix/bin/pkg-config.exe","$NativePrefix/bin/libgmp-10.dll","$NativePrefix/bin/libwinpthread-1.dll","$NativePrefix/bin/libpkgconf-8.dll")) {
        $imports[[IO.Path]::GetFileName($file)] = Get-PeImports $file
    }
    Write-ReleaseJson "$Output/pe-imports.json" $imports
    Assert-ReleaseSources $root $report.sources
    Assert-Release ((Get-ReleaseHash $runner) -eq $runnerHash) 'Compiler test runner changed during qualification'
    Assert-Release ((Get-ReleaseHash $compiler) -eq $report.compiler_sha256 -and (Get-ReleaseHash $manager) -eq $report.manager_sha256 -and (Get-ReleaseHash $helper) -eq $report.helper_sha256 -and (Get-ReleaseHash $buildRunner) -eq $report.build_runner_sha256) 'Qualified tools changed during validation'
    foreach ($file in (Get-ChildItem -LiteralPath $Output -File | Where-Object Name -ne 'release-validation.json')) { $report.evidence[$file.Name] = Get-ReleaseHash $file.FullName }
    $report.complete = $true
    Write-ReleaseJson $reportPath $report
    Write-ReleaseTestEvent $suite $testCase pass @{receipt=$reportPath;compiler_sha256=$report.compiler_sha256;manager_sha256=$report.manager_sha256}
    Write-Output "Windows qualification passed: $reportPath"
} catch {
    $report.error = $_.Exception.Message
    Write-ReleaseTestEvent $suite $testCase fail $report.error
    Write-ReleaseJson $reportPath $report
    throw
} finally {
    foreach ($name in $variables) { [Environment]::SetEnvironmentVariable($name,$saved[$name],'Process') }
}
