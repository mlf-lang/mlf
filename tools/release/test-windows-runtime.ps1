#Requires -Version 7.0
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$NativePrefix,
    [Parameter(Mandatory)][string]$Clang,
    [Parameter(Mandatory)][string]$Output,
    [string]$HostHelper
)
$ErrorActionPreference = 'Stop'
function Write-TestEvent($event) {
    if ($env:MLF_TEST_EVENTS) {
        $line = (ConvertTo-Json -InputObject $event -Depth 5 -Compress) + [char]10
        [IO.File]::AppendAllText($env:MLF_TEST_EVENTS, $line, [Text.UTF8Encoding]::new($false))
    }
}
$activeCase = $null
$selectedCase = $env:MLF_TEST_EXACT
function Test-CaseSelected([string]$prefix) {
    return !$selectedCase -or $selectedCase.StartsWith($prefix, [StringComparison]::Ordinal)
}
. "$PSScriptRoot/windows-common.ps1"
Assert-Release $IsWindows 'Run runtime regressions in native Windows PowerShell 7'
$root = (Resolve-Path "$PSScriptRoot/../..").Path
$NativePrefix = (Resolve-Path -LiteralPath $NativePrefix).Path
$Clang = (Resolve-Path -LiteralPath $Clang).Path
$Output = [IO.Path]::GetFullPath($Output)
Assert-Release (!(Test-Path -LiteralPath $Output)) 'Use a new runtime regression directory'
New-Item -ItemType Directory -Path $Output | Out-Null
$savedPath = $env:PATH
$savedHelper = $env:MLF_WINDOWS_HOST
$report = [ordered]@{
    complete=$false; source_sha256=(Get-ReleaseHash "$root/tests/native/windows_runtime.c")
    driver_sha256=(Get-ReleaseHash $PSCommandPath)
    clang_sha256=(Get-ReleaseHash $Clang); runtime=[ordered]@{}; profiles=[ordered]@{}
}
foreach ($file in (Get-ChildItem "$root/runtime/*.c","$root/runtime/*.h")) {
    $report.runtime[$file.Name] = Get-ReleaseHash $file.FullName
}
try {
    # Verify clean BDWGC-free native Windows prefix contract: generated gmp.pc
    # fields (no PowerShell single-element array flattening into 6.pc/g.pc),
    # redistribution materials expected by package-windows.ps1, and clean
    # bootstrap-package-windows.ps1 script inputs.
    $gmpPcPath = "$NativePrefix/lib/pkgconfig/gmp.pc"
    Assert-Release (Test-Path -LiteralPath $gmpPcPath -PathType Leaf) 'Missing generated gmp.pc in native Windows prefix'
    $gmpPcText = [IO.File]::ReadAllText($gmpPcPath)
    foreach ($expectedLine in @('prefix=${pcfiledir}/../..','libdir=${prefix}/lib','includedir=${prefix}/include','Name: gmp','Description: MLF native Windows dependency','Version: 6.3.0','Libs: -L${libdir} -lgmp','Cflags: -I${includedir}')) {
        Assert-Release (($gmpPcText -split "`r?`n") -contains $expectedLine) "Generated gmp.pc missing expected line: $expectedLine"
    }
    foreach ($unexpected in @('lib/pkgconfig/6.pc','lib/pkgconfig/g.pc','lib/pkgconfig/bdw-gc.pc','sources/gc-8.2.12.tar.gz','include/gc','bin/libgc-1.dll')) {
        Assert-Release (!(Test-Path -LiteralPath "$NativePrefix/$unexpected")) "Unexpected retired or flattened path in native Windows prefix: $unexpected"
    }
    $pkgScript = Get-Content -LiteralPath "$root/tools/release/package-windows.ps1" -Raw
    $redistMatch = [regex]::Match($pkgScript, '(?m)^\s*foreach\s*\(\$path\s+in\s+@\((''licenses/[^)]+)\)\)')
    Assert-Release $redistMatch.Success 'Cannot locate redistribution material list in package-windows.ps1'
    $redistPaths = @([regex]::Matches($redistMatch.Groups[1].Value, "'([^']+)'") | ForEach-Object { $_.Groups[1].Value })
    Assert-Release ($redistPaths.Count -ge 6) 'Unexpectedly short redistribution material list in package-windows.ps1'
    foreach ($rel in $redistPaths) {
        Assert-Release (Test-Path -LiteralPath "$NativePrefix/$rel" -PathType Leaf) "Clean Windows prefix lacks redistribution material required by package-windows.ps1: $rel"
    }
    $parseTokens = $null
    $parseErrors = $null
    $bootstrapAst = [System.Management.Automation.Language.Parser]::ParseFile("$root/scripts/bootstrap-package-windows.ps1", [ref]$parseTokens, [ref]$parseErrors)
    Assert-Release ($parseErrors.Count -eq 0) 'Syntax error in scripts/bootstrap-package-windows.ps1'
    # Run just the two shared-entry guards in isolation. No compiler, linker
    # or installed SDK is needed to check argv boundaries and the source pin.
    & {
        $guards = @($bootstrapAst.EndBlock.Statements | Where-Object {
            $_ -is [System.Management.Automation.Language.IfStatementAst] -and
            $_.Clauses[0].Item1.Extent.Text -eq '$managerEntry -eq ''package/MLF/Entry/Mlfpkg.hs'''
        })
        Assert-Release ($guards.Count -eq 2) 'Missing shared manager source or import-root guard'
        $setup = [scriptblock]::Create(($guards.Extent.Text -join "`n"))
        $root = Join-Path $Output 'manager with spaces'
        $relative = 'bootstrap/MLF/BuiltinPreludeData.hs'
        $file = Join-Path $root $relative
        $managerEntry = 'package/Main.emlf'
        $start = [Diagnostics.ProcessStartInfo]::new()
        $identity = @{sources=@{}}
        & $setup
        Assert-Release (!$start.ArgumentList.Count -and !$identity.sources.Count) 'Legacy manager used shared bootstrap inputs'
        $managerEntry = 'package/MLF/Entry/Mlfpkg.hs'
        $missing = $false
        try { & $setup } catch { $missing = $_.Exception.Message -eq "Missing manager source: $relative" }
        Assert-Release $missing 'Manager accepted missing builtin image'
        New-Item -ItemType Directory -Path (Split-Path $file) -Force | Out-Null
        Set-Content -LiteralPath $file -Value 'fixture'
        & $setup
        Assert-Release ($identity.sources[$relative] -ceq (Get-ReleaseHash $file)) 'Missing builtin image SHA-256'
        Assert-Release ($start.ArgumentList.Count -eq 2 -and $start.ArgumentList[0] -ceq '-i' -and
            $start.ArgumentList[1] -ceq (Join-Path $root 'bootstrap')) 'Invalid manager bootstrap search root'
    }
    $bootstrapScript = Get-Content -LiteralPath "$root/scripts/bootstrap-package-windows.ps1" -Raw
    Assert-Release ($bootstrapScript -notmatch 'include/gc|libgc|bdw-gc|@\(\s*@\(') 'scripts/bootstrap-package-windows.ps1 contains retired GC copy or flattened single-element array'
    Assert-Release ($bootstrapScript -match [regex]::Escape('[IO.File]::WriteAllText("$Output/lib/pkgconfig/gmp.pc",$gmpPc)')) 'scripts/bootstrap-package-windows.ps1 must write lib/pkgconfig/gmp.pc directly'
    $env:PATH = "$NativePrefix/bin;$(Split-Path $Clang);" + $env:PATH
    if (!$HostHelper) {
        $HostHelper = "$Output/mlf-host.exe"
        $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"$root/runtime/mlf_windows_host.c",'-o',$HostHelper) "$Output/helper-build.log" $root
    }
    $HostHelper = (Resolve-Path -LiteralPath $HostHelper).Path
    $env:MLF_WINDOWS_HOST = $HostHelper
    $report.helper_sha256 = Get-ReleaseHash $HostHelper
    # Exercise the production helper on native Windows, including Job Object
    # cleanup when its coordinator or the runner itself is forcibly terminated.
    $BuildRunner = "$Output/mlf-build-runner.exe"
    $RunnerFixture = "$Output/build-runner-fixture.exe"
    $RunnerTests = "$Output/build-runner-tests.exe"
    $runnerFlags = @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp')
    if ((Test-CaseSelected 'native-build-runner/') -or (Test-CaseSelected 'native-process-supervisor/')) {
        $null = Invoke-ReleaseCommand $Clang ($runnerFlags + @("$root/tests/native/build_runner_fixture.c",'-o',$RunnerFixture)) "$Output/build-runner-fixture-build.log" $root
    }
    if (Test-CaseSelected 'native-build-runner/') {
        $null = Invoke-ReleaseCommand $Clang ($runnerFlags + @("$root/runtime/mlf_build_runner.c",'-lpsapi','-o',$BuildRunner)) "$Output/build-runner-build.log" $root
        $null = Invoke-ReleaseCommand $Clang ($runnerFlags + @("$root/tests/native/build_runner_tests.c",'-o',$RunnerTests)) "$Output/build-runner-tests-build.log" $root
        $text = Invoke-ReleaseCommand $RunnerTests @($BuildRunner,$RunnerFixture,"$Output/build-runner") "$Output/build-runner.log" $Output
        $expected = if ($selectedCase) { 1 } else { 22 }
        Assert-Release ($text -match "$expected native build runner tests passed") 'Missing build runner lifecycle success marker'
        $report.build_runner = @{
            passed=$true; tests=$expected; binary_sha256=(Get-ReleaseHash $BuildRunner)
            fixture_sha256=(Get-ReleaseHash $RunnerFixture); tests_sha256=(Get-ReleaseHash $RunnerTests)
            log_sha256=(Get-ReleaseHash "$Output/build-runner.log")
        }
        Write-Output 'Windows native build runner lifecycle tests passed'
    }
    if (Test-CaseSelected 'native-process-supervisor/') {
        $SupervisorTests = "$Output/process-supervisor-tests.exe"
        $null = Invoke-ReleaseCommand $Clang ($runnerFlags + @('-DMLF_PROCESS_SUPERVISOR_TEST_HOOKS',"$root/tests/native/process_supervisor_tests.c","$root/runtime/mlf_process_supervisor.c",'-lpsapi','-o',$SupervisorTests)) "$Output/process-supervisor-build.log" $root
        $text = Invoke-ReleaseCommand $SupervisorTests @($RunnerFixture,"$Output/process-supervisor") "$Output/process-supervisor.log" $Output
        Assert-Release ($text -match 'native process supervisor tests passed') 'Missing dynamic process scope success marker'
        $report.process_supervisor = @{
            passed=$true; tests_sha256=(Get-ReleaseHash $SupervisorTests)
            log_sha256=(Get-ReleaseHash "$Output/process-supervisor.log")
        }
        Write-Output 'Windows native process supervisor lifecycle tests passed'
    }
    $report.async_completions = [ordered]@{}
    foreach ($case in @('completion_cell_tests','async_completion_primitives')) {
        $prefix = if ($case -eq 'completion_cell_tests') { 'native-completion-cells/' } else { 'native-completion-primitives/' }
        if (!(Test-CaseSelected $prefix)) { continue }
        $binary = "$Output/$case.exe"
        $arguments = @('-O2','-std=c11','-Wall','-Wextra','-Werror','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"-I$NativePrefix/include","$root/tests/native/$case.c","$root/runtime/mlf_runtime.c","$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm','-o',$binary)
        $null = Invoke-ReleaseCommand $Clang $arguments "$Output/$case-build.log" $root
        $text = Invoke-ReleaseCommand $binary @() "$Output/$case.log" $Output
        Assert-Release ($text -match 'Native completion (representation|primitives): [0-9]+ checks, [0-9]+ callbacks passed') "Missing $case success marker"
        $report.async_completions[$case] = @{
            passed=$true; binary_sha256=(Get-ReleaseHash $binary)
            source_sha256=(Get-ReleaseHash "$root/tests/native/$case.c")
            log_sha256=(Get-ReleaseHash "$Output/$case.log")
        }
    }
    if ($report.async_completions.Count -gt 0) { Write-Output 'Windows native typed completion and timer tests passed' }

    if (Test-CaseSelected 'windows-runtime/reproducible-c-and-llvm') {
        # Independently compile C and LLVM twice, across a timestamp boundary and
        # into different directories. Compare real object/PE bytes, never a hash
        # with headers removed or rewritten after compilation.
        $activeCase = 'windows-runtime/reproducible-c-and-llvm'
        Write-TestEvent @{start=$activeCase}
        [IO.File]::WriteAllText("$Output/repro.c","int main(void) { return 0; }`n")
        [IO.File]::WriteAllText("$Output/repro.ll","define i32 @main() { ret i32 0 }`n")
        foreach ($round in @(1,2)) {
            $directory = "$Output/repro-$round"
            New-Item -ItemType Directory -Path $directory | Out-Null
            foreach ($language in @('c','ll')) {
                $null = Invoke-ReleaseCommand $Clang @('-O2','-Wno-override-module','-mno-incremental-linker-compatible','-c',"$Output/repro.$language",'-o',"$directory/$language.o") "$Output/repro-$round-$language-object.log" $directory
                $null = Invoke-ReleaseCommand $Clang @("$directory/$language.o",'-Wl,--no-insert-timestamp','-o',"$directory/$language.exe") "$Output/repro-$round-$language-link.log" $directory
                $null = Invoke-ReleaseCommand "$directory/$language.exe" @() "$Output/repro-$round-$language-run.log" $directory
            }
            if ($round -eq 1) { Start-Sleep -Milliseconds 2100 }
        }
        $reproducible = [ordered]@{}
        foreach ($language in @('c','ll')) {
            foreach ($extension in @('o','exe')) {
                $name = "$language.$extension"
                $hash = Get-ReleaseHash "$Output/repro-1/$name"
                Assert-Release ($hash -eq (Get-ReleaseHash "$Output/repro-2/$name")) "Windows rebuild changed $name"
                $bytes = [IO.File]::ReadAllBytes("$Output/repro-1/$name")
                $offset = if ($extension -eq 'o') { 4 } else { [BitConverter]::ToInt32($bytes,60) + 8 }
                Assert-Release ([BitConverter]::ToUInt32($bytes,$offset) -eq 0) "Windows $name contains a wall-clock timestamp"
                $reproducible[$name] = $hash
            }
        }
        $report.reproducible = $reproducible
        Write-TestEvent @{id=$activeCase;status='pass';digests=$reproducible}
        $activeCase = $null
    }
    if (Test-CaseSelected 'windows-runtime/llvm-win64-musttail') {
        $activeCase = 'windows-runtime/llvm-win64-musttail'
        Write-TestEvent @{start=$activeCase}
        $musttailRuntimeObj = "$Output/musttail-runtime.o"
        $musttailExe = "$Output/windows-musttail-smoke.exe"
        $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-mno-incremental-linker-compatible',"-I$root/runtime","-I$NativePrefix/include",'-c',"$root/runtime/mlf_runtime.c",'-o',$musttailRuntimeObj) "$Output/llvm-win64-musttail-runtime-build.log" $root
        $musttailArgs = @(
            '-O2','-Wno-override-module','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',
            "$root/tests/native/windows_musttail_smoke.ll",$musttailRuntimeObj,
            "$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm',
            '-o',$musttailExe
        )
        $null = Invoke-ReleaseCommand $Clang $musttailArgs "$Output/llvm-win64-musttail-build.log" $root
        $text = Invoke-ReleaseCommand $musttailExe @() "$Output/llvm-win64-musttail.log" $Output
        Assert-Release ($text -match 'Windows LLVM Win64 musttail smoke passed') 'Missing Win64 LLVM musttail smoke success marker'
        $report.llvm_win64_musttail = @{
            passed=$true
            source_sha256=(Get-ReleaseHash "$root/tests/native/windows_musttail_smoke.ll")
            binary_sha256=(Get-ReleaseHash $musttailExe)
            log_sha256=(Get-ReleaseHash "$Output/llvm-win64-musttail.log")
        }
        Write-TestEvent @{id=$activeCase;status='pass';binary_sha256=$report.llvm_win64_musttail.binary_sha256}
        $activeCase = $null
        Write-Output 'Windows LLVM Win64 musttail smoke passed'
    }
    if (Test-CaseSelected 'windows-runtime/nursery') {
        $activeCase = 'windows-runtime/nursery'
        Write-TestEvent @{start=$activeCase}
        $nurseryExe = "$Output/runtime-nursery.exe"
        $nurseryArgs = @(
            '-O2','-std=c11','-Wall','-Wextra','-Werror',
            '-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',
            "-I$root/runtime","-I$NativePrefix/include",
            "$root/tests/native/runtime_nursery.c","$root/runtime/mlf_runtime.c",
            "$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm',
            '-o',$nurseryExe
        )
        $null = Invoke-ReleaseCommand $Clang $nurseryArgs "$Output/nursery-build.log" $root
        $savedNurseryEnv = @{
            MLF_NURSERY = $env:MLF_NURSERY
            MLF_NURSERY_MB = $env:MLF_NURSERY_MB
            MLF_NURSERY_BLOCK_KB = $env:MLF_NURSERY_BLOCK_KB
            MLF_GC_VERIFY = $env:MLF_GC_VERIFY
        }
        $nurseryLogs = [ordered]@{}
        try {
            foreach ($mode in @(
                @{name='2kb-verify2'; env=@{MLF_NURSERY=$null; MLF_NURSERY_MB='1'; MLF_NURSERY_BLOCK_KB='2'; MLF_GC_VERIFY='2'}},
                @{name='4kb-verify2'; env=@{MLF_NURSERY=$null; MLF_NURSERY_MB='1'; MLF_NURSERY_BLOCK_KB='4'; MLF_GC_VERIFY='2'}},
                @{name='disabled';    env=@{MLF_NURSERY='0';   MLF_NURSERY_MB=$null; MLF_NURSERY_BLOCK_KB=$null; MLF_GC_VERIFY=$null}}
            )) {
                foreach ($entry in $mode.env.GetEnumerator()) {
                    if ($null -eq $entry.Value) { Remove-Item "Env:$($entry.Key)" -ErrorAction SilentlyContinue }
                    else { Set-Item "Env:$($entry.Key)" $entry.Value }
                }
                $logPath = "$Output/nursery-$($mode.name).log"
                $text = Invoke-ReleaseCommand $nurseryExe @() $logPath $Output
                Assert-Release ($text -match 'runtime nursery: evacuation, write barriers, tenured blocks and inline bump passed') "Missing nursery success marker ($($mode.name))"
                $nurseryLogs[$mode.name] = Get-ReleaseHash $logPath
            }
        } finally {
            foreach ($entry in $savedNurseryEnv.GetEnumerator()) {
                if ($null -eq $entry.Value) { Remove-Item "Env:$($entry.Key)" -ErrorAction SilentlyContinue }
                else { Set-Item "Env:$($entry.Key)" $entry.Value }
            }
        }
        $report.nursery = @{
            passed=$true
            source_sha256=(Get-ReleaseHash "$root/tests/native/runtime_nursery.c")
            binary_sha256=(Get-ReleaseHash $nurseryExe)
            logs=$nurseryLogs
        }
        Write-TestEvent @{id=$activeCase;status='pass';binary_sha256=$report.nursery.binary_sha256}
        $activeCase = $null
        Write-Output 'Windows native nursery poison/guard-page tests passed'
    }
    if (Test-CaseSelected 'windows-runtime/oldgen') {
        $activeCase = 'windows-runtime/oldgen'
        Write-TestEvent @{start=$activeCase}
        $oldgenExe = "$Output/runtime-oldgen.exe"
        $oldgenArgs = @(
            '-O2','-std=c11','-Wall','-Wextra','-Werror',
            '-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',
            "-I$root/runtime",
            "$root/tests/native/runtime_oldgen.c",
            '-o',$oldgenExe
        )
        $null = Invoke-ReleaseCommand $Clang $oldgenArgs "$Output/oldgen-build.log" $root
        $oldgenLog = "$Output/oldgen-unit.log"
        $text = Invoke-ReleaseCommand $oldgenExe @() $oldgenLog $Output
        Assert-Release ($text -match 'ALL runtime_oldgen TESTS PASSED!') 'Missing standalone oldgen success marker'
        $report.oldgen = @{
            passed=$true
            source_sha256=(Get-ReleaseHash "$root/tests/native/runtime_oldgen.c")
            binary_sha256=(Get-ReleaseHash $oldgenExe)
            log_sha256=(Get-ReleaseHash $oldgenLog)
        }
        Write-TestEvent @{id=$activeCase;status='pass';binary_sha256=$report.oldgen.binary_sha256}
        $activeCase = $null
        Write-Output 'Windows standalone precise old-gen unit tests passed'
    }
    if (Test-CaseSelected 'windows-runtime/stackmap') {
        $activeCase = 'windows-runtime/stackmap'
        Write-TestEvent @{start=$activeCase}
        $report.stackmap = & "$root/tests/native/win64_stackmap/run.ps1" $Clang $NativePrefix $Output
        Assert-Release ($report.stackmap.logs.Count -eq 32) 'Incomplete Win64 stack map matrix'
        Write-TestEvent @{id=$activeCase;status='pass';tests=$report.stackmap.logs.Count}
        $activeCase = $null
        Write-Output 'Windows MSM1 stack map tests passed'
    }
    if (Test-CaseSelected 'windows-runtime/path-guards') {
        $activeCase = 'windows-runtime/path-guards'
        Write-TestEvent @{start=$activeCase}
        $null = Invoke-ReleaseCommand $Clang @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"$root/tests/native/windows_paths.c",'-o',"$Output/path-test.exe") "$Output/paths-build.log" $root
        $text = Invoke-ReleaseCommand "$Output/path-test.exe" @() "$Output/paths.log" $Output
        Assert-Release ($text -match 'Windows path guards passed') 'Missing path guard success marker'
        $report.path_guards = @{passed=$true;source_sha256=(Get-ReleaseHash "$root/tests/native/windows_paths.c");binary_sha256=(Get-ReleaseHash "$Output/path-test.exe")}
        Write-TestEvent @{id=$activeCase;status='pass';binary_sha256=$report.path_guards.binary_sha256}
        $activeCase = $null
    }
    foreach ($profile in @('compact-gc')) {
        if (!(Test-CaseSelected "windows-runtime/$profile")) { continue }
        $activeCase = "windows-runtime/$profile"
        Write-TestEvent @{start=$activeCase}
        $directory = "$Output/$profile"
        New-Item -ItemType Directory -Path $directory | Out-Null
        $arguments = @('-O2','-std=c11','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp',"-I$NativePrefix/include","$root/tests/native/windows_runtime.c")
        $arguments += @("$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm','-Wl,--stack,268435456','-o',"$directory/runtime-test.exe")
        $null = Invoke-ReleaseCommand $Clang $arguments "$Output/$profile-build.log" $directory
        $text = Invoke-ReleaseCommand "$directory/runtime-test.exe" @() "$Output/$profile.log" $directory
        Assert-Release ($text -match 'Windows runtime regressions passed') "Missing $profile runtime success marker"
        $report.profiles[$profile] = @{passed=$true;binary_sha256=(Get-ReleaseHash "$directory/runtime-test.exe");log_sha256=(Get-ReleaseHash "$Output/$profile.log")}
        Write-TestEvent @{id=$activeCase;status='pass';binary_sha256=$report.profiles[$profile].binary_sha256;log_sha256=$report.profiles[$profile].log_sha256}
        $activeCase = $null
        Write-Output "Windows $profile runtime regressions passed"
    }
    $report.complete = !$selectedCase
    if ($selectedCase) { $report.selected_case = $selectedCase }
} catch {
    $report.error = $_.Exception.Message
    if ($activeCase) {
        Write-TestEvent @{id=$activeCase;status='fail';diagnostic=$report.error}
    }
    throw
} finally {
    Write-ReleaseJson "$Output/runtime-verification.json" $report
    $env:PATH = $savedPath
    $env:MLF_WINDOWS_HOST = $savedHelper
}
