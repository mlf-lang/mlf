#Requires -Version 7.0
[CmdletBinding()]
param([Parameter(Mandatory)][string]$Package,[Parameter(Mandatory)][string]$Clang,[Parameter(Mandatory)][string]$Output,[ValidateSet('llvm','mlf-ncg')][string]$Backend = 'llvm')
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot/windows-common.ps1"
if ($env:MLF_BACKEND -and $env:MLF_BACKEND -ne $Backend) {
    throw "Conflicting MLF_BACKEND=$($env:MLF_BACKEND) and -Backend=$Backend"
}
$Package = (Resolve-Path -LiteralPath $Package).Path
$Clang = (Resolve-Path -LiteralPath $Clang).Path
$Output = [IO.Path]::GetFullPath($Output)
Assert-Release (!(Test-Path -LiteralPath $Output)) 'Use a new release smoke directory'
$relocated = "$Output/MLF λ SDK with spaces"
New-Item -ItemType Directory -Path $relocated | Out-Null
Copy-Item -LiteralPath "$Package/bin","$Package/include","$Package/lib","$Package/runtime","$Package/Activate.ps1","$Package/Build-Program.ps1" -Destination $relocated -Recurse
$suite = 'sdk-smoke-windows'
$testCase = 'sdk/windows/relocated-activation'
$saved = @{}
$variables = @('PATH','MLF_COMPILER','MLF_PACKAGE_MANAGER','MLF_NATIVE_PREFIX','MLF_WINDOWS_HOST','MLF_CLANG','MLF_BUILD_RUNNER','MLF_BUILD_REPORT')
foreach ($name in $variables) { $saved[$name] = [Environment]::GetEnvironmentVariable($name,'Process') }
try {
    # The extracted SDK must discover itself without checkout/environment paths.
    foreach ($name in $variables) { [Environment]::SetEnvironmentVariable($name,$null,'Process') }
    $env:PATH = "$env:SystemRoot/System32;$env:SystemRoot"
    . "$relocated/Activate.ps1" -Clang $Clang
    Write-ReleaseTestEvent $suite $testCase pass @{prefix=$relocated}
    $testCase = 'sdk/windows/versions'
    $version = (Get-Content "$Package/VERSION" -Raw).Trim()
    foreach ($name in @('emlf','mlfpkg')) {
        $text = Invoke-ReleaseCommand "$relocated/bin/$name.exe" @('--version') "$Output/$name-version.log" $Output
        Assert-Release ($text.Trim() -eq "$name $version") "Relocated $name version mismatch"
    }
    Write-ReleaseTestEvent $suite $testCase pass @{version=$version}
    $testCase = 'sdk/windows/build-runner-protocol'
    $protocol = Invoke-ReleaseCommand "$relocated/bin/mlf-build-runner.exe" @('--protocol-version') "$Output/build-runner-protocol.log" $Output
    Assert-Release ($protocol.Trim() -eq '1') 'Relocated build runner protocol mismatch'
    Write-ReleaseTestEvent $suite $testCase pass @{protocol=1}
    $testCase = 'sdk/windows/compiler-type'
    $text = Invoke-ReleaseCommand "$relocated/bin/emlf.exe" @('--type','--expr','\x -> x') "$Output/type.log" $Output
    Assert-Release ($text -match '->') 'Relocated compiler type query failed'
    Write-ReleaseTestEvent $suite $testCase pass @{log="$Output/type.log"}
    $testCase = 'sdk/windows/package-plan'
    $project = "$Output/project λ with spaces"
    Copy-Item -LiteralPath "$Package/examples/packages" -Destination $project -Recurse
    $manifest = "$project/mlf-package.json"
    $build = "$Output/build λ with spaces"
    $backendArgs = @()
    if ($Backend -eq 'mlf-ncg') { $backendArgs += '--backend=mlf-ncg' }
    $prefix = @('--jobs','2','--compiler',"$relocated/bin/emlf.exe",'--manifest',$manifest,'--build-dir',$build,'--clang',$Clang) + $backendArgs
    $packageTestReportSha = $null
    foreach ($action in @('plan','lock','build','test')) {
        $testCase = "sdk/windows/package-$action"
        $null = Invoke-ReleaseCommand "$relocated/bin/mlfpkg.exe" ($prefix + @($action)) "$Output/package-$action.log" $Output
        if ($Backend -eq 'mlf-ncg' -and $action -eq 'build') {
            $buildReport = Read-ReleaseJson "$build/build-report.json"
            Assert-Release ($buildReport.complete -eq $true -and $buildReport.toolchain.backend -eq 'mlf-ncg' -and !$buildReport.toolchain.ContainsKey('ncg') -and !$buildReport.toolchain.ContainsKey('backend-crates')) 'Relocated Windows SDK build did not use pure mlf-ncg'
            foreach ($pub in $buildReport.'pending-publications') {
                Assert-Release ($pub.files.ContainsKey('program.o') -and !$pub.files.ContainsKey('program.ll')) 'Relocated Windows SDK mlf-ncg build must contain program.o and no program.ll'
            }
        }
        if ($Backend -eq 'mlf-ncg' -and $action -eq 'test') {
            $testReport = Read-ReleaseJson "$build/build-report.json"
            Assert-Release ($testReport.complete -eq $true -and $testReport.toolchain.backend -eq 'mlf-ncg' -and !$testReport.toolchain.ContainsKey('ncg') -and !$testReport.toolchain.ContainsKey('backend-crates')) 'Relocated Windows SDK test did not use pure mlf-ncg'
            $testRows = @($testReport.tests)
            Assert-Release ($testRows.Count -gt 0) 'Relocated Windows SDK test recorded no test rows'
            foreach ($row in $testRows) {
                Assert-Release ($row.passed -eq $true -and ((@($row.backends) -join ',') -eq 'interpreter,mlf-ncg')) 'Relocated Windows SDK test row did not pass both interpreter and mlf-ncg'
            }
            Copy-Item -LiteralPath "$build/build-report.json" -Destination "$Output/package-test-build-report.json"
            $packageTestReportSha = Get-ReleaseHash "$Output/package-test-build-report.json"
        }
        Write-ReleaseTestEvent $suite $testCase pass @{log="$Output/package-$action.log"}
    }
    $testCase = 'sdk/windows/package-run'
    $text = Invoke-ReleaseCommand "$relocated/bin/mlfpkg.exe" ($prefix + @('run','hello')) "$Output/package-run.log" $Output -StdoutOnly
    Assert-Release ($text -eq "Hello, local packages!`n") 'Relocated package manager run produced unexpected stdout'
    Write-ReleaseTestEvent $suite $testCase pass @{log="$Output/package-run.log"}
    $testCase = 'sdk/windows/standalone-native'
    # The published program must carry its runtime dependencies with it.
    $env:PATH = "$env:SystemRoot/System32;$env:SystemRoot"
    $text = Invoke-ReleaseCommand "$build/bin/hello.exe" @() "$Output/standalone-executable.log" $Output -StdoutOnly
    Assert-Release ($text -eq "Hello, local packages!`n") 'Published native executable cannot run with system-only PATH'
    $smokeReceipt = @{complete=$true;backend=$Backend;platform='windows-x64';version=$version;compiler_sha256=(Get-ReleaseHash "$relocated/bin/emlf.exe");manager_sha256=(Get-ReleaseHash "$relocated/bin/mlfpkg.exe");build_runner_sha256=(Get-ReleaseHash "$relocated/bin/mlf-build-runner.exe");build_runner_protocol=1;checks=@('relocated Unicode/spaced SDK','system-only initial PATH','embedded versions','relocated build runner protocol','bounded parallel package build','compiler type query','plan','lock','build','both package test backends','run stdout','standalone generated executable')}
    if ($packageTestReportSha) { $smokeReceipt.package_test_report_sha256 = $packageTestReportSha }
    Write-ReleaseJson "$Output/verification.json" $smokeReceipt
    Write-ReleaseTestEvent $suite $testCase pass @{log="$Output/standalone-executable.log";receipt="$Output/verification.json"}
    Write-Output 'Windows release smoke passed: relocated SDK, compiler, plan/lock/build/test/run, standalone native executable.'
} catch {
    Write-ReleaseTestEvent $suite $testCase fail $_.Exception.Message
    throw
} finally {
    foreach ($name in $variables) { [Environment]::SetEnvironmentVariable($name,$saved[$name],'Process') }
}
