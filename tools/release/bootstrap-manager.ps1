#Requires -Version 7.0
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$Compiler,
    [Parameter(Mandatory)][string]$Manager,
    [Parameter(Mandatory)][string]$Clang,
    [Parameter(Mandatory)][string]$Output
)
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot/windows-common.ps1"
Assert-Release $IsWindows 'Use native Windows PowerShell 7'
$root = (Resolve-Path "$PSScriptRoot/../..").Path
$Compiler = (Resolve-Path -LiteralPath $Compiler).Path
$Manager = (Resolve-Path -LiteralPath $Manager).Path
$Clang = (Resolve-Path -LiteralPath $Clang).Path
$Output = [IO.Path]::GetFullPath($Output)
Assert-Release (!(Test-Path -LiteralPath $Output)) 'Use a fresh manager bootstrap directory'
New-Item -ItemType Directory -Path $Output -Force | Out-Null
$expectedIdentity = 'MLF/shared-haskell-v1 native-MLF'
foreach ($entry in @(@('compiler', $Compiler), @('seed-manager', $Manager))) {
    $observed = Invoke-ReleaseCommand $entry[1] @('--implementation-identity') "$Output/$($entry[0]).identity.log" $root
    Assert-Release ($observed.Trim() -eq $expectedIdentity) 'Explicit inputs require a native-MLF manager as well as compiler'
}
Write-Output 'Building the current manager from the checkout manifest with the verified native seed manager.'
$arguments = @('--manifest',"$root/mlf-package.json",'--compiler',$Compiler,'--clang',$Clang,'--runtime',"$root/runtime/mlf_runtime.c",'--timeout','21600','--locked','--build-dir',$Output,'build','--target','mlfpkg')
$null = Invoke-ReleaseCommand $Manager $arguments "$Output/seed-manager.log" $root
$report = Read-ReleaseJson "$Output/build-report.json"
Assert-Release ($report.complete -eq $true -and $report.implementation -eq 'MLF') 'Incomplete source manager bootstrap'
$produced = "$Output/bin/mlfpkg.exe"
$producedIdentity = Invoke-ReleaseCommand $produced @('--implementation-identity') "$Output/produced-manager.identity.log" $root
Assert-Release ($producedIdentity.Trim() -eq $expectedIdentity) 'Produced manager does not identify as native-MLF'
$flags = @('-O2','-std=c11','-Wall','-Wextra','-Werror','-municode','-mno-incremental-linker-compatible','-Wl,--no-insert-timestamp')
$null = Invoke-ReleaseCommand $Clang ($flags + @("$root/runtime/mlf_windows_host.c",'-o',"$Output/bin/mlf-host.exe")) "$Output/host-helper.log" $root
$null = Invoke-ReleaseCommand $Clang ($flags + @("$root/runtime/mlf_build_runner.c",'-lpsapi','-o',"$Output/bin/mlf-build-runner.exe")) "$Output/build-runner.log" $root
$protocol = Invoke-ReleaseCommand "$Output/bin/mlf-build-runner.exe" @('--protocol-version') "$Output/build-runner-protocol.log" $root
Assert-Release ($protocol.Trim() -eq '1') 'Unsupported build runner protocol'
Write-ReleaseJson "$Output/bootstrap.json" @{complete=$true;route='shared-aware-native';compiler=$Compiler;seed_manager_sha256=(Get-ReleaseHash $Manager);compiler_sha256=(Get-ReleaseHash $Compiler);manager_sha256=(Get-ReleaseHash $produced);build_runner_sha256=(Get-ReleaseHash "$Output/bin/mlf-build-runner.exe");build_runner_protocol=1;build_report_sha256=(Get-ReleaseHash "$Output/build-report.json")}
Write-Output $produced
