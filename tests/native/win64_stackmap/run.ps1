#Requires -Version 7.0
# Called by test-windows-runtime.ps1 with its native prefix on PATH.
param([string]$Clang, [string]$NativePrefix, [string]$Output)
$ErrorActionPreference = 'Stop'
$root = (Resolve-Path "$PSScriptRoot/../../..").Path
. "$root/tools/release/windows-common.ps1"

function Build-StackMapObject([string]$Name, [string]$Source, [string[]]$Options) {
    $flags = @('-O2','-std=c11','-Wall','-Wextra','-Werror','-mno-incremental-linker-compatible',
               "-I$root/runtime","-I$NativePrefix/include")
    $command = $flags + $Options + @('-c',$Source,'-o',"$Output/sm-$Name.o")
    $null = Invoke-ReleaseCommand $Clang $command "$Output/sm-$Name-build.log" $root
}

# Check the real collector counters in addition to the values returned by the frames.
function Assert-StackMapStats([string]$Text, [int]$Mode, [int]$Major, [int]$Active, [string]$Name) {
    Assert-Release ($Text -match '(?m)^PASS outer_changed=') "Missing frame result in $Name"
    $walks = $Active * (1 + $Major)
    $gap = [int]($Mode -eq 1)
    $direct = [int]($Mode -eq 2)
    $expected = @{
        active=$Active; funcs=2*$Active; mlf_frames=$walks*(2-$gap)
        transient_frames=$walks*[int]($Mode -eq 3)
        gc_slots=$walks*(2-$gap); ptr_slots=$walks*(1-$gap); gc_regs=$walks*$direct
        reg_loc_flushes=$walks*(9-$gap-$direct); fallback_tails=$walks*$gap
        remset_peak=0; indirect_shortcircuits=$Active*$Major*(1-$gap)
    }
    $lines = @($Text -split "`r?`n" | Where-Object { $_ -match '^MLF_(STACKMAP_STATS:|GC_STATS) ' })
    Assert-Release ($lines.Count -eq 2) "Missing GC or stack map statistics in $Name"
    foreach ($pair in $expected.GetEnumerator()) {
        $field = "\b$($pair.Key)=$($pair.Value)\b"
        Assert-Release (($lines -join ' ') -match $field) "Expected $($pair.Key)=$($pair.Value) in $Name"
    }
}

$settings = @{
    MLF_NURSERY_DISABLE=[NullString]::Value
    MLF_NURSERY='1'; MLF_NURSERY_MB='1'; MLF_NURSERY_BLOCK_KB='8'; MLF_GC_VERIFY='2'
    MLF_GC_STATS='1'; MLF_STACKMAP_STATS='1'; MLF_STACKMAP='1'
}
$saved = @{}
$logs = [ordered]@{}
$binaries = [ordered]@{}
try {
    foreach ($key in $settings.Keys) {
        # Preserve absence as well as empty strings when restoring the environment.
        $saved[$key] = [Environment]::GetEnvironmentVariable($key) ?? [NullString]::Value
        [Environment]::SetEnvironmentVariable($key, $settings[$key])
    }
    Build-StackMapObject 'check' "$PSScriptRoot/check.c" @('-fomit-frame-pointer')
    Build-StackMapObject 'default' "$root/runtime/mlf_runtime.c" @()
    Build-StackMapObject 'disabled' "$root/runtime/mlf_runtime.c" @('-DMLF_WIN64_STACKMAP_SEH=0')
    Build-StackMapObject 'bridge' "$PSScriptRoot/gap.c" @()
    Build-StackMapObject 'gap' "$PSScriptRoot/gap.c" @('-fno-unwind-tables','-fno-asynchronous-unwind-tables')

    # Two separate COFF units. No test loader or explicit references to their tables.
    foreach ($mode in 0..3) {
        $bridge = if ($mode -eq 1) { 'gap' } else { 'bridge' }
        $defines = @()
        if ($mode -eq 2) { $defines = @('-DDIRECT') }
        if ($mode -eq 3) { $defines = @('-DTRANSIENT') }
        foreach ($part in 'outer','inner') {
            $null = Invoke-ReleaseCommand $Clang ($defines + @('-c',"$PSScriptRoot/$part.S",'-o',"$Output/sm-$part-$mode.o")) "$Output/sm-$part-$mode-build.log" $root
        }
        foreach ($runtime in 'default','disabled') {
            $name = "sm-$runtime-$mode"
            $exe = "$Output/$name.exe"
            $link = @("$Output/sm-check.o","$Output/sm-$runtime.o","$Output/sm-$bridge.o",
                      "$Output/sm-outer-$mode.o","$Output/sm-inner-$mode.o",
                      "$NativePrefix/lib/libgmp.dll.a",'-lshell32','-lm','-Wl,--stack,268435456',
                      '-Wl,--gc-sections','-Wl,--no-insert-timestamp','-o',$exe)
            $null = Invoke-ReleaseCommand $Clang $link "$Output/$name-link.log" $root
            $binaries[$name] = Get-ReleaseHash $exe
            foreach ($major in 0,1) {
                foreach ($switch in 0,1) {
                    $active = [int]($runtime -eq 'default' -and $switch -eq 1)
                    # Exercise the production default with no environment override.
                    $env:MLF_STACKMAP = if ($active) { $null } else { "$switch" }
                    $id = "$name-$major-$switch"
                    $text = Invoke-ReleaseCommand $exe @("$major","$mode","$active") "$Output/$id.log" $Output
                    Assert-StackMapStats $text $mode $major $active $id
                    $logs[$id] = Get-ReleaseHash "$Output/$id.log"
                }
            }
        }
    }
    return @{passed=$true; binaries=$binaries; logs=$logs}
} finally {
    foreach ($key in $saved.Keys) {
        [Environment]::SetEnvironmentVariable($key, $saved[$key])
    }
}
