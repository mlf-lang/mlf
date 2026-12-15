# Shared release bookkeeping; all compilation and package policy stays in MLF.
function Get-ReleaseHash([string]$Path) {
    (Get-FileHash -LiteralPath $Path -Algorithm SHA256 -ErrorAction Stop).Hash.ToLowerInvariant()
}
function Read-ReleaseJson([string]$Path) {
    Get-Content -LiteralPath $Path -Raw -Encoding utf8 | ConvertFrom-Json -AsHashtable
}
function Write-ReleaseJson([string]$Path, $Value) {
    [IO.File]::WriteAllText($Path, ($Value | ConvertTo-Json -Depth 30) + "`n", [Text.UTF8Encoding]::new($false))
}
function Write-ReleaseTestEvent([string]$Suite, [string]$CaseId, [string]$Status, $Detail) {
    if ($env:MLF_TEST_SUITE -ne $Suite -or !$env:MLF_TEST_EVENTS) { return }
    $event = @{id=$CaseId;status=$Status;detail=$Detail} | ConvertTo-Json -Depth 8 -Compress
    [IO.File]::AppendAllText($env:MLF_TEST_EVENTS, $event + "`n", [Text.UTF8Encoding]::new($false))
}
function Assert-Release($Condition, [string]$Message) {
    if (!$Condition) { throw $Message }
}
function Get-ReleaseSources([string]$Root) {
    $snapshot = [ordered]@{}
    $files = @(& git -C $Root ls-files --cached --others --exclude-standard)
    if ($LASTEXITCODE) { throw 'Cannot enumerate release source inputs' }
    foreach ($relative in ($files | Sort-Object -Unique)) {
        if ($relative -match '^(bootstrap|package|libraries|runtime|scripts|tests|testing|examples|benchmarks)/' -or
            $relative -in @('VERSION','mlf-package.json','mlfpkg','mlfpkg.cmd','mlfpkg.ps1')) {
            $path = Join-Path $Root $relative
            if (Test-Path -LiteralPath $path -PathType Leaf) { $snapshot[$relative] = Get-ReleaseHash $path }
        }
    }
    return $snapshot
}
function Assert-ReleaseSources([string]$Root, $Expected) {
    $actual = Get-ReleaseSources $Root
    Assert-Release ($actual.Count -eq $Expected.Count) 'Release source input set changed after qualification'
    foreach ($entry in $Expected.GetEnumerator()) {
        Assert-Release ($actual[$entry.Key] -eq $entry.Value) "Release source changed after qualification: $($entry.Key)"
    }
}
function Invoke-ReleaseCommand([string]$Executable, [string[]]$Arguments, [string]$Log, [string]$Directory, [switch]$StdoutOnly, [switch]$IsolateTestEvents) {
    $start = [Diagnostics.ProcessStartInfo]::new($Executable)
    $start.UseShellExecute = $false
    $start.CreateNoWindow = $true
    $start.RedirectStandardOutput = $true
    $start.RedirectStandardError = $true
    $start.WorkingDirectory = $Directory
    foreach ($argument in $Arguments) { $start.ArgumentList.Add($argument) }
    if ($IsolateTestEvents) {
        foreach ($name in 'MLF_TEST_SUITE','MLF_TEST_ID_PREFIX','MLF_TEST_EXACT','MLF_TEST_LIST','MLF_TEST_EVENTS') {
            $null = $start.Environment.Remove($name)
        }
    }
    $process = [Diagnostics.Process]::Start($start)
    $output = $process.StandardOutput.ReadToEndAsync()
    $errors = $process.StandardError.ReadToEndAsync()
    $process.WaitForExit()
    $stdout = $output.GetAwaiter().GetResult()
    $text = $stdout + $errors.GetAwaiter().GetResult()
    [IO.File]::WriteAllText($Log, $text, [Text.UTF8Encoding]::new($false))
    if ($process.ExitCode) {
        if ($text) {
            $lines = @($text -split "`r?`n")
            if ($lines.Count -gt 0 -and $lines[$lines.Count - 1] -eq '') {
                $lines = if ($lines.Count -gt 1) { $lines[0..($lines.Count - 2)] } else { @() }
            }
            if ($lines.Count -gt 0) {
                $start = [Math]::Max(0, $lines.Count - 60)
                $tail = $lines[$start..($lines.Count - 1)]
                [Console]::Error.WriteLine("--- tail of $Log (last $($tail.Count) of $($lines.Count) lines) ---")
                foreach ($line in $tail) { [Console]::Error.WriteLine($line) }
                [Console]::Error.WriteLine("--- end tail of $Log ---")
            }
        }
        throw "Command exited $($process.ExitCode): $Executable; see $Log"
    }
    if ($StdoutOnly) { return $stdout } else { return $text }
}
function Get-PeImports([string]$Path) {
    # Read the PE import directory directly, so qualification needs no objdump.
    $bytes = [IO.File]::ReadAllBytes($Path)
    Assert-Release ($bytes.Length -gt 128 -and $bytes[0] -eq 77 -and $bytes[1] -eq 90) "Not a PE executable: $Path"
    $pe = [BitConverter]::ToInt32($bytes, 60)
    Assert-Release ([BitConverter]::ToUInt32($bytes, $pe) -eq 0x4550) "Invalid PE signature: $Path"
    Assert-Release ([BitConverter]::ToUInt16($bytes, $pe + 4) -eq 0x8664) "Expected Windows x64 PE: $Path"
    $count = [BitConverter]::ToUInt16($bytes, $pe + 6)
    $optionalSize = [BitConverter]::ToUInt16($bytes, $pe + 20)
    $optional = $pe + 24
    Assert-Release ([BitConverter]::ToUInt16($bytes, $optional) -eq 0x20b) "Expected PE32+: $Path"
    $importRva = [BitConverter]::ToUInt32($bytes, $optional + 120)
    $sections = @()
    for ($i = 0; $i -lt $count; $i++) {
        $offset = $optional + $optionalSize + $i * 40
        $sections += @{ rva=[BitConverter]::ToUInt32($bytes,$offset+12); size=[Math]::Max([BitConverter]::ToUInt32($bytes,$offset+8),[BitConverter]::ToUInt32($bytes,$offset+16)); raw=[BitConverter]::ToUInt32($bytes,$offset+20) }
    }
    function Convert-Rva([uint32]$Rva) {
        foreach ($section in $sections) { if ($Rva -ge $section.rva -and $Rva -lt ($section.rva+$section.size)) { return [int]($Rva-$section.rva+$section.raw) } }
        throw "Unmapped PE RVA in $Path"
    }
    $imports = @()
    if ($importRva) {
        $offset = Convert-Rva $importRva
        while ([BitConverter]::ToUInt32($bytes,$offset+12)) {
            $name = Convert-Rva ([BitConverter]::ToUInt32($bytes,$offset+12))
            $end = $name
            while ($bytes[$end]) { $end++ }
            $imports += [Text.Encoding]::ASCII.GetString($bytes,$name,$end-$name)
            $offset += 20
        }
    }
    Assert-Release (!($imports | Where-Object { $_ -match '^(msys-|cygwin)' })) "POSIX runtime imported by $Path"
    return ,$imports
}
function Assert-PortableLlvmIr([string]$Path, [string]$Label, [string]$ExpectedLibraryId = '') {
    $info = [IO.FileInfo]::new($Path)
    Assert-Release ($info.Exists -and (($info.Attributes -band [IO.FileAttributes]::ReparsePoint) -eq 0)) "Expected regular non-symlink LLVM file: $Label"
    Assert-Release ($info.Length -gt 0) "Empty LLVM IR file: $Label"
    $expectedDefine = if ($ExpectedLibraryId) { "define ptr @mlf_crate_${ExpectedLibraryId}_get(i64 " } else { $null }
    $expectedDsoDefine = if ($ExpectedLibraryId) { "define dso_local ptr @mlf_crate_${ExpectedLibraryId}_get(i64 " } else { $null }
    $sawDefine = ($null -eq $expectedDefine)
    $lineNo = 0
    foreach ($line in [IO.File]::ReadLines($Path)) {
        $lineNo++
        Assert-Release ($line -notmatch '^\s*target\s+(triple|datalayout)\s*=') "Target-specific LLVM directive in ${Label}:${lineNo}"
        if (-not $sawDefine -and ($line.StartsWith($expectedDefine, [StringComparison]::Ordinal) -or $line.StartsWith($expectedDsoDefine, [StringComparison]::Ordinal))) {
            $sawDefine = $true
        }
    }
    Assert-Release $sawDefine "Missing crate export entry @mlf_crate_${ExpectedLibraryId}_get in $Label"
}
function Read-PortableLlvmSeed([string]$SeedPath) {
    $rootInfo = [IO.DirectoryInfo]::new($SeedPath)
    Assert-Release ($rootInfo.Exists -and (($rootInfo.Attributes -band [IO.FileAttributes]::ReparsePoint) -eq 0)) "Seed path must be a real directory: $SeedPath"
    $rootFull = $rootInfo.FullName
    $actualFiles = [System.Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
    $actualDirs = [System.Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
    $queue = [System.Collections.Generic.Queue[IO.DirectoryInfo]]::new()
    $queue.Enqueue($rootInfo)
    while ($queue.Count -gt 0) {
        $current = $queue.Dequeue()
        foreach ($entry in $current.EnumerateFileSystemInfos()) {
            Assert-Release (($entry.Attributes -band [IO.FileAttributes]::ReparsePoint) -eq 0) "Symlink or reparse point forbidden in seed: $($entry.FullName)"
            $rel = [IO.Path]::GetRelativePath($rootFull, $entry.FullName).Replace('\', '/')
            if ($entry -is [IO.DirectoryInfo]) {
                $null = $actualDirs.Add($rel)
                $queue.Enqueue($entry)
            } elseif ($entry -is [IO.FileInfo]) {
                $null = $actualFiles.Add($rel)
            } else {
                throw "Unexpected seed entry: $rel"
            }
        }
    }
    Assert-Release ($actualFiles.Contains('SHA256SUMS')) 'Missing SHA256SUMS in portable LLVM seed'
    $checksumLines = @(Get-Content -LiteralPath (Join-Path $rootFull 'SHA256SUMS') -Encoding utf8)
    Assert-Release ($checksumLines.Count -gt 0) 'Empty SHA256SUMS in portable LLVM seed'
    $checksums = @{}
    $orderedNames = [System.Collections.Generic.List[string]]::new()
    foreach ($line in $checksumLines) {
        Assert-Release ($line -match '^([0-9a-f]{64})  (.+)$') "Malformed SHA256SUMS line: $line"
        $digest = $Matches[1]
        $rel = $Matches[2]
        Assert-Release (-not $rel.StartsWith('/') -and -not $rel.Contains('\') -and -not $rel.Contains('//') -and $rel -ne 'SHA256SUMS') "Invalid path in SHA256SUMS: $rel"
        $parts = $rel.Split('/')
        foreach ($part in $parts) {
            Assert-Release ($part -ne '' -and $part -ne '.' -and $part -ne '..') "Path traversal or non-canonical path in SHA256SUMS: $rel"
        }
        Assert-Release (-not $checksums.ContainsKey($rel)) "Duplicate entry in SHA256SUMS: $rel"
        $checksums[$rel] = $digest
        $orderedNames.Add($rel)
    }
    $sortedNames = [string[]]$orderedNames.ToArray()
    [Array]::Sort($sortedNames, [StringComparer]::Ordinal)
    Assert-Release ([string]::Join("`n", $orderedNames) -eq [string]::Join("`n", $sortedNames)) 'SHA256SUMS must be sorted'
    Assert-Release (($actualFiles.Count - 1) -eq $checksums.Count) 'Seed directory file inventory differs from SHA256SUMS'
    foreach ($rel in $checksums.Keys) {
        Assert-Release ($actualFiles.Contains($rel)) "Missing checked seed file: $rel"
    }
    Assert-Release ($checksums.ContainsKey('manifest.json')) 'Missing manifest.json in SHA256SUMS'
    $manifestPath = Join-Path $rootFull 'manifest.json'
    Assert-Release ((Get-ReleaseHash $manifestPath) -eq $checksums['manifest.json']) 'Invalid manifest.json checksum'
    $manifest = Read-ReleaseJson $manifestPath
    Assert-Release ($manifest -is [hashtable]) 'Invalid portable LLVM manifest object'
    $topKeys = @($manifest.Keys | Sort-Object)
    Assert-Release ([string]::Join(',', $topKeys) -eq 'format,libraries,tools') 'Invalid portable LLVM manifest structure'
    Assert-Release ($manifest['format'] -eq 'mlf-portable-llvm-v2') "Unsupported portable LLVM format: $($manifest['format'])"
    Assert-Release ($manifest['libraries'] -is [System.Collections.IList]) 'Manifest libraries must be an array'
    $libByPath = @{}
    $libPaths = [System.Collections.Generic.List[string]]::new()
    $libraries = [System.Collections.Generic.List[hashtable]]::new()
    foreach ($entry in $manifest['libraries']) {
        Assert-Release ($entry -is [hashtable]) 'Invalid library entry in manifest.json'
        $keys = @($entry.Keys | Sort-Object)
        Assert-Release ([string]::Join(',', $keys) -eq 'contract_sha256,dependency,identity,path,sha256') 'Invalid library fields in manifest.json'
        $dep = $entry['dependency']
        $id = $entry['identity']
        $rel = $entry['path']
        $digest = $entry['sha256']
        $contractSha = $entry['contract_sha256']
        Assert-Release (($dep -is [string]) -and $dep.Length -gt 0) 'Empty library dependency name'
        Assert-Release (($id -is [string]) -and $id -match '^[0-9a-f]{64}$') "Invalid library identity: $id"
        Assert-Release (($digest -is [string]) -and $digest -match '^[0-9a-f]{64}$') "Invalid library sha256: $rel"
        Assert-Release (($contractSha -is [string]) -and $contractSha -match '^[0-9a-f]{64}$') "Invalid library contract_sha256: $rel"
        Assert-Release ($rel -eq "libraries/$id.ll") "Unexpected library path: $rel"
        Assert-Release (-not $libByPath.ContainsKey($rel)) "Duplicate library path in manifest: $rel"
        Assert-Release ($checksums.ContainsKey($rel) -and $checksums[$rel] -eq $digest) "Library checksum mismatch in manifest: $rel"
        $fullPath = Join-Path $rootFull 'libraries' "$id.ll"
        Assert-Release ((Get-ReleaseHash $fullPath) -eq $digest) "Invalid library LLVM checksum: $rel"
        Assert-PortableLlvmIr $fullPath $rel $id
        $libByPath[$rel] = $entry
        $libPaths.Add($rel)
        $libraries.Add($entry)
    }
    $sortedLibPaths = [string[]]$libPaths.ToArray()
    [Array]::Sort($sortedLibPaths, [StringComparer]::Ordinal)
    Assert-Release ([string]::Join("`n", $libPaths) -eq [string]::Join("`n", $sortedLibPaths)) 'Manifest libraries must be sorted'
    if ($libraries.Count -gt 0) {
        Assert-Release ($actualDirs.Count -eq 1 -and $actualDirs.Contains('libraries')) 'Unexpected subdirectories in portable LLVM seed'
    } else {
        Assert-Release ($actualDirs.Count -eq 0) 'Unexpected subdirectories in single-file portable LLVM seed'
    }
    $tools = $manifest['tools']
    Assert-Release ($tools -is [hashtable]) 'Manifest tools must be an object'
    $toolKeys = @($tools.Keys | Sort-Object)
    Assert-Release ([string]::Join(',', $toolKeys) -eq 'emlf,mlfpkg') 'Manifest tools must contain exactly emlf and mlfpkg'
    $referenced = [System.Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
    foreach ($name in @('emlf', 'mlfpkg')) {
        $entry = $tools[$name]
        Assert-Release ($entry -is [hashtable]) "Invalid tool entry in manifest.json: $name"
        $entryKeys = @($entry.Keys | Sort-Object)
        Assert-Release ([string]::Join(',', $entryKeys) -eq 'libraries,path,sha256') "Invalid tool fields in manifest.json: $name"
        $rel = $entry['path']
        $digest = $entry['sha256']
        Assert-Release ($rel -eq "$name.ll") "Unexpected tool path: $rel"
        Assert-Release (($digest -is [string]) -and $digest -match '^[0-9a-f]{64}$') "Invalid tool sha256: $name"
        Assert-Release ($checksums.ContainsKey($rel) -and $checksums[$rel] -eq $digest) "Tool checksum mismatch in manifest: $name"
        $fullPath = Join-Path $rootFull "$name.ll"
        Assert-Release ((Get-ReleaseHash $fullPath) -eq $digest) "Invalid $name seed LLVM checksum"
        Assert-PortableLlvmIr $fullPath $rel
        Assert-Release ($entry['libraries'] -is [System.Collections.IList]) "Tool libraries must be an array: $name"
        $seenForTool = [System.Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
        foreach ($libRel in $entry['libraries']) {
            Assert-Release (($libRel -is [string]) -and $libByPath.ContainsKey($libRel) -and $seenForTool.Add($libRel)) "Invalid or duplicate library reference $libRel for $name"
            $null = $referenced.Add($libRel)
        }
    }
    Assert-Release ($referenced.Count -eq $libByPath.Count) 'Manifest contains unreferenced shared library files'
    Assert-Release ($checksums.Count -eq (3 + $libByPath.Count)) 'SHA256SUMS inventory differs from manifest.json'
    return @{
        manifest = $manifest
        checksums = $checksumLines
        libraries = $libraries.ToArray()
        tools = $tools
    }
}
