# ================================================================================
#   Canontra v0.4.0 Live Empirical Benchmark Automation Runner
#   Measures with sub-millisecond .NET ProcessStartInfo + Stopwatch precision:
#     1. Cold Ingestion Throughput & Multi-Tier Fingerprint Generation (writes CNTR\x07)
#     2. Warm (CNTR\x07 Slab Cache) Ingestion Latency & Speedup
#     3. CSR-Native Batch Change Impact Analysis (CIA 2.0) Latency
#     4. Stateless AI Harness Warm Hook Latency (canontra snap mark --skip-noop)
# ================================================================================
[CmdletBinding()]
param (
    [string]$CanontraExe = "dist-bin\canontra.exe",
    [string]$BenchmarkDir = "benchmarks",
    [string]$OutputDir = "researchBenchmarks"
)

$ErrorActionPreference = "Stop"

if (-not (Test-Path $CanontraExe)) {
    Write-Error "Canontra executable not found at: $CanontraExe"
    exit 1
}

function Invoke-TimedCanontra {
    param (
        [string]$ExePath,
        [string]$Arguments,
        [string]$StdOutPath,
        [string]$StdErrPath
    )

    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = (Resolve-Path $ExePath).Path
    $psi.Arguments = $Arguments
    $psi.WorkingDirectory = (Get-Location).Path
    $psi.UseShellExecute = $false
    $psi.CreateNoWindow = $true
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.StandardOutputEncoding = [System.Text.Encoding]::UTF8
    $psi.StandardErrorEncoding = [System.Text.Encoding]::UTF8

    $proc = New-Object System.Diagnostics.Process
    $proc.StartInfo = $psi

    $sw = [System.Diagnostics.Stopwatch]::StartNew()
    [void]$proc.Start()
    $outTask = $proc.StandardOutput.ReadToEndAsync()
    $errTask = $proc.StandardError.ReadToEndAsync()
    $proc.WaitForExit()
    $sw.Stop()

    $stdoutText = $outTask.GetAwaiter().GetResult()
    $stderrText = $errTask.GetAwaiter().GetResult()
    $exitCode = $proc.ExitCode
    $proc.Dispose()

    if ($StdOutPath) {
        [System.IO.File]::WriteAllText($StdOutPath, $stdoutText, [System.Text.UTF8Encoding]::new($false))
    }
    if ($StdErrPath) {
        [System.IO.File]::WriteAllText($StdErrPath, $stderrText, [System.Text.UTF8Encoding]::new($false))
    }

    return [PSCustomObject]@{
        ElapsedMs = [Math]::Round($sw.Elapsed.TotalMilliseconds, 2)
        ExitCode  = $exitCode
        StdOut    = $stdoutText
        StdErr    = $stderrText
    }
}

$repos = @(
    "bottle", "toml", "requests", "flask", "marshmallow",
    "chalk", "click", "gin", "jinja", "ripgrep",
    "express", "rich", "hugo", "deno_core", "prometheus"
)

$repoLanguages = @{
    "bottle"      = "Python"
    "toml"        = "Rust"
    "requests"    = "Python"
    "flask"       = "Python"
    "marshmallow" = "Python"
    "chalk"       = "JavaScript"
    "click"       = "Python"
    "gin"         = "Go"
    "jinja"       = "Python"
    "ripgrep"     = "Rust"
    "express"     = "JavaScript"
    "rich"        = "Python"
    "hugo"        = "Go"
    "deno_core"   = "TypeScript/Rust"
    "prometheus"  = "Go"
}

$v3CompPath = Join-Path $OutputDir "v0.3.0_benchmark_comparative_summary.csv"
$v3CompByRepo = @{}
if (Test-Path $v3CompPath) {
    foreach ($row in (Import-Csv $v3CompPath)) {
        $v3CompByRepo[$row.Repository] = $row
    }
}

Write-Host "================================================================================" -ForegroundColor Cyan
Write-Host " Starting Canontra v0.4.0 Live Empirical Benchmark Suite across 15 Repositories" -ForegroundColor Cyan
Write-Host "================================================================================" -ForegroundColor Cyan

$summary = @()
$summary += '"Repository","Language","TotalSourceFiles","IndexedFiles","TotalLOC","ColdLatencyMs","WarmLatencyMs","CacheSpeedup","ThroughputLOCsec","BatchCIALatencyMs","SnapWarmMarkMs","RepositoryHash","WholeRepoCallGraph","WholeRepoDataFlow","ColdExitCode","WarmExitCode","SnapExitCode"'

$comparative = @()
$comparative += 'Repository,Language,Files,LOC,Canontra_Elapsed_s,Canontra_LOCs,Git_Elapsed_s,Turborepo_Elapsed_s,Sccache_Elapsed_s,CodeQL_Elapsed_s,ExitCode'

foreach ($repo in $repos) {
    $repoPath = Join-Path $BenchmarkDir $repo
    if (Test-Path $repoPath) {
        $lang = $repoLanguages[$repo]
        Write-Host "Benchmarking ${repo} (${lang})..." -ForegroundColor Yellow

        # Clean existing cache/snaps before counting & cold measurement
        $cacheDir = Join-Path $repoPath ".canontra"
        if (Test-Path $cacheDir) {
            Remove-Item -Path $cacheDir -Recurse -Force
        }

        # Count total source files and LOC
        $files = Get-ChildItem -Path $repoPath -Recurse -Include *.py, *.js, *.ts, *.go, *.rs -File
        $totalFiles = $files.Count
        $totalLoc = 0
        foreach ($f in $files) {
            $totalLoc += [System.IO.File]::ReadAllLines($f.FullName).Length
        }

        # 1. Cold Run (full ByteString/SIMD parse + pipeline fusion + graph summary synthesis + writes CNTR\x07 slab)
        $coldOut = Join-Path $OutputDir "${repo}_manifest.json"
        $coldErr = Join-Path $OutputDir "${repo}_err.log"
        $resCold = Invoke-TimedCanontra -ExePath $CanontraExe -Arguments "repo `"$repoPath`" --json --cache" -StdOutPath $coldOut -StdErrPath $coldErr
        $coldMs = $resCold.ElapsedMs

        # 2. Warm Run (hits CNTR\x07 slab cache + summary-backed CSR graph synthesis)
        $warmOut = Join-Path $OutputDir "${repo}_cached_manifest.json"
        $warmErr = Join-Path $OutputDir "${repo}_cached_err.log"
        $resWarm = Invoke-TimedCanontra -ExePath $CanontraExe -Arguments "repo `"$repoPath`" --json --cache" -StdOutPath $warmOut -StdErrPath $warmErr
        $warmMs = $resWarm.ElapsedMs

        # 3. Batch Change Impact Analysis (CIA 2.0) Latency Test
        $batchCiaMs = 0.0
        if ($files.Count -gt 0) {
            $targetSampleFile = Resolve-Path -Relative $files[0].FullName
            $ciaOut = Join-Path $OutputDir "${repo}_cia.json"
            $ciaErr = Join-Path $OutputDir "${repo}_cia_err.log"
            $resCia = Invoke-TimedCanontra -ExePath $CanontraExe -Arguments "impact `"$targetSampleFile`" -r `"$repoPath`" --json" -StdOutPath $ciaOut -StdErrPath $ciaErr
            $batchCiaMs = $resCia.ElapsedMs
        }

        # 4. Stateless AI Harness Warm Hook Latency (canontra snap init -> timed snap mark --skip-noop)
        $snapInitRes = Invoke-TimedCanontra -ExePath $CanontraExe -Arguments "snap init --dir `"$repoPath`" --json" -StdOutPath $null -StdErrPath $null
        $snapWarmMs = 0.0
        $snapExit = $snapInitRes.ExitCode
        if ($snapInitRes.ExitCode -eq 0) {
            $snapMarkRes = Invoke-TimedCanontra -ExePath $CanontraExe -Arguments "snap mark --dir `"$repoPath`" --skip-noop --json" -StdOutPath $null -StdErrPath $null
            $snapWarmMs = $snapMarkRes.ElapsedMs
            $snapExit = $snapMarkRes.ExitCode
        }

        # Clean .canontra/ directory from benchmark corpus repo after measuring
        if (Test-Path $cacheDir) {
            Remove-Item -Path $cacheDir -Recurse -Force
        }

        # Parse Manifest Data
        $repoHash = ""
        $wcgHash = ""
        $wdfHash = ""
        $indexedFiles = 0
        if (Test-Path $coldOut) {
            try {
                $rawJson = Get-Content $coldOut -Raw
                $json = ConvertFrom-Json -InputObject $rawJson
                $repoHash = $json.repository_fingerprint
                $wcgHash = $json.whole_repo_call_graph
                $wdfHash = $json.whole_repo_data_flow
                if ($null -ne $json.files) {
                    $indexedFiles = $json.files.Count
                }
            } catch {
                Write-Warning "Could not parse JSON output for ${repo}"
            }
        }

        $speedup = if ($warmMs -gt 0) { [Math]::Round(($coldMs / $warmMs), 2) } else { 1.0 }
        $speedupStr = "${speedup}x"
        $coldSec = [Math]::Round(($coldMs / 1000.0), 3)
        $throughput = if ($coldMs -gt 0) { [Math]::Round($totalLoc / ($coldMs / 1000.0), 0) } else { 0 }

        $summary += "`"$repo`",`"$lang`",`"$totalFiles`",`"$indexedFiles`",`"$totalLoc`",`"$coldMs`",`"$warmMs`",`"$speedupStr`",`"$throughput`",`"$batchCiaMs`",`"$snapWarmMs`",`"$repoHash`",`"$wcgHash`",`"$wdfHash`",`"$($resCold.ExitCode)`",`"$($resWarm.ExitCode)`",`"$snapExit`""

        $baseRow = $v3CompByRepo[$repo]
        $gitS = if ($baseRow) { $baseRow.Git_Elapsed_s } else { "N/A" }
        $turboS = if ($baseRow) { $baseRow.Turborepo_Elapsed_s } else { "N/A" }
        $sccacheS = if ($baseRow) { $baseRow.Sccache_Elapsed_s } else { "N/A" }
        $codeqlS = if ($baseRow) { $baseRow.CodeQL_Elapsed_s } else { "N/A" }
        $compFiles = if ($baseRow) { $baseRow.Files } else { $totalFiles }
        $comparative += "$repo,$lang,$compFiles,$totalLoc,$coldSec,$throughput,$gitS,$turboS,$sccacheS,$codeqlS,$($resCold.ExitCode)"

        Write-Host "  * ${repo}: ${indexedFiles}/${totalFiles} files, ${totalLoc} LOC | Cold: ${coldMs}ms (${throughput} LOC/s) | Warm: ${warmMs}ms (${speedupStr}) | CIA: ${batchCiaMs}ms | SnapMark: ${snapWarmMs}ms" -ForegroundColor Green
    }
}

$summaryPath = Join-Path $OutputDir "v0.4.0_benchmark_summary.csv"
$summary | Out-File -FilePath $summaryPath -Encoding ascii
$compPath = Join-Path $OutputDir "v0.4.0_benchmark_comparative_summary.csv"
$comparative | Out-File -FilePath $compPath -Encoding ascii

Write-Host "================================================================================" -ForegroundColor Cyan
Write-Host " Canontra v0.4.0 Benchmark Execution Complete." -ForegroundColor Green
Write-Host "   Summary:     $summaryPath" -ForegroundColor Green
Write-Host "   Comparative: $compPath" -ForegroundColor Green
Write-Host "================================================================================" -ForegroundColor Cyan
