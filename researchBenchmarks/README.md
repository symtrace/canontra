# Canontra Research Benchmarks Artifact Repository

This directory contains the primary empirical research deliverables and benchmark datasets produced under the Canontra benchmark protocol (`v0.4.0` primary dataset + preserved `v0.2.0`/`v0.3.0` historical baselines).

All `v0.4.0` metrics reflect live `-O2` process executions (`dist-bin/canontra.exe`) captured via `.NET ProcessStartInfo` and high-resolution `[System.Diagnostics.Stopwatch]` timers.

## Directory Contents

| Filename / Pattern | Format | Description |
| :--- | :--- | :--- |
| **`v0.4.0_benchmark_summary.csv`** | CSV | Comprehensive `v0.4.0` cold/warm indexing, CIA 2.0, `canontra snap` warm mark latency, and $F_R$ / $F_{WCG}$ / $F_{WDF}$ hashes across all 15 repositories. |
| **`v0.4.0_benchmark_comparative_summary.csv`** | CSV | Multi-tool cold timings comparing Canontra `v0.4.0` against Git, Turborepo, Sccache, and GitHub CodeQL. |
| **`v0.4.0_microbench_results.csv`** | CSV | 159 `tasty-bench` microbenchmark measurements (`RQ1`–`RQ19`, strict `NFData`) including `CNTR\x07` `SlabV7` and `canontra snap` kernels. |
| **`run_v0.4.0_benchmarks.ps1`** | PowerShell | Automated 15-repository live benchmark runner (`Cold`, `Warm CNTR\x07`, `Batch CIA`, `snap mark`). |
| **`v0.3.0_benchmark_summary.csv`** | CSV | Historical `v0.3.0` 15-repo baseline dataset. |
| **`v0.3.0_benchmark_comparative_summary.csv`** | CSV | Historical `v0.3.0` multi-tool comparative dataset. |
| **`mutation_eval_results.csv`** | CSV | Metamorphic mutation sensitivity evaluation validating $\text{FDR} = 0.0\%$ and $\text{TDR} = 100.0\%$. |
| **`<repo>_manifest.json`** | JSON | Latest cold-pass cryptographic manifest for each repository ($F_0..F_4$, $F_R$, $F_{WCG}$, $F_{WDF}$). |
| **`<repo>_cached_manifest.json`** | JSON | Latest warm-pass manifest using `CNTR\x07` persistent slab cache. |
| **`<repo>_cia.json`** | JSON | Change Impact Analysis (`canontra impact`) sample slice per repository. |
| **`<repo>_err.log`** | Plaintext | Non-fatal parse diagnostics captured during repository ingestion. |

## `v0.4.0` Corpus Ingestion & `canontra snap` Summary

| Repository | Language | Indexed / Total Files | Total LOC | Cold Latency | Warm Latency | `snap mark` Warm | Throughput (LOC/s) | $F_R$ Prefix |
| :--- | :--- | :---: | :---: | :---: | :---: | :---: | :---: | :--- |
| **`bottle`** | Python | 16 / 30 | 9,228 | 339.50 ms | 290.75 ms | 325.56 ms | 27,181 | `066eea6c...` |
| **`toml`** | Rust | 166 / 166 | 49,698 | 2,291.04 ms | 1,186.62 ms | 1,288.91 ms | 21,692 | `f6319c62...` |
| **`requests`** | Python | 21 / 37 | 12,032 | 335.08 ms | 276.05 ms | 290.19 ms | 35,908 | `4f6ca7d7...` |
| **`flask`** | Python | 43 / 83 | 18,345 | 607.21 ms | 435.56 ms | 440.52 ms | 30,212 | `91de3959...` |
| **`marshmallow`** | Python | 17 / 38 | 15,704 | 285.55 ms | 245.70 ms | 301.55 ms | 54,996 | `d004bdec...` |
| **`chalk`** | JavaScript | 14 / 20 | 2,215 | 135.64 ms | 103.50 ms | 143.61 ms | 16,330 | `34785a97...` |
| **`click`** | Python | 54 / 90 | 29,121 | 490.85 ms | 362.07 ms | 408.79 ms | 59,328 | `ecccb6e8...` |
| **`gin`** | Go | 99 / 99 | 24,226 | 763.45 ms | 243.88 ms | 356.78 ms | 31,732 | `35cbeb98...` |
| **`jinja`** | Python | 25 / 60 | 22,875 | 336.25 ms | 300.64 ms | 350.97 ms | 68,030 | `4a5080b6...` |
| **`ripgrep`** | Rust | 110 / 110 | 56,386 | 1,216.22 ms | 388.11 ms | 477.16 ms | 46,362 | `4cf1916d...` |
| **`express`** | JavaScript | 141 / 141 | 21,492 | 1,201.91 ms | 520.51 ms | 571.66 ms | 17,882 | `d15eb48a...` |
| **`rich`** | Python | 142 / 213 | 51,866 | 1,297.27 ms | 1,301.98 ms | 1,215.36 ms | 39,981 | `d09ca131...` |
| **`hugo`** | Go | 937 / 936 | 235,224 | 9,054.14 ms | 3,672.67 ms | 5,022.56 ms | 25,980 | `57209ce8...` |
| **`deno_core`** | TS/Rust | 318 / 315 | 69,692 | 2,799.02 ms | 1,113.87 ms | 1,352.99 ms | 24,899 | `bad5e9ce...` |
| **`prometheus`** | Go | 994 / 844 | 408,417 | 12,027.97 ms | 3,786.11 ms | 3,978.55 ms | 33,956 | `9571da7d...` |

## Live Multi-Tool Comparative Latency (`v0.4.0`)

| Repository | Language | LOC | Canontra `v0.4.0` (s) | Canontra LOC/s | Git (s) | Turborepo (s) | Sccache (s) | CodeQL (s) | Speedup vs CodeQL |
| :--- | :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **`bottle`** | Python | 9,228 | **0.340 s** | 27,181 | 1.456 s | 0.031 s | N/A | 18.052 s | **53.1×** |
| **`toml`** | Rust | 49,698 | **2.291 s** | 21,692 | 7.909 s | 0.177 s | 3.308 s | 279.388 s | **122.0×** |
| **`requests`** | Python | 12,032 | **0.335 s** | 35,908 | 2.514 s | 0.039 s | N/A | 18.054 s | **53.9×** |
| **`flask`** | Python | 18,345 | **0.607 s** | 30,212 | 4.212 s | 0.056 s | N/A | 19.060 s | **31.4×** |
| **`marshmallow`** | Python | 15,704 | **0.286 s** | 54,996 | 1.795 s | 0.051 s | N/A | 17.093 s | **59.8×** |
| **`chalk`** | JavaScript | 2,215 | **0.136 s** | 16,330 | 0.695 s | 0.140 s | N/A | 22.040 s | **162.1×** |
| **`click`** | Python | 29,121 | **0.491 s** | 59,328 | 4.074 s | 0.095 s | N/A | 19.057 s | **38.8×** |
| **`gin`** | Go | 24,226 | **0.763 s** | 31,732 | 4.525 s | 0.082 s | 2.626 s | 25.045 s | **32.8×** |
| **`jinja`** | Python | 22,875 | **0.336 s** | 68,030 | 2.699 s | 0.075 s | N/A | 19.059 s | **56.7×** |
| **`ripgrep`** | Rust | 56,386 | **1.216 s** | 46,362 | 4.931 s | 0.204 s | 3.493 s | 249.391 s | **205.1×** |
| **`express`** | JavaScript | 21,492 | **1.202 s** | 17,882 | 6.732 s | 1.365 s | N/A | 26.056 s | **21.7×** |
| **`rich`** | Python | 51,866 | **1.297 s** | 39,981 | 9.882 s | 0.183 s | N/A | 29.100 s | **22.4×** |
| **`hugo`** | Go | 235,224 | **9.054 s** | 25,980 | 42.110 s | 0.812 s | 9.262 s | 266.449 s | **29.4×** |
| **`deno_core`** | TS/Rust | 69,692 | **2.799 s** | 24,899 | 14.516 s | 1.151 s | 3.829 s | 27.050 s | **9.7×** |
| **`prometheus`** | Go | 408,417 | **12.028 s** | 33,956 | 47.279 s | 1.552 s | 14.640 s | 1,043.217 s | **86.7×** |
