<#
.SYNOPSIS
  Run the package's unit tests and R CMD check under several local R versions.

.DESCRIPTION
  Runs dev/check-local.R once per R version, the way CI runs it on 4.2.2.
  Each R version gets its own package library and its own internal repos
  (see dev/check-local.R), and its own R CMD check output in .rcheck/.

.PARAMETER Versions
  R versions to use, as installed (e.g. 4.2.2, 4.6.1) or as a prefix (4.6).
  Default: 4.2.2 (the CI version) and the newest installed R.

.PARAMETER Tasks
  Any of deps, test, check. Default: all three.

.PARAMETER Fresh
  Delete each version's dedicated library first, like the ephemeral
  library in CI.

.EXAMPLE
  .\dev\check-local.ps1
  .\dev\check-local.ps1 -Tasks check
  .\dev\check-local.ps1 -Versions 4.6 -Tasks test
#>
param(
  [string[]]$Versions,
  [string[]]$Tasks = @('deps', 'test', 'check'),
  [switch]$Fresh
)

$ErrorActionPreference = 'Stop'

# With `powershell -File`, "-Tasks test,check" arrives as one string: split it.
$Tasks = @($Tasks | ForEach-Object { $_ -split ',' } | ForEach-Object { $_.Trim() } | Where-Object { $_ })
$Versions = @($Versions | ForEach-Object { $_ -split ',' } | ForEach-Object { $_.Trim() } | Where-Object { $_ })
$badTasks = $Tasks | Where-Object { $_ -notin 'deps', 'test', 'check' }
if ($badTasks) { throw "Unknown task(s): $($badTasks -join ', '). Use deps, test and/or check." }
$root = Split-Path -Parent $PSScriptRoot
Set-Location $root

# ---- Find installed R versions ----------------------------------------------
$installs = @{}
$dirs = @("$env:ProgramFiles\R", "$env:LOCALAPPDATA\Programs\R")
foreach ($d in $dirs) {
  if (Test-Path $d) {
    Get-ChildItem $d -Directory -Filter 'R-*' | ForEach-Object {
      $exe = Join-Path $_.FullName 'bin\Rscript.exe'
      if (Test-Path $exe) { $installs[$_.Name.Substring(2)] = $exe }
    }
  }
}
foreach ($k in 'HKLM:\SOFTWARE\R-core\R', 'HKCU:\SOFTWARE\R-core\R') {
  if (Test-Path $k) {
    Get-ChildItem $k | ForEach-Object {
      $p = (Get-ItemProperty $_.PSPath).InstallPath
      $exe = Join-Path "$p" 'bin\Rscript.exe'
      if ($p -and (Test-Path $exe)) { $installs[$_.PSChildName] = $exe }
    }
  }
}
if ($installs.Count -eq 0) { throw 'No R installation found.' }

$sorted = $installs.Keys | Sort-Object { [version]$_ }
if (-not $Versions) {
  $Versions = @('4.2.2', ($sorted | Select-Object -Last 1)) | Select-Object -Unique
}

$targets = foreach ($v in $Versions) {
  $match = $sorted | Where-Object { $_ -eq $v -or $_.StartsWith("$v.") } |
    Select-Object -Last 1
  if (-not $match) {
    throw "R $v is not installed. Installed: $($sorted -join ', ')"
  }
  $match
}

# ---- Run ----------------------------------------------------------------------
$rArgs = @('--vanilla', 'dev/check-local.R') + $Tasks
if ($Fresh) { $rArgs += '--fresh' }

$results = [ordered]@{}
foreach ($v in $targets) {
  Write-Host "`n######## R $v ($($installs[$v])) ########" -ForegroundColor Cyan
  & $installs[$v] @rArgs
  $results[$v] = $LASTEXITCODE
}

# ---- Summary ------------------------------------------------------------------
Write-Host "`n######## Summary ########" -ForegroundColor Cyan
foreach ($v in $results.Keys) {
  if ($results[$v] -eq 0) {
    Write-Host ("  R {0,-8} OK" -f $v) -ForegroundColor Green
  } else {
    Write-Host ("  R {0,-8} FAILED (see output above and .rcheck\R-{0})" -f $v) -ForegroundColor Red
  }
}
if ($results.Values | Where-Object { $_ -ne 0 }) { exit 1 }
