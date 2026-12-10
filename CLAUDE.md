# PMXtte

R package supporting (repeated) time-to-event analysis.

## Rules

- **Before any `git push`, run the tests and R CMD check on both R versions**
  (`.\dev\check-local.ps1`; see below). Push only if both are OK. If one
  fails, report what failed and ask before pushing anyway.
- `main` only accepts rebase merges (branch ruleset with linear history);
  merge commits and squash merges are rejected.

## R versions

CI (`.github/workflows/ci.yml`) runs on a single, fixed R version: **4.2.2**.
This machine also has a newer R (**4.6.1**), and the two can give different
results: R CMD check can pass with warnings on 4.2.2 and fail on 4.6.

| R     | Location                                 | Rtools               |
|-------|------------------------------------------|----------------------|
| 4.2.2 | `C:\Program Files\R\R-4.2.2`             | `C:\rtools42`        |
| 4.6.1 | `%LOCALAPPDATA%\Programs\R\R-4.6.1`      | `C:\rtools45`        |

## Checking on both versions: `dev/check-local.ps1`

Run from the package root in PowerShell:

```powershell
.\dev\check-local.ps1                              # 4.2.2 + newest R: deps, test, check
.\dev\check-local.ps1 -Tasks check                 # R CMD check only
.\dev\check-local.ps1 -Tasks test                  # unit tests only
.\dev\check-local.ps1 -Versions 4.6 -Tasks test    # one version only
.\dev\check-local.ps1 -Fresh                       # wipe the check libraries first
```

If script execution is blocked, use
`powershell -ExecutionPolicy Bypass -File dev\check-local.ps1`.
Exit code is 0 only if every version passed.

How it works:

1. `dev/check-local.ps1` finds the installed R versions (default: 4.2.2 and
   the newest one), runs `Rscript --vanilla dev/check-local.R <tasks>` with
   each, and prints an OK/FAILED summary per version.
2. `dev/check-local.R` runs inside one R version and mirrors the CI jobs:
   - **deps**: installs the package's dependencies (`remotes::install_deps`,
     `dependencies = TRUE`, `upgrade = "never"`) plus testthat and rcmdcheck
     into a dedicated library,
     `%LOCALAPPDATA%\R\pmxtte-check\<x.y>\library`. Only that library and R's
     own are on the library path, so the interactive user library does not
     affect results. Packages come from the internal Package Manager repos for
     that R version, as in CI:
     `https://rpkgs.pmx.one/r<x.y>-unqualified/latest` and
     `.../r<x.y>-qualified/latest` (Windows binaries available for 4.2 and 4.6).
   - **test**: `testthat::test_local(stop_on_failure = TRUE)`, like the
     `unit-test` job.
   - **check**: `rcmdcheck::rcmdcheck()` with the CI arguments
     (`--no-manual --as-cran --no-tests`, build `--no-manual`) and
     `_R_CHECK_FORCE_SUGGESTS_=false`, `_R_CHECK_CRAN_INCOMING_=false`.
     As in CI (`error_on = "warning"`), any error or warning counts as a
     failure; notes do not. Output: `.rcheck\R-<version>\PMXtte.Rcheck\`
     (`00check.log` there has the details).
3. Pandoc (needed for the vignettes) is not on PATH; the script uses the copy
   bundled with Quarto or RStudio if it finds one.

`dev/` and `.rcheck/` are in `.Rbuildignore`; `.rcheck/` is in `.gitignore`.

## Other CI checks (Linux, R 4.2.2, not covered by the script)

- `make check-lint`: `lintr::lint_package()` with lintr 3.0.2.
- `make check-format`: `styler::style_pkg()` with styler 1.8.0; fails if it
  changes any file.
- `build-pkgdown` (`.github/workflows/pkgdown.yml`): builds the pkgdown site
  from `_pkgdown.yml`.
