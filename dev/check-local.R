# Local equivalent of the `unit-test` and `check-r-package` jobs in
# .github/workflows/ci.yml, for whichever R runs this script.
#
# Usage (from the package root):
#   Rscript --vanilla dev/check-local.R [deps] [test] [check] [--fresh]
#
# Normally called by dev/check-local.ps1, which runs it under several R
# versions. With no task given, runs deps, test and check.
#
# - Packages are installed into a dedicated library per R minor version
#   (%LOCALAPPDATA%/R/pmxtte-check/<x.y>/library), not the interactive user
#   library, so results are not affected by whatever is installed there.
#   `--fresh` deletes that library first, like the ephemeral library in CI.
# - Packages come from the internal Package Manager repos for the running R
#   version (r<x.y>-unqualified and r<x.y>-qualified), as in CI.
# - R CMD check output goes to .rcheck/R-<version>/ in the package root.

args <- commandArgs(trailingOnly = TRUE)
fresh <- "--fresh" %in% args
tasks <- setdiff(args, "--fresh")
if (length(tasks) == 0) tasks <- c("deps", "test", "check")
bad <- setdiff(tasks, c("deps", "test", "check"))
if (length(bad) > 0) {
  stop("Unknown task(s): ", paste(bad, collapse = ", "),
       ". Use deps, test and/or check.", call. = FALSE)
}

if (!file.exists("DESCRIPTION")) {
  stop("Run this script from the package root.", call. = FALSE)
}

r_version <- paste(R.version$major, R.version$minor, sep = ".")
r_minor <- sub("^(\\d+\\.\\d+).*$", "\\1", r_version)

cat("\n==== R", r_version, "-", paste(tasks, collapse = ", "), "====\n\n")

# ---- Library: dedicated per R minor version ---------------------------------
root <- file.path(Sys.getenv("LOCALAPPDATA"), "R", "pmxtte-check", r_minor)
lib <- normalizePath(file.path(root, "library"), winslash = "/",
                     mustWork = FALSE)
if (fresh && dir.exists(lib)) {
  cat("Removing library", lib, "\n")
  unlink(lib, recursive = TRUE)
}
dir.create(lib, recursive = TRUE, showWarnings = FALSE)

# Only this library and R's own: the user library stays out of the way.
# Child processes (R CMD build/check, tests) inherit it through R_LIBS.
.libPaths(lib, include.site = FALSE)
Sys.setenv(R_LIBS = lib, R_LIBS_USER = lib, R_LIBS_SITE = "")
cat("Library paths:\n")
cat(paste0("  ", .libPaths(), collapse = "\n"), "\n\n")

# ---- Repositories: same as CI, for this R version ---------------------------
options(
  repos = c(
    unqualified = sprintf("https://rpkgs.pmx.one/r%s-unqualified/latest",
                          r_minor),
    qualified = sprintf("https://rpkgs.pmx.one/r%s-qualified/latest",
                        r_minor)
  ),
  install.packages.compile.from.source = "never",
  Ncpus = max(1L, parallel::detectCores() - 1L)
)

# ---- Pandoc: needed to build the vignettes ----------------------------------
if (!nzchar(Sys.which("pandoc")) && !nzchar(Sys.getenv("RSTUDIO_PANDOC"))) {
  candidates <- c(
    file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Quarto", "bin",
              "tools"),
    file.path(Sys.getenv("ProgramFiles"), "Quarto", "bin", "tools"),
    file.path(Sys.getenv("ProgramFiles"), "RStudio", "resources", "app",
              "bin", "quarto", "bin", "tools"),
    file.path(Sys.getenv("ProgramFiles"), "RStudio", "bin", "pandoc"),
    file.path(Sys.getenv("LOCALAPPDATA"), "Pandoc")
  )
  found <- candidates[file.exists(file.path(candidates, "pandoc.exe"))]
  if (length(found) > 0) {
    Sys.setenv(RSTUDIO_PANDOC = found[1])
    cat("Using pandoc from", found[1], "\n\n")
  } else {
    cat("WARNING: pandoc not found; vignettes will fail to build.\n\n")
  }
}

# ---- deps ---------------------------------------------------------------------
if ("deps" %in% tasks) {
  if (!requireNamespace("remotes", quietly = TRUE)) {
    install.packages("remotes", lib = lib)
  }
  remotes::install_deps(dependencies = TRUE, lib = lib, upgrade = "never")
  for (pkg in c("testthat", "rcmdcheck")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg, lib = lib)
    }
  }
}

status <- c()

# ---- test -------------------------------------------------------------------
if ("test" %in% tasks) {
  cat("\n---- testthat ----\n")
  status["test"] <- tryCatch(
    {
      testthat::set_max_fails(Inf)
      testthat::test_local(stop_on_failure = TRUE)
      "OK"
    },
    error = function(e) {
      cat("\n", conditionMessage(e), "\n")
      "FAILED"
    }
  )
}

# ---- check ------------------------------------------------------------------
if ("check" %in% tasks) {
  cat("\n---- R CMD check ----\n")
  check_dir <- file.path(".rcheck", paste0("R-", r_version))
  unlink(check_dir, recursive = TRUE)
  dir.create(check_dir, recursive = TRUE, showWarnings = FALSE)
  Sys.setenv(
    `_R_CHECK_FORCE_SUGGESTS_` = "false",
    `_R_CHECK_CRAN_INCOMING_` = "false"
  )
  status["check"] <- tryCatch(
    {
      res <- rcmdcheck::rcmdcheck(
        ".",
        args = c("--no-manual", "--as-cran", "--no-tests"),
        build_args = c("--no-manual"),
        check_dir = check_dir,
        libpath = .libPaths(),
        error_on = "never"
      )
      n_err <- length(res$errors)
      n_warn <- length(res$warnings)
      n_note <- length(res$notes)
      # CI uses error_on = "warning": warnings fail the job too.
      sprintf(
        "%s (%d error(s), %d warning(s), %d note(s))",
        if (n_err + n_warn > 0) "FAILED" else "OK",
        n_err, n_warn, n_note
      )
    },
    error = function(e) {
      cat("\n", conditionMessage(e), "\n")
      "FAILED (check did not run)"
    }
  )
  cat("Check log:", normalizePath(file.path(check_dir, "PMXtte.Rcheck"),
                                  mustWork = FALSE), "\n")
}

# ---- summary ----------------------------------------------------------------
if (length(status) > 0) {
  cat("\n==== R", r_version, "summary ====\n")
  for (n in names(status)) cat(sprintf("  %-6s %s\n", n, status[[n]]))
  if (any(startsWith(status, "FAILED"))) quit(status = 1)
}
