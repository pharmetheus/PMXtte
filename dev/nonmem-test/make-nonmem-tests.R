# NONMEM tests of createTTEStart() and createTTESim() (see README.md)
#
# Run from the package root, with the branch version of PMXtte:
#
#   devtools::load_all()   # or install the branch
#   source("dev/nonmem-test/make-nonmem-tests.R")
#   make_tests("nmtest")   # data + estimation models
#   # ... run the estimation models in NONMEM, copy back the .ext files ...
#   make_sims("nmtest")    # simulation models (needs the .ext files)
#   # ... run the simulation models in NONMEM (make_sims() prints the PsN
#   # commands), copy back the simtab_<run>.csv files ...
#   check_sims("nmtest")   # check the simulated data
#
# NONMEM runs on a server: README.md lists which files to copy, from and to
# which folder, at each step.
#
# The data are simulated in R with known parameters (expected.csv): the
# estimates should recover them.

library(dplyr)
library(survival)

# Test runs ---------------------------------------------------------------

# True parameters, with the names of the NONMEM code of createTTEStart().
# OM: variance of ETA(1) (on LAM, or on MU for the log-normal), RTTE only.
runs <- list(
  # TTE, exact event times
  list(run = "tte_exponential", distribution = "exponential", par = list(LAM = 0.005)),
  list(run = "tte_weibull", distribution = "weibull", par = list(LAM = 0.01, GAM = 1.5)),
  list(run = "tte_weibull_exp", distribution = "weibull_exp", par = list(LAM = 0.001, BETA = 0.5)),
  list(run = "tte_gompertz", distribution = "gompertz", par = list(LAM = 0.003, GAM = 0.01)),
  list(run = "tte_loglogistic", distribution = "loglogistic", par = list(LAM = 0.01, GAM = 2)),
  list(run = "tte_lognormal", distribution = "lognormal", par = list(MU = 4.6, SIG = 1)),
  # TTE, interval-censored events (visits every 28 days)
  list(run = "ic_weibull", distribution = "weibull", par = list(LAM = 0.01, GAM = 1.5), ic = TRUE),
  list(run = "ic_loglogistic", distribution = "loglogistic", par = list(LAM = 0.01, GAM = 2), ic = TRUE),
  list(run = "ic_lognormal", distribution = "lognormal", par = list(MU = 4.6, SIG = 1), ic = TRUE),
  # RTTE, time since previous event, IIV
  list(run = "rtte_loglogistic", distribution = "loglogistic", par = list(LAM = 0.02, GAM = 2), OM = 0.1, rtte = TRUE),
  list(run = "rtte_lognormal", distribution = "lognormal", par = list(MU = 3.9, SIG = 0.8), OM = 0.01, rtte = TRUE)
)

n_tte <- 500 # subjects, TTE
n_rtte <- 200 # subjects, RTTE
end_time <- 336 # end of follow-up (days)
visits <- seq(0, end_time, by = 28) # visits, interval censoring

# Simulation of event times in R ------------------------------------------

# Event time by inversion of the cumulative hazard: T = H^-1(E), E ~ exp(1)
r_event_time <- function(n, distribution, p) {
  e <- rexp(n)
  switch(distribution,
    exponential = e / p$LAM,
    weibull = e^(1 / p$GAM) / p$LAM,
    # hazard LAM*t^BETA, H = LAM*t^(BETA+1)/(BETA+1)
    weibull_exp = ((p$BETA + 1) * e / p$LAM)^(1 / (p$BETA + 1)),
    gompertz = log(1 + p$GAM * e / p$LAM) / p$GAM,
    loglogistic = (exp(e) - 1)^(1 / p$GAM) / p$LAM,
    lognormal = exp(p$MU + p$SIG * rnorm(n))
  )
}

# Individual parameters: ETA(1) on the first parameter (LAM or MU), as in
# createTTEStart(rtte = TRUE)
ind_par <- function(p, om) {
  p[[1]] <- p[[1]] * exp(rnorm(1, sd = sqrt(om)))
  p
}

make_data_tte <- function(x) {
  t <- r_event_time(n_tte, x$distribution, x$par)
  event <- t <= end_time
  bind_rows(
    tibble(ID = seq_len(n_tte), TIME = 0, DV = 0, EVID = 2),
    tibble(ID = seq_len(n_tte), TIME = pmin(t, end_time), DV = as.integer(event), EVID = 0)
  ) %>%
    mutate(ENDTIME = end_time) %>%
    arrange(ID, TIME, desc(EVID))
}

# One record per visit (VISIT = 1): EVID=2, DV=0 without event (also after the
# observed event), EVID=0, DV=1 at the visit where the event is observed,
# EVID=0, DV=0 at the last visit if no event (censoring)
make_data_ic <- function(x) {
  t <- r_event_time(n_tte, x$distribution, x$par)
  purrr::map_dfr(seq_len(n_tte), function(i) {
    obs_visit <- visits[visits >= t[i] & visits > 0][1] # NA if no event by the end
    tibble(ID = i, TIME = visits, VISIT = 1, DV = 0, EVID = 2) %>%
      mutate(
        DV = ifelse(!is.na(obs_visit) & TIME == obs_visit, 1, 0),
        EVID = ifelse(DV == 1 | (is.na(obs_visit) & TIME == end_time), 0, 2)
      )
  }) %>%
    mutate(ENDTIME = end_time)
}

make_data_rtte <- function(x) {
  purrr::map_dfr(seq_len(n_rtte), function(i) {
    p <- ind_par(x$par, x$OM)
    times <- numeric(0)
    tlast <- 0
    repeat { # time since previous event: the gaps follow the distribution
      tlast <- tlast + r_event_time(1, x$distribution, p)
      if (tlast > end_time) break
      times <- c(times, tlast)
    }
    tibble(
      ID = i,
      TIME = c(0, times, end_time),
      DV = c(0, rep(1, length(times)), 0),
      EVID = c(2, rep(0, length(times)), 0)
    )
  }) %>%
    mutate(ENDTIME = end_time)
}

# Simulation data set: for exact event times, NONMEM can only simulate events
# up to the last record, so one record at 0 and one at ENDTIME. The interval
# censoring data already have all the visits.
make_data_sim <- function(data, x) {
  if (isTRUE(x$ic)) {
    return(data)
  }
  ids <- unique(data$ID)
  bind_rows(
    tibble(ID = ids, TIME = 0, DV = 0, EVID = 2),
    tibble(ID = ids, TIME = end_time, DV = 0, EVID = 0)
  ) %>%
    mutate(ENDTIME = end_time) %>%
    arrange(ID, TIME)
}

# Estimation models ---------------------------------------------------------

# $THETA with initial estimates away from the true values
theta_lines <- function(x) {
  p <- x$par
  init <- function(v) signif(v * 1.3, 3)
  switch(x$distribution,
    exponential = sprintf("$THETA (0,%s) ; LAM (true %s)", init(p$LAM), p$LAM),
    weibull = ,
    loglogistic = c(
      sprintf("$THETA (0,%s) ; LAM (true %s)", init(p$LAM), p$LAM),
      sprintf("$THETA (0,%s) ; GAM (true %s)", init(p$GAM), p$GAM)
    ),
    weibull_exp = c(
      sprintf("$THETA (0,%s) ; LAM (true %s)", init(p$LAM), p$LAM),
      sprintf("$THETA %s ; BETA (true %s)", init(p$BETA), p$BETA)
    ),
    gompertz = c(
      sprintf("$THETA (0,%s) ; LAM (true %s)", init(p$LAM), p$LAM),
      sprintf("$THETA %s ; GAM (true %s)", init(p$GAM), p$GAM)
    ),
    lognormal = c(
      sprintf("$THETA %s ; MU (true %s)", signif(p$MU * 1.1, 3), p$MU),
      sprintf("$THETA (0.00001,%s) ; SIG (true %s)", init(p$SIG), p$SIG)
    )
  )
}

make_tests <- function(outDir = "nmtest", seed = 20261215) {
  dir.create(outDir, showWarnings = FALSE, recursive = TRUE)
  old <- setwd(outDir)
  on.exit(setwd(old))
  set.seed(seed)

  expected <- list()
  for (x in runs) {
    data <- if (isTRUE(x$rtte)) make_data_rtte(x) else if (isTRUE(x$ic)) make_data_ic(x) else make_data_tte(x)
    write.csv(data, paste0(x$run, ".csv"), row.names = FALSE, quote = FALSE)
    write.csv(make_data_sim(data, x), paste0(x$run, "_sim.csv"), row.names = FALSE, quote = FALSE)

    mod <- paste0(x$run, ".mod")
    createTTEStart(
      outFile = mod,
      dataFile = paste0(x$run, ".csv"),
      distribution = x$distribution,
      rtte = isTRUE(x$rtte),
      intervalCensoring = if (isTRUE(x$ic)) "VISIT" else NULL
    )
    code <- readLines(mod)
    # New initial estimates (createTTEStart() writes generic ones)
    i_theta <- grep("^\\$THETA", code)
    code <- c(code[seq_len(i_theta[1] - 1)], theta_lines(x), code[-seq_len(max(i_theta))])
    if (isTRUE(x$rtte)) {
      code <- sub("^\\$OMEGA 0\\.1", sprintf("$OMEGA %s", signif(x$OM * 1.5, 3)), code)
    }
    code <- sub("; NOTE - DROP COLUMNS NEEDS TO BE ADDED MANUALLY", "", code, fixed = TRUE)
    code <- sub("; NOTE - ADDITIONAL IGNORE NEEDS TO BE ADDED MANUALLY", "", code, fixed = TRUE)
    writeLines(code, mod)

    expected[[x$run]] <- tibble(
      run = x$run, distribution = x$distribution,
      censoring = if (isTRUE(x$ic)) "interval" else "exact",
      rtte = isTRUE(x$rtte),
      parameter = c(names(x$par), if (isTRUE(x$rtte)) "OMEGA(1,1)"),
      true = c(unlist(x$par), x$OM)
    )
  }
  expected <- bind_rows(expected)
  write.csv(expected, "expected.csv", row.names = FALSE)
  message("Written in ", normalizePath("."), ":")
  message(paste(" ", c(paste0(sapply(runs, `[[`, "run"), ".mod"), "expected.csv"), collapse = "\n"))
  invisible(expected)
}

# Simulation models ------------------------------------------------------------

make_sims <- function(outDir = "nmtest", updateInits = TRUE, nSubs = 100) {
  old <- setwd(outDir)
  on.exit(setwd(old))
  for (x in runs) {
    mod <- paste0(x$run, ".mod")
    if (updateInits && !file.exists(paste0(x$run, ".ext"))) {
      warning("No ", x$run, ".ext: run the estimation first. Skipped.", call. = FALSE)
      next
    }
    simmod <- paste0(x$run, "_sim.mod")
    createTTESim(
      modFile = mod,
      outFile = simmod,
      simTabFile = paste0("simtab_", x$run, ".csv"),
      rtte = isTRUE(x$rtte),
      intervalCensoring = if (isTRUE(x$ic)) "VISIT" else NULL,
      updateInits = updateInits,
      nSubs = nSubs
    )
    code <- readLines(simmod)
    code <- sub(paste0("^\\$DATA ", x$run, "\\.csv"), paste0("$DATA ", x$run, "_sim.csv"), code)
    writeLines(code, simmod)
  }
  message("Simulation models written in ", normalizePath("."))
}

# Checks of the simulated data ---------------------------------------------------

check_sims <- function(outDir = "nmtest") {
  old <- setwd(outDir)
  on.exit(setwd(old))
  res <- list()
  for (x in runs) {
    simtab <- paste0("simtab_", x$run, ".csv")
    if (!file.exists(simtab)) {
      warning("No ", simtab, ": run ", x$run, "_sim.mod first. Skipped.", call. = FALSE)
      next
    }
    sdata <- read.csv(simtab)
    odata <- read.csv(paste0(x$run, ".csv")) %>% filter(EVID == 0)
    message("== ", x$run)
    checkTTESim(sdata = sdata, odata = odata, rtte = isTRUE(x$rtte)) # warns if a check fails

    out <- tibble(run = x$run)
    if (isTRUE(x$rtte)) {
      # mean number of events per subject
      out$obs <- sum(odata$DV) / n_distinct(odata$ID)
      out$sim <- sum(sdata$DV) / n_distinct(paste(sdata$ITER, sdata$ID))
      out$what <- "events per subject"
    } else {
      # fraction of subjects with an event, and median event time (KM)
      km_median <- function(time, dv) unname(summary(survfit(Surv(time, dv) ~ 1))$table["median"])
      out$obs <- km_median(odata$TIME, odata$DV)
      out$sim <- km_median(sdata$TIME, sdata$DV)
      out$what <- "KM median event time"
    }
    if (isTRUE(x$ic)) {
      # events and censoring only at visit times, up to ENDTIME
      out$only_visit_times <- all(sdata$TIME %in% visits)
    }
    res[[x$run]] <- out
  }
  bind_rows(res)
}
