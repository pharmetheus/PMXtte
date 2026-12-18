## Code to prepare `RTTEnonmemdata`, `RTTEdata` and `RTTEsimdata`
##
## Repeated time-to-event data simulated from a Weibull hazard (time in weeks)
## with inter-individual variability, a dose effect (Emax), a sex effect and a
## body weight effect:
##   hazard is h(t) = LAMBDA * SHAPE * t^(SHAPE-1) * exp(ETA)
##     * (1 - EMAX*DOSE/(ED50+DOSE)) * exp(BSEX*FEMALE) * exp(BWT*(WT-70))
## Events are drawn as in NONMEM: a uniform random number RAND is drawn, and
## the next event happens when the survival since the previous event drops
## below RAND.
##
## The seasonal covariate COSEAS has no effect on the hazard.

set.seed(24)

par <- list(
  LAMBDA = 0.04, SHAPE = 0.9, OMEGA = 0.5^2,
  EMAX = 0.9, ED50 = 25, BSEX = 0.3, BWT = 0.01
)
NID <- 120
NITER <- 100
FOLLOWUP <- 52 # weeks
NEXTENDED <- 6 # subjects with records after their censoring
COVINTERVAL <- 4 # weeks between updates of the time-varying covariate

# Design: 3 arms of 40 subjects, some drop out before the end of the study
design <- data.frame(
  ID = seq_len(NID),
  DOSE = rep(c(0, 50, 100), each = NID / 3)
)
design$SEXN <- rbinom(NID, 1, 0.5) + 1 # 1 = Male, 2 = Female
design$WT <- round(rnorm(NID, 70 + 10 * (design$SEXN == 1), 10), 1)
# Time of censoring of the observed events
design$CENSTIME <- ifelse(
  runif(NID) < 0.15,
  round(runif(NID, 4, FOLLOWUP), 2), # drop-out
  FOLLOWUP
)

# Cumulative hazard and its inverse (scale = individual multiplier)
cumhaz <- function(t, scale) scale * par$LAMBDA * t^par$SHAPE
inv_cumhaz <- function(H, scale) (H / (scale * par$LAMBDA))^(1 / par$SHAPE)

# Simulate the event history of one subject
sim_subject <- function(scale, endtime) {
  time <- c()
  dv <- c()
  sur <- c()
  rand <- c()
  tprev <- 0
  repeat {
    r <- runif(1)
    tnext <- inv_cumhaz(cumhaz(tprev, scale) - log(r), scale)
    tnext <- max(round(tnext, 2), tprev + 0.01)
    if (tnext >= endtime) {
      time <- c(time, endtime)
      dv <- c(dv, 0)
      rand <- c(rand, r)
      sur <- c(sur, exp(-(cumhaz(endtime, scale) - cumhaz(tprev, scale))))
      break
    }
    time <- c(time, tnext)
    dv <- c(dv, 1)
    sur <- c(sur, r)
    rand <- c(rand, r)
    tprev <- tnext
  }
  data.frame(TIME = time, DV = dv, SUR = sur, RAND = rand)
}

# Simulate one replicate of the whole study, each subject followed until
# `endtime`
sim_study <- function(endtime) {
  eta <- rnorm(NID, 0, sqrt(par$OMEGA))
  scale <- exp(eta) *
    (1 - par$EMAX * design$DOSE / (par$ED50 + design$DOSE)) *
    exp(par$BSEX * (design$SEXN == 2)) *
    exp(par$BWT * (design$WT - 70))
  out <- lapply(seq_len(NID), function(i) {
    cbind(ID = design$ID[i], sim_subject(scale[i], endtime[i]))
  })
  out <- do.call(rbind, out)
  out$RTTE <- stats::ave(out$ID, out$ID, FUN = seq_along)
  out
}

add_factors <- function(x) {
  x$TRTF <- factor(
    x$DOSE,
    levels = c(0, 50, 100),
    labels = c("Placebo", "50 mg", "100 mg")
  )
  x$SEXF <- factor(x$SEXN, levels = c(1, 2), labels = c("Male", "Female"))
  x
}

add_covariates <- function(x) {
  add_factors(merge(x, design, by = "ID", sort = FALSE))
}

# Observed events ####
obs <- sim_study(design$CENSTIME)

# End of the records: the censoring time, except for a few subjects (2 per
# arm) who still have records (time-varying covariate) after their censoring
extended <- unlist(lapply(split(design$ID, design$DOSE), sample, size = 2))
design$ENDTIME <- design$CENSTIME
design$ENDTIME[extended] <- design$CENSTIME[extended] +
  round(runif(length(extended), 2, 8), 2)

# Time-varying covariate: cosine of the calendar week (season), updated every
# COVINTERVAL weeks. Each subject enters the study at a random calendar week.
design$ENTRYWK <- sample(0:51, NID, replace = TRUE)
coseas <- function(id, time) {
  week <- design$ENTRYWK[match(id, design$ID)] +
    COVINTERVAL * floor(time / COVINTERVAL)
  round(cos(2 * pi * week / 52), 3)
}

# NONMEM data set ####
# Records per subject: EVID=3 (reset) and EVID=1 (dose) at time 0, EVID=2
# every COVINTERVAL weeks (covariate update), EVID=0 (events and censoring),
# and a last EVID=2 at ENDTIME. ORD sorts records at the same time.
grid <- do.call(rbind, lapply(seq_len(NID), function(i) {
  times <- seq(COVINTERVAL, design$ENDTIME[i], by = COVINTERVAL)
  times <- times[times < design$ENDTIME[i]]
  data.frame(ID = rep(design$ID[i], length(times)), TIME = times)
}))
nm <- rbind(
  data.frame(ID = design$ID, TIME = 0, DV = 0, EVID = 3, RTTE = 0, ORD = 1),
  data.frame(ID = design$ID, TIME = 0, DV = 0, EVID = 1, RTTE = 0, ORD = 2),
  data.frame(grid, DV = 0, EVID = 2, RTTE = 0, ORD = 3),
  data.frame(obs[, c("ID", "TIME", "DV", "RTTE")], EVID = 0, ORD = 4),
  data.frame(
    ID = design$ID, TIME = design$ENDTIME, DV = 0, EVID = 2, RTTE = 0, ORD = 5
  )
)
nm <- nm[order(nm$ID, nm$TIME, nm$ORD), ]
nm <- merge(nm, design, by = "ID", sort = FALSE)
nm <- nm[order(nm$ID, nm$TIME, nm$ORD), ]
nm$AMT <- ifelse(nm$EVID == 1, nm$DOSE, 0)
nm$EVCOUNT <- stats::ave(nm$DV, nm$ID, FUN = cumsum)
nm$INCLFIRST <- as.numeric(nm$EVID != 0 | nm$RTTE == 1)
# COSEAS is updated on EVID=2/3 records only, and carried forward
upd <- nm$EVID %in% c(2, 3)
nm$COSEAS <- coseas(nm$ID, nm$TIME)
nm$COSEAS <- nm$COSEAS[which(upd)[cumsum(upd)]]

RTTEnonmemdata <- nm[, c(
  "ID", "TIME", "DV", "EVID", "AMT", "RTTE", "EVCOUNT", "INCLFIRST",
  "ENDTIME", "DOSE", "SEXN", "WT", "COSEAS"
)]
rownames(RTTEnonmemdata) <- NULL

# Observed data: the EVID=0 records, with factors ####
RTTEdata <- add_factors(RTTEnonmemdata[RTTEnonmemdata$EVID == 0, ])
RTTEdata <- RTTEdata[order(RTTEdata$ID, RTTEdata$TIME), c(
  "ID", "TIME", "DV", "EVID", "AMT", "RTTE", "EVCOUNT", "INCLFIRST",
  "ENDTIME", "DOSE", "TRTF", "SEXN", "SEXF", "WT", "COSEAS"
)]
rownames(RTTEdata) <- NULL

# Simulated data: each subject followed until ENDTIME, as in NONMEM ####
RTTEsimdata <- lapply(seq_len(NITER), function(i) {
  cbind(ITER = i, sim_study(design$ENDTIME))
})
RTTEsimdata <- add_covariates(do.call(rbind, RTTEsimdata))
RTTEsimdata <- RTTEsimdata[
  order(RTTEsimdata$ITER, RTTEsimdata$ID, RTTEsimdata$TIME),
]
RTTEsimdata$ICOUNT <- cumsum(!duplicated(RTTEsimdata[, c("ITER", "ID")]))
RTTEsimdata$SUR <- signif(RTTEsimdata$SUR, 4)
RTTEsimdata$RAND <- signif(RTTEsimdata$RAND, 4)
RTTEsimdata <- RTTEsimdata[, c(
  "ITER", "ID", "TIME", "DV", "RTTE", "SUR", "ICOUNT", "RAND",
  "DOSE", "TRTF", "SEXN", "SEXF", "WT"
)]
rownames(RTTEsimdata) <- NULL

usethis::use_data(
  RTTEnonmemdata, RTTEdata, RTTEsimdata,
  overwrite = TRUE, compress = "xz", version = 2
)

# CSV for NM-TRAN ($DATA RTTEnonmemdata.csv IGNORE=@)
utils::write.csv(
  RTTEnonmemdata, "inst/extdata/RTTEnonmemdata.csv",
  row.names = FALSE, quote = FALSE
)
