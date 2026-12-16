## Code to prepare `RTTEdata` and `RTTEsimdata`
##
## Repeated time-to-event data simulated from a Weibull hazard (time in weeks)
## with inter-individual variability, a dose effect (Emax), a sex effect and a
## body weight effect:
##   hazard is h(t) = LAMBDA * SHAPE * t^(SHAPE-1) * exp(ETA)
##     * (1 - EMAX*DOSE/(ED50+DOSE)) * exp(BSEX*FEMALE) * exp(BWT*(WT-70))
## Events are drawn as in NONMEM: a uniform random number RAND is drawn, and
## the next event happens when the survival since the previous event drops
## below RAND.

set.seed(24)

par <- list(
  LAMBDA = 0.04, SHAPE = 0.9, OMEGA = 0.5^2,
  EMAX = 0.9, ED50 = 25, BSEX = 0.3, BWT = 0.01
)
NID <- 120
NITER <- 100
FOLLOWUP <- 52 # weeks

# Design: 3 arms of 40 subjects, some drop out before the end of the study
design <- data.frame(
  ID = seq_len(NID),
  DOSE = rep(c(0, 50, 100), each = NID / 3)
)
design$SEX <- rbinom(NID, 1, 0.5) + 1 # 1 = Male, 2 = Female
design$WT <- round(rnorm(NID, 70 + 10 * (design$SEX == 1), 10), 1)
design$ENDTIME <- ifelse(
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

# Simulate one replicate of the whole study
sim_study <- function() {
  eta <- rnorm(NID, 0, sqrt(par$OMEGA))
  scale <- exp(eta) *
    (1 - par$EMAX * design$DOSE / (par$ED50 + design$DOSE)) *
    exp(par$BSEX * (design$SEX == 2)) *
    exp(par$BWT * (design$WT - 70))
  out <- lapply(seq_len(NID), function(i) {
    cbind(ID = design$ID[i], sim_subject(scale[i], design$ENDTIME[i]))
  })
  out <- do.call(rbind, out)
  out$RTTE <- stats::ave(out$ID, out$ID, FUN = seq_along)
  out
}

add_covariates <- function(x) {
  x <- merge(x, design, by = "ID", sort = FALSE)
  x$TRTF <- factor(
    x$DOSE,
    levels = c(0, 50, 100),
    labels = c("Placebo", "50 mg", "100 mg")
  )
  x$SEXF <- factor(x$SEX, levels = c(1, 2), labels = c("Male", "Female"))
  x
}

# "Observed" data ####
RTTEdata <- add_covariates(sim_study())
RTTEdata <- RTTEdata[order(RTTEdata$ID, RTTEdata$TIME), ]
RTTEdata$EVID <- 0
RTTEdata$EVCOUNT <- stats::ave(RTTEdata$DV, RTTEdata$ID, FUN = cumsum)
RTTEdata <- RTTEdata[, c(
  "ID", "TIME", "DV", "EVID", "RTTE", "EVCOUNT", "ENDTIME",
  "DOSE", "TRTF", "SEXF", "WT"
)]
rownames(RTTEdata) <- NULL

# Simulated data ####
RTTEsimdata <- lapply(seq_len(NITER), function(i) {
  cbind(ITER = i, sim_study())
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
  "DOSE", "TRTF", "SEXF", "WT"
)]
rownames(RTTEsimdata) <- NULL

usethis::use_data(
  RTTEdata, RTTEsimdata,
  overwrite = TRUE, compress = "xz", version = 2
)
