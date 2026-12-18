#' Repeated Time-To-Event data
#'
#' Simulated "observed" data from a fictive 52-week study with 120 subjects
#' randomized to placebo, 50 mg or 100 mg. Each subject has one record per
#' event, and one last record for censoring (end of study or drop-out).
#'
#' The time to first event (TTE) data is the subset of the first records:
#' `filter_xth_event(RTTEdata, 1, time_col = "TIME")`.
#'
#' Events were simulated from a Weibull hazard with inter-individual
#' variability, an Emax dose effect, a sex effect and a body weight effect. See
#' `data-raw/RTTEdata.R` in the source of the package.
#'
#' @format A data frame with 256 rows and 11 columns:
#' \describe{
#'   \item{ID}{subject identifier (1 to 120)}
#'   \item{TIME}{time since first dose (weeks)}
#'   \item{DV}{1 for event, 0 for censoring}
#'   \item{EVID}{event identifier, always 0 (observation)}
#'   \item{RTTE}{record number within a subject: 1 for the first event,
#'     2 for the second, etc.}
#'   \item{EVCOUNT}{cumulative number of events of the subject}
#'   \item{ENDTIME}{end of follow-up of the subject (weeks)}
#'   \item{DOSE}{dose (mg): 0, 50 or 100}
#'   \item{TRTF}{treatment, a factor: "Placebo", "50 mg", "100 mg"}
#'   \item{SEXF}{sex, a factor: "Male", "Female"}
#'   \item{WT}{body weight (kg)}
#' }
#' @seealso [RTTEsimdata] for the matching simulations.
"RTTEdata"

#' Simulated Repeated Time-To-Event data
#'
#' 100 replicates of the study in [RTTEdata], simulated from the same model,
#' with the same subjects and the same follow-up. The structure mimics a
#' simulation table from NONMEM, as expected by [checkTTESim()].
#'
#' @format A data frame with 23593 rows and 12 columns:
#' \describe{
#'   \item{ITER}{replicate number (1 to 100)}
#'   \item{ID}{subject identifier (1 to 120)}
#'   \item{TIME}{time since first dose (weeks)}
#'   \item{DV}{1 for event, 0 for censoring}
#'   \item{RTTE}{record number within a subject and replicate}
#'   \item{SUR}{survival probability since the previous event}
#'   \item{ICOUNT}{counter of subjects across replicates}
#'   \item{RAND}{uniform random number used to simulate the event}
#'   \item{DOSE}{dose (mg): 0, 50 or 100}
#'   \item{TRTF}{treatment, a factor: "Placebo", "50 mg", "100 mg"}
#'   \item{SEXF}{sex, a factor: "Male", "Female"}
#'   \item{WT}{body weight (kg)}
#' }
#' @seealso [RTTEdata] for the "observed" data.
"RTTEsimdata"
