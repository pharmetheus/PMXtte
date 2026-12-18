#' Repeated Time-To-Event data, NONMEM data set
#'
#' Simulated "derived data set" from a fictive 52-week study with 120 subjects
#' randomized to placebo, 50 mg or 100 mg, ready for NM-TRAN: numeric columns
#' only, with NONMEM records. [RTTEdata] is the subset of the observation
#' records (`EVID == 0`), with factors added.
#'
#' The same data is available as a CSV file, e.g. for the `dataFile` argument
#' of [createTTEStart()] or for `$DATA RTTEnonmemdata.csv IGNORE=@` in a
#' NONMEM control stream:
#' `system.file("extdata", "RTTEnonmemdata.csv", package = "PMXtte")`.
#'
#' Records of each subject, sorted by `TIME`:
#' 1. `EVID = 3` at time 0: reset.
#' 2. `EVID = 1` at time 0: dose (`AMT`, 0 for placebo).
#' 3. `EVID = 2` every 4 weeks before `ENDTIME`: update of the time-varying
#'    covariate `COSEAS`.
#' 4. `EVID = 0`: one record per event (`DV = 1`), and one record for censoring
#'    (`DV = 0`, end of study or drop-out).
#' 5. `EVID = 2` at `ENDTIME`: last record of the subject.
#'
#' For 6 subjects (2 per arm), `ENDTIME` is after the censoring: their records
#' (`EVID = 2`) continue after the last observation.
#'
#' Events were simulated from a Weibull hazard with inter-individual
#' variability, an Emax dose effect, a sex effect and a body weight effect. The
#' seasonal covariate `COSEAS` has no effect. See `data-raw/RTTEdata.R` in the
#' source of the package.
#'
#' @format A data frame with 1967 rows and 13 numeric columns:
#' \describe{
#'   \item{ID}{subject identifier (1 to 120)}
#'   \item{TIME}{time since first dose (weeks)}
#'   \item{DV}{1 for event, 0 for censoring, 0 for `EVID != 0` records}
#'   \item{EVID}{event identifier: 0 observation (event or censoring), 1 dose,
#'     2 other type event (covariate update, end of records), 3 reset}
#'   \item{AMT}{dose amount (mg) on `EVID = 1` records, 0 otherwise}
#'   \item{RTTE}{for `EVID = 0` records, record number within a subject: 1 for
#'     the first event, 2 for the second, etc. 0 for other records}
#'   \item{EVCOUNT}{cumulative number of events of the subject}
#'   \item{INCLFIRST}{1 for the first `EVID = 0` record of each subject and for
#'     all `EVID != 0` records, 0 for the other `EVID = 0` records. Use
#'     `IGNORE=(INCLFIRST.EQ.0)` in NONMEM for the time to first event data}
#'   \item{ENDTIME}{end of the records of the subject (weeks), i.e. the
#'     maximum `TIME` of the subject}
#'   \item{DOSE}{dose (mg): 0, 50 or 100}
#'   \item{SEXN}{sex: 1 Male, 2 Female}
#'   \item{WT}{body weight (kg)}
#'   \item{COSEAS}{time-varying covariate: cosine of the calendar week (season),
#'     updated on `EVID = 2` records and carried forward}
#' }
#' @seealso [RTTEdata] for the observation records, [RTTEsimdata] for the
#'   matching simulations.
"RTTEnonmemdata"

#' Repeated Time-To-Event data
#'
#' Simulated "observed" data from a fictive 52-week study with 120 subjects
#' randomized to placebo, 50 mg or 100 mg. Each subject has one record per
#' event, and one last record for censoring (end of study or drop-out).
#'
#' `RTTEdata` is the subset of the observation records of [RTTEnonmemdata]
#' (`EVID == 0`), with the factors `TRTF` and `SEXF` added.
#'
#' The time to first event (TTE) data is the subset of the first records:
#' `filter_xth_event(RTTEdata, 1)`, or `subset(RTTEdata, INCLFIRST == 1)`.
#'
#' @format A data frame with 256 rows and 15 columns (see [RTTEnonmemdata] for
#' details):
#' \describe{
#'   \item{ID}{subject identifier (1 to 120)}
#'   \item{TIME}{time since first dose (weeks)}
#'   \item{DV}{1 for event, 0 for censoring}
#'   \item{EVID}{event identifier, always 0 (observation)}
#'   \item{AMT}{dose amount, always 0}
#'   \item{RTTE}{record number within a subject: 1 for the first event,
#'     2 for the second, etc.}
#'   \item{EVCOUNT}{cumulative number of events of the subject}
#'   \item{INCLFIRST}{1 for the first record of each subject (time to first
#'     event data), 0 otherwise}
#'   \item{ENDTIME}{end of the records of the subject in [RTTEnonmemdata]
#'     (weeks): the time of censoring, except for 6 subjects with records
#'     after it}
#'   \item{DOSE}{dose (mg): 0, 50 or 100}
#'   \item{TRTF}{treatment, a factor: "Placebo", "50 mg", "100 mg"}
#'   \item{SEXN}{sex: 1 Male, 2 Female}
#'   \item{SEXF}{sex, a factor: "Male", "Female"}
#'   \item{WT}{body weight (kg)}
#'   \item{COSEAS}{time-varying covariate: cosine of the calendar week
#'     (season)}
#' }
#' @seealso [RTTEnonmemdata] for the full NONMEM data set, [RTTEsimdata] for
#'   the matching simulations.
"RTTEdata"

#' Simulated Repeated Time-To-Event data
#'
#' 100 replicates of the study in [RTTEdata], simulated from the same model,
#' with the same subjects. Each subject is followed until `ENDTIME` of
#' [RTTEnonmemdata], as in a NONMEM simulation from [createTTESim()]. The
#' structure mimics a simulation table from NONMEM, as expected by
#' [checkTTESim()].
#'
#' @format A data frame with 23966 rows and 13 columns:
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
#'   \item{SEXN}{sex: 1 Male, 2 Female}
#'   \item{SEXF}{sex, a factor: "Male", "Female"}
#'   \item{WT}{body weight (kg)}
#' }
#' @seealso [RTTEdata] for the "observed" data.
"RTTEsimdata"
