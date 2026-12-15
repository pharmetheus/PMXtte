#' Create NONMEM control stream for Time-To-Event (TTE) models
#'
#' @description This function generates a NONMEM control stream file for
#'   time-to-event (TTE) or repeated time-to-event (RTTE) models. It supports
#'   different survival distributions and allows for data input from a file.
#'
#' @param outFile Character string specifying the filename (and path) for the
#'   NONMEM estimation file to be written to disk. If `NULL`, no file is
#'   written, and the model code is returned as a character vector.
#' @param rtte Logical, indicating whether to create a model for repeated
#'   time-to-event simulations (`TRUE`) or standard time-to-event simulations
#'   (`FALSE`, default).
#' @param dataFile Character string specifying the path to a data file to be
#'   used for the `$INPUT` and `$DATA` sections of the NONMEM control stream.
#'   If provided, the function will attempt to read the headers from this file
#'   to create the `$INPUT` statement. If `NULL` (default), a dummy `$DATA`
#'   section is created, and a basic `$INPUT ID TIME DV EVID` is used.
#' @param replaceAsId Character string. If a data file is provided via
#'   `dataFile`, this argument allows you to specify a string in the data file
#'   header that should be replaced with "ID" in the `$INPUT` statement.
#'   Default is `NULL` (no replacement).
#' @param replaceAsTime Character string.  If a data file is provided via
#'   `dataFile`, this argument allows you to specify a string in the data file
#'   header that should be replaced with "TIME" in the `$INPUT` statement.
#'   Default is `NULL` (no replacement).
#' @param distribution Character string specifying the survival distribution
#'   to be used. Options are: `"exponential"` (default), `"weibull"`,
#'   `"weibull_exp"`, `"gompertz"`, `"loglogistic"`, `"lognormal"`, and `"no"`
#'   (for a user-defined hazard function, where "PAR=THETA(1)*EXP(ETA(1))" is
#'   used). The hazards, with `t` the time (since the previous event if `rtte =
#'   TRUE`), are:
#'   * `"exponential"`: `LAM`.
#'   * `"weibull"`: `LAM*GAM*(LAM*t)**(GAM-1)`.
#'   * `"weibull_exp"`: `LAM*EXP(BETA*LOG(t))`.
#'   * `"gompertz"`: `LAM*EXP(GAM*t)`.
#'   * `"loglogistic"`: `LAM*GAM*(LAM*t)**(GAM-1)/(1+(LAM*t)**GAM)`; the median
#'     event time is `1/LAM`.
#'   * `"lognormal"`: `f(t)/S(t)` with `Z=(LOG(t)-MU)/SIG`,
#'     `f(t)=EXP(-Z*Z/2)/(t*SIG*SQRT(2*PI))` and `S(t)=1-PHI(Z)`; `MU` and `SIG`
#'     are the mean and standard deviation of the log event time.
#' @param includeTable Logical, indicating whether to include a `$TABLE`
#'   section in the NONMEM control stream. Only relevant if `dataFile` is not
#'   `NULL`. Default is `TRUE`.
#' @param intervalCensoring Character string, the name of the data column that
#'   flags the visits (assessment times), e.g. `"VISIT"`, for interval-censored
#'   events: the event is only known to have happened between the previous
#'   visit and the visit where it is observed. `NULL` (default): exact event
#'   times. Only for TTE (`rtte = FALSE`). The data must have one record per
#'   visit, with the visit column set to 1: `EVID=2, DV=0` for a visit without
#'   event (including the visits after the event), `EVID=0, DV=1` for the visit
#'   where the event is observed, and `EVID=0, DV=0` for the censoring record.
#'   The likelihood is `S(previous visit) - S(visit)` for an event and `S(t)`
#'   for a censored record.
#'
#' @return If `outFile` is specified, the function writes the NONMEM control
#'   stream to the specified file and returns `NULL` invisibly. If `outFile`
#'   is `NULL`, the function returns the NONMEM control stream as a character
#'   vector.
#' @export
#'
#' @examples
#' # NONMEM data set, as a CSV file (see `?RTTEnonmemdata`)
#' dataPath <- system.file("extdata", "RTTEnonmemdata.csv", package = "PMXtte")
#'
#' # Example RTTE model with Weibull distribution, output to file
#' modPath <- tempfile(fileext = ".mod")
#' createTTEStart(
#'   outFile = modPath,
#'   dataFile = dataPath,
#'   distribution = "weibull",
#'   rtte = TRUE
#' )
#' cat(readLines(modPath), sep = "\n")
#'
#' # Example TTE model with Weibull distribution, returned as a character
#' # vector. For time to first event data, add `IGNORE=(INCLFIRST.EQ.0)` to
#' # $DATA.
#' createTTEStart(
#'   outFile = NULL,
#'   dataFile = dataPath,
#'   distribution = "weibull",
#'   rtte = FALSE
#' )
#'
#' # The time column is named "TSFDW" in the data: replace it with "TIME" in
#' # $INPUT
#' nmdata <- PMXtte::RTTEnonmemdata
#' names(nmdata)[names(nmdata) == "TIME"] <- "TSFDW"
#' nmdataPath <- tempfile(fileext = ".csv")
#' utils::write.csv(nmdata, nmdataPath, row.names = FALSE, quote = FALSE)
#' createTTEStart(
#'   outFile = NULL,
#'   dataFile = nmdataPath,
#'   distribution = "weibull",
#'   rtte = TRUE,
#'   replaceAsTime = "TSFDW"
#' )
#'
#' # Example TTE model with log-normal distribution and interval-censored
#' # events, the visits being flagged by the VISIT data column
#' createTTEStart(distribution = "lognormal", intervalCensoring = "VISIT")
createTTEStart <- function(outFile = NULL, # nolint: cyclocomp_linter.
                           rtte = FALSE,
                           dataFile = NULL,
                           replaceAsId = NULL,
                           replaceAsTime = NULL,
                           distribution = "exponential",
                           includeTable = TRUE,
                           intervalCensoring = NULL) {
  distributions <- c(
    "exponential", "weibull", "weibull_exp", "gompertz",
    "loglogistic", "lognormal", "no"
  )
  if (length(distribution) != 1 || !distribution %in% distributions) {
    stop(
      "`distribution` must be one of: ",
      paste0("\"", distributions, "\"", collapse = ", "),
      call. = FALSE
    )
  }
  ic <- check_interval_censoring(intervalCensoring, rtte)

  type <- "time-to-event"
  if (rtte) {
    type <- paste0("repeated ", type)
  }
  description <- paste0(type, " with ", distribution, " distribution")
  if (ic) {
    description <- paste0(description, " and interval censoring")
  }

  inputSection <- c(
    paste0("$INPUT ID TIME DV EVID", if (ic) paste0(" ", intervalCensoring)),
    "; NOTE - DROP COLUMNS NEEDS TO BE ADDED MANUALLY"
  )
  dataSection <- c("$DATA datafile.csv")

  if (!is.null(dataFile)) {
    if (!file.exists(dataFile)) {
      stop(paste0("Cannot find data file: ", dataFile))
    }
    headers <- names(utils::read.csv(dataFile, nrows = 1, header = TRUE))
    if (!is.null(replaceAsId)) {
      headers <- gsub(replaceAsId, "ID", headers)
    }
    if (!is.null(replaceAsTime)) {
      headers <- gsub(replaceAsTime, "TIME", headers)
    }
    if (ic && !intervalCensoring %in% headers) {
      stop(
        "The interval censoring column \"", intervalCensoring,
        "\" is not in the data file: ", dataFile,
        call. = FALSE
      )
    }

    inputSection <- c(
      paste0("$INPUT ", paste0(headers, collapse = " ")),
      "; NOTE - DROP COLUMNS NEEDS TO BE ADDED MANUALLY"
    )
    dataSection <- paste0("$DATA ", dataFile)
  }

  dataSection <- c(
    dataSection,
    "          IGNORE=@",
    "; NOTE - ADDITIONAL IGNORE NEEDS TO BE ADDED MANUALLY"
  )

  subroutineSection <- "$SUBROUTINE ADVAN=13 TOL=9"
  modelSection <- "$MODEL    COMP=(HAZARD)"

  pkSection <- "$PK"
  if (rtte) {
    pkSection <- c(
      pkSection,
      "",
      "IF (NEWIND.NE.2) TIMEP = 0  ; New subject, reset previous event time",
      ""
    )
  }
  if (ic) {
    pkSection <- c(
      pkSection,
      "",
      paste0(
        "IF (NEWIND.NE.2) PCHZ = 0  ; New subject, ",
        "reset cumulative hazard at previous visit"
      ),
      ""
    )
  }

  # Distributions with a hazard undefined (or infinite) at t = 0
  needsDel <- distribution %in% c(
    "weibull", "weibull_exp", "loglogistic", "lognormal"
  )

  desSection <- c("$DES")
  if (needsDel) {
    desSection <- c(
      desSection,
      "",
      "    DEL=1E-12 ;Protect against events as T=0"
    )
  }

  if (distribution == "no") {
    pkSection <- c(
      pkSection,
      "          PAR=THETA(1)*EXP(ETA(1))"
    )
    desSection <- c(
      desSection,
      "DADT(1)=PAR ; Hazard expression for the distribution"
    )
  }

  hazardNow <- "PAR"
  hazardNowPre <- NULL # $ERROR code needed before HAZNOW
  destination <- "T"
  destinationError <- "TIME"

  if (rtte) {
    destination <- "(ABS(T-TIMEP))"
    destinationError <- "(ABS(TIME-TIMEP))"
  }

  hasLam <- c(
    "exponential", "weibull", "gompertz", "weibull_exp", "loglogistic"
  )
  if (distribution %in% hasLam) {
    pkSection <- c(
      pkSection,
      "    LAM=THETA(1)*EXP(ETA(1)) ; Scale parameter"
    )
  }
  if (distribution %in% c("weibull", "gompertz", "loglogistic")) {
    pkSection <- c(
      pkSection,
      "    GAM=THETA(2) ; Shape parameter"
    )
  }
  if (distribution == "weibull_exp") {
    pkSection <- c(
      pkSection,
      "    BETA=THETA(2) ; Shape parameters"
    )
  }
  if (distribution == "lognormal") {
    pkSection <- c(
      pkSection,
      "    MU=THETA(1)*EXP(ETA(1)) ; Mean of the log event time",
      "    SIG=THETA(2) ; Standard deviation of the log event time",
      "    CONST=SQRT(2*3.14159265)"
    )
  }

  thetasSection <- "$THETA 1"

  if (distribution == "exponential") {
    desSection <- c(
      desSection,
      "    DADT(1)=LAM ; Exponential distribution"
    )
    hazardNow <- "LAM"
    thetasSection <- "$THETA (0,1) ; Scale parameter (1/time unit)"
  }

  if (distribution == "weibull") {
    desSection <- c(
      desSection,
      paste0(
        "    DADT(1)=LAM*GAM*(LAM*", destination,
        "+DEL)**(GAM-1) ; Weibull distribution"
      )
    )
    hazardNow <- paste0("LAM*GAM*(LAM*", destinationError, "+DELX)**(GAM-1)")
    thetasSection <- c(
      "$THETA (0,1) ; Scale parameter (1/time unit)",
      "$THETA (0,1) ; Shape parameter"
    )
  }

  if (distribution == "weibull_exp") {
    desSection <- c(
      desSection,
      paste0(
        "    DADT(1)=LAM*EXP(BETA*LOG(", destination,
        "+DEL)) ; Weibull distribution, alt parameterization"
      )
    )
    hazardNow <- paste0("LAM*EXP(BETA*LOG(", destinationError, "+DELX))")
    thetasSection <- c(
      "$THETA (0,1) ; Scale parameter (1/time unit)",
      "$THETA 0.01    ; Shape parameter"
    )
  }

  if (distribution == "gompertz") {
    desSection <- c(
      desSection,
      paste0(
        "    DADT(1)=LAM*EXP(GAM*", destination, ") ; Gompertz distribution"
      )
    )
    hazardNow <- paste0("LAM*EXP(GAM*", destinationError, ")")
    thetasSection <- c(
      "$THETA (0,1) ; Scale parameter (1/time unit)",
      "$THETA 0.01    ; Shape parameter"
    )
  }

  if (distribution == "loglogistic") {
    desSection <- c(
      desSection,
      paste0(
        "    DADT(1)=LAM*GAM*(LAM*", destination,
        "+DEL)**(GAM-1)/(1+(LAM*", destination,
        "+DEL)**GAM) ; Log-logistic distribution"
      )
    )
    hazardNow <- paste0(
      "LAM*GAM*(LAM*", destinationError, "+DELX)**(GAM-1)/(1+(LAM*",
      destinationError, "+DELX)**GAM)"
    )
    thetasSection <- c(
      "$THETA (0,1) ; Scale parameter (1/time unit), 1/median event time",
      "$THETA (0,1) ; Shape parameter"
    )
  }

  if (distribution == "lognormal") {
    desSection <- c(
      desSection,
      paste0("    Z=(LOG(", destination, "+DEL)-MU)/SIG"),
      paste0(
        "    DADT(1)=(1/((", destination,
        "+DEL)*SIG*CONST)*EXP(-1/2*Z*Z))/(1-PHI(Z)) ; Log-normal distribution"
      )
    )
    hazardNowPre <- paste0("    ZX=(LOG(", destinationError, "+DELX)-MU)/SIG")
    hazardNow <- paste0(
      "(1/((", destinationError,
      "+DELX)*SIG*CONST)*EXP(-1/2*ZX*ZX))/(1-PHI(ZX))"
    )
    thetasSection <- c(
      "$THETA 1 ; Mean of the log event time (MU)",
      "$THETA (0.00001,3) ; Standard deviation of the log event time (SIG)"
    )
  }

  errorSection <- c("$ERROR")
  if (needsDel && !ic) {
    errorSection <- c(
      errorSection,
      "    DELX=1E-12 ;Protect against events as T=0",
      hazardNowPre
    )
  }

  if (rtte) { # RTTE
    errorSection <- c(
      errorSection,
      "",
      paste0(
        "  IF (NEWIND.NE.2) OCHZ=0    ; ",
        "Reset old cumulative hazard for new subjects"
      ),
      "",
      "  IF(EVID.EQ.0) THEN      ; if event observation",
      paste0(
        "    CHZ = A(1)-OCHZ      ; ",
        "cumulative hazard from previous event time in dataset"
      ),
      "    OCHZ = A(1)          ; store CHZ from previous event as OCHZ",
      "    SUR = EXP(-CHZ)      ; survival prob",
      paste0("    HAZNOW = ", hazardNow, "  ; hazard at event time"),
      "    TIMEP = TIME ; save event time",
      "  ENDIF"
    )
    errorSection <- c(
      errorSection,
      "",
      paste0(
        "  IF (EVID.EQ.0.AND.DV.EQ.0) Y=SUR         ; ",
        "censoring (survival probability)"
      ),
      "  IF (EVID.EQ.0.AND.DV.NE.0) Y = SUR*HAZNOW  ; pdf of event variable"
    )
  } else if (ic) { # TTE, interval censoring
    errorSection <- c(
      errorSection,
      "",
      "  CHZ = A(1)              ; cumulative hazard",
      "  SURX = EXP(-CHZ)        ; survival prob",
      "  PSURX = EXP(-PCHZ)      ; survival prob at previous visit",
      "",
      "  Y = SURX                     ; censoring (survival probability)",
      paste0(
        "  IF (DV.EQ.1) Y = PSURX-SURX  ; ",
        "prob of event between previous visit and TIME"
      ),
      paste0(
        "  IF (", intervalCensoring,
        ".EQ.1) PCHZ = A(1)  ; update cumulative hazard at visit"
      )
    )
  } else { # TTE
    errorSection <- c(
      errorSection,
      "",
      "  IF(EVID.EQ.0) THEN      ; if event observation",
      "    CHZ = A(1)            ; cumulative hazard",
      "    SURX = EXP(-CHZ)      ; survival prob",
      paste0("    HAZNOW = ", hazardNow, "  ; hazard at event time"),
      "  ENDIF"
    )
    errorSection <- c(
      errorSection,
      "",
      paste0(
        "  IF (EVID.EQ.0.AND.DV.EQ.0) Y=SURX         ; ",
        "censoring (survival probability)"
      ),
      paste0(
        "  IF (EVID.EQ.0.AND.DV.NE.0) Y = SURX*HAZNOW  ; ",
        "pdf of event variable"
      )
    )
  }

  msfoSection <- paste0("MSFO=msfb_", tools::file_path_sans_ext(outFile))
  estimationSection <- c(
    "$ESTIMATION MAXEVAL=9999 METHOD=0 LIKE SIGL=9 NSIG=3 PRINT=1",
    paste0("    ", msfoSection)
  )
  if (rtte) {
    estimationSection <- c(
      paste0(
        "$ESTIMATION MAXEVAL=9999 METHOD=1 LAPLACE LIKELIHOOD ",
        "SIGL=9 NSIG=3 PRINT=1"
      ),
      paste0("    ", msfoSection)
    )
  }

  omegaSection <- "$OMEGA 0 FIX"
  if (rtte) {
    omegaSection <- "$OMEGA 0.1 ; IIV of scale parameter"
    if (distribution == "lognormal") {
      omegaSection <- "$OMEGA 0.1 ; IIV of MU"
    }
  }

  covarianceSection <- "$COVARIANCE PRINT=E MATRIX=R UNCONDITIONAL"

  tableSection <- ""
  if (includeTable && !is.null(dataFile)) {
    tableSection <- c(
      paste0("$TABLE ", paste0(headers, collapse = " ")),
      paste0(
        "      NOPRINT ONEHEADER FILE=xptab_",
        tools::file_path_sans_ext(outFile)
      )
    )
  }

  lines <- c(
    ";; 1. Based on:",
    paste0(";; 2. Description: ", description),
    ";; 3. Label:",
    paste0("$PROBLEM ", description),
    inputSection,
    dataSection,
    subroutineSection,
    modelSection,
    pkSection,
    desSection,
    errorSection,
    thetasSection,
    omegaSection,
    estimationSection,
    covarianceSection,
    tableSection
  )

  if (!is.null(outFile)) { # Print simulation file
    con <- file(outFile, open = "w")
    writeLines(lines, con)
    close(con)
    invisible(NULL) # Return NULL invisibly when file is written
  } else { # Or return model code as strings
    return(lines)
  }
}

# Check the `intervalCensoring` argument of createTTEStart() and
# createTTESim(). Returns TRUE if interval censoring is requested.
check_interval_censoring <- function(intervalCensoring, rtte) {
  if (is.null(intervalCensoring)) {
    return(FALSE)
  }
  if (!is.character(intervalCensoring) || length(intervalCensoring) != 1 ||
    is.na(intervalCensoring) || !nzchar(intervalCensoring)) {
    stop(
      "`intervalCensoring` must be NULL or the name of the visit column, ",
      "e.g. \"VISIT\"",
      call. = FALSE
    )
  }
  if (rtte) {
    stop(
      "Interval censoring (`intervalCensoring`) is not supported for RTTE ",
      "(`rtte = TRUE`)",
      call. = FALSE
    )
  }
  TRUE
}
