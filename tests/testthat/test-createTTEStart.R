# Tests for createTTEStart()

test_that("createTTEStart function generates basic NONMEM model", {
  model_code <- createTTEStart(outFile = NULL)
  expect_type(model_code, "character")
  expect_true(any(grepl("\\$PROBLEM", model_code)))
  expect_true(any(grepl("\\$INPUT ID TIME DV EVID", model_code)))
  expect_true(any(grepl("\\$DATA datafile.csv", model_code)))
  expect_true(any(grepl("\\$SUBROUTINE", model_code)))
  expect_true(any(grepl("\\$MODEL", model_code)))
  expect_true(any(grepl("\\$PK", model_code)))
  expect_true(any(grepl("\\$DES", model_code)))
  expect_true(any(grepl("\\$ERROR", model_code)))
  expect_true(any(grepl("\\$THETA", model_code)))
  expect_true(any(grepl("\\$OMEGA", model_code)))
  expect_true(any(grepl("\\$ESTIMATION", model_code)))
  expect_true(any(grepl("\\$COVARIANCE", model_code)))
})

test_that("createTTEStart generates exponential distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "exponential")
  des_section <- model_code[grep("\\$DES", model_code) + 1] # Line after $DES
  expect_match(des_section, "DADT\\(1\\)=LAM ; Exponential distribution")
  theta_section <- model_code[
    grepl("\\$THETA", model_code) & grepl("Scale parameter", model_code)
  ]
  expect_match(theta_section, "\\$THETA \\(0,1\\) ; Scale parameter")
})

test_that("createTTEStart generates weibull distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "weibull")
  des_section <- model_code[grep("\\$DES", model_code) + 3]
  expect_match(
    des_section,
    paste0(
      "DADT\\(1\\)=LAM\\*GAM\\*\\(LAM\\*T\\+DEL\\)\\*\\*\\(GAM-1\\) ; ",
      "Weibull distribution"
    )
  )
  theta_sections <- model_code[grepl("\\$THETA", model_code)]
  expect_match(theta_sections[1], "\\$THETA \\(0,1\\) ; Scale parameter")
  expect_match(theta_sections[2], "\\$THETA \\(0,1\\) ; Shape parameter")
})

test_that("createTTEStart generates gompertz distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "gompertz")
  des_section <- model_code[grep("\\$DES", model_code) + 1]
  expect_match(
    des_section,
    "DADT\\(1\\)=LAM\\*EXP\\(GAM\\*T\\) ; Gompertz distribution"
  )
  theta_sections <- model_code[grepl("\\$THETA", model_code)]
  expect_match(theta_sections[1], "\\$THETA \\(0,1\\) ; Scale parameter")
  expect_match(theta_sections[2], "\\$THETA 0\\.01    ; Shape parameter")
})

test_that("createTTEStart generates weibull_exp distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "weibull_exp")
  des_section <- model_code[grep("\\$DES", model_code) + 3]
  expect_match(
    des_section,
    paste0(
      "DADT\\(1\\)=LAM\\*EXP\\(BETA\\*LOG\\(T\\+DEL\\)\\) ; ",
      "Weibull distribution, alt parameterization"
    )
  )
  expect_true(any(grepl(
    "HAZNOW = LAM*EXP(BETA*LOG(TIME+DELX))", model_code,
    fixed = TRUE
  )))
  theta_sections <- model_code[grepl("\\$THETA", model_code)]
  expect_match(theta_sections[1], "\\$THETA \\(0,1\\) ; Scale parameter")
  expect_match(theta_sections[2], "\\$THETA 0\\.01    ; Shape parameter")
})

test_that("createTTEStart generates 'no' distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "no")
  pk_section <- model_code[
    grep("\\$PK", model_code) & grepl("PAR=THETA", model_code)
  ]
  expect_match(pk_section, "PAR=THETA\\(1\\)\\*EXP\\(ETA\\(1\\)\\)")
  des_section <- model_code[grep("\\$DES", model_code) + 1]
  expect_match(
    des_section,
    "DADT\\(1\\)=PAR ; Hazard expression for the distribution"
  )
})

test_that("createTTEStart differentiates between TTE and RTTE models", {
  tte_model <- createTTEStart(outFile = NULL, rtte = FALSE)
  rtte_model <- createTTEStart(outFile = NULL, rtte = TRUE)

  expect_false(any(grepl("TIMEP = 0", tte_model))) # TIMEP reset not in TTE $PK
  expect_true(any(grepl("TIMEP = 0", rtte_model))) # TIMEP reset in RTTE $PK

  expect_false(any(grepl("OCHZ=0", tte_model))) # OCHZ reset not in TTE $ERROR
  expect_true(any(grepl("OCHZ=0", rtte_model))) # OCHZ reset in RTTE $ERROR
})

# NONMEM data set shipped as a CSV file
nm_csv <- system.file("extdata", "RTTEnonmemdata.csv", package = "PMXtte")

# Write `data` to a temporary data file, as NONMEM reads it, and return its
# path (with forward slashes). Temporary files are removed at the end of the R
# session.
write_data_file <- function(data, fileext = ".csv") {
  path <- tempfile("data", fileext = fileext)
  utils::write.csv(data, path, row.names = FALSE, quote = FALSE)
  normalizePath(path, winslash = "/")
}

test_that("createTTEStart uses dataFile to create $INPUT and $DATA sections", {
  model_code_csv <- createTTEStart(outFile = NULL, dataFile = nm_csv)

  # Check $DATA path
  expect_match(
    model_code_csv[grepl("\\$DATA", model_code_csv)],
    paste0("$DATA ", nm_csv),
    fixed = TRUE
  )
  # Get the first $INPUT line: headers from the CSV
  input_line_csv <- model_code_csv[grepl("\\$INPUT", model_code_csv)][1]
  expect_equal(
    input_line_csv,
    paste(
      "$INPUT ID TIME DV EVID AMT RTTE EVCOUNT INCLFIRST ENDTIME DOSE SEXN",
      "WT COSEAS"
    )
  )

  data_file_path_dat <- write_data_file(RTTEnonmemdata, fileext = ".dat")
  model_code_dat <- createTTEStart(
    outFile = NULL, dataFile = data_file_path_dat
  )

  # Check $DATA path
  expect_match(
    model_code_dat[grepl("\\$DATA", model_code_dat)],
    paste0("$DATA ", data_file_path_dat),
    fixed = TRUE
  )
  # Get the first $INPUT line
  input_line_dat <- model_code_dat[grepl("\\$INPUT", model_code_dat)][1]
  expect_match(input_line_dat, "\\$INPUT ID") # Check for header from DAT
})

test_that("createTTEStart replaces headers using replaceAsId and replaceAsTime", { # nolint: line_length_linter.
  nmdata <- RTTEnonmemdata
  names(nmdata)[names(nmdata) == "ID"] <- "SUBJ"
  names(nmdata)[names(nmdata) == "TIME"] <- "TSFDW"
  data_file_path_csv <- write_data_file(nmdata)
  model_code <- createTTEStart(
    outFile = NULL,
    dataFile = data_file_path_csv,
    replaceAsId = "SUBJ",
    replaceAsTime = "TSFDW"
  )
  # Get the first $INPUT line
  input_line <- model_code[grepl("\\$INPUT", model_code)][1]
  # Check if SUBJ replaced with ID and TSFDW with TIME
  expect_match(input_line, "\\$INPUT ID TIME DV ")
})

test_that("createTTEStart includes $TABLE section when includeTable is TRUE and dataFile is provided", { # nolint: line_length_linter.
  model_code_table <- createTTEStart(
    outFile = NULL, dataFile = nm_csv, includeTable = TRUE
  )
  expect_true(any(grepl("\\$TABLE", model_code_table)))

  model_code_no_table <- createTTEStart(
    outFile = NULL, dataFile = nm_csv, includeTable = FALSE
  )
  expect_false(any(grepl("\\$TABLE", model_code_no_table)))

  model_code_no_datafile_table <- createTTEStart(
    outFile = NULL, dataFile = NULL, includeTable = TRUE
  )
  # No table if no dataFile even if includeTable=TRUE
  expect_false(any(grepl("\\$TABLE", model_code_no_datafile_table)))
})
test_that("createTTEStart returns NULL invisibly when outFile is specified", {
  temp_file <- tempfile("test_model", fileext = ".mod")
  result <- createTTEStart(outFile = temp_file)
  expect_null(result)
  expect_true(file.exists(temp_file))
  file.remove(temp_file) # Clean up temp file
})

test_that("createTTEStart returns character vector when outFile is NULL", {
  result <- createTTEStart(outFile = NULL)
  expect_type(result, "character")
})

test_that("createTTEStart generates loglogistic distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "loglogistic")
  expect_true(any(
    model_code == "    LAM=THETA(1)*EXP(ETA(1)) ; Scale parameter"
  ))
  expect_true(any(model_code == "    GAM=THETA(2) ; Shape parameter"))
  expect_true(any(model_code == "    DEL=1E-12 ;Protect against events as T=0"))
  expect_true(any(grepl(
    paste0(
      "DADT(1)=LAM*GAM*(LAM*T+DEL)**(GAM-1)/(1+(LAM*T+DEL)**GAM) ; ",
      "Log-logistic distribution"
    ),
    model_code,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "HAZNOW = LAM*GAM*(LAM*TIME+DELX)**(GAM-1)/(1+(LAM*TIME+DELX)**GAM)",
    model_code,
    fixed = TRUE
  )))
  theta_sections <- model_code[grepl("\\$THETA", model_code)]
  expect_length(theta_sections, 2)

  # RTTE: time since previous event
  model_code <- createTTEStart(
    outFile = NULL, distribution = "loglogistic", rtte = TRUE
  )
  expect_true(any(grepl(
    paste0(
      "DADT(1)=LAM*GAM*(LAM*(ABS(T-TIMEP))+DEL)**(GAM-1)/",
      "(1+(LAM*(ABS(T-TIMEP))+DEL)**GAM)"
    ),
    model_code,
    fixed = TRUE
  )))
})

test_that("createTTEStart generates lognormal distribution model", {
  model_code <- createTTEStart(outFile = NULL, distribution = "lognormal")
  expect_true(any(
    model_code == "    MU=THETA(1)*EXP(ETA(1)) ; Mean of the log event time"
  ))
  expect_true(any(
    model_code ==
      "    SIG=THETA(2) ; Standard deviation of the log event time"
  ))
  expect_true(any(model_code == "    CONST=SQRT(2*3.14159265)"))
  expect_true(any(model_code == "    Z=(LOG(T+DEL)-MU)/SIG"))
  expect_true(any(grepl(
    paste0(
      "DADT(1)=(1/((T+DEL)*SIG*CONST)*EXP(-1/2*Z*Z))/(1-PHI(Z)) ; ",
      "Log-normal distribution"
    ),
    model_code,
    fixed = TRUE
  )))
  # ZX is computed before HAZNOW
  i_zx <- which(model_code == "    ZX=(LOG(TIME+DELX)-MU)/SIG")
  i_haz <- grep(
    "HAZNOW = (1/((TIME+DELX)*SIG*CONST)*EXP(-1/2*ZX*ZX))/(1-PHI(ZX))",
    model_code,
    fixed = TRUE
  )
  expect_length(i_zx, 1)
  expect_length(i_haz, 1)
  expect_lt(i_zx, i_haz)
  expect_lt(
    which(model_code == "    DELX=1E-12 ;Protect against events as T=0"),
    i_zx
  )
  theta_sections <- model_code[grepl("\\$THETA", model_code)]
  expect_equal(
    theta_sections,
    c(
      "$THETA 1 ; Mean of the log event time (MU)",
      "$THETA (0.00001,3) ; Standard deviation of the log event time (SIG)"
    )
  )

  # RTTE: time since previous event
  model_code <- createTTEStart(
    outFile = NULL, distribution = "lognormal", rtte = TRUE
  )
  expect_true(any(model_code == "    Z=(LOG((ABS(T-TIMEP))+DEL)-MU)/SIG"))
  expect_true(any(model_code == "    ZX=(LOG((ABS(TIME-TIMEP))+DELX)-MU)/SIG"))
  expect_true(any(model_code == "$OMEGA 0.1 ; IIV of MU"))
})

test_that("createTTEStart stops on unknown distribution", {
  expect_error(
    createTTEStart(distribution = "foo"),
    "`distribution` must be one of"
  )
})

test_that("createTTEStart generates interval censoring model", {
  model_code <- createTTEStart(
    outFile = NULL, distribution = "weibull", intervalCensoring = "VISIT"
  )
  expect_true(any(model_code == "$INPUT ID TIME DV EVID VISIT"))
  expect_true(any(grepl(
    "IF (NEWIND.NE.2) PCHZ = 0", model_code,
    fixed = TRUE
  )))
  expect_true(any(grepl("PSURX = EXP(-PCHZ)", model_code, fixed = TRUE)))
  expect_true(any(grepl(
    "IF (DV.EQ.1) Y = PSURX-SURX", model_code,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "IF (VISIT.EQ.1) PCHZ = A(1)", model_code,
    fixed = TRUE
  )))
  # no hazard at event time needed
  expect_false(any(grepl("HAZNOW", model_code)))
  expect_true(any(grepl("and interval censoring", model_code)))
  # Y = PSURX-SURX is computed before PCHZ is updated
  expect_lt(
    grep("Y = PSURX-SURX", model_code, fixed = TRUE),
    grep("PCHZ = A(1)", model_code, fixed = TRUE)
  )

  # Another name for the visit column
  model_code <- createTTEStart(
    outFile = NULL, distribution = "lognormal", intervalCensoring = "ASSESS"
  )
  expect_true(any(grepl(
    "IF (ASSESS.EQ.1) PCHZ = A(1)", model_code,
    fixed = TRUE
  )))
  expect_true(any(model_code == "    Z=(LOG(T+DEL)-MU)/SIG"))

  # No interval censoring by default
  model_code <- createTTEStart(outFile = NULL)
  expect_false(any(grepl("PCHZ", model_code)))
})

test_that("createTTEStart checks intervalCensoring", {
  expect_error(
    createTTEStart(rtte = TRUE, intervalCensoring = "VISIT"),
    "not supported for RTTE"
  )
  expect_error(
    createTTEStart(intervalCensoring = 1),
    "must be NULL or the name"
  )
  expect_error(
    createTTEStart(intervalCensoring = c("A", "B")),
    "must be NULL or the name"
  )
  expect_error(
    createTTEStart(dataFile = nm_csv, intervalCensoring = "VISIT"),
    "is not in the data file"
  )
})
