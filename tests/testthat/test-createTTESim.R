# Tests for createTTESim()

test_that("createTTESim function generates basic NONMEM simulation model", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  model_code <- createTTESim(modFile = mod_file_path, outFile = NULL)
  expect_type(model_code, "character")
  expect_true(any(grepl("\\$PROBLEM", model_code)))
  expect_true(any(grepl("\\$SIMULATION", model_code)))
  expect_true(any(grepl("OPEN \\(99, FILE = ", model_code)))
})

test_that("createTTESim differentiates between TTE and RTTE simulations", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  tte_model <- createTTESim(
    modFile = mod_file_path, outFile = NULL, rtte = FALSE
  )
  rtte_model <- createTTESim(
    modFile = mod_file_path, outFile = NULL, rtte = TRUE
  )

  expect_false(any(grepl("RTTE Simulation specific", tte_model)))
  expect_true(any(grepl("RTTE Simulation specific", rtte_model)))

  # Not checked: whether strRTTEVar is set to 1 (it is only defined in the
  # RTTE $ERROR, not in the TTE one).
})

test_that("createTTESim includes time-varying covariates in output for RTTE", {
  mod_file_path <- system.file("extdata", "rtte_mod.mod", package = "PMXtte")
  rtte_model_cov <- createTTESim(
    modFile = mod_file_path, outFile = NULL, rtte = TRUE,
    timeVaryingCovs = "COSEAS", updateInits = FALSE
  )
  des_section_index <- grep(
    ";---------- RTTE Simulation specific", rtte_model_cov
  )
  # Not checked: whether COSEAS is in the WRITE statement of $DES.

  pk_section_com <- rtte_model_cov[grepl("COM\\(7\\+i\\)=", rtte_model_cov)]
  # Check if COM(8) is assigned COSEAS
  expect_true(any(grepl("COM\\(8\\)=COSEAS", rtte_model_cov)))
})

test_that("createTTESim includes baseline covariates in output", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  model_code_basecov <- createTTESim(
    modFile = mod_file_path, outFile = NULL, baselineCovs = c("AGE", "SEX")
  )

  des_section_index_tte <- grep(
    ";---------- TTE Simulation specific", model_code_basecov
  )
  # Line with WRITE for TTE
  des_section <- model_code_basecov[des_section_index_tte + 31]
  # Handle both RTTE and TTE if test is run for RTTE model
  if (any(grepl(";---------- RTTE Simulation specific", model_code_basecov))) {
    des_section_index_rtte <- grep(
      ";---------- RTTE Simulation specific", model_code_basecov
    )
    # Line with WRITE for RTTE
    des_section <- model_code_basecov[des_section_index_rtte + 9]
  }
  # Check if AGE and SEX are in WRITE statement
  expect_match(des_section, "WRITE \\(99,.*?AGE.*?SEX")
})


test_that("createTTESim updates initial estimates from .ext file when updateInits=TRUE", { # nolint: line_length_linter.
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  model_code_update_inits <- createTTESim(
    modFile = mod_file_path, outFile = NULL, updateInits = TRUE
  )
  theta_lines <- model_code_update_inits[
    grepl("\\$THETA", model_code_update_inits)
  ]
  # Assuming tte_weibull.ext has THETA1 and THETA2 values different from
  # default in .mod
  expect_match(theta_lines[1], "\\$THETA 0\\.0109.* ") # Check if THETA1 updated
  expect_match(theta_lines[2], "\\$THETA 1\\.31.* ") # Check if THETA2 updated
})

test_that("createTTESim does not update initial estimates when updateInits=FALSE", { # nolint: line_length_linter.
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  model_code_no_update_inits <- createTTESim(
    modFile = mod_file_path, outFile = NULL, updateInits = FALSE
  )
  theta_lines <- model_code_no_update_inits[
    grepl("\\$THETA", model_code_no_update_inits)
  ]
  # Expecting default THETA values from tte_weibull.mod (or function defaults
  # if not in .mod)
  # Check if THETA1 is default (or from .mod if default in .mod)
  expect_match(theta_lines[1], "\\$THETA.*\\(0,5E-03\\)")
  # Check if THETA2 is default (or from .mod if default in .mod)
  expect_match(theta_lines[2], "\\$THETA.*\\(0\\.2\\,1\\.3\\)")
})

test_that("createTTESim replaces SUBROUTINE to ADVAN6 when replaceSUB=TRUE", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  model_code_replace_sub <- createTTESim(
    modFile = mod_file_path, outFile = NULL, replaceSUB = TRUE
  )
  sub_line <- model_code_replace_sub[
    grepl("\\$SUBROUTINE", model_code_replace_sub)
  ]
  # Check if ADVAN=6 is present
  expect_match(sub_line, "\\$SUBROUTINE.*?ADVAN=6")

  expect_warning(
    createTTESim(modFile = mod_file_path, outFile = NULL, replaceSUB = FALSE),
    "Note that other settings ADVAN6 "
  )
  model_code_no_replace_sub <- suppressWarnings(
    createTTESim(modFile = mod_file_path, outFile = NULL, replaceSUB = FALSE)
  )
  sub_line_no_replace <- model_code_no_replace_sub[
    grepl("\\$SUBROUTINE", model_code_no_replace_sub)
  ]
  # Get original $SUB from mod file
  original_sub_line <- readLines(mod_file_path)[
    grepl("\\$SUBROUTINE", readLines(mod_file_path))
  ]
  # Check if $SUB is original
  expect_equal(sub_line_no_replace, original_sub_line)
})


test_that("createTTESim writes to outFile and returns NULL invisibly when outFile is specified", { # nolint: line_length_linter.
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  temp_file <- tempfile("test_sim_model", fileext = ".mod")
  result <- createTTESim(
    modFile = mod_file_path, outFile = temp_file, printPsn = FALSE
  )
  expect_null(result)
  expect_true(file.exists(temp_file))
  file_content <- readLines(temp_file)
  # Check if file contains model code
  expect_true(any(grepl("\\$PROBLEM", file_content)))
  file.remove(temp_file) # Clean up temp file
})

test_that("createTTESim writes a comma-separated simTabFile", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  code <- createTTESim(
    modFile = mod_file_path, outFile = NULL, baselineCovs = "AGE",
    updateInits = FALSE
  )
  expect_true(any(grepl(
    "OPEN (99, FILE = 'vpctabtte_weibull.csv', POSITION='APPEND')", code,
    fixed = TRUE
  )))
  # Header: 9 columns, no spaces
  expect_true(any(grepl(
    "WRITE (99,'(A,8(\",\",A))') 'ID','DV','TIME','RTTE','SUR','ICOUNT',",
    code,
    fixed = TRUE
  )))
  # Data: default E13.7, comma between values
  writes <- grep("WRITE \\(99,'\\(E", code, value = TRUE)
  expect_length(writes, 2) # event and right censoring
  expect_true(all(grepl(
    "WRITE (99,'(E13.7,8(\",\",E13.7))') ID,", writes,
    fixed = TRUE
  )))

  code <- createTTESim(
    modFile = mod_file_path, outFile = NULL, updateInits = FALSE,
    simTabFile = "sim.csv", fortranOutputFormat = "1PE15.8"
  )
  expect_true(any(grepl("FILE = 'sim.csv'", code, fixed = TRUE)))
  expect_true(any(grepl(
    "'(1PE15.8,7(\",\",1PE15.8))'", code,
    fixed = TRUE
  )))
})

test_that("createTTESim prints the PsN command when printPsn = TRUE", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  temp_file <- tempfile("run1", fileext = ".mod")
  on.exit(unlink(temp_file))
  expect_message(
    createTTESim(
      modFile = mod_file_path, outFile = temp_file, simTabFile = "xptab1.csv"
    ),
    paste0("^execute ", basename(temp_file), " -extra_output=xptab1.csv\n$")
  )
  expect_no_message(
    createTTESim(
      modFile = mod_file_path, outFile = temp_file, printPsn = FALSE
    )
  )
  # Nothing to execute when outFile = NULL
  expect_no_message(createTTESim(modFile = mod_file_path, outFile = NULL))
})

test_that("createTTESim returns character vector when outFile is NULL", {
  mod_file_path <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  result <- createTTESim(modFile = mod_file_path, outFile = NULL)
  expect_type(result, "character")
})

test_that("createTTESim stops if modFile does not exist", {
  expect_error(
    createTTESim(modFile = "non_existent_model.mod"),
    "Cannot find model file: non_existent_model.mod"
  )
})

test_that("createTTESim make correct simfile name", {
  expect_equal(
    make_simtab_name("run101.mod"),
    "vpctabrun101"
  )
  expect_equal(
    make_simtab_name("path/to/model/run101.mod"),
    "vpctabrun101"
  )
  expect_equal(
    make_simtab_name("run101.mod", prefix = "simtab"),
    "simtabrun101"
  )
  expect_equal(
    make_simtab_name("run101.mod", prefix = "", suffix = "sim"),
    "run101sim"
  )
  expect_equal(
    make_simtab_name("path/to/model/run101.mod", suffix = ".csv"),
    "vpctabrun101.csv"
  )
})

test_that("createTTESim wrap hazard time with abs()", {
  rec1 <- "HAZ = LAM * EXP(SHP*(T-TIMEP)) ; Hazard for Placebo + Placebo "
  rec2 <- "HAZ = LAM * EXP(SHP*(T) + RF) ;"
  rec3 <- "DADT(1)=LAM*GAM*(LAM*(T-TIMEP)+DEL)**(GAM-1) ; Weibull distribution"
  rec4 <- "TIMEP is time previous event"
  rec5 <- "hello world"
  # ignore if T is end of a word and TIMEP the beginning of a new one
  rec6 <- "BEST-TIMEPREVIOUS"
  rec7 <- "HAZ = LAM * EXP(SHP*(T -TIMEP))" # deals with white space
  rec8 <- "HAZ = LAM * EXP(SHP*(T - TIMEP))"
  rec9 <- "HAZ = LAM * EXP(SHP*(T- TIMEP))"
  # dont wrap again if already there
  rec10 <- "HAZ = LAM * EXP(SHP*(ABS(T-TIMEP)))"

  recs <- c(rec1, rec2, rec3, rec4, rec5, rec6, rec7, rec8, rec9, rec10)
  expect_equal(
    wrap_abs(recs, timepVar = "TIMEP"),
    c(
      "HAZ = LAM * EXP(SHP*(ABS(T-TIMEP))) ; Hazard for Placebo + Placebo ",
      "HAZ = LAM * EXP(SHP*(T) + RF) ;",
      paste0(
        "DADT(1)=LAM*GAM*(LAM*(ABS(T-TIMEP))+DEL)**(GAM-1) ; ",
        "Weibull distribution"
      ),
      "TIMEP is time previous event",
      "hello world",
      "BEST-TIMEPREVIOUS",
      "HAZ = LAM * EXP(SHP*(ABS(T-TIMEP)))",
      "HAZ = LAM * EXP(SHP*(ABS(T-TIMEP)))",
      "HAZ = LAM * EXP(SHP*(ABS(T-TIMEP)))",
      "HAZ = LAM * EXP(SHP*(ABS(T-TIMEP)))"
    )
  )

  rec <- "HAZ = LAM * EXP(SHP*(T- PTIME))" # Anything else than TIMEP
  expect_equal(
    wrap_abs(rec, timepVar = "PTIME"),
    "HAZ = LAM * EXP(SHP*(ABS(T-PTIME)))"
  )

  # works in the user-level function
  mypath <- system.file("extdata", "rtte_mod.mod", package = "PMXtte")
  newcode <- createTTESim(
    modFile = mypath, rtte = TRUE, outFile = NULL, updateInits = FALSE
  )
  index_to_check <- str_which(newcode, "DADT\\(1\\)=")
  expect_match(newcode[index_to_check], "ABS\\(T-COM\\(1\\)\\)")
})

test_that("createTTESim comments out $ERROR", {
  # In RTTE
  mypath <- system.file("extdata", "rtte_mod.mod", package = "PMXtte")
  # if TRUE (the default)
  newcode <- createTTESim(
    modFile = mypath, rtte = TRUE, outFile = NULL, updateInits = FALSE
  )
  index_to_check <- str_which(newcode, "\\$ERROR") + 1
  expect_match(newcode[index_to_check], "^; DELX")
  # if FALSE
  newcode <- createTTESim(
    modFile = mypath, rtte = TRUE, outFile = NULL, updateInits = FALSE,
    commentERROR = FALSE
  )
  expect_match(newcode[index_to_check], "^DELX")

  # In TTE
  mypath <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  # if TRUE (the default)
  newcode <- createTTESim(
    modFile = mypath, rtte = FALSE, outFile = NULL, updateInits = FALSE
  )
  index_to_check <- str_which(newcode, "\\$ERROR") + 2
  expect_match(newcode[index_to_check], "^;   CHZ")
  # if FALSE
  newcode <- createTTESim(
    modFile = mypath, rtte = FALSE, outFile = NULL, updateInits = FALSE,
    commentERROR = FALSE
  )
  expect_match(newcode[index_to_check], "^  CHZ")
})

test_that("createTTESim does not create empty if", {
  # In TTE
  mypath <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  # if has time varying
  newcode <- createTTESim(
    modFile = mypath, rtte = FALSE, outFile = NULL, updateInits = FALSE,
    timeVaryingCovs = "AGE"
  )
  index_to_check <- which(newcode == "$DES") - (4:1)
  expect_equal(
    newcode[index_to_check],
    c(
      "IF (COM(1).EQ.-1) THEN ; IF NO EVENT SIMULATED YET", " ", " COM(8)=AGE",
      "ENDIF"
    )
  )

  # if does not have time varying
  newcode <- createTTESim(
    modFile = mypath, rtte = FALSE, outFile = NULL, updateInits = FALSE
  )
  index_to_check <- which(newcode == "$DES") - (2:1)
  expect_equal(
    newcode[index_to_check],
    c("", "")
  )

  # In RTTE
  mypath <- system.file("extdata", "rtte_mod.mod", package = "PMXtte")
  # if has time varying
  newcode <- createTTESim(
    modFile = mypath, rtte = TRUE, outFile = NULL, updateInits = FALSE,
    timeVaryingCovs = "COSEAS"
  )
  index_to_check <- which(newcode == "$DES") - (3:1)
  expect_equal(
    newcode[index_to_check],
    c("", "", "COM(8)=COSEAS")
  )
  # if does not have time varying
  newcode <- createTTESim(
    modFile = mypath, rtte = TRUE, outFile = NULL, updateInits = FALSE
  )
  index_to_check <- which(newcode == "$DES") - (2:1)
  newcode[index_to_check]
  expect_equal(
    newcode[index_to_check],
    c("", "")
  )
})



test_that("createTTESim fixes OMEGA BLOCK", {
  if (requireNamespace("PMXFrem", quietly = TRUE)) {
    tmpdir <- tempdir()
    # nolint start: line_length_linter.
    dummyext <- "TABLE NO.     1:  ESTIMATION STEP
 ITERATION         THETA1      THETA2      THETA3    SIGMA(1,1)   OMEGA(1,1)   OMEGA(2,1)   OMEGA(2,2)   OMEGA(3,1)   OMEGA(3,2)   OMEGA(3,3)   OMEGA(4,1)   OMEGA(4,2)   OMEGA(4,3)   OMEGA(4,4)   OMEGA(5,1)   OMEGA(5,2)   OMEGA(5,3)   OMEGA(5,4)   OMEGA(5,5)        OBJ
-1000000000    1.50E+00    2.00E+01    5.00E-01     4.00E-02     1.23E-01     0.00E+00     4.56E-01     0.00E+00     0.00E+00     4.56E-01     0.00E+00     0.00E+00     0.00E+00     2.50E-01     0.00E+00     0.00E+00     0.00E+00     1.50E-01     3.60E-01    123.456
-1000000006    0.00E+00    0.00E+00    0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00     0.00E+00"
    # nolint end
    writeLines(dummyext, file.path(tmpdir, "test.ext"))
    writeLines(
      paste0(
        "$PROBLEM\nDUMMY\n$PK\nDUMMY\n$DES\nDUMMY\n$TAB\nDUMMY\n",
        "$THETA 1 2 3\n$OMEGA 1\n$OMEGA BLOCK(1)  2\n$OMEGA BLOCK(1) SAME\n",
        "$OMEGA BLOCK(2) 2 1 2\n$COV\nDUMMY\n$ERROR\nDUMMY\n"
      ),
      con = file.path(tmpdir, "test.mod")
    )
    ans <- createTTESim(file.path(tmpdir, "test.mod"), outFile = NULL)
    expect_equal(
      PMXFrem:::findrecord(ans),
      c(
        "$OMEGA BLOCK(1)  FIXED", "0.123 ",
        "$OMEGA BLOCK(1)  FIXED", "0.456 ",
        "$OMEGA BLOCK(1)  FIXED", "0.456 ",
        "$OMEGA BLOCK(2)  FIXED", "0.25 ", "0.15 0.36 "
      )
    )
    file.remove(file.path(tmpdir, "test.ext"))
    file.remove(file.path(tmpdir, "test.mod"))
  }
})


test_that("createTTESim works with the loglogistic and lognormal models of createTTEStart", { # nolint: line_length_linter.
  tmp <- tempfile(fileext = ".mod")
  on.exit(unlink(tmp))
  for (distribution in c("loglogistic", "lognormal")) {
    # TTE
    writeLines(createTTEStart(distribution = distribution), tmp)
    newcode <- createTTESim(modFile = tmp, outFile = NULL, updateInits = FALSE)
    expect_true(any(grepl("TTE Simulation specific", newcode)))
    expect_true(any(grepl("^ *DADT\\(1\\)=", newcode)))
    expect_true(any(newcode == "$SUBROUTINE ADVAN=6 TOL=6"))
    # the original $ERROR, including HAZNOW, is commented out
    expect_true(all(grepl("^; ", newcode[grepl("HAZNOW", newcode)])))

    # RTTE: time since previous event in COM(1)
    writeLines(createTTEStart(distribution = distribution, rtte = TRUE), tmp)
    newcode <- createTTESim(
      modFile = tmp, outFile = NULL, rtte = TRUE, updateInits = FALSE
    )
    des <- PMXFrem:::findrecord(newcode, "\\$DES")
    expect_true(any(grepl("ABS(T-COM(1))", des, fixed = TRUE)))
    expect_false(any(grepl("TIMEP", des)))
  }
})

test_that("createTTESim simulates interval-censored events", {
  tmp <- tempfile(fileext = ".mod")
  on.exit(unlink(tmp))
  writeLines(
    createTTEStart(distribution = "weibull", intervalCensoring = "VISIT"),
    tmp
  )

  newcode <- createTTESim(
    modFile = tmp, outFile = NULL, updateInits = FALSE,
    intervalCensoring = "VISIT", timeVaryingCovs = "DOSE"
  )
  err <- PMXFrem:::findrecord(newcode, "\\$ERR")
  expect_true(any(grepl(
    "IF (VISIT.EQ.1.AND.TIME.LE.COM(4)) THEN", err,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "IF (COM(6).EQ.0.AND.COM(2).GT.SURX2) THEN", err,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "IF (LIREC.EQ.NDREC.AND.COM(6).EQ.0) THEN", err,
    fixed = TRUE
  )))
  # event written at the visit time, censoring at the last visit without event
  writes <- err[grepl("WRITE \\(99", err)]
  expect_length(writes, 2)
  # comma-separated, as the other WRITE statements (9 columns)
  expect_true(all(grepl(
    "WRITE (99,'(E13.7,8(\",\",E13.7))') ", writes,
    fixed = TRUE
  )))
  expect_match(
    writes[1], "ID,TDVX,TIME,RTTE,COM(3),COM(5),ITER,COM(2),COM(8)",
    fixed = TRUE
  )
  expect_match(
    writes[2], "ID,TDVX,LVTIME,RTTE,COM(3),COM(5),ITER,COM(2),COM(8)",
    fixed = TRUE
  )
  # time-varying covariates frozen at the visit where the event is observed
  expect_true(any(
    newcode == "IF (COM(6).EQ.0) THEN ; IF NO EVENT OBSERVED YET"
  ))
  expect_false(any(grepl("IF NO EVENT SIMULATED YET", newcode)))
  # exact event time logic not used
  expect_false(any(grepl("Integrated too far", newcode)))

  # Default: exact event times
  newcode <- createTTESim(modFile = tmp, outFile = NULL, updateInits = FALSE)
  expect_true(any(grepl("Integrated too far", newcode)))
  expect_false(any(grepl("LVTIME", newcode)))
})

test_that("createTTESim checks intervalCensoring", {
  mypath <- system.file("extdata", "tte_weibull.mod", package = "PMXtte")
  expect_error(
    createTTESim(
      modFile = mypath, outFile = NULL, updateInits = FALSE,
      intervalCensoring = "VISIT"
    ),
    "is not in \\$INPUT"
  )
  expect_error(
    createTTESim(
      modFile = mypath, outFile = NULL, rtte = TRUE, updateInits = FALSE,
      intervalCensoring = "VISIT"
    ),
    "not supported for RTTE"
  )
  # a column name containing the visit name is not enough
  tmp <- tempfile(fileext = ".mod")
  on.exit(unlink(tmp))
  writeLines(createTTEStart(intervalCensoring = "NVISIT"), tmp)
  expect_error(
    createTTESim(
      modFile = tmp, outFile = NULL, updateInits = FALSE,
      intervalCensoring = "VISIT"
    ),
    "is not in \\$INPUT"
  )
})

test_that("update_sub_advan_tol correctly enforces ADVAN=6 and TOL=6", {
  # Test Case 1: Simple replacement
  expect_equal(update_sub_advan_tol("$SUB ADVAN2"), "$SUB ADVAN=6 TOL=6")

  # Test Case 2: Existing TOL update
  expect_equal(
    update_sub_advan_tol("$SUBROUTINES ADVAN=11 TOL=9"),
    "$SUBROUTINES ADVAN=6 TOL=6"
  )

  # Test Case 3: Mixed formatting and other parameters
  expect_equal(
    update_sub_advan_tol("$SUB ADVAN 4 TOL 3 TRANS=1"),
    "$SUB ADVAN=6 TOL=6 TRANS=1"
  )

  # Test Case 4: Case insensitivity
  expect_equal(update_sub_advan_tol("$sub advan13"), "$sub ADVAN=6 TOL=6")

  # Test Case 5: TOL already present at 6
  expect_equal(update_sub_advan_tol("$SUB ADVAN=6 TOL=6"), "$SUB ADVAN=6 TOL=6")

  # Test Case: ADVAN on line 1, TOL on line 2
  input_split <- c("$SUB ADVAN=2", "TOL=9 TRANS=1")
  expected_split <- c("$SUB ADVAN=6", "TOL=6 TRANS=1")
  expect_equal(update_sub_advan_tol(input_split), expected_split)

  # Test Case: ADVAN on line 1, TOL missing entirely
  input_no_tol <- c("$SUB ADVAN2", "TRANS1")
  expected_no_tol <- c("$SUB ADVAN=6", "TRANS1 TOL=6")
  expect_equal(update_sub_advan_tol(input_no_tol), expected_no_tol)

  # Test Case: Single line still works
  expect_equal(update_sub_advan_tol("$SUB ADVAN2"), "$SUB ADVAN=6 TOL=6")

  # Test Case: Case insensitivity across vector
  input_caps <- c("$sub advan13", "tol 1")
  expect_equal(update_sub_advan_tol(input_caps), c("$sub ADVAN=6", "TOL=6"))
})
