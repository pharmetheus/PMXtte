test_that("RTTEdata and RTTEsimdata are consistent simulations", {
  # RTTE
  expect_no_warning(checkTTESim(RTTEsimdata, RTTEdata, rtte = TRUE))
  # TTE subset
  expect_no_warning(checkTTESim(
    filter_xth_event(RTTEsimdata, 1),
    filter_xth_event(RTTEdata, 1)
  ))
})

test_that("RTTEdata has one censoring record per subject, as last record", {
  last <- RTTEdata[!duplicated(RTTEdata$ID, fromLast = TRUE), ]
  expect_true(all(last$DV == 0))
  expect_equal(sum(RTTEdata$DV == 0), length(unique(RTTEdata$ID)))
  # Censoring at ENDTIME, except for 6 subjects with records after it
  expect_true(all(last$TIME <= last$ENDTIME))
  expect_equal(sum(last$TIME < last$ENDTIME), 6)
})

test_that("RTTEdata is the EVID == 0 subset of RTTEnonmemdata", {
  evid0 <- RTTEnonmemdata[RTTEnonmemdata$EVID == 0, ]
  rownames(evid0) <- NULL
  expect_equal(RTTEdata[names(RTTEnonmemdata)], evid0)
  expect_equal(RTTEdata$SEXF == "Female", RTTEdata$SEXN == 2)
  expect_equal(RTTEsimdata$SEXF == "Female", RTTEsimdata$SEXN == 2)
  # INCLFIRST selects the time to first event data
  expect_equal(
    RTTEdata[RTTEdata$INCLFIRST == 1, "ID"],
    filter_xth_event(RTTEdata, 1)$ID
  )
})

test_that("RTTEnonmemdata has the expected NONMEM records", {
  nm <- RTTEnonmemdata
  expect_true(all(vapply(nm, is.numeric, logical(1))))
  first <- !duplicated(nm$ID)
  second <- c(FALSE, first[-length(first)])
  last <- !duplicated(nm$ID, fromLast = TRUE)
  # EVID=3 then EVID=1 (dose) at time 0, last record EVID=2 at ENDTIME
  expect_true(all(nm$EVID[first] == 3 & nm$TIME[first] == 0))
  expect_true(all(nm$EVID[second] == 1 & nm$TIME[second] == 0))
  expect_equal(nm$AMT, ifelse(nm$EVID == 1, nm$DOSE, 0))
  expect_true(all(nm$EVID[last] == 2 & nm$TIME[last] == nm$ENDTIME[last]))
  expect_equal(nm$ENDTIME, stats::ave(nm$TIME, nm$ID, FUN = max))
  # Non-observation records
  expect_true(all(nm$DV[nm$EVID != 0] == 0))
  expect_true(all(nm$RTTE[nm$EVID != 0] == 0))
  expect_true(all(nm$INCLFIRST[nm$EVID != 0] == 1))
  expect_equal(nm$EVCOUNT, stats::ave(nm$DV, nm$ID, FUN = cumsum))
  # The time-varying covariate changes on EVID=2/3 records only
  changes <- c(TRUE, diff(nm$COSEAS) != 0 | diff(nm$ID) != 0)
  expect_true(all(nm$EVID[changes] %in% c(2, 3)))
  # The CSV file has the same content
  csv <- utils::read.csv(
    system.file("extdata", "RTTEnonmemdata.csv", package = "PMXtte")
  )
  expect_equal(csv, nm, ignore_attr = TRUE)
})
