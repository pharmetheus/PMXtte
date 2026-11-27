test_that("RTTEdata and RTTEsimdata are consistent simulations", {
  # RTTE
  expect_no_warning(checkTTESim(RTTEsimdata, RTTEdata, rtte = TRUE))
  # TTE subset
  expect_no_warning(checkTTESim(
    filter_xth_event(RTTEsimdata, 1, time_col = "TIME"),
    filter_xth_event(RTTEdata, 1, time_col = "TIME")
  ))
})

test_that("RTTEdata has one censoring record per subject, as last record", {
  last <- RTTEdata[!duplicated(RTTEdata$ID, fromLast = TRUE), ]
  expect_true(all(last$DV == 0))
  expect_equal(sum(RTTEdata$DV == 0), length(unique(RTTEdata$ID)))
  expect_true(all(last$TIME == last$ENDTIME))
})
