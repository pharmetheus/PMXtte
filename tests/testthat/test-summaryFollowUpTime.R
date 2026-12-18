rttedata <- RTTEdata

test_that("summaryFollowUpTime() works", {
  ans <- summaryFollowUpTime(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    myTIME = "TIME",
    timeConversion = 7 / 365.25,
    asList = TRUE
  )

  expect_equal(ans[[1]]$nEvent, 136)
  expect_equal(ans[[3]]$nEvent, c(39, 43, 17, 18, 8, 11))
  expect_equal(
    ans[[2]]$TotalFollowUpTime, c(36.6511, 37.1045, 37.6517),
    tolerance = 1e-5
  )
  expect_equal(
    ans[[3]]$nEvent / ans[[3]]$TotalFollowUpTime, ans[[3]]$AnnualizedEventRate,
    tolerance = 0.1
  )
})

test_that("digits works", {
  ans <- summaryFollowUpTime(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    myTIME = "TIME",
    timeConversion = 7 / 365.25,
    digits = 0,
    digits_rate = 2
  ) %>% capture_latex()
  expect_match(ans[25], "~~All&136&111&1.2\\\\tabular")

  ans <- summaryFollowUpTime(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    myTIME = "TIME",
    timeConversion = 7 / 365.25,
    digits = 1,
    digits_rate = 2
  ) %>% capture_latex()

  expect_match(ans[25], "~~All&136&111.4&1.2\\\\tabular")

  ans <- summaryFollowUpTime(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    myTIME = "TIME",
    timeConversion = 7 / 365.25,
    digits = 1,
    digits_rate = 3
  ) %>% capture_latex()

  expect_match(ans[25], "~~All&136&111.4&1.22\\\\tabular")
})


test_that("summaryFollowUpTime() works with short durations", {
  dat <- data.frame(
    ID = 1:20,
    TSFDD = rep(3, 20),
    DV = c(1, 1, rep(0, 20 - 2)),
    STUDYIDN = rep(1, 20)
  ) %>%
    mutate(EVCOUNT = DV)

  ans <- summaryFollowUpTime(
    dat,
    outerLevel = "STUDYIDN", myTIME = "TSFDD", timeConversion = (1 / 365)
  ) %>% capture_latex()
  expect_equal(ans[9], "All&2&0&12\\tabularnewline")

  ans <- summaryFollowUpTime(dat,
    outerLevel = "STUDYIDN", myTIME = "TSFDD", timeConversion = (1 / 365),
    digits = 3, digits_rate = 4
  ) %>% capture_latex()
  expect_equal(ans[9], "All&2&0.164&12.17\\tabularnewline")
})
