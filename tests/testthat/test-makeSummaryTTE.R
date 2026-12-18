rttedata <- RTTEdata

test_that("makeSummaryTableTTE works with RTTE", {
  ans <- makeSummaryTableTTE(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    asList = TRUE
  )
  expect_equal(ans[[3]]$subjects, c(19, 21, 27, 13, 21, 19))
  expect_equal(ans[[3]]$nObs, c(39, 43, 17, 18, 8, 11))
  expect_equal(ans[[3]]$avnObs, rep("", 6))

  expect_true(ans[[1]]$avnObs == "")

  ans <- makeSummaryTableTTE(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex"
  ) %>%
    capture_latex()
  expect_false(any(stringr::str_detect(ans, "\\{c\\}Proportion of ")))

  # Can force avn
  ans <- makeSummaryTableTTE(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    showAvnObs = TRUE,
    avnObsPercent = FALSE,
    asList = TRUE
  )
  # avnObs is rounded to digits = 3 significant digits
  expect_equal(
    as.double(ans[[3]]$avnObs), signif(ans[[3]]$nObs / ans[[3]]$subjects, 3)
  )
  ans <- makeSummaryTableTTE(rttedata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    showAvnObs = TRUE
  ) %>%
    capture_latex()
  expect_true(any(stringr::str_detect(ans, "\\{c\\}Proportion of ")))
})

test_that("makeSummaryTableTTE works with TTE", {
  tt1edata <- rttedata %>% filter_xth_event(1, time_col = "TIME")
  ans <- makeSummaryTableTTE(tt1edata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    asList = TRUE
  )
  expect_equal(ans[[3]]$subjects, c(19, 21, 27, 13, 21, 19))
  expect_equal(ans[[3]]$nObs, c(14, 17, 15, 8, 5, 7))
  # checking formatting only
  expect_equal(ans[[3]]$avnObs[c(1, 4)], c("73.7%", "61.5%"))
  ans <- makeSummaryTableTTE(tt1edata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    asList = TRUE,
    digits = 4
  )
  # checking formatting only
  expect_equal(ans[[3]]$avnObs[c(1, 4)], c("73.68%", "61.54%"))

  ans <- makeSummaryTableTTE(tt1edata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex",
    asList = TRUE,
    avnObsPercent = FALSE
  )
  # checking numbers
  expect_equal(
    as.double(ans[[3]]$avnObs), ans[[3]]$nObs / ans[[3]]$subjects,
    tolerance = .001
  )


  ans <- makeSummaryTableTTE(tt1edata,
    outerLevel = "TRTF",
    outerLabel = "Treatment",
    innerLevel = "SEXF",
    innerLabel = "Sex"
  ) %>%
    capture_latex()
  expect_true(any(stringr::str_detect(ans, "\\{c\\}Proportion of ")))
})

test_that("myID, myDV work", {
  expect_equal(
    makeSummaryTableTTE(rttedata %>% rename(BLABLA = ID), myID = "BLABLA"),
    makeSummaryTableTTE(rttedata)
  )
  expect_equal(
    makeSummaryTableTTE(
      rttedata %>% rename(BLABLA = ID, FOO = DV),
      myID = "BLABLA", myDV = "FOO"
    ),
    makeSummaryTableTTE(rttedata)
  )
})

test_that("No superfluous 'All'-row when grouping by two variables results in a single group", { # nolint: line_length_linter.
  ans <- rttedata %>%
    # Male is the only category in Placebo
    filter(!(TRTF == "Placebo" & SEXF != "Male")) %>%
    makeSummaryTableTTE(outerLevel = "TRTF", innerLevel = "SEXF") %>%
    capture_latex()
  row_to_check <- str_which(ans, "Male&19&39&") + 1
  expect_false(str_detect(ans[row_to_check], "All")) # No "All line" after
  # But new line (hline) instead
  expect_true(str_detect(ans[row_to_check], "hline"))
})
