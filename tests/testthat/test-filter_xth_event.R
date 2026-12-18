rttedata <- RTTEdata

test_that("filter_xth_event() works", {
  expect_error(
    filter_xth_event(rttedata, id_col = "IDDD", time_col = "TIME"),
    "id_col.*IDDD not found"
  )

  expect_error(
    filter_xth_event(rttedata, event = 2, time_col = "TSFDX"),
    "time_col.*TSFDX not found"
  )

  expect_error(
    filter_xth_event(
      mutate(rttedata, TSLE = -99),
      event = 2, time_col = "TIME"
    ),
    "time_since_last_event.*TSLE already exists in the data"
  )

  # Event 1: the first record of each subject
  first <- rttedata[!duplicated(rttedata$ID), ]
  rownames(first) <- NULL
  expect_equal(
    filter_xth_event(rttedata, 1, time_col = "TIME") %>% select(-TSLE),
    first
  )

  # Event 2: the second record of the subjects with at least one event, and
  # the time since the first event
  ans <- filter_xth_event(rttedata, 2, time_col = "TIME")
  expect_equal(ans$ID, first$ID[first$DV == 1])
  expect_true(all(ans$RTTE == 2))
  expect_equal(ans$TSLE, ans$TIME - first$TIME[first$DV == 1])
})

test_that("preserve tibble/data.frame class", {
  input <- as_tibble(rttedata)
  ans <- filter_xth_event(input, time_col = "TIME")
  expect_s3_class(ans, "tbl_df")

  input <- as.data.frame(rttedata)
  ans <- filter_xth_event(input, time_col = "TIME")
  expect_false(inherits(ans, "tbl_df"))
})

test_that("preserves groups", {
  input <- rttedata %>% group_by(DOSE, SEXF)
  ans <- filter_xth_event(input, time_col = "TIME")
  expect_equal(group_vars(input), group_vars(ans))
})

test_that("isRTTE is working", {
  expect_true(isRTTE(rttedata))
  expect_false(isRTTE(rttedata %>% filter_xth_event(1, time_col = "TIME")))
  expect_false(isRTTE(rttedata %>% filter_xth_event(2, time_col = "TIME")))
})
