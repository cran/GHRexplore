# Tests for get_time_interval ----

test_that("get_time_interval detects daily data correctly", {
  # A minimal daily dataset
  df_daily <- data.frame(
    time = c("2021-01-01", "2021-01-02", "2021-01-03")
  )

  interval <- get_time_interval(data = df_daily, time = "time")
  expect_equal(interval, "day")
})

test_that("get_time_interval detects weekly data correctly", {
  df_weekly <- data.frame(
    time = c("2021-01-01", "2021-01-08", "2021-01-15")
  )
  interval <- get_time_interval(df_weekly, time = "time")
  expect_equal(interval, "week")
})

test_that("get_time_interval requires no duplicate time if unit is NULL", {
  df_dup <- data.frame(
    time = c("2021-01-01", "2021-01-01")
  ) # duplicated date

  expect_error(
    get_time_interval(df_dup, time = "time"),
    "Duplicated time units detected"
  )
})

test_that("get_time_interval can handle multiple units", {
  df_groups <- data.frame(
    group = c("A", "A", "B", "B"),
    time = as.Date(c("2021-01-01", "2021-01-02", "2021-01-01", "2021-01-02"))
  )
  # No error should occur, because we specified `group`
  interval <- get_time_interval(df_groups, time = "time", unit = "group")
  # Because the difference between first two time points is 1 day
  expect_equal(interval, "day")
})

test_that("get_time_interval soft-deprecates 'area' in favor of 'unit'", {
  df_groups <- data.frame(
    group = c("A", "A", "B", "B"),
    time = as.Date(c("2021-01-01", "2021-01-02", "2021-01-01", "2021-01-02"))
  )
  expect_message(
    interval <- get_time_interval(df_groups, time = "time", area = "group"),
    "deprecated"
  )
  expect_equal(interval, "day")

  expect_warning(
    get_time_interval(
      df_groups,
      time = "time",
      unit = "group",
      area = "group"
    ),
    "will be used"
  )
})

test_that("get_time_interval detects monthly data correctly", {
  df_monthly <- data.frame(
    time = as.Date(c("2021-01-01", "2021-02-01", "2021-03-01"))
  )
  interval <- get_time_interval(df_monthly, time = "time")
  expect_equal(interval, "month")
})

test_that("get_time_interval detects yearly data correctly", {
  df_yearly <- data.frame(
    time = as.Date(c("2019-01-01", "2020-01-01", "2021-01-01"))
  )
  interval <- get_time_interval(df_yearly, time = "time")
  expect_equal(interval, "year")
})

test_that("get_time_interval returns 'unknown' for irregular intervals", {
  df_irregular <- data.frame(
    time = as.Date(c("2021-01-01", "2021-01-04", "2021-01-10"))
  )
  interval <- get_time_interval(df_irregular, time = "time")
  expect_equal(interval, "unknown")
})

test_that("get_time_interval errors when 'data' or 'time' is missing", {
  df <- data.frame(time = as.Date(c("2021-01-01", "2021-01-02")))

  expect_error(
    get_time_interval(time = "time"),
    "'data' and 'time' must be provided"
  )
  expect_error(
    get_time_interval(df),
    "'data' and 'time' must be provided"
  )
})

test_that("get_time_interval errors when 'data' is not a data.frame", {
  expect_error(
    get_time_interval(c("2021-01-01", "2021-01-02"), time = "time"),
    "'data' must be a data.frame"
  )
})

test_that("get_time_interval errors when 'data' has fewer than two rows", {
  df_single <- data.frame(time = as.Date("2021-01-01"))

  expect_error(
    get_time_interval(df_single, time = "time"),
    "'data' must have at least two rows"
  )
})

test_that("get_time_interval errors when 'time' column is not found", {
  df <- data.frame(time = as.Date(c("2021-01-01", "2021-01-02")))

  expect_error(
    get_time_interval(df, time = "nonexistent_col"),
    "Time column nonexistent_col not found"
  )
})

test_that("get_time_interval errors when 'unit' column is not found", {
  df <- data.frame(time = as.Date(c("2021-01-01", "2021-01-02")))

  expect_error(
    get_time_interval(df, time = "time", unit = "nonexistent_unit"),
    "The variable specified in 'unit' can't be found"
  )
})

test_that("get_time_interval errors on duplicated time within the same unit", {
  df_dup <- data.frame(
    group = c("A", "A", "B", "B"),
    time = as.Date(c("2021-01-01", "2021-01-01", "2021-01-01", "2021-01-02"))
  )

  expect_error(
    get_time_interval(df_dup, time = "time", unit = "group"),
    "Duplicated time units detected"
  )
})

test_that("get_time_interval errors when a unit has fewer than two time points", {
  df_groups <- data.frame(
    group = c("A", "B", "B"),
    time = as.Date(c("2021-06-15", "2021-01-01", "2021-01-08"))
  )

  expect_error(
    get_time_interval(df_groups, time = "time", unit = "group"),
    "Each unit must have at least two time points"
  )
})

test_that("get_time_interval errors on invalid date format", {
  # The second value uses "/" as separator, which as.Date() cannot parse
  # against the default "yyyy-mm-dd" format and silently turns into NA.
  df_invalid <- data.frame(time = c("2021-01-01", "2021/02/01"))

  expect_error(
    get_time_interval(df_invalid, time = "time"),
    "NA detected"
  )
})
