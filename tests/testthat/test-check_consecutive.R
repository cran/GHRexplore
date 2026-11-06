# Tests for check_consecutive ----
test_that("check_consecutive identifies consecutive daily data (no unit)", {
  df_daily <- data.frame(
    time = c("2021-01-01", "2021-01-02", "2021-01-03")
  )
  # All consecutive daily intervals
  expect_true(check_consecutive(df_daily, time = "time"))
})

test_that("check_consecutive returns FALSE if daily data is missing a date", {
  # Skipping 2021-01-02
  df_skip <- data.frame(
    time = c("2021-01-01", "2021-01-03")
  )
  # Not consecutive
  expect_warning(
    check_consecutive(df_skip, time = "time"),
    "Some intervals between consecutive time points"
  )
})

test_that("check_consecutive works with multiple units", {
  df_group <- data.frame(
    group = c("A", "A", "B", "B"),
    time = as.Date(c("2021-01-01", "2021-01-02", "2021-01-01", "2021-01-02"))
  )
  # Both A and B are consecutive daily
  expect_true(check_consecutive(df_group, time = "time", unit = "group"))
})

test_that("check_consecutive error if time duplicates and no unit", {
  df_dup <- data.frame(
    time = as.Date(c("2021-01-01", "2021-01-01"))
  )
  expect_error(
    check_consecutive(df_dup, time = "time"),
    "Duplicated time units detected"
  )
})

test_that("check_consecutive soft-deprecates 'area' in favor of 'unit'", {
  df_group <- data.frame(
    group = c("A", "A", "B", "B"),
    time = as.Date(c("2021-01-01", "2021-01-02", "2021-01-01", "2021-01-02"))
  )
  expect_message(
    result <- check_consecutive(df_group, time = "time", area = "group"),
    "deprecated"
  )
  expect_true(result)

  expect_warning(
    check_consecutive(
      df_group,
      time = "time",
      unit = "group",
      area = "group"
    ),
    "will be used"
  )
})

test_that("check_consecutive throws an error when strict = TRUE", {
  df_strict <- data.frame(time = c("2021-01-01", "2021-01-02", "2021-01-04"))
  expect_error(
    check_consecutive(df_strict, time = "time", strict = TRUE),
    "Some intervals between consecutive time points"
  )
})

test_that("check_consecutive warns with an 'unknown' interval it can't classify", {
  # 2-day spacing doesn't match day/week/month/year
  df_unknown <- data.frame(
    time = as.Date(c("2021-01-01", "2021-01-03", "2021-01-05"))
  )
  expect_warning(
    result <- check_consecutive(df_unknown, time = "time"),
    "unknown"
  )
  expect_false(result)
})

test_that("check_consecutive errors on a data.frame with fewer than two rows", {
  df_single <- data.frame(time = as.Date("2021-01-01"))
  expect_error(
    check_consecutive(df_single, time = "time"),
    "at least two rows"
  )
})

test_that("check_consecutive catches duplicates that differ in date format", {
  df_fmt <- data.frame(time = c("2021-01-01", "2021-1-1", "2021-01-02"))
  expect_error(
    check_consecutive(df_fmt, time = "time"),
    "Duplicated time units detected"
  )
})

test_that("check_consecutive works regardless of input row order", {
  df_unsorted <- data.frame(
    time = as.Date(c("2021-01-03", "2021-01-01", "2021-01-02"))
  )
  expect_true(check_consecutive(df_unsorted, time = "time"))
})

test_that("check_consecutive errors if 'unit' column is not found in 'data'", {
  df_nounit <- data.frame(time = as.Date(c("2021-01-01", "2021-01-02")))
  expect_error(
    check_consecutive(df_nounit, time = "time", unit = "group"),
    "can't be found in 'data'"
  )
})
