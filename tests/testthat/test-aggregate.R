# Tests for aggregate_cov ----

test_that("'data' should be a data.frame", {
  expect_error(
    aggregate_cov(data = NULL, var = "cases", time = "date"),
    "'data' should be a data.frame"
  )
})

test_that("'time' and/or 'var' not found in the data", {
  data <- data.frame(region = c("A", "B"), cases = c(10, 20))
  expect_error(
    aggregate_cov(data = data, var = "cases", time = "date"),
    "'time' and/or 'var' not found in the data"
  )
})

test_that("'var' should be numeric", {
  data <- data.frame(
    date = as.Date(c("2025-01-01", "2025-01-02")),
    cases = c("ten", "twenty")
  )
  expect_error(
    aggregate_cov(data = data, var = "cases", time = "date"),
    "'var' should be numeric"
  )
})


test_that("'aggregate_time' should be valid", {
  data <- data.frame(date = as.Date("2025-01-01"), cases = 10)
  expect_error(
    aggregate_cov(
      data = data,
      var = "cases",
      time = "date",
      aggregate_time = "quarter"
    ),
    "'aggregate_time' can be 'week','month', or 'year'"
  )
})

test_that("'aggregate_space_fun' should be valid", {
  data <- data.frame(
    date = as.Date("2025-01-01"),
    cases = 10,
    unit = "c",
    region = "a"
  )
  expect_error(
    aggregate_cov(
      data = data,
      var = "cases",
      time = "date",
      unit = "unit",
      aggregate_space = "region",
      aggregate_space_fun = "max"
    ),
    "aggregate_space_fun can be 'sum', 'mean', or 'median'"
  )
})

test_that("'aggregate_time_fun' should be valid", {
  data <- data.frame(date = as.Date("2025-01-01"), cases = 10)
  expect_error(
    aggregate_cov(
      data = data,
      var = "cases",
      time = "date",
      aggregate_time = "month",
      aggregate_time_fun = "mode"
    ),
    "aggregate_time_fun can be 'sum', 'mean', or 'median'"
  )
})

test_that("'Date' should be in 'yyyy-mm-dd' format", {
  data <- data.frame(date = c("2025-18-02", "2025-19-02"), cases = c(10, 15))
  expect_error(
    aggregate_cov(data = data, var = "cases", time = "date"),
    "'Date' should be in 'yyyy-mm-dd' format"
  )
})

test_that("aggregate_cov errors when 'unit' column doesn't exist", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    covar = c(1, 2)
  )
  expect_error(
    aggregate_cov(
      data = data,
      var = "covar",
      time = "date",
      unit = "nonexistent",
      aggregate_time = "year"
    ),
    "'unit' not found in the data"
  )
})

test_that("aggregate_cov errors when no aggregation is requested", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    covar = c(1, 2)
  )
  expect_error(
    aggregate_cov(data = data, var = "covar", time = "date"),
    "Either 'aggregate_space' or 'aggregate_time' must be not NULL"
  )
})

test_that("aggregate_cov errors when 'aggregate_space' lacks 'unit'", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-01", "2021-01-02", "2021-01-02")),
    micro_area = c("A", "B", "A", "B"),
    macro_area = c("Z", "Z", "Z", "Z"),
    covar = c(1, 2, 3, 4)
  )
  expect_error(
    aggregate_cov(
      data = data,
      var = "covar",
      time = "date",
      aggregate_space = "macro_area"
    ),
    "Please specify both 'aggregate_space' and 'unit'"
  )
})

test_that("aggregate_cov errors for unrecognized current data scale", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-11", "2021-01-21")),
    covar = c(1, 2, 3)
  )
  expect_error(
    aggregate_cov(
      data = data,
      var = "covar",
      time = "date",
      aggregate_time = "month"
    ),
    "Unrecognized current data scale"
  )
})

test_that("aggregate_cov errors when aggregating to a finer time scale", {
  data <- data.frame(
    date = seq.Date(
      as.Date("2021-01-01"),
      as.Date("2021-06-01"),
      by = "1 month"
    ),
    covar = 1
  )
  expect_error(
    aggregate_cov(
      data = data,
      var = "covar",
      time = "date",
      aggregate_time = "week"
    ),
    "Cannot aggregate from month data to week data"
  )
})

test_that("aggregate_cov returns numeric NA for insufficient time points", {
  data <- data.frame(
    date = seq.Date(as.Date("2021-01-01"), as.Date("2021-01-10"), by = "1 day"),
    covar = 1
  )
  out <- aggregate_cov(
    data = data,
    var = "covar",
    time = "date",
    aggregate_time = "month",
    aggregate_time_fun = "sum"
  )
  expect_equal(nrow(out), 1)
  expect_true(is.na(out$var))
  expect_type(out$var, "double")
})

test_that("aggregate_cov aggregates daily data to ISO week", {
  data <- data.frame(
    # Monday 2021-01-04 to Sunday 2021-01-10, ISO week 2021-01
    date = seq.Date(as.Date("2021-01-04"), as.Date("2021-01-10"), by = "1 day"),
    covar = 1
  )
  out <- aggregate_cov(
    data = data,
    var = "covar",
    time = "date",
    aggregate_time = "week",
    aggregate_time_fun = "sum"
  )
  expect_equal(nrow(out), 1)
  expect_equal(out$time, "2021-01")
  expect_equal(out$var, 7)
})

test_that("aggregate_cov basic mean over time (e.g. month)", {
  df <- data.frame(
    date = seq.Date(
      as.Date("2021-01-01"),
      as.Date("2021-01-31"),
      by = "1 day"
    ),
    covar = 1
  )
  out <- aggregate_cov(
    data = df,
    var = "covar",
    time = "date",
    aggregate_time = "month",
    aggregate_time_fun = "sum"
  )
  expect_equal(nrow(out), 1)
  expect_equal(sort(out$var), 31)
})

test_that("aggregate_cov multiple units, week to year", {
  df1 <- data.frame(
    date = seq.Date(
      as.Date("2021-01-01"),
      as.Date("2021-12-31"),
      by = "1 week"
    ),
    covar = 1,
    area = "A"
  )
  df2 <- data.frame(
    date = seq.Date(
      as.Date("2021-01-01"),
      as.Date("2021-12-31"),
      by = "1 week"
    ),
    covar = 1,
    area = "B"
  )
  out <- aggregate_cov(
    data = rbind(df1, df2),
    unit = "area",
    var = "covar",
    time = "date",
    aggregate_time = "year",
    aggregate_time_fun = "sum"
  )
  expect_equal(nrow(out), 2)
  expect_equal(sort(out$var), c(53, 53))
})

test_that("aggregate_cov sum over space, no time aggregation", {
  df <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-01", "2021-01-02", "2021-01-02")),
    micro_area = c("A", "B", "A", "B"),
    macro_area = c("Z", "Z", "Z", "Z"),
    covar = c(1, 2, 3, 4)
  )
  #Sum across dept
  out <- aggregate_cov(
    data = df,
    var = "covar",
    time = "date",
    unit = "micro_area", # original unit col
    aggregate_space = "macro_area",
    aggregate_space_fun = "sum",
    # no aggregate_time => results remain daily
    aggregate_time = NULL
  )
  # So for date=2021-01-01 => sum(1+2)=3
  # for date=2021-01-02 => sum(3+4)=7
  expect_equal(nrow(out), 2)
  expect_equal(out$var, c(3, 7))
})

test_that("aggregate_cov spatio-temporal aggregation", {
  df <- data.frame(
    date = as.Date(c(
      "2021-02-01",
      "2021-02-01",
      "2021-02-08",
      "2021-02-08",
      "2021-02-15",
      "2021-02-15",
      "2021-02-22",
      "2021-02-22"
    )),
    microarea = c("A", "B", "A", "B", "A", "B", "A", "B"),
    macroarea = c("Z", "Z", "Z", "Z", "Z", "Z", "Z", "Z"),
    covar = c(1, 4, 3, 2, 1, 2, 1, 5)
  )
  # Space: sum per date across microareas => 5, 5, 3, 6
  # Time: mean across the 4 weeks of February => 4.75
  out <- aggregate_cov(
    data = df,
    var = "covar",
    time = "date",
    unit = "microarea",
    aggregate_space = "macroarea",
    aggregate_space_fun = "sum",
    aggregate_time = "month",
    aggregate_time_fun = "mean"
  )
  expect_equal(nrow(out), 1)
  expect_equal(round(out$var, 3), 4.75)
})

test_that("aggregate_cov fails if var is not numeric", {
  df <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    covar = c("x", "y")
  )
  expect_error(
    aggregate_cov(df, var = "covar", time = "date"),
    "'var' should be numeric"
  )
})


# Tests for aggregate_cases ----
test_that("'data' should be a data.frame", {
  expect_error(
    aggregate_cases(data = NULL, cases = "cases", time = "time"),
    "'data' should be a data.frame"
  )
})

test_that("'time' and/or 'cases' should exist in data", {
  data <- data.frame(date = as.Date("2025-01-01"), counts = 10, pop = 1)
  expect_error(
    aggregate_cases(data = data, cases = "cases", time = "time", pop = "pop"),
    "'time', 'pop' or 'cases' not found in the data"
  )
})

test_that("'cases' should be numeric", {
  data <- data.frame(time = as.Date("2025-01-01"), cases = "ten", pop = 1)
  expect_error(
    aggregate_cases(data = data, cases = "cases", time = "time", pop = "pop"),
    "'cases' should be numeric"
  )
})

test_that("'aggregate_space' should exist in data", {
  data <- data.frame(
    time = as.Date("2025-01-01"),
    cases = 10,
    region = "A",
    pop = 1
  )
  expect_error(
    aggregate_cases(
      data = data,
      cases = "cases",
      time = "time",
      pop = "pop",
      unit = "region",
      aggregate_space = "nonexistent_column"
    ),
    "No column of the data matches the 'aggregate_space' argument"
  )
})

test_that("'aggregate_time' should be valid", {
  data <- data.frame(time = as.Date("2025-01-01"), cases = 10, pop = 1)
  expect_error(
    aggregate_cases(
      data = data,
      cases = "cases",
      time = "time",
      pop = "pop",
      aggregate_time = "daily"
    ),
    "'aggregate_time' can be 'week','month', or 'year'"
  )
})

test_that("'Date' should be in 'yyyy-mm-dd' format", {
  data <- data.frame(
    date = c("2025-18-02", "2025-19-02"),
    cases = c(10, 15),
    pop = 1
  )
  expect_error(
    aggregate_cases(data = data, cases = "cases", time = "date", pop = "pop"),
    "'Date' should be in 'yyyy-mm-dd' format"
  )
})

test_that("'pop' should be numeric", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    cases = c(1, 2),
    pop = c("a", "b")
  )
  expect_error(
    aggregate_cases(data = data, cases = "cases", pop = "pop", time = "date"),
    "'pop' should be numeric"
  )
})

test_that("'pop' not found in the data", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    cases = c(1, 2)
  )
  expect_error(
    aggregate_cases(data = data, cases = "cases", pop = "pop", time = "date"),
    "'time', 'pop' or 'cases' not found in the data"
  )
})

test_that("aggregate_cases errors when 'unit' column doesn't exist", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    cases = c(1, 2),
    pop = c(10, 20)
  )
  expect_error(
    aggregate_cases(
      data = data,
      cases = "cases",
      pop = "pop",
      time = "date",
      unit = "nonexistent",
      aggregate_time = "year"
    ),
    "'unit' not found in the data"
  )
})

test_that("aggregate_cases errors when no aggregation is requested", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02")),
    cases = c(1, 2),
    pop = c(10, 20)
  )
  expect_error(
    aggregate_cases(data = data, cases = "cases", pop = "pop", time = "date"),
    "Either 'aggregate_space' or 'aggregate_time' must be not NULL"
  )
})

test_that("aggregate_cases errors when 'aggregate_space' lacks 'unit'", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-01", "2021-01-02", "2021-01-02")),
    micro_area = c("A", "B", "A", "B"),
    macro_area = c("Z", "Z", "Z", "Z"),
    cases = c(1, 2, 3, 4),
    pop = c(10, 20, 30, 40)
  )
  expect_error(
    aggregate_cases(
      data = data,
      cases = "cases",
      pop = "pop",
      time = "date",
      aggregate_space = "macro_area"
    ),
    "Please specify both 'aggregate_space' and 'unit'"
  )
})

test_that("aggregate_cases errors for unrecognized current data scale", {
  data <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-11", "2021-01-21")),
    cases = c(1, 2, 3),
    pop = c(10, 20, 30)
  )
  expect_error(
    aggregate_cases(
      data = data,
      cases = "cases",
      pop = "pop",
      time = "date",
      aggregate_time = "month"
    ),
    "Unrecognized current data scale"
  )
})

test_that("aggregate_cases errors when aggregating to a finer time scale", {
  data <- data.frame(
    date = seq.Date(
      as.Date("2021-01-01"),
      as.Date("2021-06-01"),
      by = "1 month"
    ),
    cases = 1,
    pop = 100
  )
  expect_error(
    aggregate_cases(
      data = data,
      cases = "cases",
      pop = "pop",
      time = "date",
      aggregate_time = "week"
    ),
    "Cannot aggregate from month data to week data"
  )
})

test_that("aggregate_cases returns numeric NA for insufficient time points", {
  data <- data.frame(
    date = seq.Date(as.Date("2021-01-01"), as.Date("2021-01-10"), by = "1 day"),
    cases = 1,
    pop = 100
  )
  out <- aggregate_cases(
    data = data,
    cases = "cases",
    pop = "pop",
    time = "date",
    aggregate_time = "month"
  )
  expect_equal(nrow(out), 1)
  expect_true(is.na(out$cases))
  expect_type(out$cases, "double")
})

test_that("aggregate_cases aggregates daily data to ISO week", {
  data <- data.frame(
    # Monday 2021-01-04 to Sunday 2021-01-10, ISO week 2021-01
    date = seq.Date(as.Date("2021-01-04"), as.Date("2021-01-10"), by = "1 day"),
    cases = 1,
    pop = 100
  )
  out <- aggregate_cases(
    data = data,
    cases = "cases",
    pop = "pop",
    time = "date",
    aggregate_time = "week"
  )
  expect_equal(nrow(out), 1)
  expect_equal(out$time, "2021-01")
  expect_equal(out$cases, 7)
  expect_equal(out$pop, 100)
})

## old code
test_that("aggregate_cases sums  'cases' and  sum 'pop' across space", {
  df <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-01", "2021-01-02", "2021-01-02")),
    microarea = c("A", "B", "A", "B"),
    macroarea = c("Z", "Z", "Z", "Z"),
    cases = c(10, 20, 30, 40),
    pop = c(100, 200, 100, 200),
    pt = 100000
  )
  # sum(cases) per date, average(pop) per date if we do no time aggregation
  out <- aggregate_cases(
    data = df,
    cases = "cases",
    pop = "pop",
    time = "date",
    unit = "microarea",
    aggregate_space = "macroarea"
  )
  # For 2021-01-01 => sum(10+20)=30, pop= sum(100,200)=300
  # For 2021-01-02 => sum(30+40)=70, pop= sum(100,200)=300
  expect_equal(nrow(out), 2)
  expect_equal(out$cases, c(30, 70))
  expect_equal(out$pop, c(300, 300))
  # inc = (cases / pop) * pt (default pt = 100000)

  expect_equal(round(out$inc, 2), c(10000, 23333.33))
})

test_that("aggregate_cases time only (sums 'cases' averages 'pop')", {
  df <- data.frame(
    date = as.Date(c("2021-02-01", "2021-02-08", "2021-02-15", "2021-02-22")),
    region = c("Z", "Z", "Z", "Z"),
    cases = c(1, 3, 2, 1),
    pop = c(100, 100, 100, 100)
  )
  # We do not specify 'aggregate_space', so no spatial aggregation
  # We'll aggregate by 'month' in time
  out <- aggregate_cases(
    data = df,
    cases = "cases",
    pop = "pop",
    time = "date",
    unit = "region",
    aggregate_time = "month"
  )
  # Expected:
  # For February 2021 => sum(cases) = 1 + 3 + 2 + 1 = 7, average(pop) = 100
  # inc => (cases / pop) * pt => c((7/100)*100000) => c(7000)

  # There should be 2 rows: one for 2021-01 and one for 2021-02
  expect_equal(nrow(out), 1)

  # Sort by time if needed, or match exactly
  expect_equal(out$cases, c(7))
  expect_equal(out$pop, c(100))
  expect_equal(out$inc, c(7000))
})


test_that("aggregate_cases spatio-temporal", {
  # sums 'cases' across space and time, avg pop
  df <- data.frame(
    date = as.Date(c(
      "2021-02-01",
      "2021-02-01",
      "2021-02-08",
      "2021-02-08",
      "2021-02-15",
      "2021-02-15",
      "2021-02-22",
      "2021-02-22"
    )),
    microarea = c("A", "B", "A", "B", "A", "B", "A", "B"),
    macroarea = c("Z", "Z", "Z", "Z", "Z", "Z", "Z", "Z"),
    cases = c(1, 4, 3, 2, 1, 2, 1, 5),
    pop = c(100, 200, 100, 200, 100, 200, 100, 200)
  )
  # We want to aggregate both in space (macroarea) and time (month).
  # => For each month, sum the cases and sum the pop across all microareas
  out <- aggregate_cases(
    data = df,
    cases = "cases",
    pop = "pop",
    time = "date",
    unit = "microarea", # your "finest" unit
    aggregate_space = "macroarea", # aggregated variable
    aggregate_time = "month" # temporal aggregation
  )

  #  February 2021:
  #   Cases => sum() = 19
  #   Pop   => sum for the two areas (100+200) and averaged across times (300)
  # inc => (cases / pop)
  #   Fev inc => 19/300 = 0.063

  expect_equal(nrow(out), 1)

  # Cases
  expect_equal(sort(out$cases), c(19))

  # Pop
  expect_equal(out$pop, c(300))

  # Inc
  # Check approximate decimal
  expect_equal(round(out$inc, 3), c(6333.333))
})

# Tests for 'area' soft-deprecation ----
test_that("aggregate_cov soft-deprecates 'area' in favor of 'unit'", {
  df <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02", "2021-01-03", "2021-01-04")),
    region = c("A", "A", "B", "B"),
    covar = c(1, 2, 3, 4)
  )

  expect_message(
    out_area <- aggregate_cov(
      data = df,
      var = "covar",
      time = "date",
      area = "region",
      aggregate_time = "year"
    ),
    "deprecated"
  )
  out_unit <- aggregate_cov(
    data = df,
    var = "covar",
    time = "date",
    unit = "region",
    aggregate_time = "year"
  )
  expect_equal(out_area, out_unit)

  expect_warning(
    aggregate_cov(
      data = df,
      var = "covar",
      time = "date",
      unit = "region",
      area = "region",
      aggregate_time = "year"
    ),
    "will be used"
  )
})

test_that("aggregate_cases soft-deprecates 'area' in favor of 'unit'", {
  df <- data.frame(
    date = as.Date(c("2021-01-01", "2021-01-02", "2021-01-03", "2021-01-04")),
    region = c("A", "A", "B", "B"),
    cases = c(10, 20, 30, 40),
    pop = c(100, 200, 300, 400)
  )

  expect_message(
    out_area <- aggregate_cases(
      data = df,
      cases = "cases",
      pop = "pop",
      time = "date",
      area = "region",
      aggregate_time = "year"
    ),
    "deprecated"
  )
  out_unit <- aggregate_cases(
    data = df,
    cases = "cases",
    pop = "pop",
    time = "date",
    unit = "region",
    aggregate_time = "year"
  )
  expect_equal(out_area, out_unit)

  expect_warning(
    aggregate_cases(
      data = df,
      cases = "cases",
      pop = "pop",
      time = "date",
      unit = "region",
      area = "region",
      aggregate_time = "year"
    ),
    "will be used"
  )
})
