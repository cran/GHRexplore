# Test case: Missing 'data' argument
test_that("Error when 'data' is missing", {
  expect_error(
    plot_timeseries(time = "date"),
    "Error: Missing required argument 'data'"
  )
})

# Test case: 'data' is not a data.frame
test_that("'data' should be a data.frame", {
  expect_error(
    plot_timeseries(data = list(a = 1), time = "date"),
    "'data' should be a data.frame"
  )
})

# Test case: Missing 'time' argument
test_that("Error when 'time' is missing", {
  data <- data.frame(a = 1:5)
  expect_error(
    plot_timeseries(data = data, var = "a"),
    "Error: Missing required argument 'time'"
  )
})

# Test case: 'time' missing in input
test_that("'time' argument missing", {
  data <- data.frame(time = as.Date("2025-02-18"), a = 10)
  expect_error(
    plot_timeseries(data = data, var = "a"),
    "Error: Missing required argument 'time'"
  )
})

# Test case: Invalid 'time' format
test_that("'Date' format is invalid", {
  data <- data.frame(time = c("2025-18-02", "2025-19-02"), a = 10)
  expect_error(
    plot_timeseries(data = data, var = "a", time = "time"),
    "'Date' should be in 'yyyy-mm-dd' format"
  )
})

# Test case: Missing 'var' argument
test_that("Error when 'var' is missing", {
  data <- data.frame(time = as.Date("2025-01-01"), a = 1)
  expect_error(
    plot_timeseries(data = data, time = time),
    "Error: Missing required argument 'var'"
  )
})

# Test case: Check if 'unit' exists in data
test_that("No column matches the 'unit' argument", {
  data <- data.frame(time = as.Date("2025-01-01"), a = 1)
  expect_error(
    plot_timeseries(data = data, time = "time", unit = "region", var = "a"),
    "No column of the data matches the 'unit' argument"
  )
})

# Test case: 'aggregate_space' is invalid if specified
test_that("No column matches the 'aggregate_space' argument", {
  data <- data.frame(time = as.Date("2025-01-01"), a = 1)
  expect_error(
    plot_timeseries(
      data = data,
      time = "time",
      var = "a",
      aggregate_space = "region"
    ),
    "No column of the data match the 'aggregate_space' argument"
  )
})

test_that("incorrect type", {
  data <- data.frame(time = as.Date("2025-01-01"), cases = 1)
  expect_error(
    plot_timeseries(
      data = data,
      var = "cases",
      time = "time",
      type = "invalid"
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )
})

# Test case: 'aggregate_time' has invalid value
test_that("'aggregate_time' can be 'week','month',year'", {
  data <- data.frame(time = as.Date("2025-01-01"), a = 1)
  expect_error(
    plot_timeseries(
      data = data,
      time = "time",
      aggregate_time = "day",
      var = "a"
    ),
    "'aggregate_time' can be 'week','month', or 'year'"
  )
})

# Test case: 'aggregate_space_fun' has invalid function
test_that("aggregate_space_fun can be 'sum', 'mean', 'median'", {
  data <- data.frame(time = as.Date("2025-01-01"), cases = 10, region = "a")
  # Test that invalid aggregate_space_fun throws the expected error
  expect_error(
    plot_timeseries(
      data = data,
      var = "cases",
      time = "time",
      unit = "region",
      aggregate_space = "region",
      aggregate_space_fun = "max"
    ),
    "aggregate_space_fun can be 'sum', 'mean', or 'median'"
  )
})


# Test case: 'aggregate_time_fun' has invalid function
test_that("aggregate_time_fun can be 'sum', 'mean', 'median'", {
  data <- data.frame(date = as.Date("2025-01-01"), cases = 10)
  expect_error(
    plot_timeseries(
      data = data,
      var = "cases",
      time = "date",
      aggregate_time = "month",
      aggregate_time_fun = "max"
    ),
    "aggregate_time_fun can be 'sum', 'mean', or 'median'"
  )
})

# Test case: 'transform' has invalid function
test_that("valid transform", {
  data <- data.frame(date = as.Date("2025-01-01"), cases = 10)
  expect_error(
    plot_timeseries(
      data = data,
      var = "cases",
      time = "date",
      aggregate_time = "month",
      transform = "wrong"
    ),
    "Invalid transform."
  )
})

# Test case: 'facet' and 'highlight' cannot be specified together
test_that("'facet' and 'highlight' cannot be specified together", {
  data <- data.frame(time = as.Date("2025-01-01"), a = 1)
  expect_error(
    plot_timeseries(
      data = data,
      time = "time",
      var = "a",
      facet = TRUE,
      highlight = "a"
    ),
    "'facet' and 'highlight' cannot be specified together"
  )
})

# Test case: Missing values in 'var'
test_that("Missing values in 'var'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03")),
    a = c(1, NA, 3)
  )
  # Match only the warning related to missing values in 'cases', ignore others.
  expect_warning(
    plot_timeseries(data = data, time = "time", var = "a"),
    "Missing values found in the ' a ' column",
    fixed = TRUE # Use fixed = TRUE for exact matching
  )
})

test_that("Missing values in 'var'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03")),
    cases = c(1, NA, 3)
  )
  # Match only the warning related to missing values in 'cases', ignore others.
  expect_warning(
    plot_timeseries(data = data, var = "cases", time = "time"),
    "Missing values found in the ' cases ' column",
    fixed = TRUE # Use fixed = TRUE for exact matching
  )
})


# Option 1. If the variable to be plotted is a covariate ----

# Test case: 'var' is not a column in the data
test_that("Error when 'var' is not found in the data", {
  data <- data.frame(time = as.Date("2025-01-01"), value = 5)

  expect_error(
    plot_timeseries(data, var = "missing_var", time = "time"),
    "No column of the data matches the 'var' argument"
  )
})

# Test case: 'var' is not numeric
test_that("'var' should be numeric", {
  data <- data.frame(time = as.Date("2025-01-01"), value = "non-numeric")

  expect_error(
    plot_timeseries(data, var = "value", time = "time"),
    "'var' should be numeric"
  )
})

# Test case: Duplicated time units detected in a single time series
test_that("Duplicated time units in a single time series", {
  data <- data.frame(time = as.Date(c("2025-01-01", "2025-01-01")), value = 5)

  expect_error(
    plot_timeseries(data, var = "value", time = "time"),
    "Duplicated time units detected. If the data contains"
  )
})

# Test case: Duplicated time units within the same area
test_that("Duplicated time units detected within the same 'unit'", {
  data <- data.frame(
    time = rep(as.Date("2025-01-01"), 2),
    value = 5,
    area = c("Area1", "Area1")
  )

  expect_error(
    plot_timeseries(data, var = "value", time = "time", unit = "area"),
    "Duplicated time units detected. Ensure "
  )
})

# Test case: Correct plot for a single time series (no unit)
test_that("Correct plot for single time series", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02")),
    value = c(5, 6)
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    facet = FALSE
  )

  expect_s3_class(plot_result, "gg") # Ensure it's a ggplot object
})

# Warning when there are more than 15 areas and highlight is not specified
test_that("Warning when more than 15 units without highlight", {
  data <- data.frame(
    time = rep(as.Date(c("2025-01-01", "2025-01-02")), times = 20),
    value = 5,
    area = rep(letters[1:20], each = 2)
  )

  expect_warning(
    plot_timeseries(data, var = "value", time = "time", unit = "area"),
    "More than 15 time series detected. Try 'highlight' or 'aggregate_space'?"
  )
})


# Test case: Correct handling of aggregation for multiple time series
test_that("Correct handling of aggregation", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    value = c(1, 2, 2, 1),
    area = rep(1:2, each = 2)
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area",
    aggregate_space = "area"
  )

  expect_s3_class(plot_result, "gg") # Ensure it's a ggplot object
})


# Test case: Test for free y-axis scaling if free_y_scale is TRUE
test_that("Free y-axis scaling when free_y_scale is TRUE", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    value = c(1, 2, 3, 1),
    area = rep(1:2, each = 2)
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area",
    facet = TRUE,
    free_y_scale = TRUE
  )

  expect_s3_class(plot_result, "gg") # Ensure it's a ggplot object

  # Extract the plot's scales using ggplot_build
  plot_build <- ggplot2::ggplot_build(plot_result)

  # Check if the facet_wrap facet has 'scales = "free_y"'
  facet_info <- plot_build$layout$facet$params
  expect_true(facet_info$free$y == "TRUE")
})

# Test case: Check for plot title generation logic
test_that("Correct title generation", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    value = c(1, 2, 3, 1),
    area = rep(1:2, each = 2)
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area",
    title = "Custom Title"
  )
  expect_equal(plot_result$labels$title, "Custom Title")

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area"
  )
  expect_equal(plot_result$labels$title, NULL)
})

# Test case: Correct handling of different time aggregation - week
test_that("Correct time aggregation handling", {
  data <- data.frame(
    time = as.Date(c(
      "2021-01-05",
      "2021-01-06",
      "2021-01-07",
      "2021-01-08",
      "2021-01-09",
      "2021-01-10",
      "2021-01-11"
    )),
    var = 1
  )
  plot_result_week <- plot_timeseries(
    data,
    var = "var",
    time = "time",
    aggregate_time = "week"
  )
  expect_equal(
    as.Date(c("2021-01-04", "2021-01-11")),
    plot_result_week$data$time
  )
})

# Test case: Correct handling of different time aggregation - month
test_that("Correct time aggregation handling", {
  data <- data.frame(
    time = seq.Date(as.Date("2021-01-01"), as.Date("2021-02-28"), "week"),
    var = 1
  )
  plot_result_month <- plot_timeseries(
    data,
    var = "var",
    time = "time",
    aggregate_time = "month"
  )
  expect_equal(
    as.Date(c("2021-01-01", "2021-02-01")),
    plot_result_month$data$time
  )
})

# Test case: Highlight functionality for units
test_that("Highlight functionality for units", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    value = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area",
    highlight = "a"
  )

  expect_s3_class(plot_result, "gg") # Ensure it's a ggplot object

  # Extract the plot's scales using ggplot_build
  plot_build <- ggplot2::ggplot_build(plot_result)

  # Check if the color 'red' is found in the computed geometry of layer 2
  green_line_found <- "#168C81" %in%
    plot_build$plot$layers[[2]]$computed_geom_params$colour

  # Expect that the red line is found
  expect_true(green_line_found)

  # Warning if highlight and a color palette
  expect_message(
    plot_timeseries(
      data,
      var = "value",
      time = "time",
      unit = "area",
      highlight = "a",
      palette = "IDE1"
    ),
    "A color ramp was selected for highlight. "
  )
})


# Test case: facet = TRUE for multiple units
test_that("Correct handling for facet = TRUE", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    value = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area",
    facet = TRUE
  )

  # Extract the plot's scales using ggplot_build
  plot_build <- ggplot2::ggplot_build(plot_result)

  facet_info <- plot_build$layout$facet$params$facets

  # Check if facets are present in the plot
  expect_true(!is.null(facet_info), "Facets should be present in the plot")
})


# Option 2. If the variable to be plotted is cases ----
test_that("Error when 'var' (cases) is missing or incorrect", {
  # Create a mock dataframe with no 'cases' column
  data <- data.frame(time = as.Date("2022-01-01"), pop = 1000)

  # Expect an error when 'cases' argument is missing
  expect_error(
    plot_timeseries(data = data, time = "time", type = "counts", var = "cases"),
    "No column of the data matches the 'var' argument"
  )

  # Create a mock dataframe with 'cases' as a non-numeric column
  data <- data.frame(
    time = as.Date("2022-01-01"),
    cases = "non_numeric",
    pop = 1000
  )

  # Expect an error when 'cases' is not numeric
  expect_error(
    plot_timeseries(
      data = data,
      time = "time",
      var = "cases",
      pop = "pop",
      type = "counts"
    ),
    "'var' should be numeric"
  )
})


test_that("Error when 'pop' is missing for 'incidence'", {
  data <- data.frame(time = as.Date("2022-01-01"), cases = 100)

  # Expect error when 'pop' is missing for 'incidence' type
  expect_error(
    plot_timeseries(data = data, time = "time", var = "cases", type = "inc"),
    "pop' required if type = 'inc'"
  )
})


test_that("Duplicated time units are present in single time series", {
  data <- data.frame(
    time = as.Date(c("2022-01-01", "2022-01-01")),
    cases = c(100, 150),
    pop = c(1000, 1000)
  )

  # Expect error when duplicated time units are detected
  expect_error(
    plot_timeseries(
      data = data,
      time = "time",
      var = "cases",
      type = "counts",
      pop = "pop"
    ),
    "Duplicated time units detected"
  )
})


test_that("Error when 'unit' column is missing", {
  data <- data.frame(time = as.Date("2022-01-01"), cases = 100, pop = 1000)

  # Expect error when unit is specified but column doesn't exist
  expect_error(
    plot_timeseries(
      data = data,
      time = "time",
      var = "cases",
      pop = "pop",
      unit = "area",
      type = "counts"
    ),
    "No column of the data matches the 'unit' argument"
  )
})


test_that("Correct time aggregation based on 'aggregate_time' - month", {
  data <- data.frame(
    time = seq.Date(as.Date("2021-01-01"), as.Date("2021-02-28"), "week"),
    cases = 1,
    pop = 100
  )

  # Test for monthly aggregation
  result <- plot_timeseries(
    data = data,
    time = "time",
    var = "cases",
    pop = "pop",
    aggregate_time = "month",
    type = "counts"
  )
  expect_equal(length(unique(result$data$time)), 2)
})


test_that("Correct time aggregation based on 'aggregate_time' - week", {
  data <- data.frame(
    time = as.Date(c(
      "2021-01-04",
      "2021-01-05",
      "2021-01-06",
      "2021-01-07",
      "2021-01-08",
      "2021-01-09",
      "2021-01-10",
      "2021-01-11"
    )),
    cases = rep(1:2, each = 2),
    pop = rep(1000, 8)
  )

  result <- plot_timeseries(
    data,
    var = "cases",
    type = "counts",
    pop = "pop",
    time = "time",
    aggregate_time = "week"
  )

  expect_equal(length(unique(result$data$time)), 2)
})

test_that("facets adjust properly based on unit", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    cases = c(1, 2, 3, 1),
    pop = c(1000, 1000, 1000, 1000),
    area = rep(letters[1:2], each = 2)
  )

  result <- plot_timeseries(
    data = data,
    time = "time",
    var = "cases",
    unit = "area",
    type = "counts",
    facet = TRUE
  )

  # Extract the plot's scales using ggplot_build
  plot_build <- ggplot2::ggplot_build(result)

  facet_info <- plot_build$layout$facet$params$facets

  # Check if facets are present in the plot
  expect_true(!is.null(facet_info), "Facets should be present in the plot")
})


test_that("Correct plot type is returned for 'counts' and 'incidence'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    cases = c(1, 2, 3, 1),
    pop = c(1000, 1000, 1000, 1000),
    area = rep(letters[1:2], each = 2)
  )

  result <- plot_timeseries(
    data = data,
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    type = "counts"
  )
  expect_true("gg" %in% class(result)) # Should return a ggplot object

  result <- plot_timeseries(
    data = data,
    time = "time",
    var = "cases",
    pop = "pop",
    type = "inc",
    unit = "area"
  )
  expect_true("gg" %in% class(result)) # Should return a ggplot object

  result <- plot_timeseries(
    data = data,
    time = "time",
    var = "cases",
    pop = "pop",
    type = "inc",
    unit = "area",
    transform = "sqrt"
  )
  expect_true("gg" %in% class(result)) # Should return a ggplot object

  result <- plot_timeseries(
    data = data,
    time = "time",
    var = "cases",
    pop = "pop",
    type = "inc",
    unit = "area",
    transform = "log10p1"
  )
  expect_true("gg" %in% class(result)) # Should return a ggplot object
})

test_that("Palette message when there is no grouping", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03", "2025-01-04")),
    cases = c(1, 2, 3, 1),
    pop = c(1000, 1000, 1000, 1000),
    area = rep(letters[1:2], each = 2)
  )
  expect_message(
    plot_timeseries(
      data = data,
      time = "time",
      var = "cases",
      pop = "pop",
      type = "counts",
      palette = "IDE1"
    ),
    paste0(
      "A color ramp was selected for a single time series. ",
      "Please select a single color to have more control."
    )
  )

  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    cases = c(1, 2, 3, 1),
    pop = c(1000, 1000, 1000, 1000),
    area = rep(letters[1:2], each = 2)
  )
  expect_message(
    plot_timeseries(
      data = data,
      time = "time",
      var = "cases",
      pop = "pop",
      type = "counts",
      unit = "area",
      facet = TRUE,
      palette = "IDE1"
    ),
    paste0(
      "A color ramp was selected for a single time series. ",
      "Please select a single color to have more control."
    )
  )
})

test_that("plot_timeseries soft-deprecates 'area' in favor of 'unit'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    value = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  expect_message(
    plot_timeseries(data, var = "value", time = "time", area = "area"),
    "deprecated"
  )
  expect_warning(
    plot_timeseries(
      data,
      var = "value",
      time = "time",
      unit = "area",
      area = "area"
    ),
    "will be used"
  )
})

# Test case: multi-unit palette must be applied even when units don't share
# the same time points (regression test: previously relied on duplicated
# time values as a proxy for "multiple units", which missed this case).
test_that("Correct palette applied for multiple units with non-overlapping times", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-03-01", "2025-03-02")),
    value = c(1, 2, 3, 4),
    area = c("a", "a", "b", "b")
  )

  plot_result <- plot_timeseries(
    data,
    var = "value",
    time = "time",
    unit = "area"
  )
  plot_build <- ggplot2::ggplot_build(plot_result)

  expect_setequal(
    unique(plot_build$data[[1]]$colour),
    GHR_palette("IDE2", 2)(2)
  )
})

# Test case: 'aggregate_time' = "year"
test_that("Correct time aggregation handling - year", {
  data <- data.frame(
    time = seq.Date(as.Date("2019-01-01"), as.Date("2021-12-31"), "month"),
    var = 1
  )
  plot_result_year <- plot_timeseries(
    data,
    var = "var",
    time = "time",
    aggregate_time = "year"
  )
  expect_equal(
    as.Date(c("2019-01-01", "2020-01-01", "2021-01-01")),
    plot_result_year$data$time
  )
})

# Test case: incidence for a single time series (no 'unit')
test_that("Correct handling of incidence for a single time series (no 'unit')", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03")),
    cases = c(1, 2, 3),
    pop = c(1000, 1000, 1000)
  )

  result <- plot_timeseries(
    data,
    var = "cases",
    time = "time",
    type = "inc",
    pop = "pop"
  )

  expect_s3_class(result, "gg")
  expect_equal(result$data$plot_var, (data$cases / data$pop) * 100000)
})

# Test case: 'log10p1' transform is restricted to counts/incidence
test_that("log10p1 transform is not allowed for covariates", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03")),
    value = c(1, 2, 3)
  )
  expect_error(
    plot_timeseries(
      data,
      var = "value",
      time = "time",
      type = "cov",
      transform = "log10p1"
    ),
    "Transform log10p1 is only available for case counts and incidence rates."
  )
})

# Test case: custom and default axis labels
test_that("Custom and default axis labels", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03")),
    cases = c(1, 2, 3),
    pop = c(1000, 1000, 1000)
  )

  # Custom xlab/ylab override the defaults
  plot_result <- plot_timeseries(
    data,
    var = "cases",
    time = "time",
    type = "counts",
    pop = "pop",
    xlab = "Custom x",
    ylab = "Custom y"
  )
  expect_equal(plot_result$labels$x, "Custom x")
  expect_equal(plot_result$labels$y, "Custom y")

  # Default incidence ylab includes the person-time scale and interval
  plot_result_inc <- plot_timeseries(
    data,
    var = "cases",
    time = "time",
    type = "inc",
    pop = "pop",
    pt = 1000
  )
  expect_equal(plot_result_inc$labels$y, "Incidence (1,000 person-day)")
})

# Test case: legend uses two columns when there are more than 15 units
test_that("Legend uses two columns when there are more than 15 units", {
  data <- data.frame(
    time = rep(as.Date(c("2025-01-01", "2025-01-02")), times = 20),
    value = 5,
    area = rep(letters[1:20], each = 2)
  )

  plot_result <- suppressWarnings(
    plot_timeseries(data, var = "value", time = "time", unit = "area")
  )

  expect_equal(plot_result$guides$guides[["colour"]]$params$ncol, 2)
})

# Test case: x-axis breaks adapt for long time series (more than 2 years)
test_that("X-axis breaks adapt for long time series", {
  data <- data.frame(
    time = seq.Date(as.Date("2015-01-01"), as.Date("2020-01-01"), "year"),
    value = 1
  )

  plot_result <- suppressWarnings(
    plot_timeseries(data, var = "value", time = "time")
  )
  plot_build <- ggplot2::ggplot_build(plot_result)
  x_labels <- plot_build$layout$panel_params[[1]]$x$get_labels()

  # Yearly "%Y" labels and rotated axis text for long series
  expect_true(all(grepl("^\\d{4}$", stats::na.omit(x_labels))))
  expect_equal(plot_result$theme$axis.text.x$angle, 90)
})
