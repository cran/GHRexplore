test_that("plot_seasonality handles missing or invalid data", {
  data <- data.frame(
    time = as.Date("2025-01-01"),
    cases = 10,
    pop = 1000,
    area = "A"
  )

  # Test missing 'data'
  expect_error(plot_seasonality(), "Error: Missing required argument 'data'")

  # Test invalid 'data' type (e.g., not a data.frame)
  expect_error(
    plot_seasonality(data = list(time = as.Date("2025-01-01"), cases = 10)),
    "'data' should be a data.frame"
  )

  # Test missing 'time'
  expect_error(
    plot_seasonality(data = data),
    "Error: Missing required argument 'var'"
  )

  # Test missing 'time'
  expect_error(
    plot_seasonality(
      data = data,
      var = "cases",
      time = "time",
      type = "invalid"
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )
})


test_that("Apropriate facets for unit", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  plot_result <- plot_seasonality(
    data = data,
    var = "var",
    time = "time",
    unit = "area"
  )

  # Extract the plot's build components using ggplot_build
  plot_build <- ggplot2::ggplot_build(plot_result)

  # Test if facets are used correctly for multiple areas
  facet_info <- plot_build$layout$facet$params$facets$unit
  #
  expect_true(!is.null(facet_info), "Unit facets should be present in the plot")
})


test_that("plot_seasonality aggregates data correctly", {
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

  # Test aggregation by week
  plot_result <- plot_seasonality(
    data = df,
    var = "cases",
    time = "date",
    unit = "microarea",
    aggregate_time = "week"
  )

  expect_equal(length(unique(plot_result$data$time)), 4)
})

test_that("plot_seasonality detects inappropriate fun for type!='cov'", {
  # Simulate monthly data
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-02-01", "2025-01-01", "2025-02-01")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  expect_warning(
    plot_seasonality(
      data = data,
      var = "var",
      time = "time",
      type = "counts",
      unit = "area",
      aggregate_time = "month",
      aggregate_time_fun = "sum"
    ),
    "aggregate_time_fun' for case counts and incidence rates"
  )
})

test_that("Error when population is missing for incidence", {
  data <- data.frame(
    time = as.Date(c(
      "2021-02-01",
      "2021-02-01",
      "2021-02-08",
      "2021-02-08",
      "2021-02-15",
      "2021-02-15",
      "2021-02-22",
      "2021-02-22"
    )),
    area = c("A", "B", "A", "B", "A", "B", "A", "B"),
    cases = c(1, 4, 3, 2, 1, 2, 1, 5),
    pop = NA
  )

  # Test for missing population with incidence type
  expect_error(
    plot_seasonality(data = data, var = "cases", time = "time", type = "inc"),
    "'pop' required if type = 'inc'"
  )
})

# Test case: 'transform' has invalid function
test_that("valid transform", {
  data <- data.frame(date = as.Date("2025-01-01"), cases = 10)
  expect_error(
    plot_seasonality(
      data = data,
      var = "cases",
      time = "date",
      aggregate_time = "month",
      transform = "wrong"
    ),
    "Invalid transform."
  )
})


test_that("Person-time subtitle is correctly displayed for incidence", {
  data <- data.frame(
    time = as.Date(c(
      "2021-02-01",
      "2021-02-01",
      "2021-02-08",
      "2021-02-08",
      "2021-02-15",
      "2021-02-15",
      "2021-02-22",
      "2021-02-22"
    )),
    area = c("A", "B", "A", "B", "A", "B", "A", "B"),
    cases = c(1, 4, 3, 2, 1, 2, 1, 5),
    pop = c(100, 200, 100, 200, 100, 200, 100, 200)
  )

  plot_result <- plot_seasonality(
    data = data,
    var = "cases",
    time = "time",
    unit = "area",
    pop = "pop",
    type = "inc",
    pt = 1000
  )
  plot_build <- ggplot2::ggplot_build(plot_result)

  # Check if subtitle contains person-time
  expect_true(plot_build$plot$labels$y == "Incidence (1,000 person-month)")
})

test_that("Valid transforms", {
  df <- data.frame(
    time = as.Date(c(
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

  p <- plot_seasonality(
    data = df,
    var = "cases",
    time = "time",
    unit = "microarea",
    pop = "pop",
    type = "inc",
    pt = 1000
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_seasonality(
    data = df,
    var = "cases",
    time = "time",
    unit = "microarea",
    pop = "pop",
    type = "inc",
    pt = 1000,
    transform = "sqrt"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_seasonality(
    data = df,
    var = "cases",
    time = "time",
    unit = "microarea",
    pop = "pop",
    type = "inc",
    pt = 1000,
    transform = "log10p1"
  )
  expect_true(ggplot2::is_ggplot(p))
})

test_that("plot_seasonality soft-deprecates 'area' in favor of 'unit'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  expect_message(
    plot_seasonality(data = data, var = "var", time = "time", area = "area"),
    "deprecated"
  )
  expect_warning(
    plot_seasonality(
      data = data,
      var = "var",
      time = "time",
      unit = "area",
      area = "area"
    ),
    "will be used"
  )
})

test_that("plot_seasonality performs spatial aggregation via 'aggregate_space'", {
  df <- data.frame(
    time = as.Date(rep(c("2025-01-01", "2025-01-02"), 4)),
    micro = rep(c("a", "b", "c", "d"), each = 2),
    region = rep(c("R1", "R2"), each = 4),
    cases = c(1, 2, 3, 1, 4, 2, 1, 5),
    pop = rep(1000, 8)
  )

  p_cov <- plot_seasonality(
    df,
    var = "cases",
    time = "time",
    unit = "micro",
    aggregate_space = "region",
    aggregate_time = "month"
  )
  expect_setequal(ggplot2::ggplot_build(p_cov)$plot$data$unit, c("R1", "R2"))

  p_counts <- plot_seasonality(
    df,
    var = "cases",
    time = "time",
    type = "counts",
    unit = "micro",
    aggregate_space = "region",
    aggregate_time = "month"
  )
  expect_true(ggplot2::is_ggplot(p_counts))

  p_inc <- plot_seasonality(
    df,
    var = "cases",
    time = "time",
    type = "inc",
    pop = "pop",
    unit = "micro",
    aggregate_space = "region",
    aggregate_time = "month"
  )
  expect_true(ggplot2::is_ggplot(p_inc))
})

test_that("plot_seasonality validates 'var' content and column existence", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    cat_var = c("x", "y", "x", "y"),
    area = rep(letters[1:2], each = 2)
  )

  expect_error(
    plot_seasonality(data, var = "not_a_column", time = "time", unit = "area"),
    "No column of the data matches the 'var' argument"
  )
  expect_error(
    plot_seasonality(data, var = "cat_var", time = "time", unit = "area"),
    "'var' should be numeric"
  )
})

test_that("plot_seasonality validates 'unit' and 'aggregate_space' columns", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  expect_error(
    plot_seasonality(data, var = "var", time = "time", unit = "not_a_column"),
    "No column of the data matches the 'unit' argument"
  )
  expect_error(
    plot_seasonality(data, var = "var", time = "time", aggregate_space = "area"),
    "No 'unit' argument provided"
  )
})

test_that("plot_seasonality validates 'aggregate_space_fun'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  expect_error(
    plot_seasonality(
      data,
      var = "var",
      time = "time",
      unit = "area",
      aggregate_space = "area",
      aggregate_space_fun = "bogus"
    ),
    "aggregate_space_fun can be 'sum', 'mean', or 'median'"
  )
})

test_that("plot_seasonality validates and infers 'aggregate_time'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  # Explicit invalid value
  expect_error(
    plot_seasonality(
      data,
      var = "var",
      time = "time",
      unit = "area",
      aggregate_time = "day"
    ),
    "'aggregate_time' must be 'week' or 'month'"
  )

  # NULL is inferred from monthly data
  monthly <- data.frame(
    time = as.Date(c("2025-01-01", "2025-02-01", "2025-01-01", "2025-02-01")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )
  p <- plot_seasonality(
    monthly,
    var = "var",
    time = "time",
    unit = "area",
    aggregate_time = NULL
  )
  expect_true(ggplot2::is_ggplot(p))

  # NULL cannot be inferred from daily data
  expect_error(
    plot_seasonality(
      data,
      var = "var",
      time = "time",
      unit = "area",
      aggregate_time = NULL
    ),
    "The data is not 'weekly' or 'monthly'"
  )
})

test_that("plot_seasonality rejects the 'log10p1' transform for type = 'cov'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  expect_error(
    plot_seasonality(
      data,
      var = "var",
      time = "time",
      unit = "area",
      transform = "log10p1"
    ),
    "Transform log10p1 is only available for case counts and incidence rates"
  )
})

test_that("plot_seasonality warns or errors on missing values", {
  data_var_na <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, NA, 3, 1),
    area = rep(letters[1:2], each = 2)
  )
  expect_warning(
    plot_seasonality(data_var_na, var = "var", time = "time", unit = "area"),
    "Missing values found in the ' var ' column"
  )

  data_unit_na <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = c("a", "a", NA, "b")
  )
  expect_error(
    plot_seasonality(data_unit_na, var = "var", time = "time", unit = "area"),
    "Missing values found in the ' area ' column"
  )

  data_pop_na <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    cases = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2),
    pop = c(100, NA, 100, 200)
  )
  expect_warning(
    plot_seasonality(
      data_pop_na,
      var = "cases",
      time = "time",
      unit = "area",
      type = "inc",
      pop = "pop"
    ),
    "Missing values found in the ' pop ' column"
  )
})

test_that("plot_seasonality's 'free_y_scale' toggles free y scales across facets", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  p_free <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    free_y_scale = TRUE
  )
  p_fixed <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    free_y_scale = FALSE
  )

  expect_true(ggplot2::ggplot_build(p_free)$layout$facet$params$free$y)
  expect_false(ggplot2::ggplot_build(p_fixed)$layout$facet$params$free$y)
})

test_that("plot_seasonality applies custom title, var_label, xlab and ylab", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  p <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    title = "My title",
    var_label = "My variable",
    xlab = "Custom x",
    ylab = "Custom y"
  )

  expect_equal(p$labels$title, "My title")
  expect_equal(p$labels$y, "Custom y")
  expect_equal(p$labels$x, "Custom x")

  # var_label is used as the default ylab when 'ylab' is not provided
  p_var_label <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    var_label = "My variable"
  )
  expect_equal(p_var_label$labels$y, "My variable")
})

test_that("plot_seasonality uses two legend columns for more than 15 years", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )
  p_few_years <- plot_seasonality(data, var = "var", time = "time", unit = "area")
  expect_equal(p_few_years$guides$guides$colour$params$ncol, 1)

  many_years <- do.call(rbind, lapply(2000:2020, function(y) {
    data.frame(
      time = as.Date(c(sprintf("%d-01-01", y), sprintf("%d-01-02", y))),
      var = c(1, 2),
      area = "a"
    )
  }))
  p_many_years <- suppressWarnings(
    plot_seasonality(many_years, var = "var", time = "time", unit = "area")
  )
  expect_equal(p_many_years$guides$guides$colour$params$ncol, 2)
})

test_that("plot_seasonality builds month and week x-axis labels", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )
  p_month <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    aggregate_time = "month"
  )
  x_scale_month <- ggplot2::ggplot_build(p_month)$layout$panel_params[[1]]$x
  expect_true(all(x_scale_month$get_labels() %in% month.abb))

  weekly <- data.frame(
    time = seq(as.Date("2024-01-01"), by = "week", length.out = 8),
    var = 1:8,
    area = "a"
  )
  p_week <- plot_seasonality(
    weekly,
    var = "var",
    time = "time",
    unit = "area",
    aggregate_time = "week"
  )
  x_scale_week <- ggplot2::ggplot_build(p_week)$layout$panel_params[[1]]$x
  week_labels <- x_scale_week$get_labels()
  expect_true(all(grepl("^(W[0-9]+)?$", week_labels)))
  expect_true(any(week_labels != ""))
})

test_that("plot_seasonality applies a custom 'palette'", {
  data <- data.frame(
    time = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-02")),
    var = c(1, 2, 3, 1),
    area = rep(letters[1:2], each = 2)
  )

  p_default <- plot_seasonality(data, var = "var", time = "time", unit = "area")
  p_explicit <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    palette = "IDE1"
  )
  p_other <- plot_seasonality(
    data,
    var = "var",
    time = "time",
    unit = "area",
    palette = "Reds"
  )

  expect_equal(
    ggplot2::ggplot_build(p_default)$data[[1]]$colour,
    ggplot2::ggplot_build(p_explicit)$data[[1]]$colour
  )
  expect_false(isTRUE(all.equal(
    ggplot2::ggplot_build(p_default)$data[[1]]$colour,
    ggplot2::ggplot_build(p_other)$data[[1]]$colour
  )))
})
