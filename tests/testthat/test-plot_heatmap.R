# Sample data for testing
data <- data.frame(
  time = as.Date(c(
    "2025-01-01",
    "2025-01-08",
    "2025-01-15",
    "2025-01-22",
    "2025-01-29"
  )),
  cases = c(10, 15, 20, 25, 30),
  var = c(1, 2, 3, 1, 1),
  area = rep(letters[1:2], each = 5),
  region = rep("R1", 10),
  pop = rep(1000, 5)
)

test_that("plot_heatmap handles missing arguments correctly", {
  expect_error(
    plot_heatmap(),
    "Missing required argument\\(s\\): data, var, time"
  )
  expect_error(
    plot_heatmap(data),
    "Missing required argument\\(s\\): var, time"
  )
})

# Test case: 'transform' has invalid function
test_that("valid transform", {
  data <- data.frame(date = as.Date("2025-01-01"), cases = 10)
  expect_error(
    plot_heatmap(
      data = data,
      var = "cases",
      time = "date",
      aggregate_time = "month",
      transform = "wrong"
    ),
    "Invalid transform."
  )
})

test_that("plot_heatmap handles incorrect argument types", {
  expect_error(
    plot_heatmap(data = list(), time = "time", var = "cases"),
    "'data' should be a data.frame"
  )
  expect_error(
    plot_heatmap(data, time = "invalid_column", var = "cases"),
    "'time' not found in the data"
  )
  expect_error(
    plot_heatmap(data, time = "time", var = "var", aggregate_time = "invalid"),
    "'aggregate_time' must be 'week' or 'month'"
  )
})

test_that("plot_heatmap correctly processes valid input", {
  expect_silent(plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "counts",
    unit = "area"
  ))
  expect_silent(plot_heatmap(data, time = "time", var = "var", unit = "area"))
})

test_that("incorrect type", {
  expect_error(
    plot_heatmap(
      data = data,
      var = "cases",
      time = "time",
      type = "invalid"
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )
})

test_that("plot_heatmap respects aggregation options", {
  expect_silent(plot_heatmap(
    data,
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week"
  ))
  expect_silent(plot_heatmap(
    data,
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "month"
  ))
})

test_that("plot_heatmap produces a ggplot object (cov)", {
  p <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop"
  )
  expect_true(ggplot2::is_ggplot(p))
})

test_that("plot_heatmap produces a ggplot object (counts)", {
  p <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "counts",
    unit = "area",
    pop = "pop"
  )
  expect_true(ggplot2::is_ggplot(p))
})

test_that("plot_heatmap produces a ggplot object (inc)", {
  p <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "inc",
    unit = "area",
    pop = "pop"
  )
  expect_true(ggplot2::is_ggplot(p))
})

test_that("plot_heatmap can handle centering", {
  expect_error(
    plot_heatmap(
      data,
      time = "time",
      var = "cases",
      unit = "area",
      pop = "pop",
      centering = -1
    ),
    "The centering value must be within the range of the data"
  )
  expect_error(
    plot_heatmap(
      data,
      time = "time",
      var = "cases",
      unit = "area",
      pop = "pop",
      centering = 100000000
    ),
    "The centering value must be within the range of the data"
  )
  p <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    centering = 25
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    type = "counts",
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    centering = "median"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    type = "inc",
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    centering = "median"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    centering = "median"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    type = "counts",
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    centering = "median"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    type = "inc",
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    centering = "median"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    type = "inc",
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    transform = "log10p1"
  )
  expect_true(ggplot2::is_ggplot(p))
  p <- plot_heatmap(
    data,
    type = "inc",
    time = "time",
    var = "cases",
    unit = "area",
    pop = "pop",
    aggregate_time = "week",
    transform = "sqrt"
  )
  expect_true(ggplot2::is_ggplot(p))
})

test_that("plot_heatmap soft-deprecates 'area' in favor of 'unit'", {
  expect_message(
    plot_heatmap(data, time = "time", var = "var", area = "area"),
    "deprecated"
  )
  expect_warning(
    plot_heatmap(
      data,
      time = "time",
      var = "var",
      unit = "area",
      area = "area"
    ),
    "will be used"
  )
})

test_that("plot_heatmap performs spatial aggregation via 'aggregate_space'", {
  p_cov <- plot_heatmap(
    data,
    time = "time",
    var = "var",
    unit = "area",
    aggregate_space = "region",
    aggregate_time = "month"
  )
  expect_true(ggplot2::is_ggplot(p_cov))

  p_counts <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "counts",
    unit = "area",
    aggregate_space = "region",
    aggregate_time = "month"
  )
  expect_true(ggplot2::is_ggplot(p_counts))

  p_inc <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "inc",
    pop = "pop",
    unit = "area",
    aggregate_space = "region",
    aggregate_time = "month"
  )
  expect_true(ggplot2::is_ggplot(p_inc))
})

test_that("plot_heatmap infers 'aggregate_time' when set to NULL", {
  p <- plot_heatmap(
    data,
    time = "time",
    var = "var",
    unit = "area",
    aggregate_time = NULL
  )
  expect_true(ggplot2::is_ggplot(p))
})

test_that("plot_heatmap rejects 'centering' with a non-identity transform", {
  expect_error(
    plot_heatmap(
      data,
      time = "time",
      var = "var",
      unit = "area",
      transform = "sqrt",
      centering = 2
    ),
    "Centering is only possible if transform is set to 'identity'."
  )
})

test_that("plot_heatmap validates 'pop' requirements for type = 'inc'", {
  expect_error(
    plot_heatmap(
      data,
      time = "time",
      var = "cases",
      type = "inc",
      unit = "area"
    ),
    "'pop' required if type = 'inc'"
  )
  expect_error(
    plot_heatmap(
      data,
      time = "time",
      var = "cases",
      type = "inc",
      unit = "area",
      pop = "not_a_column"
    ),
    "No column of the data matches the 'pop' argument"
  )
})

test_that("plot_heatmap validates 'unit' and 'aggregate_space' columns", {
  expect_error(
    plot_heatmap(data, time = "time", var = "var", unit = "not_a_column"),
    "No column of the data matches the 'unit' argument."
  )
  expect_error(
    plot_heatmap(
      data,
      time = "time",
      var = "var",
      unit = "area",
      aggregate_space = "not_a_column"
    ),
    "No column of the data match the 'aggregate_space' argument."
  )
  expect_error(
    plot_heatmap(data, time = "time", var = "var", aggregate_space = "region"),
    "No 'unit' argument provided."
  )
})

test_that("plot_heatmap validates 'var' and 'time' content", {
  expect_error(
    plot_heatmap(
      data.frame(time = as.Date("2025-01-01"), var = "a"),
      time = "time",
      var = "var"
    ),
    "'var' should be numeric"
  )
  expect_error(
    plot_heatmap(
      data.frame(time = "01-01-2025", cases = 10),
      time = "time",
      var = "cases"
    ),
    "'Date' should be in 'yyyy-mm-dd' format"
  )
})

test_that("plot_heatmap adds an 'NA' legend entry for missing values", {
  data_na <- data
  data_na$var[1] <- NA
  p_na <- suppressWarnings(plot_heatmap(
    data_na,
    time = "time",
    var = "var",
    unit = "area"
  ))
  p_full <- plot_heatmap(data, time = "time", var = "var", unit = "area")
  expect_length(p_na$layers, 2)
  expect_length(p_full$layers, 1)
})

test_that("plot_heatmap picks the default palette based on 'type'", {
  p_default_cov <- plot_heatmap(data, time = "time", var = "var", unit = "area")
  p_explicit_cov <- plot_heatmap(
    data,
    time = "time",
    var = "var",
    unit = "area",
    palette = "IDE1"
  )
  expect_equal(
    ggplot2::ggplot_build(p_default_cov)$data[[1]]$fill,
    ggplot2::ggplot_build(p_explicit_cov)$data[[1]]$fill
  )

  p_default_counts <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "counts",
    unit = "area"
  )
  p_explicit_counts <- plot_heatmap(
    data,
    time = "time",
    var = "cases",
    type = "counts",
    unit = "area",
    palette = "Purp"
  )
  expect_equal(
    ggplot2::ggplot_build(p_default_counts)$data[[1]]$fill,
    ggplot2::ggplot_build(p_explicit_counts)$data[[1]]$fill
  )
})

test_that("plot_heatmap builds month and week x-axis labels", {
  p_month <- plot_heatmap(
    data,
    time = "time",
    var = "var",
    unit = "area",
    aggregate_time = "month"
  )
  x_scale_month <- ggplot2::ggplot_build(p_month)$layout$panel_params[[1]]$x
  month_labels <- x_scale_month$get_labels()
  expect_true(all(month_labels %in% month.abb))

  p_week <- plot_heatmap(
    data,
    time = "time",
    var = "var",
    unit = "area",
    aggregate_time = "week"
  )
  x_scale_week <- ggplot2::ggplot_build(p_week)$layout$panel_params[[1]]$x
  week_labels <- x_scale_week$get_labels()
  expect_true(all(grepl("^(W[0-9]+)?$", week_labels)))
})
