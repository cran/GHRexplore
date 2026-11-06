library(testthat)
library(ggplot2)

df <- data.frame(
  date = as.Date("2020-01-01") + 0:59,
  x = rnorm(60),
  y = rnorm(60),
  cases = 1:60,
  pop = rep(1000, 60),
  area = rep(c("A", "B"), each = 60),
  group = rep(c("G1", "G2"), each = 60)
)

# A single (non-recycled), multi-year series for temporal-aggregation and
# long-range x-axis tests
df_long <- data.frame(
  date = seq(as.Date("2001-01-01"), by = "day", length.out = 365 * 3),
  x = rnorm(365 * 3),
  y = rnorm(365 * 3)
)

test_that("basic input validation works", {
  expect_error(plot_timeseries2(), "Missing required argument 'data'")
  expect_error(plot_timeseries2(data = df), "Missing required argument 'var'")
  expect_error(
    plot_timeseries2(data = df, var = c("x", "y")),
    "Missing required argument 'time'"
  )
  expect_error(
    plot_timeseries2(data = "notdf", var = c("x", "y"), time = "date"),
    "should be a data.frame"
  )
  expect_error(
    plot_timeseries2(df, var = "x", time = "date"),
    "'var' must have length 2"
  )
  expect_error(
    plot_timeseries2(df, var = c("x", "notacol"), time = "date"),
    "do not include the 'var'"
  )
  expect_error(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      type = c("bad", "cov")
    ),
    "type must be"
  )
  expect_error(
    plot_timeseries2(df, var = c("x", "y"), time = "date", align = "bad"),
    "'align' must"
  )
  expect_error(
    plot_timeseries2(
      df,
      var = c("cases", "x"),
      time = "date",
      type = c("inc", "cov")
    ),
    "'pop' required"
  )
})

test_that("plot is returned for valid input types", {
  p <- plot_timeseries2(df, var = c("x", "y"), time = "date", unit = "area")
  expect_s3_class(p, "ggplot")
})

test_that("incidence requires population + pt", {
  p1 <- plot_timeseries2(
    df,
    var = c("cases", "y"),
    type = c("inc", "cov"),
    unit = "area",
    pop = "pop",
    time = "date"
  )
  expect_s3_class(p1, "ggplot")
  p2 <- plot_timeseries2(
    df,
    var = c("cases", "y"),
    type = c("inc", "cov"),
    unit = "area",
    pop = "pop",
    time = "date",
    pt = 1e+05 * 2
  )
  expect_s3_class(p2, "ggplot")
  expect_equal(p1$data$inc1 / p2$data$inc1, rep(0.5, 120))
})

test_that("temporal aggregation works", {
  p <- plot_timeseries2(
    df,
    var = c("cases", "y"),
    type = c("counts", "cov"),
    time = "date",
    unit = "area",
    aggregate_time = "month"
  )
  expect_s3_class(p, "ggplot")
  expect_equal(sum(p$data$plot_var1), sum(1:60) * 2)
  expect_equal(
    p$data$plot_var1,
    c(sum(1:31), sum(32:60), sum(1:31), sum(32:60))
  )
})

test_that("spatial aggregation works and facets", {
  p <- plot_timeseries2(
    df,
    var = c("cases", "y"),
    type = c("counts", "cov"),
    time = "date",
    unit = "area",
    aggregate_space = "group"
  )
  expect_s3_class(p, "ggplot")
  expect_true("FacetWrap" %in% class(p$facet))
  expect_false(p$facet$params$free$y)
})

test_that("custom labels and legend work", {
  p <- plot_timeseries2(
    df,
    var = c("cases", "y"),
    type = c("inc", "cov"),
    time = "date",
    pop = "pop",
    unit = "area",
    var_label = c("Incid", "Covariate"),
    legend = "CustomLegend",
    ylab = c("Left", "Right"),
    xlab = "Time axis",
    title = "My Title"
  )
  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$title, "My Title")
  expect_equal(p$labels$x, "Time axis")
  expect_equal(p$labels$colour, "CustomLegend")
})

test_that("the different alignment possibilities work", {
  p <- plot_timeseries2(
    df,
    var = c("x", "y"),
    time = "date",
    align = "min",
    unit = "area"
  )
  expect_s3_class(p, "ggplot")
  p <- plot_timeseries2(
    df,
    var = c("x", "y"),
    time = "date",
    align = "mean",
    unit = "area"
  )
  expect_s3_class(p, "ggplot")
  p <- plot_timeseries2(
    df,
    var = c("x", "y"),
    time = "date",
    align = "median",
    unit = "area"
  )
  expect_s3_class(p, "ggplot")
})

test_that("palette and alpha work", {
  p <- plot_timeseries2(
    df,
    var = c("x", "y"),
    time = "date",
    unit = "area",
    palette = c("red", "blue"),
    alpha = 0.1
  )

  expect_equal(p$layers[[1]]$aes_params$alpha, 0.1)
  expect_equal(
    p$scales$scales[[2]]$palette(1),
    c("red", "blue"),
    ignore_attr = TRUE
  )
})

test_that("plot_timeseries2 soft-deprecates 'area' in favor of 'unit'", {
  expect_message(
    plot_timeseries2(df, var = c("x", "y"), time = "date", area = "area"),
    "deprecated"
  )
  expect_warning(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      unit = "area",
      area = "area"
    ),
    "will be used"
  )
})

test_that("invalid 'type' length errors with the correct message", {
  expect_error(
    plot_timeseries2(df, var = c("x", "y"), time = "date", type = "cov"),
    "'type' must have length 2"
  )
})

test_that("aggregate_space_fun and aggregate_time_fun values are validated", {
  expect_error(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      unit = "area",
      aggregate_space = "group",
      aggregate_space_fun = "bad"
    ),
    "aggregate_space_fun can be"
  )
  expect_error(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      aggregate_time = "month",
      aggregate_time_fun = "bad"
    ),
    "aggregate_time_fun can be"
  )
})

test_that("aggregate_*_fun notices fire when type is not 'cov'", {
  expect_warning(
    plot_timeseries2(
      df,
      var = c("cases", "y"),
      type = c("counts", "inc"),
      pop = "pop",
      time = "date",
      unit = "area",
      aggregate_space = "group",
      aggregate_space_fun = "sum"
    ),
    "predefined and cannot be modified"
  )
  expect_warning(
    plot_timeseries2(
      df,
      var = c("cases", "y"),
      type = c("counts", "inc"),
      pop = "pop",
      time = "date",
      unit = "area",
      aggregate_time = "month",
      aggregate_time_fun = "sum"
    ),
    "predefined and cannot be modified"
  )
})

test_that("weekly and yearly temporal aggregation work", {
  p_week <- plot_timeseries2(
    df_long,
    var = c("x", "y"),
    time = "date",
    aggregate_time = "week"
  )
  expect_s3_class(p_week, "ggplot")
  expect_s3_class(p_week$data$time, "Date")

  p_year <- plot_timeseries2(
    df_long,
    var = c("x", "y"),
    time = "date",
    aggregate_time = "year"
  )
  expect_s3_class(p_year, "ggplot")
  expect_s3_class(p_year$data$time, "Date")
  expect_equal(nrow(p_year$data), 3)
})

test_that("aggregation and column-existence errors are raised", {
  expect_error(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      aggregate_space = "group"
    ),
    "No 'unit' argument provided"
  )
  expect_error(
    plot_timeseries2(df, var = c("x", "y"), time = "date", unit = "notacol"),
    "matches the 'unit' argument"
  )
  expect_error(
    plot_timeseries2(
      df,
      var = c("cases", "y"),
      type = c("inc", "cov"),
      time = "date",
      unit = "area",
      pop = "notacol"
    ),
    "matches the 'pop' argument"
  )
  expect_error(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      aggregate_time = "bad"
    ),
    "'aggregate_time' can be"
  )
})

test_that("var_label, ylab, and palette length/type are validated", {
  expect_error(
    plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      var_label = "only one"
    ),
    "'var_label' must be a character vector of length 2"
  )
  expect_error(
    plot_timeseries2(df, var = c("x", "y"), time = "date", ylab = "only one"),
    "'ylab' must be a character vector of length 2"
  )
  expect_error(
    plot_timeseries2(df, var = c("x", "y"), time = "date", palette = "red"),
    "'palette' must be of length 2"
  )
})

test_that("spatial aggregation works with incidence type", {
  p <- plot_timeseries2(
    df,
    var = c("cases", "y"),
    type = c("inc", "cov"),
    pop = "pop",
    time = "date",
    unit = "area",
    aggregate_space = "group"
  )
  expect_s3_class(p, "ggplot")
  expect_true("FacetWrap" %in% class(p$facet))
  expect_true(all(c("inc1", "var2") %in% names(p$data)))
})

test_that("align aligns the requested summary statistic of both variables", {
  for (stat in c("min", "mean", "median")) {
    p <- plot_timeseries2(
      df,
      var = c("x", "y"),
      time = "date",
      unit = "area",
      align = stat
    )
    built <- ggplot2::layer_data(p, 2)
    summary_fun <- match.fun(stat)
    expect_equal(
      summary_fun(built$y, na.rm = TRUE),
      summary_fun(p$data$plot_var1, na.rm = TRUE)
    )
  }
})

test_that("long time series adjust x-axis breaks", {
  p <- plot_timeseries2(df_long, var = c("x", "y"), time = "date")
  expect_s3_class(p, "ggplot")
  expect_equal(p$theme$axis.text.x$angle, 90)
})

test_that("a constant 2nd variable errors instead of an Inf/NaN scale", {
  df_const <- data.frame(
    date = as.Date("2020-01-01") + 0:59,
    x = rnorm(60),
    y = rep(5, 60)
  )
  expect_error(
    plot_timeseries2(df_const, var = c("x", "y"), time = "date"),
    "'y' is constant over the plotted range"
  )
})
