# Input checks ----

test_that("data is required and must be a data.frame", {
  expect_error(
    plot_crosscorrelation(),
    "Missing required argument 'data'"
  )

  expect_error(
    plot_crosscorrelation(
      data = 1:10,
      var = c("a", "b"),
      time = "date"
    ),
    "'data' should be a data.frame"
  )
})

test_that("var must exist, have length 2, exist in data, and be numeric", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:9,
    x = rnorm(10),
    y = rnorm(10)
  )

  expect_error(
    plot_crosscorrelation(df, time = "date"),
    "Missing required argument 'var'"
  )

  expect_error(
    plot_crosscorrelation(df, var = "x", time = "date"),
    "'var' must have length 2"
  )

  expect_error(
    plot_crosscorrelation(df, var = c("x", "z"), time = "date"),
    "do not include the 'var' argument"
  )

  df$y <- as.character(df$y)
  expect_error(
    plot_crosscorrelation(df, var = c("x", "y"), time = "date"),
    "'var' should be numeric"
  )
})

test_that("time must exist and be in yyyy-mm-dd format", {
  df <- data.frame(
    date = c("2020-01-01", "2020/01/02"),
    x = rnorm(2),
    y = rnorm(2)
  )

  expect_error(
    plot_crosscorrelation(df, var = c("x", "y")),
    "Missing required argument 'time'"
  )

  expect_error(
    plot_crosscorrelation(df, var = c("x", "y"), time = "t"),
    "'time' not found"
  )

  expect_error(
    plot_crosscorrelation(df, var = c("x", "y"), time = "date"),
    "yyyy-mm-dd"
  )
})

test_that("type must be valid and pop required for incidence", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:9,
    x = rpois(10, 5),
    y = rnorm(10),
    pop = rep(1000, 10)
  )

  expect_error(
    plot_crosscorrelation(
      df,
      var = c("x", "y"),
      time = "date",
      type = "cov"
    ),
    "'type' must have length 2"
  )

  expect_error(
    plot_crosscorrelation(
      df,
      var = c("x", "y"),
      time = "date",
      type = c("wrong", "cov")
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )

  expect_error(
    plot_crosscorrelation(
      df,
      var = c("x", "y"),
      time = "date",
      type = c("inc", "cov")
    ),
    "'pop' required if type = 'inc'"
  )

  expect_error(
    plot_crosscorrelation(
      df,
      var = c("x", "y"),
      time = "date",
      type = c("inc", "cov"),
      pop = "pop4"
    ),
    "No column of the data matches the 'pop' argument"
  )
})

test_that("lags must be numeric and non-negative", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:9,
    x = rnorm(10),
    y = rnorm(10)
  )

  expect_error(
    plot_crosscorrelation(
      df,
      c("x", "y"),
      time = "date",
      lags = -1:3
    ),
    "lags"
  )
})

test_that("unit checks", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:9,
    x = rnorm(10),
    y = rnorm(10),
    space = rep(c("A", "B"), each = 5)
  )

  expect_error(
    plot_crosscorrelation(
      df,
      c("x", "y"),
      time = "date",
      unit = "wrong",
      lags = -1:3
    ),
    "No column of the data matches the 'unit'"
  )

  expect_error(
    plot_crosscorrelation(
      df,
      c("x", "y"),
      time = "date",
      aggregate_space = "wrong",
      lags = -1:3
    ),
    "No column of the data matches the 'aggregate_space'"
  )

  expect_error(
    plot_crosscorrelation(
      df,
      c("x", "y"),
      time = "date",
      aggregate_space = "space",
      lags = -1:3
    ),
    "No 'unit' argument provided"
  )
})

# Data structure paths ----

test_that("single time series (no unit) works", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(df, c("x", "y"), time = "date")
  expect_s3_class(p, "ggplot")
})

test_that("multiple units without aggregation works", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 2),
    area = rep(c("A", "B"), each = 10),
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(
    df,
    var = c("x", "y"),
    time = "date",
    lags = 0:4,
    unit = "area"
  )

  expect_s3_class(p, "ggplot")
  expect_true("unit" %in% names(p$data))
})

test_that("aggregation over space for type='cov' works", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 4),
    area = rep(LETTERS[1:4], each = 10),
    region = rep(c("R1", "R1", "R2", "R2"), each = 10),
    x = rnorm(40),
    y = rnorm(40)
  )

  p <- plot_crosscorrelation(
    df,
    var = c("x", "y"),
    time = "date",
    lags = 0:5,
    unit = "area",
    aggregate_space = "region"
  )

  expect_s3_class(p, "ggplot")
})

test_that("aggregation over space for type='counts' works", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 4),
    area = rep(LETTERS[1:4], each = 10),
    region = rep(c("R1", "R1", "R2", "R2"), each = 10),
    x = rnorm(40),
    y = rnorm(40)
  )

  p <- plot_crosscorrelation(
    df,
    var = c("x", "y"),
    type = c("cov", "counts"),
    time = "date",
    lags = 0:5,
    unit = "area",
    aggregate_space = "region"
  )

  expect_s3_class(p, "ggplot")
})


test_that("aggregation over space for type='inc' works", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 4),
    area = rep(LETTERS[1:4], each = 10),
    region = rep(c("R1", "R1", "R2", "R2"), each = 10),
    x = rnorm(40),
    y = rnorm(40),
    pop = 100
  )

  p <- plot_crosscorrelation(
    df,
    var = c("x", "y"),
    type = c("inc", "cov"),
    pop = "pop",
    time = "date",
    lags = 0:5,
    unit = "area",
    aggregate_space = "region",
    method = "spearman"
  )

  expect_s3_class(p, "ggplot")
})


# Statistical correctness at lag0 ----

test_that("lag 0 correlation matches cor()", {
  set.seed(1)
  x <- rnorm(20)
  y <- rnorm(20)

  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = x,
    y = y
  )

  p <- plot_crosscorrelation(
    df,
    c("x", "y"),
    time = "date",
    lags = 0
  )

  expect_equal(
    p$data$correlation,
    cor(x, y, method = "pearson"),
    tolerance = 1e-8
  )
})


# Plot structure ----

test_that("facet = TRUE produces a faceted plot", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 2),
    area = rep(c("A", "B"), each = 10),
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(
    df,
    c("x", "y"),
    time = "date",
    unit = "area",
    facet = TRUE
  )

  expect_true(inherits(p$facet, "FacetWrap"))
})


# .lag_crosscor ----

test_that(".lag_crosscor returns correct structure and lags", {
  df <- data.frame(
    time = as.Date("2020-01-01") + 0:9,
    a = rnorm(10),
    b = rnorm(10)
  )

  out <- .lag_crosscor(
    df,
    name1 = "a",
    name2 = "b",
    time = "time",
    unit = NULL,
    lag = c(0, 4, 5),
    method = "pearson"
  )

  expect_equal(names(out), c("lag", "correlation"))
  expect_equal(sort(out$lag), c(0, 4, 5))
})

test_that(".lag_crosscor computes correct per-unit correlations", {
  set.seed(3)
  df <- data.frame(
    time = rep(as.Date("2020-01-01") + 0:9, 2),
    unit = rep(c("A", "B"), each = 10),
    a = rnorm(20),
    b = rnorm(20)
  )

  out <- .lag_crosscor(
    df,
    name1 = "a",
    name2 = "b",
    time = "time",
    unit = "unit",
    lag = c(0, 1),
    method = "pearson"
  )

  # Manual computation: lag(b, 1) drops the first observation per unit,
  # and that row must be excluded from every lag (including lag 0) so
  # that all correlations use the same observations (see @details)
  compute_expected <- function(sub) {
    sub <- sub[order(sub$time), ]
    b_l1 <- dplyr::lag(sub$b, 1)
    keep <- !is.na(b_l1)
    c(lag0 = cor(sub$a[keep], sub$b[keep]), lag1 = cor(sub$a[keep], b_l1[keep]))
  }
  expA <- compute_expected(subset(df, unit == "A"))
  expB <- compute_expected(subset(df, unit == "B"))

  get_cor <- function(u, l) out$correlation[out$unit == u & out$lag == l]

  expect_equal(get_cor("A", 0), unname(expA["lag0"]), tolerance = 1e-8)
  expect_equal(get_cor("A", 1), unname(expA["lag1"]), tolerance = 1e-8)
  expect_equal(get_cor("B", 0), unname(expB["lag0"]), tolerance = 1e-8)
  expect_equal(get_cor("B", 1), unname(expB["lag1"]), tolerance = 1e-8)
})

# Correlation methods ----

test_that("method = 'kendall' matches cor()", {
  set.seed(2)
  x <- rnorm(20)
  y <- rnorm(20)

  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = x,
    y = y
  )

  p <- plot_crosscorrelation(
    df,
    c("x", "y"),
    time = "date",
    lags = 0,
    method = "kendall"
  )

  expect_equal(
    p$data$correlation,
    cor(x, y, method = "kendall"),
    tolerance = 1e-8
  )
})

# Warnings and messages ----

test_that("more than 15 units triggers a warning", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 16),
    area = rep(paste0("A", 1:16), each = 10),
    x = rnorm(160),
    y = rnorm(160)
  )

  expect_warning(
    plot_crosscorrelation(df, c("x", "y"), time = "date", unit = "area"),
    "More than 15 time series"
  )
})

test_that("facet = TRUE without 'unit' triggers a warning", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  expect_warning(
    plot_crosscorrelation(df, c("x", "y"), time = "date", facet = TRUE),
    "Multiple facets not possible"
  )
})

test_that("a multi-color palette on a single time series triggers a message", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  expect_message(
    plot_crosscorrelation(df, c("x", "y"), time = "date", palette = "IDE2"),
    "A color ramp was selected"
  )
})

# Customization arguments ----

test_that("custom 'palette' is applied to the single-series line", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(df, c("x", "y"), time = "date", palette = "red")

  line_colors <- vapply(
    p$layers,
    function(l) {
      if (inherits(l$geom, "GeomLine")) l$aes_params$colour else NA_character_
    },
    character(1)
  )
  expect_true("#FF0000" %in% toupper(stats::na.omit(line_colors)))
})

test_that("custom 'title' is applied", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(df, c("x", "y"), time = "date", title = "My title")
  expect_equal(p$labels$title, "My title")
})

test_that("custom 'var_label' is used to build the default axis labels", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(
    df,
    c("x", "y"),
    time = "date",
    var_label = c("Cases", "Rainfall")
  )

  expect_match(p$labels$y, "Cases vs. Rainfall")
  expect_match(p$labels$x, "Rainfall")
})

test_that("custom 'xlab' and 'ylab' override the defaults", {
  df <- data.frame(
    date = as.Date("2020-01-01") + 0:19,
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(
    df,
    c("x", "y"),
    time = "date",
    xlab = "Custom lag",
    ylab = "Custom corr"
  )

  expect_equal(p$labels$x, "Custom lag")
  expect_equal(p$labels$y, "Custom corr")
})

test_that("custom 'legend' name is applied for multiple units", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 2),
    area = rep(c("A", "B"), each = 10),
    x = rnorm(20),
    y = rnorm(20)
  )

  p <- plot_crosscorrelation(
    df,
    c("x", "y"),
    time = "date",
    unit = "area",
    legend = "My legend"
  )

  expect_equal(ggplot2::get_labs(p)$colour, "My legend")
})

# 'area' soft-deprecation ----

test_that("plot_crosscorrelation soft-deprecates 'area' in favor of 'unit'", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01") + 0:9, 2),
    area = rep(c("A", "B"), each = 10),
    x = rnorm(20),
    y = rnorm(20)
  )

  expect_message(
    plot_crosscorrelation(df, c("x", "y"), time = "date", area = "area"),
    "deprecated"
  )
  expect_warning(
    plot_crosscorrelation(
      df,
      c("x", "y"),
      time = "date",
      unit = "area",
      area = "area"
    ),
    "will be used"
  )
})
