test_that("error if var is not length 2 or doesn't exist in data", {
  df <- data.frame(a = 1:5, b = 6:10, c = 11:15)
  expect_error(
    plot_bivariate(df, var = "a"),
    "'var' is required and must be a vector with exactly 2 elements"
  )
  expect_error(
    plot_bivariate(df, var = c("a", "z")),
    "One or more elements in 'var' are not found in 'data'"
  )
})

test_that("error if var_label is not of length 2", {
  df <- data.frame(a = 1:5, b = 6:10)
  expect_error(
    plot_bivariate(df, var = c("a", "b"), var_label = "label"),
    "'var_label' must be a vector with exactly 2 elements "
  )
})

test_that("error if data is not a data.frame", {
  expect_error(
    plot_bivariate(data = list(a = 1), var = c("a", "b")),
    "data.*data.frame"
  )
})

test_that("error if both variables are categorical", {
  df <- data.frame(
    cat1 = as.factor(c("a", "b", "c")),
    cat2 = as.factor(c("x", "y", "z"))
  )
  expect_error(
    plot_bivariate(df, var = c("cat1", "cat2")),
    "Only one categorical variable is allowed"
  )
})

test_that("error if unit column does not exist", {
  df <- data.frame(a = 1:5, b = 6:10)
  expect_error(
    plot_bivariate(df, var = c("a", "b"), unit = "fake_area"),
    "No column of the data matches the 'unit' argument"
  )
})

test_that("returns ggplot object for numeric variables", {
  df <- data.frame(a = rnorm(100), b = runif(100))
  result <- plot_bivariate(df, var = c("a", "b"))
  expect_s3_class(result, "ggplot")
})

test_that("returns ggplot object with factor + numeric (boxplot)", {
  df <- data.frame(group = factor(rep(c("A", "B"), 5)), value = rnorm(10))
  result <- plot_bivariate(df, var = c("group", "value"))
  expect_s3_class(result, "ggplot")
})

test_that("returns ggplot object with factor + numeric (boxplot) and unit grouping", {
  df <- data.frame(
    group = factor(rep(c("A", "B"), 10)),
    value = rnorm(20),
    region = rep(c("X", "Y"), 10)
  )
  result <- plot_bivariate(df, var = c("group", "value"), unit = "region")
  expect_s3_class(result, "ggplot")
})

test_that("error if both variables are categorical, including ordered factors", {
  df <- data.frame(
    cat1 = factor(c("a", "b", "c", "a", "b", "c"), ordered = TRUE),
    cat2 = factor(c("x", "y", "z", "x", "y", "z"))
  )
  expect_error(
    plot_bivariate(df, var = c("cat1", "cat2")),
    "Only one categorical variable is allowed"
  )
})

test_that("warning if missing values are found in 'var' columns", {
  df <- data.frame(a = c(rnorm(9), NA), b = rnorm(10))
  expect_warning(
    plot_bivariate(df, var = c("a", "b")),
    "Missing values found in the ' a ' column"
  )
})

test_that("warning if facet = TRUE without a unit", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_warning(
    plot_bivariate(df, var = c("a", "b"), facet = TRUE),
    "Multiple facets not possible for a single time series"
  )
})

test_that("works with unit grouping", {
  df <- data.frame(a = rnorm(20), b = rnorm(20), region = rep(c("X", "Y"), 10))
  p <- plot_bivariate(df, var = c("a", "b"), unit = "region")
  expect_s3_class(p, "ggplot")
})

test_that("works with facets", {
  df <- data.frame(a = rnorm(20), b = rnorm(20), region = rep(c("X", "Y"), 10))
  p <- plot_bivariate(df, var = c("a", "b"), unit = "region", facet = TRUE)
  expect_s3_class(p, "ggplot")
})

test_that("free_x_scale and free_y_scale work", {
  df <- data.frame(a = rnorm(20), b = rnorm(20), region = rep(c("X", "Y"), 10))
  expect_s3_class(
    plot_bivariate(
      df,
      var = c("a", "b"),
      unit = "region",
      facet = TRUE,
      free_x_scale = TRUE
    ),
    "ggplot"
  )
  expect_s3_class(
    plot_bivariate(
      df,
      var = c("a", "b"),
      unit = "region",
      facet = TRUE,
      free_y_scale = TRUE
    ),
    "ggplot"
  )
  expect_s3_class(
    plot_bivariate(
      df,
      var = c("a", "b"),
      unit = "region",
      facet = TRUE,
      free_x_scale = TRUE,
      free_y_scale = TRUE
    ),
    "ggplot"
  )
})

test_that("custom title, labels, and legend are handled", {
  df <- data.frame(a = 1:10, b = 11:20, region = rep(c("A", "B"), 5))
  p <- plot_bivariate(
    df,
    var = c("a", "b"),
    unit = "region",
    title = "Custom Title",
    var_label = c("Var A", "Var B"),
    legend = "Region"
  )
  expect_s3_class(p, "ggplot")
})

test_that("Color palette message", {
  df <- data.frame(a = rnorm(20), b = rnorm(20), region = rep(c("X", "Y"), 10))
  expect_message(
    plot_bivariate(data = df, var = c("a", "b"), palette = "IDE1"),
    paste0(
      "A color ramp was selected for a single grouping. ",
      "Please select a single color to have more control."
    )
  )
  expect_message(
    plot_bivariate(
      data = df,
      var = c("a", "b"),
      unit = "region",
      facet = TRUE,
      palette = "IDE1"
    ),
    paste0(
      "A color ramp was selected for a single grouping. ",
      "Please select a single color to have more control."
    )
  )
})

test_that("plot_bivariate soft-deprecates 'area' in favor of 'unit'", {
  df <- data.frame(a = rnorm(20), b = rnorm(20), region = rep(c("X", "Y"), 10))
  expect_message(
    plot_bivariate(df, var = c("a", "b"), area = "region"),
    "deprecated"
  )
  expect_warning(
    plot_bivariate(df, var = c("a", "b"), unit = "region", area = "region"),
    "will be used"
  )
})
