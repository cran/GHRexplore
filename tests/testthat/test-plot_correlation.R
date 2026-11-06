test_that("error if 'data' argument is missing", {
  expect_error(
    plot_correlation(var = c("a", "b")),
    "Missing required argument\\(s\\): data"
  )
})

test_that("error if 'var' argument is missing", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_error(
    plot_correlation(df),
    "Missing required argument\\(s\\): var"
  )
})

test_that("error if data is not a data.frame", {
  expect_error(
    plot_correlation(data = list(a = 1), var = "a"),
    "'data' should be a 'data.frame'"
  )
})

test_that("error if 'var' is not a character vector", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_error(
    plot_correlation(df, var = c(1, 2)),
    "'var' should be a character vector"
  )
})

test_that("error if 'var' has fewer than two elements", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_error(
    plot_correlation(df, var = "a"),
    "At least two variables must be selected in 'var'."
  )
})

test_that("error if 'var' contains columns not found in data", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_error(
    plot_correlation(df, var = c("a", "z")),
    "Some variables in 'var' not found in the data."
  )
})

test_that("error if 'var' contains duplicated variable names", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_error(
    plot_correlation(df, var = c("a", "a", "b")),
    "'var' contains duplicated variable names."
  )
})

test_that("error if variables are not numeric", {
  df <- data.frame(num1 = rnorm(10), cat1 = letters[1:10])
  expect_error(
    plot_correlation(df, var = c("num1", "cat1")),
    "All 'var' should be numeric"
  )
})

test_that("returns a ggplot object for valid inputs", {
  df <- data.frame(a = rnorm(10), b = rnorm(10), c = rnorm(10))
  result <- plot_correlation(df, var = c("a", "b", "c"))
  expect_s3_class(result, "ggplot")
})

test_that("uses var_label when provided", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_no_error(plot_correlation(
    df,
    var = c("a", "b"),
    var_label = c("Var A", "Var B")
  ))
})

test_that("error if 'var_label' length does not match 'var'", {
  df <- data.frame(a = rnorm(10), b = rnorm(10), c = rnorm(10))
  expect_error(
    plot_correlation(
      df,
      var = c("a", "b", "c"),
      var_label = c("Var A", "Var B")
    ),
    "'var_label' must have the same length as 'var'"
  )
})

test_that("handles custom title correctly", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  plot <- plot_correlation(df, var = c("a", "b"), title = "Test Title")
  expect_s3_class(plot, "ggplot")
})

test_that("handles palette argument", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_no_error(plot_correlation(df, var = c("a", "b"), palette = "Rocket"))
})

test_that("works with different correlation methods", {
  df <- data.frame(a = rnorm(10), b = rnorm(10), c = rnorm(10))
  expect_no_error(plot_correlation(
    df,
    var = c("a", "b", "c"),
    method = "pearson"
  ))
  expect_no_error(plot_correlation(
    df,
    var = c("a", "b", "c"),
    method = "spearman"
  ))
  expect_no_error(plot_correlation(
    df,
    var = c("a", "b", "c"),
    method = "kendall"
  ))
})

test_that("warns and reports the correct count when NA values are dropped", {
  df <- data.frame(a = c(1, NA, 3), b = c(4, 5, NA))
  expect_warning(
    plot_correlation(df, var = c("a", "b")),
    "2 rows have been dropped from the data due to missing values"
  )
})

test_that("does not warn when there are no missing values", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  expect_no_warning(plot_correlation(df, var = c("a", "b")))
})

test_that("error for invalid plot_type", {
  df <- data.frame(num1 = rnorm(10), num2 = rnorm(10))
  expect_error(
    plot_correlation(df, var = c("num1", "num2"), plot_type = 1),
    "plot_type must be a character vector of length 2"
  )
  expect_error(
    plot_correlation(df, var = c("num1", "num2"), plot_type = c(1, "circle")),
    "Accepted plot_type include: 'raster', 'number', 'circle'"
  )
})


test_that("returns a ggplot for each valid plot_type combination", {
  df <- data.frame(num1 = rnorm(10), num2 = rnorm(10))
  result <- plot_correlation(
    df,
    var = c("num1", "num2"),
    plot_type = c("raster", "circle")
  )
  expect_s3_class(result, "ggplot")
  result <- plot_correlation(
    df,
    var = c("num1", "num2"),
    plot_type = c("raster", "number")
  )
  expect_s3_class(result, "ggplot")
  result <- plot_correlation(
    df,
    var = c("num1", "num2"),
    plot_type = c("number", "circle")
  )
  expect_s3_class(result, "ggplot")
})

test_that("plot_type is placed in the correct triangle, in the right order", {
  df <- data.frame(a = rnorm(10), b = rnorm(10), c = rnorm(10))
  result <- plot_correlation(
    df,
    var = c("a", "b", "c"),
    plot_type = c("number", "raster")
  )

  # plot_type[1] (lower + diagonal) is added as the first layer
  expect_s3_class(result$layers[[1]]$geom, "GeomLabel")
  # plot_type[2] (strict upper) is added as the second layer
  expect_s3_class(result$layers[[2]]$geom, "GeomRaster")

  # For 3 variables: lower triangle + diagonal has 6 cells, upper has 3
  expect_equal(nrow(result$layers[[1]]$data), 6)
  expect_equal(nrow(result$layers[[2]]$data), 3)
})

test_that("'scale' proportionally resizes circle points and number labels", {
  df <- data.frame(a = rnorm(10), b = rnorm(10), c = rnorm(10))

  plot_scale1 <- plot_correlation(
    df,
    var = c("a", "b", "c"),
    plot_type = c("circle", "number"),
    scale = 1
  )
  plot_scale2 <- plot_correlation(
    df,
    var = c("a", "b", "c"),
    plot_type = c("circle", "number"),
    scale = 2
  )

  size_range1 <- range(ggplot2::ggplot_build(plot_scale1)$data[[1]]$size)
  size_range2 <- range(ggplot2::ggplot_build(plot_scale2)$data[[1]]$size)
  expect_equal(size_range2, size_range1 * 2)

  label_size1 <- plot_scale1$layers[[2]]$aes_params$size
  label_size2 <- plot_scale2$layers[[2]]$aes_params$size
  expect_equal(label_size2, label_size1 * 2)
})

test_that("custom title is set on the plot", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  plot <- plot_correlation(df, var = c("a", "b"), title = "Test Title")
  expect_equal(plot$labels$title, "Test Title")
})

test_that("legend name reflects the capitalized correlation method", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  plot <- plot_correlation(df, var = c("a", "b"), method = "spearman")
  color_scale <- Find(
    function(s) "colour" %in% s$aesthetics,
    plot$scales$scales
  )
  expect_equal(color_scale$name, "Spearman")
})
