# log10p1_trans ----------------------------------------------------------

test_that("log10p1_trans is a scales transform named 'log10p1'", {
  expect_s3_class(log10p1_trans, "transform")
  expect_equal(log10p1_trans$name, "log10p1")
})

test_that("log10p1_trans transforms as log10(x + 1)", {
  expect_equal(log10p1_trans$transform(c(0, 9, 99)), c(0, 1, 2))
  expect_equal(log10p1_trans$transform(NA_real_), NA_real_)
})

test_that("log10p1_trans inverse recovers the original values", {
  x <- c(0, 0.5, 1, 9, 99, 1234)
  expect_equal(log10p1_trans$inverse(log10p1_trans$transform(x)), x)
  expect_equal(log10p1_trans$inverse(c(0, 1, 2)), c(0, 9, 99))
})

test_that("log10p1_trans is exported", {
  expect_true("log10p1_trans" %in% getNamespaceExports("GHRexplore"))
})

# log10p1_breaks_like ------------------------------------------------------

test_that("log10p1_breaks_like includes 0 when data contain values below 1", {
  expect_equal(
    log10p1_breaks_like(c(0, 5, 2000)),
    c(0, 1, 10, 100, 1000, 10000)
  )
})

test_that("log10p1_breaks_like omits 0 when all values are at least 1", {
  expect_equal(log10p1_breaks_like(c(1, 50, 800)), c(1, 10, 100, 1000))
})

test_that("log10p1_breaks_like starts at the power of 10 below the minimum", {
  expect_equal(log10p1_breaks_like(c(3, 50, 800)), c(1, 10, 100, 1000))
  expect_equal(log10p1_breaks_like(c(150, 5000)), c(100, 1000, 10000))
})

test_that("log10p1_breaks_like ignores NAs", {
  expect_equal(
    log10p1_breaks_like(c(NA, 0, 5, NA, 2000)),
    log10p1_breaks_like(c(0, 5, 2000))
  )
})

test_that("log10p1_breaks_like breaks cover the data range", {
  x <- c(0, 7, 420)
  b <- log10p1_breaks_like(x)
  expect_true(min(b) <= min(x))
  expect_true(max(b) >= max(x))
})

test_that("log10p1_breaks_like is exported", {
  expect_true("log10p1_breaks_like" %in% getNamespaceExports("GHRexplore"))
})

# Integration ------------------------------------------------------------

test_that("log10p1_trans and log10p1_breaks_like work in a ggplot scale", {
  df <- data.frame(x = 1:5, y = c(0, 3, 30, 300, 3000))
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    ggplot2::scale_y_continuous(
      transform = log10p1_trans,
      breaks = log10p1_breaks_like
    )
  expect_no_error(ggplot2::ggplot_build(p))
})
