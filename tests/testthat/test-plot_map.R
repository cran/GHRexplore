# Sample data for testing
testdata <- data.frame(
  time = as.Date(c(
    "2023-01-01",
    "2023-01-01",
    "2023-01-01",
    "2024-01-02",
    "2024-01-02",
    "2024-01-02"
  )),
  area = c("50001", "50002", "50003", "50001", "50002", "50003"),
  cat_char = LETTERS[1:6],
  cat_factor = as.factor(LETTERS[1:6]),
  cases = c(10, 20, 30, 10, 20, 30),
  pop = c(1000, 2000, 3000, 1000, 2000, 3000)
)


# import a simple sf object for testing
requireNamespace("sf", quietly = TRUE)
data("map_MS")
map <- map_MS |>
  dplyr::filter(code %in% c("50001", "50002", "50003"))

# Test cases
test_that("plot_map handles missing data argument", {
  expect_error(plot_map(), "Missing required argument 'data'")
})

test_that("plot_map requires a data.frame", {
  expect_error(plot_map(data = list()), "'data' should be a data.frame")
})

test_that("plot_map requires a valid var column", {
  expect_error(
    plot_map(testdata, var = "invalid"),
    "No column of the data matches the 'var' argument"
  )
})

test_that("incorrect type", {
  expect_error(
    plot_seasonality(
      data = testdata,
      var = "cases",
      time = "time",
      type = "invalid"
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )
})

test_that("plot_map supports faceting by year", {
  expect_silent(plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map, # the sf object for the map
    map_unit = "code", # Variable defining the area in the sf object
    palette = "Reds",
    aggregate_time = "year"
  ))
})

test_that("plot_map requires time to be a date when aggregate_time='year'", {
  testdata_wrongtime <- testdata
  # Convert to incorrect format
  testdata_wrongtime$time <- as.character(format.Date(
    testdata$time,
    "%d-%m-%Y"
  ))
  expect_error(
    plot_map(
      testdata_wrongtime,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      aggregate_time = "year"
    ),
    "'Date' should be in 'yyyy-mm-dd' format",
    fixed = TRUE
  )
})

test_that("plot_map requires a valid unit column", {
  expect_error(
    plot_map(testdata, var = "cases", time = "time", unit = "invalid"),
    "No column of the data matches the 'unit' argument",
    fixed = TRUE
  )
})

test_that("wrong type", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      type = "wrong",
      time = "time",
      unit = "area",
      map = map
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )
})

test_that("valid transform", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      transform = "wrong"
    ),
    "Invalid transform."
  )
})

test_that("plot_map returns a ggplot object for counts", {
  p <- plot_map(
    data = testdata,
    var = "cases", # Variable to be plotted
    type = "counts",
    time = "time", # Variable defining the date "dd-mm-yyyy"
    unit = "area", # Variable defining area in the dataframe
    map = map, # the sf object for the map
    map_unit = "code", # Variable defining the area in the sf object
    palette = "Viridis"
  )

  expect_s3_class(p, "ggplot")
})


test_that("plot_map returns a ggplot object for inc", {
  p <- plot_map(
    data = testdata,
    var = "cases", # Variable to be plotted
    type = "inc",
    time = "time", # Variable defining the date "dd-mm-yyyy"
    unit = "area", # Variable defining area in the dataframe
    pop = "pop",
    map = map, # the sf object for the map
    map_unit = "code", # Variable defining the area in the sf object
    palette = "Sunset"
  )

  expect_s3_class(p, "ggplot")
})

test_that("plot_map returns a ggplot object when var is provided", {
  testdata$var <- c(1.5, 2.5, 3.5, 5, 2, 3) # Add a numeric variable
  p <- plot_map(
    testdata,
    time = "time",
    unit = "area",
    var = "var",
    map = map,
    map_unit = "code",
    palette = "Purp"
  )
  expect_s3_class(p, "ggplot")
})


test_that("plot_map handles missing unit matches gracefully", {
  testdata_invalid <- testdata
  testdata_invalid[c(1, 4), "area"] <- 9999
  expect_warning(
    plot_map(
      testdata_invalid,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code"
    ),
    "Some IDs do not match between map and data"
  )
})

test_that("plot_map stops when var column is missing", {
  testdata_missing_var <- testdata |> dplyr::select(-cases)
  expect_error(
    plot_map(
      testdata_missing_var,
      var = "cases",
      time = "time",
      unit = "area",
      map = map, # the sf object for the map
      map_unit = "code"
    ),
    "No column of the data matches the 'var' argument"
  )
})

test_that("plot_map handles NA values in variable column", {
  testdata_na <- testdata
  testdata_na$cases[1] <- NA
  expect_warning(
    plot_map(
      testdata_na,
      var = "cases",
      time = "time",
      unit = "area",
      map = map, # the sf object for the map
      map_unit = "code"
    ),
    "Missing values found in the ' cases ' column"
  )
})

test_that("plot_map works when all values in var column are zero", {
  testdata_zeros <- testdata |> dplyr::mutate(cases = 0)
  expect_silent(plot_map(
    testdata_zeros,
    var = "cases",
    time = "time",
    unit = "area",
    map = map, # the sf object for the map
    map_unit = "code", # Variable defining the area in the sf object
    palette = "Greys"
  ))
})


test_that("bins", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      bins = 0.5
    ),
    "bins must be an integer."
  )
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      bins = 3,
      bins_method = "wrong"
    ),
    "bins_method must be 'quantile' or 'equal'."
  )
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      bins = 3,
      bins_method = "quantile",
      bins_label = c("A", "B")
    ),
    "The length of bins_label must be equal to the number of bins."
  )
  expect_silent(plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    bins = 3,
    bins_method = "equal",
    bins_label = c("A", "B", "C")
  ))
})


test_that("Categorical data", {
  p1 <- plot_map(
    testdata,
    var = "cat_char",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    palette = "Greys"
  )
  p2 <- plot_map(
    testdata,
    var = "cat_factor",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    palette = "Greys"
  )

  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
})

test_that("Transforms", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      palette = "Greys",
      transform = "log10p1"
    ),
    "Transform log10p1 is only available"
  )
  p1 <- plot_map(
    testdata,
    var = "cases",
    type = "counts",
    pop = "pop",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    palette = "Greys",
    transform = "log10p1"
  )
  p2 <- plot_map(
    testdata,
    var = "cases",
    type = "inc",
    pop = "pop",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    palette = "Greys",
    transform = "log1p"
  )

  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
})

test_that("Centering", {
  p1 <- plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    centering = 25
  )
  p2 <- plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    centering = "median"
  )
  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      centering = 0
    ),
    "The centering value must be"
  )
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      centering = 100
    ),
    "The centering value must be"
  )
})

test_that("plot_map works with aggregate_time = 'all' for numeric covariate", {
  testdata_num <- testdata
  testdata_num$var <- c(1.5, 2.5, 3.5, 5, 2, 3)
  p <- plot_map(
    testdata_num,
    var = "var",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    aggregate_time = "all"
  )
  expect_s3_class(p, "ggplot")
})

test_that("plot_map works with aggregate_time = 'all' for a time-invariant categorical covariate", {
  testdata_stable <- testdata
  testdata_stable$cat_stable <- rep(c("X", "Y", "Z"), 2)
  p <- plot_map(
    testdata_stable,
    var = "cat_stable",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    aggregate_time = "all"
  )
  expect_s3_class(p, "ggplot")
})

test_that("plot_map works with aggregate_time = 'all' for counts", {
  p <- plot_map(
    testdata,
    var = "cases",
    type = "counts",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    aggregate_time = "all"
  )
  expect_s3_class(p, "ggplot")
})

test_that("plot_map works with aggregate_time = 'all' for incidence", {
  p <- plot_map(
    testdata,
    var = "cases",
    type = "inc",
    pop = "pop",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    aggregate_time = "all"
  )
  expect_s3_class(p, "ggplot")
})

test_that("plot_map rejects time-varying categorical covariates with aggregate_time = 'all'", {
  expect_error(
    plot_map(
      testdata,
      var = "cat_char",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      aggregate_time = "all"
    ),
    "plot_map does not accept time-varying categorical covariates"
  )
})

test_that("plot_map rejects categorical covariates that vary within a year", {
  testdata_within_year <- data.frame(
    time = as.Date(c(
      "2023-01-01",
      "2023-02-01",
      "2023-01-01",
      "2023-02-01",
      "2023-01-01",
      "2023-02-01"
    )),
    area = c("50001", "50001", "50002", "50002", "50003", "50003"),
    cat = c("A", "B", "C", "C", "D", "D")
  )
  expect_error(
    plot_map(
      testdata_within_year,
      var = "cat",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      aggregate_time = "year"
    ),
    "plot_map does not accept time-varying categorical covariates"
  )
})

test_that("plot_map validates aggregate_time", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      aggregate_time = "month"
    ),
    "aggregate_time can be 'all' or 'year'"
  )
})

test_that("plot_map validates aggregate_time_fun", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      aggregate_time_fun = "wrong"
    ),
    "aggregate_time_fun can be 'sum', 'mean', 'median'"
  )
})

test_that("plot_map warns when aggregate_time_fun is set for non-cov types", {
  expect_warning(
    plot_map(
      testdata,
      var = "cases",
      type = "counts",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      aggregate_time_fun = "median"
    ),
    "is predefined and cannot be modified"
  )
})

test_that("plot_map errors when the defunct by_year argument is used", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      by_year = TRUE
    ),
    "has been deprecated"
  )
})

test_that("plot_map requires 'pop' for type = 'inc'", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      type = "inc",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code"
    ),
    "'pop' required if type = 'inc'"
  )
})

test_that("plot_map requires a numeric var for counts and incidence", {
  expect_error(
    plot_map(
      testdata,
      var = "cat_char",
      type = "counts",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code"
    ),
    "'var' should be numeric"
  )
})

test_that("plot_map rejects invalid var classes for covariates", {
  testdata_logical <- testdata
  testdata_logical$flag <- c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE)
  expect_error(
    plot_map(
      testdata_logical,
      var = "flag",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code"
    ),
    "'var' should be numeric or a factor.",
    fixed = TRUE
  )
})

test_that("plot_map validates coordgrid", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      coordgrid = "yes"
    ),
    "The argument 'coordgrid' must be a boolean."
  )
})

test_that("plot_map supports coordgrid = TRUE", {
  p <- plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    coordgrid = TRUE
  )
  expect_s3_class(p, "ggplot")
})

test_that("plot_map defaults map_unit to unit when not specified", {
  map_renamed <- map |> dplyr::rename(area = code)
  p <- plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map_renamed
  )
  expect_s3_class(p, "ggplot")
})

test_that("plot_map applies title and var_label", {
  p <- plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    title = "My title",
    var_label = "My label"
  )
  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$title, "My title")
  expect_equal(p$labels$fill, "My label")
})

test_that("plot_map supports quantile binning", {
  p <- plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    bins = 3,
    bins_method = "quantile"
  )
  expect_s3_class(p, "ggplot")
  expect_true(is.factor(p$data$plot_var))
})

test_that("plot_map allows bins with the default identity transform", {
  expect_silent(plot_map(
    testdata,
    var = "cases",
    time = "time",
    unit = "area",
    map = map,
    map_unit = "code",
    bins = 3
  ))
})

test_that("plot_map rejects bins combined with a non-identity transform", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      bins = 3,
      transform = "log10"
    ),
    "'bins' is not compatible with 'centering' or 'transform'."
  )
})

test_that("plot_map rejects centering combined with a non-identity transform", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      centering = 20,
      transform = "log10"
    ),
    "Centering is only possible if transform is set to 'identity'."
  )
})

test_that("plot_map warns that centering/bins/transform are ignored for categorical variables", {
  expect_warning(
    plot_map(
      testdata,
      var = "cat_char",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      centering = 5
    ),
    "'centering' ignored for categorical 'var'."
  )
  expect_warning(
    plot_map(
      testdata,
      var = "cat_char",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      bins = 3
    ),
    "'bins' ignored for categorical 'var'."
  )
  expect_warning(
    plot_map(
      testdata,
      var = "cat_char",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      transform = "log10"
    ),
    "'transform' ignored for categorical 'var'."
  )
})

test_that("plot_map validates that map is an sf object", {
  map_df <- as.data.frame(map)
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map_df,
      map_unit = "code"
    ),
    "The argument 'map' must be of class sf."
  )
})

test_that("plot_map validates that map_unit exists in map", {
  expect_error(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "nonexistent_column"
    ),
    "The specified 'map_unit' variable cannot be found in 'map'."
  )
})

test_that("plot_map detects whitespace differences between map and data keys", {
  map_padded <- map
  map_padded$code[1] <- paste0(" ", map_padded$code[1])
  expect_warning(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map_padded,
      map_unit = "code"
    ),
    "Some IDs do not match between map and data"
  )
})

test_that("plot_map soft-deprecates 'area'/'map_area' in favor of 'unit'/'map_unit'", {
  expect_message(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      area = "area",
      map = map,
      map_area = "code"
    ),
    "deprecated"
  )
  expect_warning(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      area = "area",
      map = map,
      map_unit = "code"
    ),
    "will be used"
  )
  expect_warning(
    plot_map(
      testdata,
      var = "cases",
      time = "time",
      unit = "area",
      map = map,
      map_unit = "code",
      map_area = "code"
    ),
    "will be used"
  )
})
