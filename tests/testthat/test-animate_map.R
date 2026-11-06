# Input checks ----

test_that("animate_map validates data argument", {
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))
  expect_error(
    animate_map(
      var = "v",
      time = "t",
      unit = "region",
      map = fake_map,
      filename = "x.gif"
    ),
    "Missing required argument 'data'"
  )
  expect_error(
    animate_map(
      data = 1,
      var = "v",
      time = "t",
      unit = "region",
      map = fake_map,
      filename = "x.gif"
    ),
    "'data' should be a data.frame"
  )
})

test_that("animate_map checks var column correctly", {
  df <- data.frame(date = "2020-01-01", region = "A", value = "not numeric")
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))
  expect_error(
    animate_map(
      df,
      var = "value2",
      time = "date",
      unit = "region",
      map = fake_map,
      filename = "x.gif"
    ),
    "No column of the data matches the 'var' argument"
  )
  expect_error(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = fake_map,
      filename = "x.gif"
    ),
    "'var' should be numeric"
  )
})

test_that("animate_map checks date format correctly", {
  df <- data.frame(
    date = c("2020-01-01", "20-05-99"),
    region = "A",
    value = c(1, 2)
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = fake_map,
      filename = "x.gif"
    ),
    "should be in 'yyyy-mm-dd' format"
  )
})


test_that("animate_map checks map is sf", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  expect_error(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = data.frame(region = "A"),
      filename = "x.gif"
    ),
    "must be of class sf"
  )
})

test_that("animate_map validates filename extension", {
  df <- data.frame(
    date = c("2020-01-01", "2020-02-01"),
    region = "A",
    value = 1
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = fake_map,
      filename = "plot.png"
    ),
    "must be '.gif'"
  )
})

test_that("animate_map validates type argument", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = fake_map,
      filename = "x.gif",
      type = "weird"
    ),
    "type must be either 'cov', 'counts' or 'inc'"
  )
})

test_that("animate_map checks pop when type = inc", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = fake_map,
      filename = "x.gif",
      type = "inc"
    ),
    "'pop' required if type = 'inc'"
  )
})

test_that("animate_map checks bin settings", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(df, "value", "date", "region", fake_map, "x.gif", bins = 3.5),
    "bins must be an integer"
  )
  expect_error(
    animate_map(
      df,
      "value",
      "date",
      "region",
      fake_map,
      "x.gif",
      bins = 4,
      bins_method = "foo"
    ),
    "bins_method must be 'quantile' or 'equal'"
  )
  expect_error(
    animate_map(
      df,
      "value",
      "date",
      "region",
      fake_map,
      "x.gif",
      bins = 3,
      bins_label = letters[2]
    ),
    "length of bins_label must be equal"
  )
})

test_that("animate_map rejects invalid transform", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      "value",
      "date",
      "region",
      fake_map,
      "x.gif",
      transform = "aaaa"
    ),
    "Invalid transform"
  )
})

test_that("animate_map validates coordgrid argument", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      "value",
      "date",
      "region",
      fake_map,
      "x.gif",
      coordgrid = "yes"
    ),
    "The argument 'coordgrid' must be a boolean."
  )
})

test_that("animate_map rejects bins combined with centering", {
  df <- data.frame(date = "2020-01-01", region = "A", value = 1)
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  expect_error(
    animate_map(
      df,
      "value",
      "date",
      "region",
      fake_map,
      "x.gif",
      bins = 3,
      centering = 1
    ),
    "Only one of 'centering' and 'bins' can be used."
  )
})


# Function checks ----
test_that("animate_map produces a GIF (basic smoke test)", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = as.character(as.Date("2020-01-01") + 0:1),
    region = "A",
    value = 1:2
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)))
  ))

  tmp <- tempfile(fileext = ".gif")
  result <- animate_map(df, "value", "date", "region", fake_map, tmp)

  expect_true(file.exists(tmp))
})

test_that("animate_map warns when map and data IDs do not match", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )

  df <- data.frame(
    date = c("2020-01-01", "2020-02-01"),
    region = "A",
    value = 1
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "B",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  # temp file for testing
  tmp <- tempfile(fileext = ".gif")

  expect_warning(
    animate_map(df, "value", "date", "region", fake_map, filename = tmp),
    "Some IDs do not match between map and data"
  )
})

test_that("animate_map simple", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  # Create minimal test data
  df <- data.frame(
    date = as.character(as.Date("2020-01-01") + 0:1),
    region = "A",
    value = 1:2
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  # temp file for testing
  tmp <- tempfile(fileext = ".gif")

  # Run
  animate_map(df, "value", "date", "region", fake_map, filename = tmp)

  expect_true(file.exists(tmp))
})

test_that("animate_map time series", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  # Create minimal test data
  df <- data.frame(
    date = as.character(as.Date("2020-01-01") + 0:1),
    region = "A",
    value = 1:2
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  # temp file for testing
  tmp <- tempfile(fileext = ".gif")

  # Run
  animate_map(
    df,
    "value",
    "date",
    "region",
    fake_map,
    filename = tmp,
    ts_include = TRUE
  )

  expect_true(file.exists(tmp))
})

test_that("animate_map handles weekly aggregation", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = as.character(seq(
      as.Date("2020-01-01"),
      as.Date("2020-03-01"),
      by = "day"
    )),
    region = "A",
    value = seq_len(61)
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  # temp file for testing
  tmp <- tempfile(fileext = ".gif")

  # Run
  animate_map(
    df,
    "value",
    "date",
    "region",
    fake_map,
    filename = tmp,
    aggregate_time = "week"
  )

  expect_true(file.exists(tmp))
})

test_that("animate_map handles weekly aggregation with time series", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = as.character(seq(
      as.Date("2020-01-01"),
      as.Date("2020-03-01"),
      by = "day"
    )),
    region = "A",
    value = seq_len(61)
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  # temp file for testing
  tmp <- tempfile(fileext = ".gif")

  # Run
  animate_map(
    df,
    "value",
    "date",
    "region",
    fake_map,
    filename = tmp,
    aggregate_time = "week",
    ts_include = TRUE
  )

  expect_true(file.exists(tmp))
})

test_that("animate_map examples", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  # temp file for testing
  tmp1 <- tempfile(fileext = ".gif")
  tmp2 <- tempfile(fileext = ".gif")
  tmp3 <- tempfile(fileext = ".gif")

  data("dengue_MS")
  data("map_MS")

  # Animation of monthly minimum temperature
  animate_map(
    data = dengue_MS[dengue_MS$year %in% 2002:2005, ],
    var = "tmin",
    time = "date",
    unit = "micro_code",
    map = map_MS,
    map_unit = "code",
    type = "cov",
    var_label = "Min Temp",
    filename = tmp1
  )

  # Yearly cases (temporal aggregation) with time series
  animate_map(
    data = dengue_MS[dengue_MS$year %in% 2002:2019, ],
    var = "dengue_cases",
    type = "counts",
    time = "date",
    unit = "micro_code",
    pop = "population",
    map = map_MS,
    map_unit = "code",
    transform = "log10p1",
    aggregate_time = "year",
    filename = tmp2,
    ts_include = TRUE,
    ts_color = "purple"
  )

  # Monthly incidence with time series, 3 frames per second
  animate_map(
    data = dengue_MS[dengue_MS$year %in% 2015:2018, ],
    var = "dengue_cases",
    type = "inc",
    time = "date",
    unit = "micro_code",
    pop = "population",
    map = map_MS,
    map_unit = "code",
    palette = "Reds",
    filename = tmp3,
    ts_include = TRUE,
    ts_color = "red3",
    fps = 3
  )

  expect_true(file.exists(tmp1))
  expect_true(file.exists(tmp2))
  expect_true(file.exists(tmp3))
})

test_that("animate_map bins and centering", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  # temp file for testing
  tmp1 <- tempfile(fileext = ".gif")
  tmp2 <- tempfile(fileext = ".gif")

  data("dengue_MS")
  data("map_MS")

  # Bins: quantile
  animate_map(
    data = dengue_MS[dengue_MS$year %in% 2002:2003, ],
    var = "tmin",
    time = "date",
    unit = "micro_code",
    map = map_MS,
    map_unit = "code",
    type = "cov",
    var_label = "Min Temp",
    aggregate_time = "year",
    filename = tmp1,
    bins = 5
  )

  # Bins: equal
  animate_map(
    data = dengue_MS[dengue_MS$year %in% 2002:2003, ],
    var = "tmin",
    time = "date",
    unit = "micro_code",
    map = map_MS,
    map_unit = "code",
    type = "cov",
    var_label = "Min Temp",
    aggregate_time = "year",
    filename = tmp2,
    bins = 7,
    bins_method = "equal"
  )

  # Wrong centering
  expect_error(
    animate_map(
      data = dengue_MS[dengue_MS$year %in% 2002, ],
      var = "tmin",
      time = "date",
      unit = "micro_code",
      map = map_MS,
      map_unit = "code",
      type = "cov",
      var_label = "Min Temp",
      aggregate_time = "month",
      filename = "err.gif",
      centering = 0,
      title = "Centered"
    ),
    "The centering value must be within"
  )

  expect_true(file.exists(tmp1))
  expect_true(file.exists(tmp2))
})

test_that("animate_map soft-deprecates 'area'/'map_area' in favor of 'unit'/'map_unit'", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = c("2020-01-01", "2020-02-01"),
    region = "A",
    value = c(1, 2)
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  expect_message(
    animate_map(
      df,
      var = "value",
      time = "date",
      area = "region",
      map = fake_map,
      filename = tempfile(fileext = ".gif")
    ),
    "deprecated"
  )
  expect_warning(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      area = "region",
      map = fake_map,
      filename = tempfile(fileext = ".gif")
    ),
    "will be used"
  )
  expect_warning(
    animate_map(
      df,
      var = "value",
      time = "date",
      unit = "region",
      map = fake_map,
      map_unit = "region",
      map_area = "region",
      filename = tempfile(fileext = ".gif")
    ),
    "will be used"
  )
})

test_that("animate_map supports coordgrid = TRUE", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = as.character(as.Date("2020-01-01") + 0:1),
    region = "A",
    value = 1:2
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  tmp <- tempfile(fileext = ".gif")
  animate_map(
    df,
    "value",
    "date",
    "region",
    fake_map,
    filename = tmp,
    coordgrid = TRUE
  )

  expect_true(file.exists(tmp))
})

test_that("animate_map messages when fps is snapped to a valid value", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = as.character(as.Date("2020-01-01") + 0:1),
    region = "A",
    value = 1:2
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  expect_message(
    animate_map(
      df,
      "value",
      "date",
      "region",
      fake_map,
      filename = tempfile(fileext = ".gif"),
      fps = 3
    ),
    "Adjusting the 'fps' to produce a valid gif. New fps: 4"
  )
})

test_that("animate_map ignores aggregate_time_fun when aggregate_time NULL", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = as.character(as.Date("2020-01-01") + 0:1),
    region = "A",
    value = 1:2
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  tmp <- tempfile(fileext = ".gif")
  animate_map(
    df,
    "value",
    "date",
    "region",
    fake_map,
    filename = tmp,
    aggregate_time_fun = "bogus"
  )

  expect_true(file.exists(tmp))
})

test_that("animate_map recovers numeric time series values when binning", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  data("dengue_MS")
  data("map_MS")

  tmp <- tempfile(fileext = ".gif")
  animate_map(
    data = dengue_MS[dengue_MS$year %in% 2002:2005, ],
    var = "tmin",
    time = "date",
    unit = "micro_code",
    map = map_MS,
    map_unit = "code",
    type = "cov",
    aggregate_time = "year",
    filename = tmp,
    bins = 5,
    ts_include = TRUE
  )

  expect_true(file.exists(tmp))
})

test_that("animate_map warns about NAs causing missing time points", {
  skip_if_not_installed("gganimate")
  skip_if_not_installed("magick")
  skip_on_ci()

  df <- data.frame(
    date = c("2020-01-01", "2020-02-01", "2020-03-01"),
    region = "A",
    value = c(1, NA, 3)
  )
  fakepoly <- matrix(
    c(0, 0, 0, 1, 1, 1, 1, 0, 0, 0),
    nrow = 5,
    ncol = 2,
    byrow = TRUE
  )
  fake_map <- sf::st_as_sf(data.frame(
    region = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(fakepoly)))
  ))

  expect_warning(
    expect_message(
      animate_map(
        df,
        "value",
        "date",
        "region",
        fake_map,
        filename = tempfile(fileext = ".gif"),
        ts_include = TRUE
      ),
      "The NAs in the data will cause missing time points"
    ),
    "Missing values found in the ' value ' column"
  )
})
