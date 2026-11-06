#' Aggregate covariates
#'
#' @description Aggregates a data frame containing a covariate of interest in
#' space and/or time.
#'
#' @param data Data frame containing equally spaced
#' (daily, weekly, monthly) incident cases for one or multiple areas.
#' @param var Name of the variable that identifies the covariate.
#' @param time Name of the variable that identifies the temporal dimension.
#' The values must be in date format ("yyyy-mm-dd").
#' representing the date of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param unit Optional name of the variable that identifies the different
#' units for which a time series is available, typically a spatial unit.
#' @param aggregate_space Name of variable used to define spatial
#' aggregation groups that contain the different units.
#' @param aggregate_time Temporal scale used to perform
#' temporal aggregation. Options are: "week" (ISO 8601), "month", "year".
#' See details.
#' @param aggregate_space_fun Character indicating the function to be used
#' in the aggregation over space, default is "mean".
#' @param aggregate_time_fun Character indicating the function to be used
#' in the aggregation over time, default is "mean".
#' @param area Deprecated, use `unit` instead.
#'
#' @details The temporal aggregation requires a number of time points
#' depending on the time scale, e.g. from days to weeks it will require
#' 7 points. Otherwise, it will return NA.
#'
#' @return A data frame with the aggregated covariate.
#'
#' @examples
#' # Load data
#' data("dengue_SP")
#'
#' # Weekly to monthly total precipitation
#' aggregate_cov(
#'   dengue_SP,
#'   var = "precip_tot",
#'   time = "date",
#'   aggregate_time = "month",
#'   aggregate_time_fun = "sum"
#' )
#'
#' @export
#'

aggregate_cov <- function(
  data,
  var,
  time,
  unit = NULL,
  aggregate_space = NULL,
  aggregate_time = NULL,
  aggregate_space_fun = "mean",
  aggregate_time_fun = "mean",
  area = NULL
) {
  # Check data is a data.frame
  if (!is.data.frame(data)) {
    stop("'data' should be a data.frame")
  }

  # Soft-deprecate 'area' in favor of 'unit'
  unit <- .deprecate_arg(unit, area, "unit", "area")

  # Check necessary columns and their type
  if (any(c(var, time) %in% colnames(data) == FALSE)) {
    stop("'time' and/or 'var' not found in the data")
  }
  if (!is.numeric(data[[var]])) {
    stop("'var' should be numeric")
  }
  if (anyNA(.ymd_strict(data[[time]]))) {
    stop("'Date' should be in 'yyyy-mm-dd' format")
  }

  # Check unit
  if (!is.null(unit)) {
    if (!unit %in% names(data)) {
      stop("'unit' not found in the data")
    }
  }

  # Validate aggregate_space and aggregate_time
  if (is.null(aggregate_space) && is.null(aggregate_time)) {
    stop("Either 'aggregate_space' or 'aggregate_time' must be not NULL")
  }
  if (!is.null(aggregate_space) && is.null(unit)) {
    stop(
      "Please specify both 'aggregate_space' and 'unit' ",
      "to perform spatial aggregation"
    )
  }
  if (!is.null(aggregate_space) && !aggregate_space %in% colnames(data)) {
    stop("No column of the data matches the 'aggregate_space' argument")
  }
  if (
    !is.null(aggregate_time) && !aggregate_time %in% c("week", "month", "year")
  ) {
    stop("'aggregate_time' can be 'week','month', or 'year'")
  }
  if (
    !is.null(aggregate_space) &&
      !aggregate_space_fun %in%
        c(
          "sum",
          "mean",
          "median"
        )
  ) {
    stop("aggregate_space_fun can be 'sum', 'mean', or 'median'")
  }

  # Check that 'aggregate_time_fun is one of the following functions
  # (sum , mean , median) if specified.
  if (
    !is.null(aggregate_time) &&
      !aggregate_time_fun %in%
        c(
          "sum",
          "mean",
          "median"
        )
  ) {
    stop("aggregate_time_fun can be 'sum', 'mean', or 'median'")
  }

  # Transform 'time' to a Date and get interval
  data[[time]] <- as.Date(data[[time]], format = "%Y-%m-%d")
  t <- get_time_interval(data = data, time = time, unit = unit)
  # Check time aggregation
  scale_rank <- c("day" = 1, "week" = 2, "month" = 3, "year" = 4)
  if (!is.null(aggregate_time)) {
    # If data scale is recognized
    if (!t %in% names(scale_rank)) {
      stop(sprintf("Unrecognized current data scale '%s'.", t))
    }

    # If user tries to go from e.g. monthly (3) -> weekly (2), throw error
    if (scale_rank[aggregate_time] < scale_rank[t]) {
      stop(sprintf(
        "Cannot aggregate from %s data to %s data (finer resolution).
         Please choose a coarser time scale.",
        t,
        aggregate_time
      ))
    }
  }

  # If unit is missing and aggregate_space is missing, create a dummy unit
  if (is.null(unit) && is.null(aggregate_space)) {
    data$unit <- 1
    unit <- "unit"
  }

  ## 1. Aggregate_space ----
  if (!is.null(aggregate_space)) {
    data <- data |>
      dplyr::select(
        time = {{ time }},
        unit = {{ aggregate_space }},
        var = {{ var }}
      ) |>
      dplyr::mutate(time = as.Date(time), unit = as.character(unit)) |>
      dplyr::group_by(time, unit) |>
      dplyr::summarise(
        var = match.fun(aggregate_space_fun)(var),
        .groups = "drop"
      )
  } else {
    data <- data |>
      dplyr::select(
        time = {{ time }},
        unit = {{ unit }},
        var = {{ var }}
      ) |>
      dplyr::mutate(time = as.Date(time), unit = as.character(unit))
  }

  # 2. Aggregate_time ----

  #  Week - special case, we need to use ISO weeks for correct aggregation
  if (!is.null(aggregate_time)) {
    if (aggregate_time == "week") {
      # Weeks
      data$time <- date_to_epiyw(as.Date(data$time))
    } else if (aggregate_time == "month") {
      # Month
      data$time <- format(as.Date(data$time), "%Y-%m")
    } else if (aggregate_time == "year") {
      # Year
      data$time <- format(as.Date(data$time), "%Y")
    }

    # Compute expected_n from 'aggregate_time' to 't'
    expected_n <- dplyr::case_when(
      t == "day" & aggregate_time == "day" ~ 1,
      t == "day" & aggregate_time == "week" ~ 7,
      t == "day" & aggregate_time == "month" ~ 28,
      t == "day" & aggregate_time == "year" ~ 365,
      t == "week" & aggregate_time == "week" ~ 1,
      t == "week" & aggregate_time == "month" ~ 4,
      t == "week" & aggregate_time == "year" ~ 52,
      t == "month" & aggregate_time == "month" ~ 1,
      t == "month" & aggregate_time == "year" ~ 12,
      t == "year" & aggregate_time == "year" ~ 1
    )

    data <- data |>
      dplyr::group_by(unit, time) |>
      dplyr::summarise(
        var = ifelse(
          dplyr::n() >= expected_n,
          match.fun(aggregate_time_fun)(var),
          NA_real_
        ),
        .groups = "drop"
      )
  }

  return(data)
}

#' Aggregate cases
#'
#' @description Aggregates a data frame containing disease cases in space and/or
#' time and provides case counts and incidence aggregations.
#'
#' @param data Data frame containing equally spaced
#' (daily, weekly, monthly) incident cases for one or multiple areas.
#' @param cases Name of the variable that identifies the cases.
#' @param pop Name of the variable that identifies the population.
#' @param time Name of the variable that identifies the temporal dimension.
#' The values must be in date format ("yyyy-mm-dd")
#' representing the day of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param unit Optional name of the variable that identifies the different
#' units for which a time series is available, typically a spatial unit.
#' @param pt Scale of the person-time (default 100,000) for incidence rates.
#' @param aggregate_space Name of variable used to define spatial
#' aggregation groups that contain the different units.
#' @param aggregate_time Temporal scale used to perform
#' temporal aggregation. Options are: "week" (ISO 8601), "month", "year".
#' @param area Deprecated, use `unit` instead.
#'
#' @return A data frame with the aggregated cases and disease incidence.
#'
#' @details The temporal aggregation requires a number of time points
#' depending on the time scale, e.g. from days to weeks it will require
#' 7 points. Otherwise, it will return NA.
#'
#' @examples
#' # Load data
#' data("dengue_MS")
#'
#' # Aggregate cases spatially from 'micro' to 'meso'
#' aggregate_cases(
#'   dengue_MS,
#'   time = "date",
#'   cases = "dengue_cases",
#'   pop = "population",
#'   unit = "micro_code",
#'   aggregate_space = "meso_name"
#' )
#'
#' @export
#'

aggregate_cases <- function(
  data,
  cases,
  pop,
  time,
  unit = NULL,
  pt = 100000,
  aggregate_space = NULL,
  aggregate_time = NULL,
  area = NULL
) {
  # Check data is a data.frame
  if (!is.data.frame(data)) {
    stop("'data' should be a data.frame")
  }

  # Soft-deprecate 'area' in favor of 'unit'
  unit <- .deprecate_arg(unit, area, "unit", "area")

  # Check necessary columns and their type
  if (any(c(cases, pop, time) %in% colnames(data) == FALSE)) {
    stop("'time', 'pop' or 'cases' not found in the data")
  }
  if (!is.numeric(data[[cases]])) {
    stop("'cases' should be numeric")
  }
  if (!is.numeric(data[[pop]])) {
    stop("'pop' should be numeric")
  }
  if (anyNA(.ymd_strict(data[[time]]))) {
    stop("'Date' should be in 'yyyy-mm-dd' format")
  }

  # Check unit
  if (!is.null(unit)) {
    if (!unit %in% names(data)) {
      stop("'unit' not found in the data")
    }
  }

  # Validate aggregate_space and aggregate_time
  if (is.null(aggregate_space) && is.null(aggregate_time)) {
    stop("Either 'aggregate_space' or 'aggregate_time' must be not NULL")
  }
  if (!is.null(aggregate_space) && is.null(unit)) {
    stop(
      "Please specify both 'aggregate_space' and 'unit' ",
      "to perform spatial aggregation"
    )
  }
  if (!is.null(aggregate_space) && !aggregate_space %in% colnames(data)) {
    stop("No column of the data matches the 'aggregate_space' argument")
  }
  if (
    !is.null(aggregate_time) && !aggregate_time %in% c("week", "month", "year")
  ) {
    stop("'aggregate_time' can be 'week','month', or 'year'")
  }

  # Transform 'time' to a Date and get interval
  data[[time]] <- as.Date(data[[time]], format = "%Y-%m-%d")
  t <- get_time_interval(data = data, time = time, unit = unit)

  # Check time aggregation
  scale_rank <- c("day" = 1, "week" = 2, "month" = 3, "year" = 4)
  if (!is.null(aggregate_time)) {
    # If data scale is recognized
    if (!t %in% names(scale_rank)) {
      stop(sprintf("Unrecognized current data scale '%s'.", t))
    }

    # If user tries to go from e.g. monthly (3) -> weekly (2), throw error
    if (scale_rank[aggregate_time] < scale_rank[t]) {
      stop(sprintf(
        "Cannot aggregate from %s data to %s data (finer resolution).
         Please choose a coarser time scale.",
        t,
        aggregate_time
      ))
    }
  }

  # Add a column for unit with same value for all observations if
  # unit is missing
  # and unit was not provided by the user
  if (is.null(unit) && is.null(aggregate_space)) {
    data$unit <- 1
    unit <- "unit"
  }

  # 1. Aggregate_space ----
  if (!is.null(aggregate_space)) {
    data <- data |>
      dplyr::select(
        time = {{ time }},
        unit = {{ aggregate_space }},
        cases = {{ cases }},
        pop = {{ pop }}
      ) |>
      dplyr::mutate(time = as.Date(time), unit = as.character(unit)) |>
      dplyr::group_by(time, unit) |>
      dplyr::summarise(cases = sum(cases), pop = sum(pop), .groups = "drop")
  } else {
    data <- data |>
      dplyr::select(
        time = {{ time }},
        unit = {{ unit }},
        cases = {{ cases }},
        pop = {{ pop }}
      ) |>
      dplyr::mutate(time = as.Date(time), unit = as.character(unit))
  }

  # 2. Aggregate_time ----

  #  Week
  if (!is.null(aggregate_time)) {
    if (aggregate_time == "week") {
      # Week
      data$time <- date_to_epiyw(as.Date(data$time))
    } else if (aggregate_time == "month") {
      # Month
      data$time <- format(as.Date(data$time), "%Y-%m")
    } else if (aggregate_time == "year") {
      # Year
      data$time <- format(as.Date(data$time), "%Y")
    }

    # Compute expected_n from 'aggregate_time' to 't'
    expected_n <- dplyr::case_when(
      t == "day" & aggregate_time == "day" ~ 1,
      t == "day" & aggregate_time == "week" ~ 7,
      t == "day" & aggregate_time == "month" ~ 28,
      t == "day" & aggregate_time == "year" ~ 365,
      t == "week" & aggregate_time == "week" ~ 1,
      t == "week" & aggregate_time == "month" ~ 4,
      t == "week" & aggregate_time == "year" ~ 52,
      t == "month" & aggregate_time == "month" ~ 1,
      t == "month" & aggregate_time == "year" ~ 12,
      t == "year" & aggregate_time == "year" ~ 1
    )

    data <- data |>
      dplyr::group_by(unit, time) |>
      dplyr::summarise(
        cases = ifelse(dplyr::n() >= expected_n, sum(cases), NA_real_),
        pop = mean(pop),
        .groups = "drop"
      ) |>
      dplyr::ungroup()
  }

  # Compute Incidence
  data$inc <- (data$cases / data$pop) * pt

  return(data)
}
