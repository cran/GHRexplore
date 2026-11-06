#' get_time_interval
#'
#' This function determines the time interval (e.g., daily, weekly,
#' monthly, yearly) of a dataset based on the differences between
#' the first two time points.
#'
#' @param data an object of class 'data.frame' containing equally spaced
#' time series data (daily, weekly, monthly data) for one or multiple
#' spatial units.
#' @param time A string representing the name of the column in `data`
#' that contains time information. The column should be in
#' "yyyy-mm-dd" format.
#' @param unit (Optional) A string representing the names of the
#' columns in `data` that identifies the different units for which a time
#' series is available, typically a spatial unit. Required
#' if `data` contains multiple units.
#' @param area Deprecated, use `unit` instead.
#'
#' @return A character string indicating the time interval of
#' the dataset. Possible values: "day", "week", "month", "year",
#' or "unknown".
#'
#' @examples
#' df <- data.frame(
#'   date = seq(as.Date("2020-01-01"), by = "week", length.out = 10),
#'   cases = 1:10
#' )
#' get_time_interval(df, time = "date")
#' @export

get_time_interval <- function(
  data,
  time,
  unit = NULL,
  area = NULL
) {
  # Check if 'data' and 'time' are provided
  if (missing(data) || missing(time)) {
    stop("'data' and 'time' must be provided.")
  }

  # Soft-deprecate 'area' in favor of 'unit'
  unit <- .deprecate_arg(unit, area, "unit", "area")

  # Check if 'data' is a data.frame of more than one row
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.")
  } else {
    if (nrow(data) < 2) {
      stop("'data' must have at least two rows to get the interval.")
    }
  }

  # Check if 'time' column exists in 'data'
  if (!(time %in% names(data))) {
    stop(paste("Time column", time, "not found in 'data'."))
  }

  # Input validation for 'unit'
  if (!is.null(unit)) {
    if (!unit %in% names(data)) {
      stop("The variable specified in 'unit' can't be found in 'data'.")
    }
  }

  # Check if there are no duplicated dates
  if (!is.null(unit)) {
    if (nrow(unique(data[, c(unit, time)])) != nrow(data[, c(unit, time)])) {
      stop(
        "Duplicated time units detected. To analyze data with multiple units",
        " please specify them using 'unit' argument."
      )
    }
  } else {
    if ((length(unique(data[[time]])) != nrow(data))) {
      stop(
        "Duplicated time units detected. If the data contains ",
        "multiple spatial units then the 'unit' argument is required"
      )
    }
  }

  # Number of rows >= 2 when unit is present
  if (!is.null(unit)) {
    data_n <- data
    data_n[, unit] <- as.character(data_n[, unit])
    data_n <- data_n |>
      dplyr::group_by(dplyr::across(dplyr::all_of(unit))) |>
      dplyr::summarise(n = dplyr::n())
    if (any(data_n[["n"]] < 2)) {
      stop(
        "Each unit must have at least two time points to get the interval."
      )
    }
  }

  # Sort data by grouping variables and time
  if (!is.null(unit)) {
    data <- data |>
      dplyr::arrange(dplyr::across(dplyr::all_of(c(unit, time))))
    date_vector <- as.Date(data[[time]])
  } else {
    data <- data |>
      dplyr::arrange(dplyr::across(dplyr::all_of(c(time))))
    date_vector <- as.Date(data[[time]])
  }

  # Check for failed date conversion
  if (anyNA(date_vector)) {
    stop("NA detected. Ensure 'time' column is in 'yyyy-mm-dd' format.")
  }

  # Calculate difference between the first two dates
  date_diffs <- diff(date_vector[1:2])
  # Determine the time interval based on the difference
  if (date_diffs == 1) {
    t <- "day"
  } else if (date_diffs == 7) {
    t <- "week"
  } else if (date_diffs >= 28 && date_diffs <= 31) {
    t <- "month"
  } else if (date_diffs >= 350 && date_diffs <= 370) {
    t <- "year"
  } else {
    t <- "unknown"
  }
  # Return the identified time interval as a string
  return(t)
}
