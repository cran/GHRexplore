#' check_consecutive
#'
#' @description
#' Verifies whether time values in a dataset are consecutive based on the
#' detected time interval (e.g., daily, weekly, monthly, yearly). If a `unit`
#' column is specified, the check is performed within each unit.
#'
#' @param data A data frame containing the dataset. Must include the
#' time variable and optionally a unit variable.
#' @param time A string representing the name of the column in `data`
#' that contains time values. The column should be in "yyyy-mm-dd"
#' format or any format recognizable by `as.Date()`.
#' @param unit (Optional) A single character representing the name
#' of the columns in `data` that identifies the different unit for which a
#' time series is available, typically a spatial unit.
#' If provided, the check will be performed separately within each unit.
#' @param strict If FALSE (default) return a warning, if TRUE return an
#' error.
#' @param area Deprecated, use `unit` instead.
#'
#' @details Different time intervals per unit are not allowed.
#'
#' @return If strict = FALSE, returns a logical value: `TRUE` if all
#' time values are consecutive, and `FALSE` otherwise. If
#' `strict = TRUE`, the function throws an error if the check is not met.
#'
#' @examples
#' df <- data.frame(
#'   date = seq(as.Date("2020-01-01"), by = "day", length.out = 10),
#'   cases = 1:10
#' )
#' check_consecutive(df, time = "date")
#'
#' @importFrom rlang := !! sym
#'
#' @export

check_consecutive <- function(
  data,
  time,
  unit = NULL,
  strict = FALSE,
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
      stop("'data' must have at least two rows to check consecutiveness.")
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

  # Subset relevant columns (unit and time) - ensure `time` is in Date format
  cols <- c(unit, time)
  data <- data |>
    dplyr::mutate(!!time := as.Date(.data[[time]])) |>
    dplyr::select(dplyr::all_of(cols))

  # Check for duplicated time entries
  if (!is.null(unit)) {
    duplicated_rows <- duplicated(data[, c(unit, time), drop = FALSE])
    if (any(duplicated_rows)) {
      stop(
        "Duplicated time units detected. Ensure each unit has ",
        "unique time points."
      )
    }
  } else {
    if (anyDuplicated(data[[time]])) {
      stop(
        "Duplicated time units detected. If the data contains multiple ",
        "spatial units, specify them using the 'unit' argument."
      )
    }
  }

  # Determine the time interval (e.g., day, week, month, year)
  interval <- get_time_interval(data, time = time, unit = unit)

  # Check consecutiveness within each 'unit' if unit is provided
  if (!is.null(unit)) {
    is_consecutive <- data |>
      dplyr::arrange(dplyr::across(dplyr::all_of(c(unit, time)))) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(unit))) |>
      dplyr::mutate(
        date_diffs = as.numeric(difftime(
          .data[[time]],
          dplyr::lag(.data[[time]]),
          units = "days"
        ))
      ) |>
      dplyr::filter(!is.na(.data$date_diffs)) |>
      dplyr::summarize(
        all_consecutive = dplyr::case_when(
          interval == "day" ~ all(.data$date_diffs == 1),
          interval == "week" ~ all(.data$date_diffs == 7),
          interval == "month" ~ all(
            .data$date_diffs >= 28 & .data$date_diffs <= 31
          ),
          interval == "year" ~ all(
            .data$date_diffs >= 350 & .data$date_diffs <= 370
          ),
          TRUE ~ FALSE
        ),
        .groups = "drop"
      ) |>
      dplyr::pull(.data$all_consecutive)

    # Combine results across all units
    is_consecutive <- all(is_consecutive)
  } else {
    # Check consecutiveness when 'unit' is not specified
    is_consecutive <- data |>
      dplyr::arrange(.data[[time]]) |>
      dplyr::mutate(
        date_diffs = as.numeric(difftime(
          .data[[time]],
          dplyr::lag(.data[[time]]),
          units = "days"
        ))
      ) |>
      dplyr::filter(!is.na(.data$date_diffs)) |>
      dplyr::summarize(
        all_consecutive = dplyr::case_when(
          interval == "day" ~ all(.data$date_diffs == 1),
          interval == "week" ~ all(.data$date_diffs == 7),
          interval == "month" ~ all(
            .data$date_diffs >= 28 & .data$date_diffs <= 31
          ),
          interval == "year" ~ all(
            .data$date_diffs >= 350 & .data$date_diffs <= 370
          ),
          TRUE ~ FALSE
        )
      ) |>
      dplyr::pull(.data$all_consecutive)
  }

  if (!isTRUE(is_consecutive)) {
    if (!isTRUE(strict)) {
      warning(
        "Some intervals between consecutive time points do not follow ",
        "the detected time interval: ",
        interval
      )
    } else {
      stop(
        "Some intervals between consecutive time points do not follow ",
        "the detected time interval: ",
        interval
      )
    }
  }

  # return the consecutivness as boolean
  return(is_consecutive)
}
