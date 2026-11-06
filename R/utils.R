#' .check_na
#' @description This function checks for NAs in a specified column and
#' returns a warning or error if there are any.
#' @param data A dataframe containing the dataset.
#' @param col_name A string representing the name of the column in `data`.
#' @param error Boolean, if FALSE return warning, if TRUE an error.
#' @return A warning specifying the columns with missing values
#'
#' @noRd
#'

.check_na <- function(col_name, data, error = FALSE) {
  if (!is.null(col_name) && col_name %in% names(data)) {
    if (anyNA(data[[col_name]])) {
      if (isTRUE(error)) {
        stop(paste("Missing values found in the '", col_name, "' column"))
      } else {
        warning(paste("Missing values found in the '", col_name, "' column"))
      }
    }
  }
}

#' .deprecate_arg
#' @description Resolves a soft-deprecated argument in favor of its
#' replacement. If only the deprecated argument is supplied, a deprecation
#' message is printed and its value is used. If both are supplied, a warning
#' is printed and the new argument takes precedence.
#' @param new The value passed to the new argument.
#' @param old The value passed to the deprecated argument.
#' @param new_name Character, name of the new argument.
#' @param old_name Character, name of the deprecated argument.
#' @return The resolved value to be used for the new argument.
#' @noRd
.deprecate_arg <- function(new, old, new_name, old_name) {
  if (!is.null(old)) {
    if (is.null(new)) {
      message(sprintf(
        "The `%s` argument is deprecated. Please use `%s` instead.",
        old_name,
        new_name
      ))
      new <- old
    } else {
      warning(sprintf(
        "Both `%s` and `%s` were supplied; `%s` will be used as %s has been deprecated.",
        old_name,
        new_name,
        new_name,
        old_name
      ))
    }
  }
  new
}

#' .validate_core_inputs
#' @description Validates the `data`, `var`, `time`, and `type` arguments
#' shared by the type-driven plotting functions ('cov'/'counts'/'inc'). Checks
#' that `data` is a data.frame, `var` (single, or a length-2 vector when
#' `pair = TRUE`) exists in `data`, is optionally numeric, and is checked for
#' missing values via `.check_na()`; that `time` exists in `data` and parses
#' as 'yyyy-mm-dd'; and that `type` (single, or length-2 when `pair = TRUE`)
#' is one of 'cov', 'counts', 'inc'.
#' @param data The `data` argument, forwarded unevaluated from the caller.
#' @param var The `var` argument, forwarded unevaluated from the caller.
#' @param time The `time` argument, forwarded unevaluated from the caller.
#' @param type The `type` argument to validate.
#' @param pair Logical, if TRUE `var` and `type` are expected to be
#' length-2 vectors (e.g. `plot_timeseries2()`, `plot_crosscorrelation()`).
#' @param var_numeric Logical, if TRUE `var` (both elements when `pair =
#' TRUE`) must be numeric.
#' @return Invisibly `TRUE` if all checks pass; otherwise throws an error.
#' @noRd
.validate_core_inputs <- function(
  data,
  var,
  time,
  type,
  pair = FALSE,
  var_numeric = TRUE
) {
  # Check data exists and is a data.frame
  if (missing(data)) {
    stop("Error: Missing required argument 'data'")
  } else if (!is.data.frame(data)) {
    stop("'data' should be a data.frame")
  }

  # Check 'var' exists, has the right length, and (optionally) is numeric
  if (missing(var)) {
    stop("Error: Missing required argument 'var'")
  } else if (isTRUE(pair)) {
    if (length(var) != 2) {
      stop("Error: 'var' must have length 2")
    } else if (!all(var %in% names(data))) {
      stop("The columns of the data do not include the 'var' argument")
    } else if (
      var_numeric &&
        (!is.numeric(data[[var[1]]]) || !is.numeric(data[[var[2]]]))
    ) {
      stop("'var' should be numeric")
    } else {
      .check_na(var[1], data)
      .check_na(var[2], data)
    }
  } else if (is.null(data[[var]])) {
    stop("No column of the data matches the 'var' argument")
  } else if (var_numeric && is.numeric(data[[var]]) == FALSE) {
    stop("'var' should be numeric")
  } else {
    .check_na(var, data)
  }

  # Check time exists, is in the data.frame and is in date format
  if (missing(time)) {
    stop("Error: Missing required argument 'time'")
  } else if (is.null(data[[time]])) {
    stop("'time' not found in the data")
  } else if (anyNA(.ymd_strict(data[[time]]))) {
    stop("'Date' should be in 'yyyy-mm-dd' format")
  }

  # Check that 'type' is valid
  if (isTRUE(pair)) {
    if (length(type) != 2) {
      stop("Error: 'type' must have length 2")
    } else if (!all(type %in% c("cov", "counts", "inc"))) {
      stop("type must be either 'cov', 'counts' or 'inc'")
    }
  } else if (!type %in% c("cov", "counts", "inc")) {
    stop("type must be either 'cov', 'counts' or 'inc'")
  }

  invisible(TRUE)
}

#' .resolve_pop
#' @description Resolves the `pop` argument shared by the type-driven
#' plotting functions ('cov'/'counts'/'inc'). If `type` includes "inc",
#' `pop` is required and validated (exists in `data`, checked for missing
#' values). Otherwise (all of `type` is "cov"/"counts"), a placeholder `pop`
#' column filled with `NA_real_` is synthesized when `pop` is not supplied,
#' since it is not used for those types.
#' @param data Data frame containing the `pop` column, if supplied.
#' @param pop Character, the `pop` argument as passed by the caller (or
#' NULL).
#' @param type Character vector ("cov"/"counts"/"inc"), single or length-2.
#' @return A list with `data` (with a synthesized `pop` column added if
#' necessary) and `pop` (the resolved column name).
#' @noRd
.resolve_pop <- function(data, pop, type) {
  if (any(type == "inc")) {
    if (is.null(pop)) {
      stop("'pop' required if type = 'inc'")
    } else if (is.null(data[[pop]])) {
      stop("No column of the data matches the 'pop' argument")
    } else {
      .check_na(pop, data)
    }
  } else if (all(type %in% c("cov", "counts")) && is.null(pop)) {
    pop <- "pop"
    data$pop <- rep(NA_real_, nrow(data))
  }
  list(data = data, pop = pop)
}

#' .check_transform
#' @description Validates the 'transform' argument against the set of
#' transforms supported by the plotting functions, and checks that
#' 'log10p1' is only used for case counts and incidence rates.
#' @param transform Character, the transform to validate.
#' @param type Character, the plot type ('cov', 'counts', or 'inc').
#' @noRd
.check_transform <- function(transform, type) {
  val_trans <- c(
    "log10p1",
    "asn",
    "atanh",
    "boxcox",
    "date",
    "exp",
    "hms",
    "identity",
    "log",
    "log10",
    "log1p",
    "log2",
    "logit",
    "modulus",
    "probability",
    "probit",
    "pseudo_log",
    "reciprocal",
    "reverse",
    "sqrt",
    "time"
  )
  if (!transform %in% val_trans) {
    stop("Invalid transform.")
  } else if (transform == "log10p1" && type == "cov") {
    stop(
      "Transform log10p1 is only available for case counts and incidence rates."
    )
  }
}

#' .snap_fps
#' @description Snaps a requested frames-per-second value to the closest
#' value that divides evenly into 100, which `gganimate`/`magick` require
#' to produce a valid gif. Prints a message if the value was adjusted.
#' @param fps Numerical, the requested frames per second.
#' @return The closest valid frames-per-second value.
#' @noRd
.snap_fps <- function(fps) {
  valid_fps <- c(
    100,
    50,
    25,
    20,
    10,
    5,
    4,
    2,
    1,
    0.9,
    0.8,
    0.5,
    0.4,
    0.25,
    0.2,
    0.1
  )
  fps_adj <- valid_fps[which.min(abs(valid_fps - fps))]
  if (fps != fps_adj) {
    message(paste0(
      "Adjusting the 'fps' to produce a valid gif. New fps: ",
      fps_adj
    ))
  }
  fps_adj
}


#' .ymd_strict
#'
#' Checks parsing of a date accoring to yyyy-mm-dd
#'
#' @param x a string to be parsed
#' @return an aggregated dataset
#' @noRd
.ymd_strict <- function(x) {
  parsed <- as.Date(x, format = "%Y-%m-%d")
  ifelse(!is.na(parsed) & format(parsed, "%Y-%m-%d") == x, parsed, as.Date(NA))
}

#' Make first element of string upper case
#'
#' @param x character
#'
#' @return the modified string
#' @noRd
.firstup <- function(x) {
  substr(x, 1, 1) <- toupper(substr(x, 1, 1))
  x
}
