#' Time series plot of two variables in two different axes
#'
#' @description Plots dual-axis time series of two covariates, case counts, or
#' incidence rates.
#'
#' @param data Data frame containing equally spaced (daily, weekly, monthly)
#' covariate or disease case observations for one or multiple locations.
#' @param var A character vector of length 2 (left axis, right axis) identifying
#' the variables to be plotted. Neither variable can be constant over the
#' plotted range, as this makes it impossible to compute a secondary axis
#' scale.
#' @param time Name of the variable that identifies the temporal dimension
#' of the data frame. Its values must be in date format ("yyyy-mm-dd")
#' representing the day of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param type A character vector of length 2 (left axis, right axis) that
#' specifies the types of variable in `var`. Possible values include
#' 'cov' (covariate, default), 'counts' (case counts), and 'inc' (case
#' incidence). If `type='inc'`, `pop` is required.
#' @param pop Character identifying the variable name for population. Only
#' needed if `type='inc'`.
#' @param pt Numerical only used for `type='inc'`. It represents the scale
#' of the person-time (default 100,000) for incidence rates.
#' @param unit Name of the variable that identifies the different units for
#' which a time series is available, typically a spatial unit.
#' @param aggregate_space Name of variable used to define spatial
#' aggregation groups that contain the different units.
#' @param aggregate_time Temporal scale used to perform
#' temporal aggregation. Options are: "week" (ISO 8601), "month", "year".
#' @param aggregate_space_fun Character indicating the function to be used
#' in the aggregation over space for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param aggregate_time_fun Character indicating the function to be used
#' in the aggregation over time for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param align Options to align the two plots. Defaults to "min", which forces
#' the minimum of the two variables to be aligned. Other options include "mean"
#' and "median".
#' @param title Optional title of the plot.
#' @param var_label A character vector of length 2 (left axis, right axis) with
#' custom names for the case or covariate variable.
#' @param legend Character with a custom name for the legend.
#' @param ylab A character vector of length 2  (left, right) for the y-axes.
#' @param xlab Label for the x-axis.
#' @param palette A character vector of length 2 (left axis, right axis)
#' indicating the colours (R or hex codes) to use for each of the two
#' variables.
#' @param alpha Numerical between 0 and 1 determining the transparency of the
#' lines. Defaults to 0.9.
#' @param area Deprecated, use `unit` instead.
#' @return A dual-axis ggplot2 time series plot.
#' @seealso [plot_timeseries] for single-axis time series plots.
#' @export
#'
#' @examples
#' # Load data
#' data("dengue_MS")
#' data("dengue_SP")
#'
#' # Plotting two covariates with temporal aggregation, align using the mean
#' plot_timeseries2(
#'   dengue_SP,
#'   var = c("temp_med", "precip_tot"),
#'   time = "date",
#'   align = "mean",
#'   aggregate_time = "month"
#' )
#'
#' # Plotting case incidence and a covariate with temporal aggregation
#' # and customized colours and labels
#' plot_timeseries2(
#'   dengue_SP,
#'   var = c("cases", "precip_tot"),
#'   type = c("inc", "cov"),
#'   var_label = c("Incidence", "Precipitation"),
#'   title = "Precipitation and dengue incidence in Sao Paulo",
#'   time = "date",
#'   pop = "pop",
#'   aggregate_time = "month",
#'   palette = c("darkgreen", "royalblue"),
#'   alpha = 0.8
#' )
#'
#' # Plotting case incidence and a covariate with spatial aggregation
#' plot_timeseries2(
#'   dengue_MS,
#'   var = c("dengue_cases", "pdsi"),
#'   type = c("inc", "cov"),
#'   pop = "population",
#'   time = "date",
#'   unit = "micro_code",
#'   aggregate_space = "meso_code"
#' )
#'
plot_timeseries2 <- function(
  data,
  var,
  time,
  type = c("cov", "cov"),
  pop = NULL,
  pt = 100000,
  unit = NULL,
  aggregate_space = NULL,
  aggregate_time = NULL,
  aggregate_space_fun = "mean",
  aggregate_time_fun = "mean",
  align = "min",
  title = NULL,
  var_label = NULL,
  legend = "Variable",
  ylab = NULL,
  xlab = NULL,
  palette = c("#168c81", "#B98AFB"),
  alpha = 0.9,
  area = NULL
) {
  # Input checks ----

  # Check data, var, time, and type
  .validate_core_inputs(data, var, time, type, pair = TRUE)

  # Soft-deprecate 'area' in favor of 'unit'
  unit <- .deprecate_arg(unit, area, "unit", "area")

  # Check if 'unit' exists in data
  if (!is.null(unit) && is.null(data[[unit]])) {
    stop("No column of the data matches the 'unit' argument")
  }

  # Check that 'aggregate_space' is valid if specified
  if (!is.null(aggregate_space) && is.null(data[[aggregate_space]])) {
    stop("No column of the data match the 'aggregate_space' argument")
  }

  # Check that if 'aggregate_space' is valid unit is also specified
  if (!is.null(aggregate_space) && is.null(unit)) {
    stop("No 'unit' argument provided")
  }

  # Check that 'aggregate_space_fun is one of the following functions
  # (sum , mean , median ) if specified.
  if (
    !is.null(aggregate_space) &&
      !aggregate_space_fun %in%
        c(
          "sum",
          "mean",
          "median"
        )
  ) {
    stop("aggregate_space_fun can be 'sum', 'mean' 'median'")
  } else if (!missing(aggregate_space_fun) && all(type != "cov")) {
    warning(paste0(
      "'aggregate_space_fun' for case counts and incidence rates ",
      "is predefined and cannot be modified."
    ))
  }

  # Check that 'aggregate_time' is valid if specified
  if (
    !is.null(aggregate_time) &&
      !(aggregate_time %in%
        c(
          "week",
          "month",
          "year"
        ))
  ) {
    stop("'aggregate_time' can be 'week','month', 'year'")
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
    stop("aggregate_time_fun can be 'sum', 'mean', 'median'")
  } else if (!missing(aggregate_time_fun) && all(type != "cov")) {
    warning(paste0(
      "'aggregate_time_fun' for case counts and incidence rates ",
      "is predefined and cannot be modified."
    ))
  }

  # Check for missing values in 'time'
  if (!is.null(time)) {
    .check_na(time, data, error = TRUE)
  }

  # Check for missing values in 'unit' if specified
  if (!is.null(unit)) {
    .check_na(unit, data, error = TRUE)
  }

  # Check requirements and missing for 'pop' if specified
  resolved <- .resolve_pop(data, pop, type)
  data <- resolved$data
  pop <- resolved$pop

  # palette check
  if (length(palette) != 2) {
    stop("'palette' must be of length 2")
  }

  # align check
  if (!align %in% c("min", "mean", "median")) {
    stop("'align' must be equal to either 'min', 'mean', or 'median'")
  }

  # alpha check
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha < 0 || alpha > 1) {
    stop("'alpha' must be a single numeric value between 0 and 1")
  }

  # Length var_label and ylab
  if (
    !is.null(var_label) &&
      (length(var_label) != 2 || !inherits(var_label, "character"))
  ) {
    stop("'var_label' must be a character vector of length 2")
  } else if (
    !is.null(ylab) && (length(ylab) != 2 || !inherits(ylab, "character"))
  ) {
    stop("'ylab' must be a character vector of length 2")
  }

  # Option A: single unit, no aggregation ----
  # 'unit' is not specified and 'aggregation' is not required
  # In this option data should be a single time series
  if (is.null(unit) && is.null(aggregate_space) && is.null(aggregate_time)) {
    # Check for duplicated dates and consecutive time points
    check_consecutive(data, time)

    # Prepare data for plotting - 1 and 2
    data1 <- .prep_var_no_agg(data, var[1], type[1], pop, time, NULL, pt, "1")
    data2 <- .prep_var_no_agg(data, var[2], type[2], pop, time, NULL, pt, "2")

    # Merge
    data <- dplyr::full_join(data1, data2, by = "time")
  } else if (
    !is.null(unit) && is.null(aggregate_space) && is.null(aggregate_time)
  ) {
    # Option B: multiple areas, no aggregation ----
    # 'unit' is specified and 'aggregation' is not required (Multiple TS)
    # Check for duplicated dates and consecutive time points
    check_consecutive(data, time, unit)

    # Warning too many areas
    if (length(unique(data[[unit]])) > 15) {
      warning(paste(
        "More than 15 time series detected.",
        "Try 'aggregate_space'?"
      ))
    }

    # Prepare data for plotting - 1 and 2
    data1 <- .prep_var_no_agg(data, var[1], type[1], pop, time, unit, pt, "1")
    data2 <- .prep_var_no_agg(data, var[2], type[2], pop, time, unit, pt, "2")

    # Merge
    data <- dplyr::full_join(data1, data2, by = c("time", "unit"))
  } else if (!is.null(aggregate_space) || !is.null(aggregate_time)) {
    # Option C: aggregation ----
    # aggregation over space or time is required
    # Check for duplicated dates and consecutive time points
    check_consecutive(data, time, unit)

    # Aggregate 1st and 2nd var
    data1 <- .prep_var_agg(
      data,
      var[1],
      type[1],
      pop,
      time,
      unit,
      pt,
      aggregate_space,
      aggregate_time,
      aggregate_space_fun,
      aggregate_time_fun,
      "1"
    )
    data2 <- .prep_var_agg(
      data,
      var[2],
      type[2],
      pop,
      time,
      unit,
      pt,
      aggregate_space,
      aggregate_time,
      aggregate_space_fun,
      aggregate_time_fun,
      "2"
    )

    # Merge
    data <- dplyr::full_join(data1, data2, by = c("time", "unit"))
  }

  # Plotting ----

  # Prepare plotting variables
  if (type[1] == "inc") {
    # 1st var
    data$plot_var1 <- data$inc1
  } else if (type[1] == "counts") {
    data$plot_var1 <- data$cases1
  } else if (type[1] == "cov") {
    data$plot_var1 <- data$var1
  }
  if (type[2] == "inc") {
    # 2nd var
    data$plot_var2 <- data$inc2
  } else if (type[2] == "counts") {
    data$plot_var2 <- data$cases2
  } else if (type[2] == "cov") {
    data$plot_var2 <- data$var2
  }

  # Temporal x axis
  if (!is.null(aggregate_time)) {
    if (aggregate_time == "week") {
      data$time <- epiyw_to_date(data$time)
    } else if (aggregate_time == "month") {
      data$time <- as.Date(
        paste(data$time, "01", sep = "-"),
        format = "%Y-%m-%d"
      )
    } else if (aggregate_time == "year") {
      data$time <- as.Date(
        paste(data$time, "01", "01", sep = "-"),
        format = "%Y-%m-%d"
      )
    }
  }

  # Default axis and legend labels
  if (!is.null(var_label)) {
    legend_label <- var_label
  } else {
    legend_label <- c(
      .default_legend_label(var[1], type[1]),
      .default_legend_label(var[2], type[2])
    )
  }

  if (is.null(xlab)) {
    xlab <- "Time"
  }

  if (is.null(ylab)) {
    if (!is.null(var_label)) {
      ylab <- c(var_label[1], var_label[2])
    } else {
      ylab <- c(
        .default_ylab(var[1], type[1], data, unit, aggregate_time, pt),
        .default_ylab(var[2], type[2], data, unit, aggregate_time, pt)
      )
    }
  }

  # Base graph
  out <- ggplot2::ggplot(data) +
    ggplot2::geom_line(
      ggplot2::aes(x = time, y = .data$plot_var1, color = legend_label[1]),
      alpha = alpha
    ) +
    ggplot2::theme_bw() +
    ggplot2::ylab(ylab[1]) +
    ggplot2::xlab(xlab) +
    ggplot2::theme(legend.position = "bottom")

  # 2nd axis
  range1 <- diff(range(data$plot_var1, na.rm = TRUE))
  range2 <- diff(range(data$plot_var2, na.rm = TRUE))
  if (isTRUE(range2 == 0)) {
    stop(sprintf(
      paste0(
        "'%s' is constant over the plotted range; a secondary axis ",
        "scale cannot be computed."
      ),
      var[2]
    ))
  }
  scale <- range1 / range2
  if (align == "min") {
    shift <- min(data$plot_var1, na.rm = TRUE) -
      min(data$plot_var2, na.rm = TRUE) * scale
  } else if (align == "mean") {
    shift <- mean(data$plot_var1, na.rm = TRUE) -
      mean(data$plot_var2, na.rm = TRUE) * scale
  } else if (align == "median") {
    shift <- stats::median(data$plot_var1, na.rm = TRUE) -
      stats::median(data$plot_var2, na.rm = TRUE) * scale
  }
  out <- out +
    ggplot2::geom_line(
      ggplot2::aes(
        x = time,
        y = .data$plot_var2 * scale + shift,
        color = legend_label[2]
      ),
      alpha = alpha
    ) +
    ggplot2::scale_y_continuous(
      sec.axis = ggplot2::sec_axis(
        ~ (. - shift) / scale,
        name = ylab[2]
      )
    )

  # Colors and legend
  col_vect <- stats::setNames(
    c(palette[1], palette[2]),
    c(legend_label[1], legend_label[2])
  )
  out <- out +
    ggplot2::scale_color_manual(values = col_vect, breaks = names(col_vect)) +
    ggplot2::labs(col = legend)

  # Facet
  if (!is.null(unit) || !is.null(aggregate_space)) {
    out <- out +
      ggplot2::facet_wrap(~unit)
  }

  # Add title if not NULL
  if (!is.null(title)) {
    out <- out + ggplot2::ggtitle(title)
  }

  # Customize time x axis labels for long time series
  nyears <- length(unique(format(as.Date(data$time), "%Y"))) # number of years

  # Adjust breaks dynamically: fewer labels for larger datasets
  if (nyears > 2) {
    if (!is.null(unit)) {
      break_interval <- ifelse(
        nyears > 50,
        "5 years",
        ifelse(nyears > 10, "2 years", "1 year")
      )
    } else {
      break_interval <- ifelse(
        nyears > 100,
        "5 years",
        ifelse(nyears > 50, "2 years", "1 year")
      )
    }
    out <- out +
      ggplot2::scale_x_date(
        date_breaks = break_interval,
        date_labels = "%Y",
        expand = ggplot2::expansion(mult = 0.02)
      ) +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5)
      )
  } else {
    out <- out +
      ggplot2::scale_x_date(date_labels = "%Y-%m-%d")

    if (!is.null(unit)) {
      out <- out +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = 90,
            hjust = 1,
            vjust = 0.5
          )
        )
    }
  }

  # return the final plot
  return(out)
}


#' .prep_var_no_agg
#' @description Prepares a single variable/axis of `plot_timeseries2()` for
#' plotting when no spatial or temporal aggregation is required (Options A
#' and B: single or multiple units).
#' @param data Data frame containing the raw input data.
#' @param var Name of the variable column for this axis.
#' @param type Type of `var`: "cov", "counts", or "inc".
#' @param pop Name of the population column.
#' @param time Name of the time column.
#' @param unit Optional name of the unit column (NULL if not used).
#' @param pt Scale of the person-time for incidence rates.
#' @param suffix Character appended to the resulting column names ("1" or "2").
#' @return A data frame with (suffixed) `time`, `unit` (if `unit` is not
#' NULL), `cases`, `pop`, `inc`, and, for `type == "cov"`, `var` columns.
#' @noRd
.prep_var_no_agg <- function(data, var, type, pop, time, unit, pt, suffix) {
  out <- data |>
    dplyr::select(dplyr::all_of(c(time, var, pop, unit))) |>
    rlang::set_names(c(
      "time",
      paste0("cases", suffix),
      paste0("pop", suffix),
      if (!is.null(unit)) "unit"
    ))
  out$time <- as.Date(out$time)
  if (!is.null(unit)) {
    out$unit <- as.character(out$unit)
  }
  out[[paste0("inc", suffix)]] <- (out[[paste0("cases", suffix)]] /
    out[[paste0("pop", suffix)]]) *
    pt
  if (type == "cov") {
    out[[paste0("var", suffix)]] <- out[[paste0("cases", suffix)]]
  }
  out
}

#' .prep_var_agg
#' @description Prepares a single variable/axis of `plot_timeseries2()` for
#' plotting when spatial and/or temporal aggregation is required (Option C),
#' dispatching to `aggregate_cov()` or `aggregate_cases()` depending on
#' `type`.
#' @inheritParams .prep_var_no_agg
#' @param aggregate_space,aggregate_time,aggregate_space_fun,aggregate_time_fun
#' Aggregation arguments forwarded to `aggregate_cov()`/`aggregate_cases()`.
#' @return An aggregated data frame with (suffixed) `cases`/`var`, `pop`, and
#' `inc` columns, as returned by `aggregate_cov()`/`aggregate_cases()`.
#' @noRd
.prep_var_agg <- function(
  data,
  var,
  type,
  pop,
  time,
  unit,
  pt,
  aggregate_space,
  aggregate_time,
  aggregate_space_fun,
  aggregate_time_fun,
  suffix
) {
  if (type == "cov") {
    out <- aggregate_cov(
      data,
      var = var,
      time = time,
      unit = unit,
      aggregate_time = aggregate_time,
      aggregate_space = aggregate_space,
      aggregate_space_fun = aggregate_space_fun,
      aggregate_time_fun = aggregate_time_fun
    )
    names(out)[names(out) == "var"] <- paste0("var", suffix)
  } else {
    out <- aggregate_cases(
      data,
      cases = var,
      pop = pop,
      time = time,
      unit = unit,
      aggregate_time = aggregate_time,
      aggregate_space = aggregate_space,
      pt = pt
    )
    names(out)[names(out) == "cases"] <- paste0("cases", suffix)
    names(out)[names(out) == "pop"] <- paste0("pop", suffix)
    names(out)[names(out) == "inc"] <- paste0("inc", suffix)
  }
  out
}

#' .default_legend_label
#' @description Builds the default legend label for a single variable/axis of
#' `plot_timeseries2()`, based on its `type`.
#' @param var Name of the variable column for this axis.
#' @param type Type of `var`: "cov", "counts", or "inc".
#' @return A character string with the default legend label.
#' @noRd
.default_legend_label <- function(var, type) {
  dplyr::case_when(
    type == "cov" ~ var,
    type == "counts" ~ "Case counts",
    type == "inc" ~ "Incidence"
  )
}

#' .default_ylab
#' @description Builds the default y-axis label for a single variable/axis of
#' `plot_timeseries2()`, based on its `type`.
#' @param var Name of the variable column for this axis.
#' @param type Type of `var`: "cov", "counts", or "inc".
#' @param data The (already prepared) plotting data frame, used to detect the
#' time interval for incidence labels.
#' @param unit Optional name of the unit column (NULL if not used).
#' @param aggregate_time Temporal aggregation scale, if any.
#' @param pt Scale of the person-time for incidence rates.
#' @return A character string with the default y-axis label.
#' @noRd
.default_ylab <- function(var, type, data, unit, aggregate_time, pt) {
  if (type == "cov") {
    return(var)
  }
  if (type == "counts") {
    return("Case counts")
  }
  # type == "inc"
  if (is.null(aggregate_time) && !is.null(unit)) {
    time_interval <- get_time_interval(
      data = data,
      time = "time",
      unit = "unit"
    )
  } else if (is.null(aggregate_time) && is.null(unit)) {
    time_interval <- get_time_interval(data = data, time = "time")
  } else {
    time_interval <- aggregate_time
  }
  paste0(
    "Incidence (",
    format(pt, big.mark = ",", scientific = FALSE),
    " person-",
    time_interval,
    ")"
  )
}
