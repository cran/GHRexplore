#' Cross-correlation function (CCF) plot for two time series
#'
#' @description Plots the correlation between one time series and lagged
#' versions of another across a range of lags.
#'
#' @param data Data frame containing equally spaced (daily, weekly, monthly)
#' covariate or disease case observations for one or multiple locations.
#' @param var A character vector of length 2 identifying the variables to
#' be included. The second variable is the one that is lagged.
#' @param time Name of the variable that identifies the temporal dimension
#' of the data frame. Its values must be in date format ("yyyy-mm-dd")
#' representing the day of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param type A character vector of length 2 that specifies the types of
#' variable in `var`. Possible values include 'cov' (covariate, default),
#' 'counts' (case counts), and 'inc' (case incidence). If `type='inc'`,
#' `pop` is required.
#' @param method Correlation method. Options include "pearson" (default),
#' "spearman" or "kendall".
#' @param lags Numerical vector indicating the lags at which the
#' cross-correlation should be computed. The second variable in 'var' will
#' be lagged.
#' @param pop Character identifying the variable name for population. Only
#' needed if `type='inc'`.
#' @param unit Name of the variable that identifies the different units for
#' which a time series is available, typically a spatial unit.
#' @param aggregate_space Name of variable used to define spatial
#' aggregation groups that contain the different units.
#' @param aggregate_space_fun Character indicating the function to be used
#' in the aggregation over space for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param facet If TRUE a separate time series for each space unit is plotted in
#' different facets.
#' @param title Optional title of the plot.
#' @param var_label A character vector of length 2 with custom names for 'var'
#' (in the same order).
#' @param legend Character with a custom name for the legend.
#' @param ylab Label for the y-axis.
#' @param xlab Label for the x-axis.
#' @param palette GHR, RColorBrewer or colorspace palette. Use "-" before
#' the palette name (e.g., "-Reds") to reverse it.
#' @param area Deprecated, use `unit` instead.
#'
#' @return A ggplot2 cross-correlation plot.
#'
#' @details Correlations are computed after deleting missing rows in the lag
#' data so that every correlation is computed with the same observations.
#'
#' @export
#'
#' @examples
#' # Load data
#' data("dengue_MS")
#' data("dengue_SP")
#'
#' # Cross-correlation (Pearson) between dengue counts and enso (single unit)
#' plot_crosscorrelation(
#'   data = dengue_SP,
#'   var = c("cases", "enso"),
#'   type = c("counts", "cov"),
#'   time = "date"
#' )
#'
#' # Cross-correlation (Spearman) between dengue inc and tmax for multiple areas
#' plot_crosscorrelation(
#'   data = dengue_MS,
#'   var = c("dengue_cases", "tmax"),
#'   type = c("inc", "cov"),
#'   pop = "population",
#'   time = "date",
#'   unit = "micro_name",
#'   method = "spearman"
#' )
#'
#' # Cross-correlation (Kendall) between dengue inc and pdsi for multiple areas
#' # aggregated by mesoregion, faceted, with custom labels
#' plot_crosscorrelation(
#'   data = dengue_MS,
#'   var = c("dengue_cases", "pdsi"),
#'   type = c("inc", "cov"),
#'   pop = "population",
#'   time = "date",
#'   unit = "micro_name",
#'   method = "kendall",
#'   aggregate_space = "meso_name",
#'   facet = TRUE,
#'   title = "Cross-correlation for meso areas"
#' )

plot_crosscorrelation <- function(
  data,
  var,
  time,
  type = c("cov", "cov"),
  method = "pearson",
  lags = 0:9,
  pop = NULL,
  unit = NULL,
  aggregate_space = NULL,
  aggregate_space_fun = "mean",
  facet = FALSE,
  title = NULL,
  var_label = NULL,
  legend = NULL,
  ylab = NULL,
  xlab = NULL,
  palette = NULL,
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
    stop("No column of the data matches the 'aggregate_space' argument")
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
  } else if (
    !is.null(aggregate_space) &&
      !missing(aggregate_space_fun) &&
      all(type != "cov")
  ) {
    message(paste0(
      "'aggregate_space_fun' for case counts and incidence rates ",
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

  # Default palette
  if (is.null(palette)) {
    palette <- ifelse(is.null(unit) | isTRUE(facet), "#168c81", "IDE2")
  }

  # Check lags
  if (!is.numeric(lags)) {
    stop("'lags' must be a numeric vector of positive integers (including 0)")
  } else if (any(lags < 0) || any(lags %% 1 != 0)) {
    stop("'lags' must be a numeric vector of positive integers (including 0)")
  }

  # Check facet
  if (isTRUE(facet) & is.null(unit)) {
    warning("Multiple facets not possible for a single time series")
  }

  # Assign fixed pt - it doesn't matter because it won't affect correlations
  pt <- 1e+05

  # Option A: single unit, no aggregation ----
  # 'unit' is not specified and 'aggregation' is not required
  # In this option data should be a single time series
  if (is.null(unit) && is.null(aggregate_space)) {
    # Check for duplicated dates and consecutive time points
    check_consecutive(data, time, strict = TRUE)

    # Prepare data for plotting - 1
    data1 <- data |>
      dplyr::select(
        dplyr::all_of(c(time, var[1], pop))
      ) |>
      rlang::set_names(c("time", "cases1", "pop1")) |>
      dplyr::mutate(
        time = as.Date(time),
        inc1 = (.data$cases1 / .data$pop1) * pt
      )
    if (type[1] == "cov") {
      data1$var1 <- data1$cases1
    }

    # Prepare data for plotting - 2
    data2 <- data |>
      dplyr::select(
        dplyr::all_of(c(time, var[2], pop))
      ) |>
      rlang::set_names(c("time", "cases2", "pop2")) |>
      dplyr::mutate(
        time = as.Date(time),
        inc2 = (.data$cases2 / .data$pop2) * pt
      )
    if (type[2] == "cov") {
      data2$var2 <- data2$cases2
    }

    # Merge
    data <- dplyr::full_join(data1, data2, by = "time")

    # Option B: multiple areas, no aggregation ----
    # 'unit' is specified and 'aggregation' is not required (Multiple time series)
  } else if (!is.null(unit) && is.null(aggregate_space)) {
    # Check for duplicated dates and consecutive time points
    check_consecutive(data, time, unit, strict = TRUE)

    # Warning too many areas
    if (length(unique(data[[unit]])) > 15) {
      warning(paste(
        "More than 15 time series detected.",
        "Try 'aggregate_space'?"
      ))
    }

    # Prepare data for plotting - 1
    data1 <- data |>
      dplyr::select(
        dplyr::all_of(c(time, var[1], pop, unit))
      ) |>
      rlang::set_names(c("time", "cases1", "pop1", "unit")) |>
      dplyr::mutate(
        time = as.Date(time),
        unit = as.character(unit),
        inc1 = (.data$cases1 / .data$pop1) * pt
      )
    if (type[1] == "cov") {
      data1$var1 <- data1$cases1
    }

    # Prepare data for plotting - 2
    data2 <- data |>
      dplyr::select(
        dplyr::all_of(c(time, var[2], pop, unit))
      ) |>
      rlang::set_names(c("time", "cases2", "pop2", "unit")) |>
      dplyr::mutate(
        time = as.Date(time),
        unit = as.character(unit),
        inc2 = (.data$cases2 / .data$pop2) * pt
      )
    if (type[2] == "cov") {
      data2$var2 <- data2$cases2
    }

    # Merge
    data <- dplyr::full_join(data1, data2, by = c("time", "unit"))

    # Option C: aggregation ----
  } else if (!is.null(aggregate_space)) {
    # Check for duplicated dates and consecutive time points
    check_consecutive(data, time, unit, strict = TRUE)

    ## Option C.1: covariate ----
    if (type[1] == "cov") {
      # Aggregate
      data1 <- aggregate_cov(
        data, # 1st var
        var = var[1],
        time = time,
        unit = unit,
        aggregate_space = aggregate_space,
        aggregate_space_fun = aggregate_space_fun
      )
      names(data1)[names(data1) == "var"] <- "var1"
    }

    if (type[2] == "cov") {
      # Aggregate
      data2 <- aggregate_cov(
        data, # 2nd var
        var = var[2],
        time = time,
        unit = unit,
        aggregate_space = aggregate_space,
        aggregate_space_fun = aggregate_space_fun
      )
      names(data2)[names(data2) == "var"] <- "var2"
    }

    # Option C.2: Counts or inc ----
    if (type[1] %in% c("counts", "inc")) {
      # Aggregate
      data1 <- aggregate_cases(
        data, # 1st var
        cases = var[1],
        pop = pop,
        time = time,
        unit = unit,
        aggregate_space = aggregate_space,
        pt = pt
      )
      names(data1)[names(data1) == "cases"] <- "cases1"
      names(data1)[names(data1) == "pop"] <- "pop1"
      names(data1)[names(data1) == "inc"] <- "inc1"
    }

    if (type[2] %in% c("counts", "inc")) {
      # Aggregate
      data2 <- aggregate_cases(
        data, # 2nd var
        cases = var[2],
        pop = pop,
        time = time,
        unit = unit,
        aggregate_space = aggregate_space,
        pt = pt
      )
      names(data2)[names(data2) == "cases"] <- "cases2"
      names(data2)[names(data2) == "pop"] <- "pop2"
      names(data2)[names(data2) == "inc"] <- "inc2"
    }

    # Merge
    data <- dplyr::full_join(data1, data2, by = c("time", "unit"))
  }

  # Lags and correlations ----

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

  # Lag second variable and compute correlation
  data_lagged <- .lag_crosscor(
    data,
    name1 = "plot_var1",
    name2 = "plot_var2",
    time = "time",
    unit = "unit",
    lag = lags,
    method = method
  )

  # Plotting ----

  # Default axis and legend labels
  if (is.null(legend)) {
    legend <- "Unit"
  }
  if (is.null(xlab)) {
    xlab <- "Lag"
    if (!is.null(var_label)) {
      xlab <- paste0(xlab, " (", var_label[2], ")")
    } else {
      xlab <- paste0(xlab, " (", var[2], ")")
    }
  }

  if (is.null(ylab)) {
    if (!is.null(var_label)) {
      ylab <- c(var_label[1], var_label[2])
    } else {
      var_label <- var
      if (type[1] == "cov") {
        # 1st axis
        ylab <- var[1]
      } else if (type[1] == "counts") {
        ylab <- "case counts"
      } else if (type[1] == "inc") {
        ylab <- "incidence"
      }

      if (type[2] == "cov") {
        # 2nd axis
        ylab <- c(ylab, var[2])
      } else if (type[2] == "counts") {
        ylab <- c(ylab, "case counts")
      } else if (type[2] == "inc") {
        ylab <- c(ylab, "incidence")
      }
    }
    ylab <- paste0(
      .firstup(method),
      "'s correlation (",
      paste(ylab, collapse = " vs. "),
      ")"
    )
  }

  # Base graph
  out <- ggplot2::ggplot(
    data_lagged,
    ggplot2::aes(x = .data$lag, y = .data$correlation, color = unit)
  ) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "black",
      alpha = 0.2
    ) +
    ggplot2::geom_hline(yintercept = -1, color = "black", alpha = 0.2) +
    ggplot2::geom_hline(yintercept = 1, color = "black", alpha = 0.2) +
    ggplot2::theme_bw() +
    ggplot2::ylab(ylab) +
    ggplot2::xlab(xlab) +
    ggplot2::scale_x_continuous(breaks = lags) +
    ggplot2::ylim(c(-1, 1))

  # Add title if not NULL
  if (!is.null(title)) {
    out <- out + ggplot2::ggtitle(title)
  }

  # Customize color for single time series plot (inc facet==TRUE and highlight)
  if (!is.null(palette)) {
    my_palette <- GHR_palette(palette, 3)(3)
    single_color <- my_palette[3]
  }

  # Customize plot for single time series and facet == FALSE
  if (is.null(unit) || length(unique(data_lagged$unit)) == 1) {
    # Message for a single time series and color ramp
    if (length(unique(my_palette)) > 1) {
      message(paste0(
        "A color ramp was selected for a single time series. ",
        "Please select a single color to have more control."
      ))
    }

    out$layers[[1]] <- NULL # substitute geom_line

    out <- out +
      ggplot2::geom_line(color = single_color) +
      ggplot2::geom_point(color = single_color) +
      ggplot2::theme(legend.position = "none")
  } else if (length(unique(data_lagged$unit)) >= 1 && !isTRUE(facet)) {
    # Customize plot for many areas - Adjust legend columns dynamically
    legend_cols <- ifelse(length(unique(data_lagged[["unit"]])) > 15, 2, 1)
    out <- out +
      ggplot2::guides(color = ggplot2::guide_legend(ncol = legend_cols))
  }

  # Customize plot if facet == TRUE
  if (isTRUE(facet) && (!is.null(unit) || !is.null(aggregate_space))) {
    # Message for a single time series and color ramp
    if (length(unique(my_palette)) > 1) {
      message(paste0(
        "A color ramp was selected for a single time series. ",
        "Please select a single color to have more control."
      ))
    }

    out$layers[[1]] <- NULL # substitute geom_line
    out <- out +
      ggplot2::geom_line(color = single_color) +
      ggplot2::geom_point(color = single_color) +
      ggplot2::facet_wrap(~unit) +
      ggplot2::guides(color = "none")
  }

  # Customize colors if multiple time series are detected and facet = FALSE
  if (
    facet == FALSE &&
      !is.null(data_lagged$unit) &&
      length(unique(data_lagged$unit)) > 1
  ) {
    nunit <- length(unique(out$data$unit))
    my_palette <- GHR_palette(palette, nunit)(nunit)
    out <- out + ggplot2::scale_color_manual(values = my_palette, name = legend)
  }

  # return the final plot
  return(out)
}


#' Lag variables in cross-correlation plots. Simplified functions with respect
#' to the version available in GHRmodel::lag_cov
#'
#' @param data A \code{data.frame} containing equally spaced observations.
#' @param name1 A character vector: name of the variable (or variables) to fix
#' in time.
#' @param name2 A character vector: name of the variable (or variables) to lag.
#' @param time A single character string: name of the time-index variable (e.g.,
#' \code{"date"}).
#' @param unit Name of the variable that identifies the different units.
#' @param lag  A numeric vector of one or more positive integers. Each value is
#' interpreted as a 'lag' (i.e. shift the series backward by \eqn{k}
#' observations).
#' @param method Correlation computation method. Options include "pearson"
#' (default), "spearman" or "kendall".
#'
#' @returns A data.frame with the cross-correlation by lag
#' @noRd
.lag_crosscor <- function(data, name1, name2, time, unit, lag, method) {
  # With spatial units ----
  if ("unit" %in% names(data)) {
    # Order
    ord_data <- data |>
      dplyr::group_by(dplyr::across(tidyr::all_of(unit))) |>
      dplyr::arrange(dplyr::across(tidyr::all_of(c(unit, time))))

    # Create lagged columns
    lag_data <- ord_data |>
      dplyr::mutate(
        dplyr::across(
          .cols = tidyr::all_of(name2),
          .fns = stats::setNames(
            lapply(lag, function(k) function(x) dplyr::lag(x, n = k)),
            paste0("l", lag)
          ),
          .names = "{.col}.{.fn}"
        )
      )

    # Delete missings in lagged variables
    lag_cols <- dplyr::select(
      dplyr::ungroup(lag_data),
      dplyr::starts_with(paste0(name2, ".l"))
    )
    lag_data <- lag_data[stats::complete.cases(lag_cols), ]

    # Compute correlations
    cor_data <- lag_data |>
      dplyr::summarise(
        dplyr::across(
          dplyr::starts_with(paste0(name2, ".l")),
          ~ cor(
            .data[[name1]],
            .x,
            method = method,
            use = "complete.obs"
          ),
          .names = "cor_{col}"
        )
      ) |>
      dplyr::ungroup()
  } else {
    # Temporal dataset ----

    # Order
    ord_data <- dplyr::arrange(data, .data[[time]])

    # Create lagged columns
    lag_data <- ord_data |>
      dplyr::mutate(
        dplyr::across(
          .cols = tidyr::all_of(name2),
          .fns = stats::setNames(
            lapply(lag, function(k) function(x) dplyr::lag(x, n = k)),
            paste0("l", lag)
          ),
          .names = "{.col}.{.fn}"
        )
      )

    # Delete missings in lagged variables
    lag_cols <- dplyr::select(lag_data, dplyr::starts_with(paste0(name2, ".l")))
    lag_data <- lag_data[stats::complete.cases(lag_cols), ]

    # Compute correlations
    cor_data <- lag_data |>
      dplyr::summarise(
        dplyr::across(
          dplyr::starts_with(paste0(name2, ".l")),
          ~ cor(
            .data[[name1]],
            .x,
            method = method,
            use = "pairwise.complete.obs"
          ),
          .names = "cor_{col}"
        )
      )
  }

  # Parse
  out_data <- tidyr::pivot_longer(
    cor_data,
    cols = dplyr::starts_with("cor_"),
    names_to = "lag",
    values_to = "correlation"
  )
  out_data$lag <- as.numeric(gsub(
    paste0("cor_", name2, ".l"),
    "",
    out_data$lag
  ))
  out_data <- as.data.frame(out_data)

  return(out_data)
}
