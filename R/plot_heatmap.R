#' Heatmap plot
#'
#' @description Plots temporal heatmaps of covariates, case counts, or
#' incidence rates.
#'
#' @param data Data frame containing equally spaced (daily, weekly, monthly)
#' covariate or disease case observations for one or multiple locations.
#' @param var Name of the column identifying the variable to be plotted.
#' @param time Name of the variable that identifies the temporal dimension
#' of the data frame. Its values must be in date format ("yyyy-mm-dd")
#' representing the day of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param type Character that specifies the type of variable in `var`.
#' Possible values include 'cov' (covariate, default), 'counts' (case counts),
#' and 'inc' (case incidence). If `type='inc'`, `pop` is required.
#' @param pop Character identifying the variable name for population. Only
#' needed if `type='inc'`.
#' @param pt Numerical only used for `type='inc'`. It represents the scale
#' of the person-time (default 100,000) for incidence rates.
#' @param unit Name of the variable that identifies the different units for
#' which a time series is available, typically a spatial unit.
#' @param aggregate_space Name of variable used to define spatial
#' aggregation groups that contain the different units.
#' @param aggregate_time Temporal scale used to perform
#' temporal aggregation. Options are: "week" (ISO 8601) or "month".
#' @param aggregate_space_fun Character indicating the function to be used
#' in the aggregation over space for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param aggregate_time_fun Character indicating the function to be used
#' in the aggregation over time for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param transform Character, defaults to "identity" (i.e., no transformation).
#' Transforms the color ramp for better visualization. Useful options include
#' "log10p1" `log10(x+1)` useful for case counts and incidence with 0s, or
#' any of the in-built ggplot2 options such as  "log10" `log10(x)`, "log1p"
#' `log(x+1)`, and "sqrt" `sqrt(x)` (check all possible options using
#' `?scale_y_continuous`).
#' @param title Optional title of the plot.
#' @param var_label Character with a custom name for 'var'.
#' @param ylab Label for the y-axis.
#' @param xlab Label for the x-axis.
#' @param palette GHR, RColorBrewer or colorspace palette. Use "-" before
#' the palette name (e.g., "-Reds") to reverse it.
#' @param centering Numerical or "median", defaults to NULL. If set,
#' it centers the palette on that value.
#' @param area Deprecated, use `unit` instead.
#' @return A ggplot2 heatmap plot.
#' @export
#'
#' @examples
#' # Load data
#' data("dengue_MS")
#'
#' # Covariate heatmap with space aggregation
#' plot_heatmap(
#'   dengue_MS,
#'   var = "tmin",
#'   time = "date",
#'   var_label = "Minimum\ntemp.",
#'   type = "cov",
#'   unit = "micro_code",
#'   aggregate_space = "meso_code",
#'   palette = "Blue-Red"
#' )
#'
#' # Case count heatmap with log scale
#' plot_heatmap(
#'   dengue_MS,
#'   var = "dengue_cases",
#'   time = "date",
#'   type = "counts",
#'   unit = "micro_code",
#'   palette = "Reds",
#'   title = "Dengue counts",
#'   var_label = "Dengue \ncounts",
#'   transform = "log10p1"
#' )
#'
#' # Case incidence (for 1,000 persons) heatmap with space aggregation
#' plot_heatmap(
#'   dengue_MS,
#'   var = "dengue_cases",
#'   time = "date",
#'   type = "inc",
#'   pop = "population",
#'   pt = 1000,
#'   unit = "micro_code",
#'   aggregate_space = "meso_code",
#'   palette = "Purp"
#' )

plot_heatmap <- function(
  data,
  var,
  time,
  type = "cov",
  pop = NULL,
  pt = 100000,
  unit = NULL,
  aggregate_space = NULL,
  aggregate_time = "month",
  aggregate_space_fun = "mean",
  aggregate_time_fun = "mean",
  transform = "identity",
  title = NULL,
  var_label = NULL,
  ylab = NULL,
  xlab = NULL,
  palette = NULL,
  centering = NULL,
  area = NULL
) {
  # Input checks ----

  # Check if required arguments are missing
  args <- match.call()
  required_args <- c("data", "var", "time")
  missing_args <- setdiff(required_args, names(args))
  if (length(missing_args) > 0) {
    stop(paste(
      "Missing required argument(s):",
      paste(missing_args, collapse = ", ")
    ))
  }

  # Check data, var, time, and type (missing-argument presence already
  # checked above; 'data'/'var'/'time' are guaranteed to be supplied here)
  .validate_core_inputs(data, var, time, type)

  # Soft-deprecate 'area' in favor of 'unit'
  unit <- .deprecate_arg(unit, area, "unit", "area")

  # Check if 'unit' exists in data
  if (!is.null(unit) && is.null(data[[unit]])) {
    stop("No column of the data matches the 'unit' argument.")
  }

  # Check that 'aggregate_space' is valid if specified
  if (!is.null(aggregate_space) && is.null(data[[aggregate_space]])) {
    stop("No column of the data match the 'aggregate_space' argument.")
  }

  # Check that if 'aggregate_space' is valid unit is also specified
  if (!is.null(aggregate_space) && is.null(unit)) {
    stop("No 'unit' argument provided.")
  }

  # Check that centering can only be applied with identiy transform
  if (!is.null(centering) && transform != "identity") {
    stop("Centering is only possible if transform is set to 'identity'.")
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
  } else if (!missing(aggregate_space_fun) && type != "cov") {
    warning(paste0(
      "'aggregate_space_fun' for case counts and incidence rates ",
      "is predefined and cannot be modified."
    ))
  }

  # Check that 'aggregate_time' is valid if specified
  if (is.null(aggregate_time)) {
    aggregate_time <- get_time_interval(data = data, time = time, unit = unit)
    if (!(aggregate_time %in% c("week", "month"))) {
      stop(
        "The data is not 'weekly' or 'monthly'. ",
        "Please specify 'aggregate_time'."
      )
    }
  } else if (!(aggregate_time %in% c("week", "month"))) {
    stop("'aggregate_time' must be 'week' or 'month'.")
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
  } else if (!missing(aggregate_time_fun) && type != "cov") {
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

  # Check requirements and missings for 'pop' if specified
  resolved <- .resolve_pop(data, pop, type)
  data <- resolved$data
  pop <- resolved$pop

  # Check that the transform is valid
  .check_transform(transform, type)

  # Check for duplicated dates and consecutive time points
  if (is.null(unit)) {
    check_consecutive(data, time)
  } else {
    check_consecutive(data, time, unit)
  }

  # Aggregate covariates ----
  if (type == "cov") {
    # Aggregate the data if requested
    data <- aggregate_cov(
      data,
      var = var,
      time = time,
      unit = unit,
      aggregate_time = aggregate_time,
      aggregate_space = aggregate_space,
      aggregate_time_fun = aggregate_time_fun,
      aggregate_space_fun = aggregate_space_fun
    )

    # Rename for plotting
    data$plot_var <- data$var
  }

  # Aggregate counts and incidence ----
  if (type %in% c("counts", "inc")) {
    # Aggregate the dataset
    data <- aggregate_cases(
      data,
      cases = var,
      pop = pop,
      time = time,
      unit = unit,
      aggregate_time = aggregate_time,
      aggregate_space = aggregate_space,
      pt = pt
    )

    # Rename for plotting
    if (type == "inc") {
      data$plot_var <- (data$cases / data$pop) * pt
    } else if (type == "counts") {
      data$plot_var <- data$cases
    }
  }

  # Plotting ----

  # Default palette
  if (is.null(palette)) {
    if (type == "cov") {
      palette <- "IDE1"
    } else {
      palette <- "Purp"
    }
  }

  # Customize dates for heatmap
  data <- data |>
    dplyr::mutate(
      year = as.integer(substr(time, 1, 4)),
      time = as.integer(substr(time, 6, 7))
    ) |>
    dplyr::filter(time > 0)

  # Customize legend label
  legend <- var_label
  if (is.null(legend)) {
    legend <- switch(
      type,
      cov = var,
      inc = paste0(
        "Incidence\n(per ",
        format(pt, big.mark = ",", scientific = FALSE),
        ")"
      ),
      counts = "Case\ncounts"
    )
  }

  # Default axis labels
  if (is.null(xlab)) {
    xlab <- .firstup(aggregate_time)
  }
  if (is.null(ylab)) {
    ylab <- "Year"
  }

  # Define ggplot variables and common layout
  out <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = as.factor(.data$time),
      y = .data$year,
      fill = .data$plot_var
    )
  ) +
    ggplot2::geom_raster(alpha = 0.9) +
    ggplot2::theme_bw() +
    ggplot2::ylab(ylab) +
    ggplot2::xlab(xlab) +
    ggplot2::labs(fill = legend) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      legend.key = ggplot2::element_rect(color = "black"),
      axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5),
      axis.text.y = ggplot2::element_text(angle = 0, hjust = 1)
    ) +
    ggplot2::theme(legend.key.height = ggplot2::unit(0.9, "cm"))

  # Add title if not NULL
  if (!is.null(title)) {
    out <- out + ggplot2::ggtitle(title)
  }

  # Handle centering if not null
  if (!is.null(centering)) {
    # Compute stats for centering
    limit <- data |>
      dplyr::summarise(
        min = min(plot_var, na.rm = TRUE),
        med = stats::median(plot_var, na.rm = TRUE),
        max = max(plot_var, na.rm = TRUE)
      ) |>
      unlist()

    if (centering == "median") {
      centering <- limit[["med"]]
    } else {
      if (centering < limit[["min"]] || centering > limit[["max"]]) {
        stop(paste0(
          "The centering value must be within the range of the data ",
          "after all transformations"
        ))
      }
    }

    # normalized the selected midpoint on a 0-1 scale
    my_palette <- GHR_palette(palette)(n = 25) # Odd number, 13 is the centre
    rescaled_center <- (centering - limit[["min"]]) /
      (limit[["max"]] - limit[["min"]])
    values_pos <- c(
      seq(0, rescaled_center, length.out = 13)[1:12],
      rescaled_center,
      seq(rescaled_center, 1, length.out = 13)[2:13]
    )
    out <- out +
      ggplot2::scale_fill_gradientn(
        colors = my_palette,
        values = values_pos
      )
  } else if (is.null(centering)) {
    my_palette <- GHR_palette(palette)(n = 30)

    # Apply transformation and palette
    if (transform == "log10p1") {
      out <- out +
        ggplot2::scale_fill_gradientn(
          colors = my_palette,
          transform = log10p1_trans,
          breaks = log10p1_breaks_like(data$plot_var),
          labels = log10p1_breaks_like(data$plot_var)
        )
    } else {
      out <- out +
        ggplot2::scale_fill_gradientn(
          colors = my_palette,
          transform = transform
        )
    }
  }

  # NA label
  if (anyNA(data$plot_var)) {
    out <- out +
      ggplot2::geom_point(
        data = data.frame(lab = "NA"),
        x = NA,
        y = NA,
        fill = NA,
        size = 7,
        shape = 15,
        na.rm = TRUE,
        ggplot2::aes(color = .data$lab),
        show.legend = TRUE
      ) +
      ggplot2::scale_color_manual(
        values = c("NA" = "grey50"),
        guide = ggplot2::guide_legend(
          override.aes = list(fill = "grey50", color = "grey20")
        )
      ) +
      ggplot2::labs(color = "") +
      ggplot2::guides(
        fill = ggplot2::guide_colorbar(order = 1),
        color = ggplot2::guide_legend(order = 2)
      ) +
      ggplot2::theme(legend.key = ggplot2::element_blank())
  }

  # X-axis label
  if (aggregate_time == "month") {
    out <- out +
      ggplot2::scale_x_discrete(labels = function(x) month.abb[as.numeric(x)])
  } else if (aggregate_time == "week") {
    out <- out +
      ggplot2::scale_x_discrete(labels = function(x) {
        ifelse(as.numeric(x) %% 4 == 0, paste0("W", as.numeric(x)), "")
      })
  }

  # Y -axis label
  min_year <- min(data$year, na.rm = TRUE)
  max_year <- max(data$year, na.rm = TRUE)

  if (max_year - min_year > 10) {
    years <- seq(min_year, max_year, by = 2)
  } else {
    years <- seq(min_year, max_year, by = 1)
  }

  out <- out +
    ggplot2::scale_y_continuous(breaks = years)

  # If required split the plot into multiple facets for each unit
  if ((!is.null(unit) || !is.null(aggregate_space))) {
    out <- out + ggplot2::facet_wrap(~unit)
  }

  # Return final plot
  return(out)
}
