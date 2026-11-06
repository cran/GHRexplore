#' Choropleth map animation
#'
#'
#' @description Produces an animation of a choropleth map optionally
#' complemented by a synchronised time series plot.
#'
#' @param data Data frame containing equally spaced (daily, weekly, monthly)
#' covariate or case observations for one or multiple locations.
#' @param var Name of the column identifying the variable to be plotted.
#' @param time Name of the variable that identifies the temporal dimension
#' of the data frame. Its values must be in date format ("yyyy-mm-dd")
#' representing the day of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param filename Path indicating the filename where the resulting gif
#' animation should be saved.
#' @param type Character that specifies the type of variable in `var`.
#' Possible values include 'cov' (covariate, default), 'counts' (case counts),
#' and 'inc' (case incidence). If `type='inc'`, `pop` is required.
#' @param pop Character identifying the variable name for population. Only
#' needed if `type='inc'`.
#' @param pt Scale of the person-time (default 100,000) for incidence rates.
#' @param unit Name of the variable that identifies the different units for
#' which a time series is available, typically a spatial unit.
#' @param map `sf` object corresponding to the spatial unit
#' specified in 'unit'.
#' @param map_unit Name of the variable that identifies the different units
#' in the map object. If not specified, it assumes the same name as in
#' `unit`.
#' @param aggregate_time Temporal scale for visualization and aggregation.
#' Options include "year", "month", "week".
#' @param aggregate_time_fun Character indicating the function to be used
#' in the aggregation over time for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param transform Character, defaults to "identity" (i.e., no transformation).
#' Transforms the color ramp for better visualization. Useful options include
#' "log10p1" `log10(x+1)` for case counts and incidence with 0s, or
#' any of the in-built ggplot2 options such as  "log10" `log10(x)`,
#' "log1p" `log(x+1)`, and "sqrt" `sqrt(x)` (check all possible options using
#' `?scale_y_continuous`). I also applies to the optional time series plot.
#' @param title Optional title of the plot.
#' @param var_label Character with a custom name for the case or covariate
#' variable.
#' @param palette GHR, RColorBrewer or colorspace palette. Use "-" before the
#' palette name (e.g., "-Reds") to reverse it.
#' @param centering Numerical or "median", defaults to NULL. If set,
#' it centers the palette on that value.
#' @param bins Number of bins for categorization of numerical variables.
#' Defaults to NULL (no binning).
#' @param bins_method Method to compute the bins, only used when `bins` is not
#' NULL. Possible values are "quantile" (default) and "equal".
#' @param bins_label Optional labels for the bins. They must have the same
#' length as the number of bins. Defaults to NULL (default interval labels).
#' @param fps Animation frames per second, defaults to 1.
#' @param out_width Horizontal size in pixels for the map gif.
#' @param out_height Vertical size in pixels for the map gif.
#' @param ts_include If TRUE, include a time series with the average value of
#' the covariate across all units (type='cov'), the total number of cases
#' (type='counts') or total incidence (type='inc'). See [Details](#details).
#' @param ts_color Color for the progress bar of the time series plot. See
#' details.
#' @param ts_title Optional title for the time series plot. Defaults to NULL
#' (no title). Only used when `ts_include=TRUE`.
#' @param coordgrid Boolean indicating whether the coordinate grid should be
#' included in the visualization. Defaults to FALSE.
#' @param ... Additional aesthetics to be passed to geom_sf. Possible values
#' include `colour` (e.g., `colour="black"`), linewidth (e.g., `linewidth=0.1`),
#' linetype (e.g., `linetype=2`), and alpha (e.g., `alpha=0.8`).
#' @param area Deprecated, use `unit` instead.
#' @param map_area Deprecated, use `map_unit` instead.
#'
#' @return Invisibly returns the path to the saved gif file; called for its
#' side effect of writing the animation to disk.
#'
#' @details
#' The `magick` package is used to merge the two gifs when `ts_include=TRUE`,
#' which may run into memory issues. Please reduce the number of time points,
#' perform a temporal aggregation, or reduce the gif size if that happens.
#'
#' @export
#'
#'
#' @examples
#' \donttest{
#' library("sf")
#' data("dengue_MS")
#' data("map_MS")
#'
#' # Animation of monthly minimum temperature in 2002
#' animate_map(
#'   data = dengue_MS[dengue_MS$year == 2002, ],
#'   var = "tmin",
#'   time = "date",
#'   unit = "micro_code",
#'   map = map_MS,
#'   map_unit = "code",
#'   type = "cov",
#'   var_label = "Min Temp",
#'   filename = tempfile(fileext = ".gif")
#' )
#' }
animate_map <- function(
  data,
  var,
  time,
  unit = NULL,
  map,
  filename,
  type = "cov",
  pop = NULL,
  pt = 100000,
  map_unit = NULL,
  aggregate_time = NULL,
  aggregate_time_fun = "mean",
  transform = "identity",
  title = NULL,
  var_label = NULL,
  palette = NULL,
  centering = NULL,
  bins = NULL,
  bins_method = "quantile",
  bins_label = NULL,
  fps = 1,
  out_width = 600,
  out_height = 600,
  ts_include = FALSE,
  ts_color = "#168c81",
  ts_title = NULL,
  coordgrid = FALSE,
  ...,
  area = NULL,
  map_area = NULL
) {
  # Data checks ----

  # Dependencies
  if (!requireNamespace("gganimate", quietly = TRUE)) {
    stop(
      "Package 'gganimate' is required for this function but is not installed.",
      call. = FALSE
    )
  }
  # Dependencies
  if (!requireNamespace("magick", quietly = TRUE)) {
    stop(
      "Package 'magick' is required for this function but is not installed.",
      call. = FALSE
    )
  }

  # Check data, var, time, and type
  .validate_core_inputs(data, var, time, type)

  # Soft-deprecate 'area'/'map_area' in favor of 'unit'/'map_unit'
  unit <- .deprecate_arg(unit, area, "unit", "area")
  map_unit <- .deprecate_arg(map_unit, map_area, "map_unit", "map_area")
  if (is.null(unit)) {
    stop("Error: Missing required argument 'unit'")
  }

  # Check if 'unit' exists in data
  if (!is.null(unit) && is.null(data[[unit]])) {
    stop("No column of the data matches the 'unit' argument")
  }

  # Check that 'aggregate_time is 'year', 'month' or 'week'
  if (!is.null(aggregate_time)) {
    if (!aggregate_time %in% c("year", "month", "week")) {
      stop("aggregate_time can be 'year', 'month' or 'week'")
    }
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
  .check_na(time, data, error = TRUE)

  # Check for missing values in 'unit' if specified
  .check_na(unit, data, error = TRUE)

  # Check valid coordgrid
  if (!is.logical(coordgrid)) {
    stop("The argument 'coordgrid' must be a boolean.")
  }

  # Check map object and that map_unit is available
  if (!inherits(map, what = "sf")) {
    stop("The argument 'map' must be of class sf.")
  }
  if (is.null(map_unit)) {
    map_unit <- unit
  }
  if (is.null(map[[map_unit]])) {
    stop("The specified 'map_unit' variable cannot be found in 'map'.")
  }

  # Check bins
  if (!is.null(centering) && !is.null(bins)) {
    stop("Only one of 'centering' and 'bins' can be used.")
  }
  if (!is.null(bins)) {
    if (abs(bins - round(bins)) > 1e-10) {
      stop("bins must be an integer.")
    } else if (!bins_method %in% c("quantile", "equal")) {
      stop("bins_method must be 'quantile' or 'equal'.")
    } else if (!is.null(bins_label) && length(bins_label) != bins) {
      stop("The length of bins_label must be equal to the number of bins.")
    }
  }

  # Check requirements and missings for 'pop' if specified
  resolved <- .resolve_pop(data, pop, type)
  data <- resolved$data
  pop <- resolved$pop

  # Check that the transform is valid
  .check_transform(transform, type)

  # Check for duplicated dates and consecutive time points
  check_consecutive(data, time, unit)

  # Check filename extension
  if (!is.character(filename)) {
    stop("the argument 'filename' must be of type character.")
  } else if (substr(filename, nchar(filename) - 3, nchar(filename)) != ".gif") {
    stop("the extension of 'filename' must be '.gif'.")
  }

  # Connect data and sf ----

  # Check for mismatches in keys before merging
  # Ensure the keys are character vectors and trim whitespace
  map_keys <- trimws(as.character(unique(map[[map_unit]])))
  data_keys <- trimws(as.character(unique(data[[unit]])))

  # Check for mismatches after normalization
  missing_in_data <- setdiff(map_keys, data_keys)
  missing_in_map <- setdiff(data_keys, map_keys)

  if (length(missing_in_data) > 0 || length(missing_in_map) > 0) {
    if (length(missing_in_data) > 0) {
      warn1 <- paste0(
        "Values in 'map' not found in 'data': ",
        paste(missing_in_data, collapse = ", "),
        ". "
      )
    } else {
      warn1 <- ""
    }
    if (length(missing_in_map) > 0) {
      warn2 <- paste0(
        "Values in 'data' not found in 'map': ",
        paste(missing_in_map, collapse = ", "),
        ". "
      )
    } else {
      warn2 <- ""
    }
    warning("Some IDs do not match between map and data. ", warn1, warn2)
  }

  # Option A: no aggregation ----
  if (is.null(aggregate_time)) {
    # Prepare data for plotting
    plot_data <- data |>
      dplyr::select(
        dplyr::all_of(c(time, var, pop, unit))
      ) |>
      rlang::set_names(c("time", "cases", "pop", "unit")) |>
      dplyr::mutate(time = as.Date(time), inc = (.data$cases / .data$pop) * pt)

    if (type == "cov") {
      plot_data$var <- plot_data$cases
    }

    # Option B: aggregation ----
  } else {
    ## Option B.1: covariate ----
    if (type == "cov") {
      # Aggregate
      plot_data <- aggregate_cov(
        data,
        var = var,
        time = time,
        unit = unit,
        aggregate_time = aggregate_time,
        aggregate_time_fun = aggregate_time_fun
      )

      ## Option B.2: Counts or inc ----
    } else if (type %in% c("counts", "inc")) {
      # Aggregate
      plot_data <- aggregate_cases(
        data,
        cases = var,
        pop = pop,
        time = time,
        unit = unit,
        aggregate_time = aggregate_time,
        pt = pt
      )
    }
  }

  # Expand the map ----

  # Extract the unique dates from the aggregated data
  all_times <- unique(plot_data$time)

  # Create all combinations of map rows and the years we have in data
  map_expanded <- merge(map, data.frame(time = all_times))

  # Merge expanded map with aggregated data
  map_data <- merge(
    map_expanded,
    plot_data,
    by.x = c(map_unit, "time"),
    by.y = c("unit", "time"),
    all.x = TRUE
  )

  # Prepare plotting variable ----
  if (type == "inc") {
    map_data$plot_var <- map_data$inc
  } else if (type == "counts") {
    map_data$plot_var <- map_data$cases
  } else if (type == "cov") {
    map_data$plot_var <- map_data$var
  }

  # Plotting ----

  # Adjust fps (fps must be a factor of 100)
  fps_adj <- .snap_fps(fps)

  # Default palettes
  if (is.null(palette)) {
    if (type == "cov" && is.factor(map_data[["plot_var"]])) {
      palette <- "IDE2"
    } else if (type == "cov") {
      palette <- "IDE1"
    } else {
      palette <- "Purp"
    }
  }

  # Bin config
  if (!is.null(bins) && !is.factor(map_data[["plot_var"]])) {
    if (bins_method == "quantile") {
      if (is.null(bins_label)) {
        map_data <- map_data |>
          dplyr::mutate(
            plot_var2 = plot_var,
            plot_var = ggplot2::cut_number(plot_var, n = bins)
          )
      } else {
        map_data <- map_data |>
          dplyr::mutate(
            plot_var2 = plot_var,
            plot_var = ggplot2::cut_number(
              plot_var,
              n = bins,
              labels = bins_label
            )
          )
      }
    } else if (bins_method == "equal") {
      if (is.null(bins_label)) {
        map_data <- map_data |>
          dplyr::mutate(
            plot_var2 = plot_var,
            plot_var = ggplot2::cut_interval(plot_var, n = bins)
          )
      } else {
        map_data <- map_data |>
          dplyr::mutate(
            plot_var2 = plot_var,
            plot_var = ggplot2::cut_interval(
              plot_var,
              n = bins,
              labels = bins_label
            )
          )
      }
    }

    # Centering config
  } else if (!is.null(centering) && !is.factor(map_data[["plot_var"]])) {
    # Compute stats for centering
    limit <- map_data |>
      dplyr::summarise(
        min = min(plot_var, na.rm = TRUE),
        med = stats::median(plot_var, na.rm = TRUE),
        max = max(plot_var, na.rm = TRUE)
      ) |>
      unlist()

    if (centering == "median") {
      centering <- limit[["med"]]
    } else {
      if (centering < limit[["min"]] | centering > limit[["max"]]) {
        stop(paste0(
          "The centering value must be within the range of the data ",
          "after all transformations"
        ))
      }
    }
  }

  # Customize legend label
  if (type == "cov") {
    if (is.null(var_label)) {
      legend <- var
    } else {
      legend <- var_label
    }
  } else if (type == "inc") {
    if (is.null(var_label)) {
      legend <- paste0(
        "Incidence\n(per ",
        format(pt, big.mark = ",", scientific = FALSE),
        ")"
      )
    } else {
      legend <- var_label
    }
  } else if (type == "counts") {
    if (is.null(var_label)) {
      legend <- "Case\ncounts"
    } else {
      legend <- var_label
    }
  }

  # Base plot
  map_static <- ggplot2::ggplot(map_data) +
    ggplot2::geom_sf(ggplot2::aes(fill = plot_var), ...) +
    ggplot2::labs(fill = legend)

  # Include grid?
  if (isTRUE(coordgrid)) {
    map_static <- map_static +
      ggplot2::theme_bw()
  } else {
    map_static <- map_static +
      ggplot2::theme_void() +
      ggplot2::theme(plot.margin = ggplot2::unit(rep(0.1, 4), "cm")) +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank()
      )
  }

  # Add title if not NULL
  if (!is.null(title)) {
    map_static <- map_static +
      ggplot2::labs(title = paste0(title, ": {current_frame}"))
  } else {
    map_static <- map_static +
      ggplot2::labs(title = "{current_frame}")
  }

  # Customize color gradient
  if (is.factor(map_data[["plot_var"]])) {
    level_names <- unique(map_data$plot_var[!is.na(map_data$plot_var)])
    my_palette <- GHR_palette(palette, length(level_names))(
      n = length(level_names)
    )
    map_static <- map_static +
      ggplot2::scale_fill_manual(values = my_palette)
  } else if (!is.null(centering)) {
    # Centering

    # normalized the selected midpoint on a 0-1 scale
    my_palette <- GHR_palette(palette)(n = 25) # Odd number, 13 is the centre
    rescaled_center <- (centering - limit[["min"]]) /
      (limit[["max"]] - limit[["min"]])
    values_pos <- c(
      seq(0, rescaled_center, length.out = 13)[1:12],
      rescaled_center,
      seq(rescaled_center, 1, length.out = 13)[2:13]
    )
    map_static <- map_static +
      ggplot2::scale_fill_gradientn(
        colors = my_palette,
        values = values_pos
      )
  } else if (is.null(centering)) {
    # All other cases

    my_palette <- GHR_palette(palette)(n = 30)

    # Apply transformation and palette
    if (transform == "log10p1") {
      map_static <- map_static +
        ggplot2::scale_fill_gradientn(
          colors = my_palette,
          transform = log10p1_trans,
          breaks = log10p1_breaks_like(map_data$plot_var),
          labels = log10p1_breaks_like(map_data$plot_var)
        )
    } else {
      map_static <- map_static +
        ggplot2::scale_fill_gradientn(
          colors = my_palette,
          transform = transform
        )
    }
    map_static <- map_static
  }

  # Optional TS ----
  if (isTRUE(ts_include)) {
    data_ts <- sf::st_drop_geometry(map_data)
    data_ts$aggr <- 1

    # Recover dates for aggregate_time = "year" and "month"
    if (!is.null(aggregate_time)) {
      if (aggregate_time == "year") {
        data_ts$time <- as.Date(paste0(data_ts$time, "-01-01"))
      } else if (aggregate_time == "month") {
        data_ts$time <- as.Date(paste0(data_ts$time, "-01"))
      }
      if (aggregate_time == "week") {
        data_ts$time <- epiyw_to_date(data_ts$time)
      }
    }

    # Recover numerical data if binning
    if (!is.null(bins)) {
      data_ts$plot_var <- data_ts$plot_var2
    }

    # Warning for NAs
    if (any(is.na(data_ts$plot_var))) {
      message(
        "The NAs in the data will cause missing time points in the time ",
        "series when all units are aggregated."
      )
    }

    if (type == "cov") {
      data_ts <- aggregate_cov(
        data = data_ts,
        var = "plot_var",
        time = "time",
        unit = map_unit,
        aggregate_space = "aggr"
      )
      data_ts$plot_var <- data_ts$var
    } else {
      data_ts <- aggregate_cases(
        data = data_ts,
        cases = "cases",
        pop = "pop",
        time = "time",
        unit = map_unit,
        pt = pt,
        aggregate_space = "aggr"
      )
      if (type == "counts") {
        data_ts$plot_var <- data_ts$cases
      } else if (type == "inc") {
        data_ts$plot_var <- data_ts$inc
      }
    }

    # TS plot
    data_vline <- data.frame(time2 = unique(data_ts$time))
    ts_static <- ggplot2::ggplot() +
      ggplot2::geom_line(
        data = data_ts,
        ggplot2::aes(x = time, y = plot_var),
        color = "grey10",
        na.rm = TRUE
      ) +
      ggplot2::geom_vline(
        data = data_vline,
        ggplot2::aes(xintercept = time2),
        color = ts_color,
        linewidth = 1,
        alpha = 0.5
      ) +
      ggplot2::theme_bw() +
      ggplot2::theme(
        axis.title = ggplot2::element_text(size = 8),
        axis.text = ggplot2::element_text(size = 8),
        plot.margin = ggplot2::margin(t = 5, r = 15, b = 5, l = 5, unit = "pt")
      ) +
      ggplot2::ylab(gsub("\n", " ", legend)) +
      ggplot2::xlab("") +
      ggplot2::scale_x_date(date_labels = "%Y-%m-%d")

    # Apply transformation
    if (transform == "log10p1") {
      ts_static <- ts_static +
        ggplot2::scale_y_continuous(
          transform = log10p1_trans,
          breaks = log10p1_breaks_like(data_ts$plot_var),
          labels = log10p1_breaks_like(data_ts$plot_var)
        )
    } else {
      ts_static <- ts_static +
        ggplot2::scale_y_continuous(transform = transform)
    }

    if (!is.null(ts_title)) {
      ts_static <- ts_static +
        ggplot2::ggtitle(ts_title) +
        ggplot2::theme(plot.title = ggplot2::element_text(size = 10))
    }
  }

  # Write ----
  if (!isTRUE(ts_include)) {
    # Write gganimate gif directly
    map_anim <- map_static + gganimate::transition_manual(time)
    gganimate::anim_save(
      filename,
      map_anim,
      fps = fps_adj,
      nframes = length(all_times),
      res = 120,
      width = out_width,
      height = out_height,
      units = "px",
      renderer = gganimate::magick_renderer()
    )
  } else {
    # Save temporary gifs - map
    map_temp <- tempfile(fileext = ".gif")
    map_anim <- map_static + gganimate::transition_manual(time)
    gganimate::anim_save(
      map_temp,
      map_anim,
      fps = fps_adj,
      nframes = length(all_times),
      res = 120,
      width = out_width,
      height = out_height * 2 / 3,
      units = "px",
      renderer = gganimate::magick_renderer()
    )

    # Save temporary gifs - ts
    ts_temp <- tempfile(fileext = ".gif")
    ts_anim <- ts_static + gganimate::transition_manual(time2)
    gganimate::anim_save(
      ts_temp,
      ts_anim,
      fps = fps_adj,
      nframes = length(all_times),
      res = 120,
      width = out_width,
      height = out_height / 3,
      units = "px",
      renderer = gganimate::magick_renderer()
    )

    # Merge using magick
    img1 <- magick::image_read(map_temp)
    img2 <- magick::image_read(ts_temp)

    combined <- lapply(seq_len(min(length(img1), length(img2))), function(i) {
      magick::image_append(c(img1[i], img2[i]), stack = TRUE)
    })
    magick::image_destroy(img1)
    magick::image_destroy(img2)
    combined <- magick::image_join(combined)
    combined <- magick::image_animate(combined, delay = round(1 / fps * 100))
    magick::image_write(combined, filename)
  }

  # Return the final plot
  invisible(filename)
}
