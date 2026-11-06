#' Choropleth map
#'
#' @import ggplot2
#'
#' @description Plots a choropleth map of covariates, case counts, or incidence
#' rates.
#'
#' @param data Data frame containing equally spaced (daily, weekly, monthly)
#' covariate or case observations for one or multiple locations.
#' @param var Name of the column identifying the variable to be plotted.
#' @param time Name of the variable that identifies the temporal dimension
#' of the data frame. Its values must be in date format ("yyyy-mm-dd")
#' representing the day of observation for daily data, the first day of the
#' week for weekly, or the first day of the month for monthly observations.
#' @param unit Name of the variable that identifies the different units for
#' which a time series is available, typically a spatial unit.
#' @param map `sf` object corresponding to the spatial unit
#' specified in 'unit'.
#' @param type Character that specifies the type of variable in `var`.
#' Possible values include 'cov' (covariate, default), 'counts' (case counts),
#' and 'inc' (case incidence). If `type='inc'`, `pop` is required.
#' @param pop Character identifying the variable name for population. Only
#' needed if `type='inc'`.
#' @param pt Scale of the person-time (default 100,000) for incidence rates.
#' @param map_unit Name of the variable that identifies the different units
#' in the map object. If not specified, it assumes the same name as in
#' `unit`.
#' @param aggregate_time Temporal scale for visualization and aggregation.
#' Options include "all" (across all time points) and "year" (default).
#' @param aggregate_time_fun Character indicating the function to be used
#' in the aggregation over time for `type="cov"`. Options are "mean" (default),
#' "median", "sum". For case counts and incidence, "sum" is always applied.
#' @param transform Character, defaults to "identity" (i.e., no transformation).
#' Transforms the color ramp for better visualization. Useful options include
#' "log10p1" `log10(x+1)` for case counts and incidence with 0s, or
#' any of the in-built ggplot2 options such as  "log10" `log10(x)`, "log1p"
#' `log(x+1)`,  and "sqrt" `sqrt(x)` (check all possible options using
#' `?scale_y_continuous`).
#' @param title Optional title of the plot.
#' @param var_label Character with a custom name for the case or covariate
#' variable.
#' @param palette GHR, RColorBrewer or colorspace palette. Use "-" before
#' the palette name (e.g., "-Reds") to reverse it.
#' @param centering Numerical or "median", defaults to NULL. If set,
#' it centers the palette on that value.
#' @param bins Number of bins for categorization of numerical variables.
#' Defaults to NULL (no binning). Can't be used if using `centering` or
#' `transform`.
#' @param bins_method Method to compute the bins, only used when `bins`
#' is not NULL.  Possible values are "quantile" (default) and "equal".
#' @param bins_label Optional labels for the bins. They must have the
#' same length as the number of bins. Defaults to NULL (default interval
#' labels).
#' @param coordgrid Boolean indicating whether the coordinate grid should be
#' included in the visualization. Defaults to FALSE.
#' @param ... Additional arguments to be passed to `geom_sf`. Possible values
#' include `colour` (e.g., `colour="black"`), linewidth (e.g., `linewidth=0.1`),
#' linetype (e.g., `linetype=2`), and alpha (e.g., `alpha=0.8`).
#' @param area Deprecated, use `unit` instead.
#' @param map_area Deprecated, use `map_unit` instead.
#' @param by_year Defunct. Use 'aggregate_time' instead.
#'
#' @return A ggplot2 choropleth map.
#' @export
#'
#'
#' @examples
#' # Load data
#' library("sf")
#' data("dengue_MS")
#' data("map_MS")
#'
#' # Temporal average of a covariate
#' plot_map(
#'   data = dengue_MS,
#'   var = "tmin",
#'   time = "date",
#'   type = "cov",
#'   unit = "micro_code",
#'   map = map_MS,
#'   map_unit = "code",
#'   aggregate_time = "all",
#'   aggregate_time_fun = "mean",
#'   palette = "Reds",
#'   var_label = "Min Temp."
#' )
#'
#' # Categorical covariate
#' plot_map(
#'   data = dengue_MS,
#'   var = "biome_name",
#'   time = "date",
#'   unit = "micro_code",
#'   aggregate_time = "all",
#'   map = map_MS,
#'   map_unit = "code",
#'   palette = "Viridis",
#'   var_label = "Biome"
#' )
#'
#' # Case counts by year (log)
#' dengue_MS |>
#'   plot_map(
#'     var = "dengue_cases",
#'     time = "date",
#'     type = "counts",
#'     unit = "micro_code",
#'     pop = "population",
#'     map = map_MS,
#'     map_unit = "code",
#'     palette = "Reds",
#'     transform = "log10p1"
#'   )
#'
#' # Case incidence by year, binned
#' plot_map(
#'   dengue_MS,
#'   var = "dengue_cases",
#'   type = "inc",
#'   time = "date",
#'   unit = "micro_code",
#'   pop = "population",
#'   pt = 1000,
#'   map = map_MS,
#'   map_unit = "code",
#'   bins = 5,
#'   palette = "Viridis"
#' )

plot_map <- function(
  data,
  var,
  time,
  unit = NULL,
  map,
  type = "cov",
  pop = NULL,
  pt = 100000,
  map_unit = NULL,
  aggregate_time = "year",
  aggregate_time_fun = "mean",
  transform = "identity",
  title = NULL,
  var_label = NULL,
  palette = NULL,
  centering = NULL,
  bins = NULL,
  bins_method = "quantile",
  bins_label = NULL,
  coordgrid = FALSE,
  ...,
  area = NULL,
  map_area = NULL,
  by_year = NULL
) {
  # Data checks ----

  # Deprecated arguments
  if (!is.null(by_year)) {
    stop(paste0(
      "The argument 'by_year' has been deprecated. Please use ",
      "'aggregate_time' instead."
    ))
  }

  # Check data, var, time, and type ('var' may be numeric, factor, or
  # character here since categorical covariates are allowed)
  .validate_core_inputs(data, var, time, type, var_numeric = FALSE)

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

  # Check that 'aggregate_time is 'all' or 'year'
  if (!aggregate_time %in% c("all", "year")) {
    stop("aggregate_time can be 'all' or 'year'")
  }

  # Check that 'aggregate_time_fun is one of the following functions
  # (sum , mean , median) if specified.
  if (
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

  # map_unit NULL, assume unit
  if (is.null(map_unit)) {
    map_unit <- unit
  }

  # Centering can only be applied with identiy transform
  if (!is.null(centering) && transform != "identity") {
    stop("Centering is only possible if transform is set to 'identity'.")
  }

  # Bins and centering/transform are not supported
  if (!is.null(bins) && (!is.null(centering) || transform != "identity")) {
    stop("'bins' is not compatible with 'centering' or 'transform'.")
  }

  # Check bins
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

  # Check valid coordgrid
  if (!is.logical(coordgrid)) {
    stop("The argument 'coordgrid' must be a boolean.")
  }

  # Check for duplicated dates and consecutive time points
  if (is.null(unit)) {
    check_consecutive(data, time)
  } else {
    check_consecutive(data, time, unit)
  }

  # Connect data and sf ----
  # Check for mismatches in keys before merging
  map_keys <- as.character(unique(map[[map_unit]]))
  data_keys <- as.character(unique(data[[unit]]))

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

  # Covariate ----
  if (type == "cov") {
    # Check that var is numeric or a factor
    if (
      !inherits(data[[var]], c("integer", "numeric", "factor", "character"))
    ) {
      stop("'var' should be numeric or a factor.")
    }

    ## Factor ----
    if (inherits(data[[var]], c("factor", "character"))) {
      # transform, centering and bins ignored with categorical variables
      if (transform != "identity") {
        warning("'transform' ignored for categorical 'var'.")
      }
      if (!is.null(centering)) {
        warning("'centering' ignored for categorical 'var'.")
      }
      if (!is.null(bins)) {
        warning("'bins' ignored for categorical 'var'.")
      }

      data[["plot_var"]] <- as.factor(data[[var]])
      data_unique <- data
      data_unique$unit <- data[[unit]]

      # Check the covariate is time-invariant during all period
      if (aggregate_time == "all") {
        data_distinct <- data_unique |>
          dplyr::group_by(unit) |>
          dplyr::summarise(
            n_unique = dplyr::n_distinct(plot_var),
            .groups = "keep"
          ) |>
          dplyr::ungroup()

        if (any(data_distinct$n_unique > 1)) {
          stop(paste0(
            "plot_map does not accept time-varying categorical covariates. ",
            "You may want to try setting aggregate_time='year'"
          ))
        } else {
          # Proceed if so
          data_unique <- data_unique |>
            dplyr::group_by(unit) |>
            dplyr::filter(!duplicated(plot_var)) |>
            dplyr::ungroup()

          # Add geometries
          map_data <- merge(
            map,
            data_unique,
            by.x = map_unit,
            by.y = unit,
            all.x = TRUE
          )
        }

        # Check the covariate is time-invariant within years
      } else if (aggregate_time == "year") {
        data_unique$year <- as.numeric(format(data[[time]], "%Y"))
        data_distinct <- data_unique |>
          dplyr::group_by(unit, .data$year) |>
          dplyr::summarise(
            n_unique = dplyr::n_distinct(plot_var),
            .groups = "keep"
          ) |>
          dplyr::ungroup()

        if (any(data_distinct$n_unique > 1)) {
          stop(paste0(
            "plot_map does not accept time-varying categorical covariates."
          ))
        } else {
          # Proceed if so
          data_unique <- data_unique |>
            dplyr::group_by(unit, .data$year) |>
            dplyr::filter(!duplicated(plot_var)) |>
            dplyr::ungroup()

          # Add geometries with yearly expansion
          map_expanded <- map |>
            dplyr::rowwise() |>
            dplyr::mutate(year = list(unique(data_unique$year))) |>
            tidyr::unnest(year)
          map_data <- merge(
            map_expanded,
            data_unique,
            by.x = c(map_unit, "year"),
            by.y = c("unit", "year"),
            all.x = TRUE
          )
        }
      }
    } else if (is.numeric(data[[var]])) {
      # Numeric ----
      # If aggregate_time == "year", add a 'year' column to the data
      if (aggregate_time == "year") {
        data_agg <- data |>
          aggregate_cov(
            var = var,
            time = time,
            unit = unit,
            aggregate_time = "year",
            aggregate_time_fun = aggregate_time_fun
          )
      } else {
        data_agg <- data |>
          dplyr::group_by(!!rlang::sym(unit)) |>
          dplyr::summarise(
            var = match.fun(aggregate_time_fun)(
              !!rlang::sym(var),
              na.rm = TRUE
            ),
            .groups = "drop"
          )
      }

      # Rename for plotting
      data_agg$plot_var <- data_agg$var

      # Expand the map if aggregate_time == "year"
      if (aggregate_time == "year") {
        # Extract the unique years from the aggregated data
        all_years <- unique(data_agg$time)

        # Create all combinations of map rows and the years we have in data
        map_expanded <- map |>
          dplyr::rowwise() |>
          dplyr::mutate(year = list(all_years)) |>
          # Attach the list of years to each row
          tidyr::unnest(year)

        # Merge expanded map with aggregated data
        map_data <- merge(
          map_expanded,
          data_agg,
          by.x = c(map_unit, "year"),
          by.y = c("unit", "time"),
          all.x = TRUE
        )
      } else {
        # If aggregate_time == "all", just merge by unit
        map_data <- merge(
          map,
          data_agg,
          by.x = map_unit,
          by.y = unit,
          all.x = TRUE
        )
      }
    }
  } else if (type %in% c("counts", "inc")) {
    # Counts or incidence ----
    # Check that var is numeric
    if (!is.numeric(data[[var]])) {
      stop("'var' should be numeric")
    }

    # If by_year = TRUE, add a 'year' column to the data
    if (aggregate_time == "year") {
      data_agg <- data |>
        aggregate_cases(
          cases = var,
          pop = pop,
          time = time,
          unit = unit,
          pt = pt,
          aggregate_time = "year"
        )
    } else {
      # Aggregate cases and pop to year within each unit
      data_agg <- data |>
        dplyr::select(
          time = {{ time }},
          unit = {{ unit }},
          cases = {{ var }},
          pop = {{ pop }}
        ) |>
        dplyr::group_by(unit, time) |>
        dplyr::summarise(
          cases = sum(.data$cases, na.rm = TRUE),
          pop = mean(pop, na.rm = TRUE),
          .groups = "drop"
        )

      # If aggregate_time=="all", just merge by unit
      # Aggregate the cases and pop across all years within each unit
      data_agg <- data_agg |>
        dplyr::group_by(unit) |>
        dplyr::summarise(
          cases = sum(.data$cases, na.rm = TRUE),
          pop = mean(pop, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(inc = (.data$cases / pop) * pt)
    }

    # Rename for plotting
    if (type == "inc") {
      data_agg$plot_var <- (data_agg$cases / data_agg$pop) * pt
    } else if (type == "counts") {
      data_agg$plot_var <- data_agg$cases
    }

    # Expand the map if aggregate_time=="year"
    if (aggregate_time == "year") {
      # Extract the unique years from the aggregated data
      all_years <- unique(data_agg$time)

      # Create all combinations of map rows and the years we have in data
      # NOTE: This effectively replicates each row of 'map' for every year
      map_expanded <- map |>
        dplyr::rowwise() |>
        dplyr::mutate(year = list(all_years)) |>
        # Attach the list of years to each row
        tidyr::unnest(year)

      # Merge expanded map with aggregated data
      map_data <- merge(
        map_expanded,
        data_agg,
        by.x = c(map_unit, "year"),
        by.y = c("unit", "time"),
        all.x = TRUE
      )
    } else {
      # Merge aggregated data with map
      map_data <- merge(
        map,
        data_agg,
        by.x = map_unit,
        by.y = "unit",
        all.x = TRUE
      )
    }
  }

  # Plotting ----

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
          dplyr::mutate(plot_var = ggplot2::cut_number(plot_var, n = bins))
      } else {
        map_data <- map_data |>
          dplyr::mutate(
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
          dplyr::mutate(plot_var = ggplot2::cut_interval(plot_var, n = bins))
      } else {
        map_data <- map_data |>
          dplyr::mutate(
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
      if (centering < limit[["min"]] || centering > limit[["max"]]) {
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
  out <- ggplot2::ggplot(map_data) +
    ggplot2::geom_sf(ggplot2::aes(fill = plot_var), ...) +
    ggplot2::labs(fill = legend)

  # Include grid?
  if (isTRUE(coordgrid)) {
    out <- out +
      ggplot2::theme_bw()
  } else {
    out <- out +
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
    out <- out + ggplot2::ggtitle(title)
  }

  # Customize color gradient
  if (is.factor(map_data[["plot_var"]])) {
    # Categorical variable and bins

    level_names <- unique(map_data$plot_var[!is.na(map_data$plot_var)])
    my_palette <- GHR_palette(palette, length(level_names))(
      n = length(level_names)
    )
    out <- out +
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
    out <- out +
      ggplot2::scale_fill_gradientn(
        colors = my_palette,
        values = values_pos
      ) +
      ggplot2::theme(legend.key.height = ggplot2::unit(0.9, "cm"))
  } else if (is.null(centering)) {
    # All other cases

    my_palette <- GHR_palette(palette)(n = 30)

    # Apply transformation and palette
    if (transform == "log10p1") {
      out <- out +
        ggplot2::scale_fill_gradientn(
          colors = my_palette,
          transform = log10p1_trans,
          breaks = log10p1_breaks_like(map_data$plot_var),
          labels = log10p1_breaks_like(map_data$plot_var)
        )
    } else {
      out <- out +
        ggplot2::scale_fill_gradientn(
          colors = my_palette,
          transform = transform
        )
    }
    out <- out + ggplot2::theme(legend.key.height = ggplot2::unit(0.9, "cm"))

    # NA label
    if (anyNA(map_data$plot_var)) {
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
  }

  # Facet by year if needed
  if (aggregate_time == "year") {
    out <- out + ggplot2::facet_wrap(~ .data$year)
  }

  # Return the final plot
  return(out)
}
