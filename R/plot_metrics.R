#' Plot Scheduled Trip Durations
#'
#' @param gtfs A GTFS object.
#' @param method `"by_route"` for trip-duration boxplots grouped by route,
#'   or `"by_trip"` for a histogram of trip-template durations.
#' @param type `NULL` selects `"boxplot"` for `by_route`, or `"histogram"`
#'   for `by_trip`. Other combinations are not supported.
#' @param top_n Maximum routes displayed with `method = "by_route"`.
#' @param max_patterns Maximum service patterns displayed; `Inf` includes all.
#' @param bins Number of histogram bins.
#' @return A `ggplot` object. Route boxplots contain one trip-template
#'   observation per active pattern. Histogram weights are pattern date counts,
#'   not numbers of frequency-based departures.
#' @examples
#' plot_durations(for_rail_gtfs)
#' plot_durations(for_rail_gtfs, method = "by_trip")
#' @seealso [get_durations()]
#' @md
#' @export
plot_durations <- function(gtfs, method = "by_route", type = NULL,
                           top_n = 20L, max_patterns = 12L, bins = 25L){
  method <- match.arg(method, c("by_route", "by_trip"))
  expected_type <- if(method == "by_route") "boxplot" else "histogram"
  if(!is.null(type) && !identical(type, expected_type)){
    gw_stop("`method = \"", method, "\"` requires `type = \"", expected_type, "\"`.")
  }
  if(method == "by_route") return(plot_durations_by_route(gtfs, top_n, max_patterns))
  data <- get_durations(gtfs, method = "by_trip") |>
    dplyr::mutate(duration_minutes = .data$duration / 60) |>
    limit_plot_patterns(max_patterns)
  plot_metric_histogram(data, "duration_minutes", bins,
    "Scheduled Trip Duration Distribution", "Scheduled duration (minutes)",
    "Each observation is one trip template and service pattern; weighted by active dates",
    "Weighted trip-pattern observations", "teal")
}

#' Plot Simultaneously Active Scheduled Trips
#'
#' @param gtfs A GTFS object.
#' @param method `"by_hour"` for hourly maximum simultaneous trips,
#'   `"by_route"` for route-direction maxima, or `"peak"` for the three
#'   highest hourly maxima per service pattern.
#' @param top_n Maximum routes displayed with `method = "by_route"`, ranked
#'   by their largest route-direction-pattern fleet estimate.
#' @param max_patterns Maximum service patterns displayed; `Inf` includes all.
#' @return A `ggplot` object. Each active trip instance counts as one vehicle
#'   between its first departure and final arrival. Layovers, deadheading,
#'   spare vehicles, and block assignments are not included, so this is not
#'   a complete operational fleet requirement. Units are vehicles, not vehicle-hours.
#' @examples
#' plot_fleet(for_rail_gtfs)
#' plot_fleet(for_rail_gtfs, method = "by_route")
#' @seealso [get_fleet()], [plot_servicesupply()]
#' @md
#' @export
plot_fleet <- function(gtfs, method = "by_hour", top_n = 25L, max_patterns = 12L){
  method <- match.arg(method, c("by_hour", "by_route", "peak"))
  data <- get_fleet(gtfs, method = method) |>
    dplyr::filter(is.finite(.data$fleet)) |>
    limit_plot_patterns(max_patterns)
  if(method == "by_route"){
    return(plot_route_metric(data, "fleet", top_n,
      "Scheduled Active Trips by Route", "Maximum simultaneous trips (vehicles)",
      "Each point is one route-direction-service pattern maximum; excludes layovers and deadheading"))
  }
  data <- data[is.finite(data$hour), , drop = FALSE]
  if(!nrow(data)) gw_stop("no fleet data are available to plot.")
  plot <- ggplot2::ggplot(data, ggplot2::aes(
    x = hour, y = fleet, color = service_pattern, group = service_pattern
  ))
  if(method == "by_hour"){
    line_data <- plot_line_groups(data)
    if(nrow(line_data)) plot <- plot + ggplot2::geom_line(data = line_data, linewidth = 1)
  }
  plot + ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_color_manual(values = plot_pattern_colors(data)) +
    hour_scale(data$hour) +
    ggplot2::labs(title = "Scheduled Fleet by Hour",
      subtitle = if(method == "peak") "Three highest hourly maxima per service pattern" else
        "Each line is one service pattern; values are hourly maximum simultaneous trips",
      x = "Scheduled clock hour", y = "Simultaneously active scheduled trips (vehicles)",
      color = "Service pattern") + theme_gtfswizard()
}

#' Plot Scheduled Speed Distributions
#'
#' @param gtfs A GTFS object.
#' @param method `"by_route"` for route-direction-pattern speed summaries,
#'   or `"by_trip"` for trip-template-pattern speeds.
#' @param type Chart type; currently `"histogram"` only.
#' @param bins Number of histogram bins.
#' @param distance_method Passed to [get_speeds()].
#' @return A `ggplot` histogram. Route summaries are weighted by their trip
#'   counts times pattern date counts; trip summaries by pattern date counts.
#'   These are distributions of summaries, not observed vehicle speeds.
#' @examples
#' plot_speeds(for_rail_gtfs)
#' @seealso [get_speeds()]
#' @md
#' @export
plot_speeds <- function(gtfs, method = "by_route", type = "histogram",
                        bins = 25L, distance_method = c("shapes", "straight")){
  method <- match.arg(method, c("by_route", "by_trip"))
  type <- match.arg(type, "histogram")
  distance_method <- match.arg(distance_method)
  data <- get_speeds(gtfs, method = method, distance_method = distance_method)
  plot_metric_histogram(data, "average.speed", bins,
    "Scheduled Speed Distribution", "Average scheduled speed (km/h)",
    if(method == "by_route")
      "Each observation is one route-direction-service pattern summary; weighted by trips and active dates" else
      "Each observation is one trip template and service pattern; weighted by active dates",
    "Weighted summary observations", "blue")
}

#' Plot Scheduled Dwell-Time Distributions
#'
#' @param gtfs A GTFS object.
#' @param method `"by_route"`, `"by_hour"`, or `"by_trip"`.
#' @param type Chart type; currently `"histogram"` only.
#' @param max_dwelltime Maximum dwell time in seconds, passed to [get_dwelltimes()].
#' @param bins Number of histogram bins.
#' @return A `ggplot` histogram of mean dwell-time summaries. Route-direction
#'   and hourly summaries are weighted by their stop-call counts times pattern
#'   date counts; trip-template summaries by pattern date counts. Hourly
#'   observations combine routes and directions within each hour and pattern.
#' @examples
#' plot_dwelltimes(for_rail_gtfs)
#' plot_dwelltimes(for_rail_gtfs, method = "by_hour")
#' @seealso [get_dwelltimes()]
#' @md
#' @export
plot_dwelltimes <- function(gtfs, method = "by_route", type = "histogram",
                            max_dwelltime = 90, bins = 25L){
  method <- match.arg(method, c("by_route", "by_hour", "by_trip"))
  type <- match.arg(type, "histogram")
  data <- get_dwelltimes(gtfs, max_dwelltime = max_dwelltime, method = method)
  unit <- switch(method, by_route = "route-direction-service pattern",
                 by_hour = "hour-service pattern", by_trip = "trip-template-service pattern")
  plot_metric_histogram(data, "average.dwelltime", bins,
    "Scheduled Dwell Time Distribution", "Average scheduled dwell time (seconds)",
    paste("Each observation is one", unit, "mean; weighted by",
      if(method == "by_trip") "active dates" else "stop calls and active dates"),
    "Weighted summary observations", "coral")
}

plot_pattern_colors <- function(data){
  patterns <- unique(as.character(data$service_pattern))
  stats::setNames(gtfswizard_palette(length(patterns)), patterns)
}

plot_line_groups <- function(data){
  keep <- duplicated(data$service_pattern) | duplicated(data$service_pattern, fromLast = TRUE)
  data[keep, , drop = FALSE]
}

plot_metric_histogram <- function(data, value, bins, title, xlab, subtitle, ylab, color){
  gw_assert_int(bins, "bins", lower = 1L)
  data$.plot_weight <- data$pattern_frequency
  if("trips" %in% names(data)) data$.plot_weight <- data$.plot_weight * data$trips
  data <- data[is.finite(data[[value]]) & data[[value]] >= 0 &
                 is.finite(data$.plot_weight) & data$.plot_weight > 0, , drop = FALSE]
  if(!nrow(data)) gw_stop("no finite observations are available to plot.")
  ggplot2::ggplot(data, ggplot2::aes(x = .data[[value]], weight = .data$.plot_weight)) +
    ggplot2::geom_histogram(fill = gtfswizard_colors()[[color]], color = "white", bins = bins) +
    ggplot2::labs(title = title, subtitle = subtitle, x = xlab, y = ylab) +
    theme_gtfswizard()
}

plot_route_metric <- function(data, value, top_n, title, xlab, subtitle){
  gw_assert_int(top_n, "top_n", lower = 1L)
  if(!nrow(data)) gw_stop("no route observations are available to plot.")
  ranking <- data |>
    dplyr::group_by(.data$route_id) |>
    dplyr::summarise(.maximum = max(.data[[value]]), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(.data$.maximum), .data$route_id) |>
    utils::head(top_n)
  data <- data[data$route_id %in% ranking$route_id, , drop = FALSE]
  data <- data[order(match(data$route_id, ranking$route_id)), , drop = FALSE]
  data$.plot_group <- as.character(data$route_id)
  if("direction_id" %in% names(data)){
    data$.plot_group <- paste(data$.plot_group, data$direction_id, sep = " | ")
  }
  data$.plot_group <- factor(data$.plot_group, levels = rev(unique(data$.plot_group)))
  ggplot2::ggplot(data, ggplot2::aes(
    x = .data[[value]], y = .data$.plot_group, color = service_pattern
  )) + ggplot2::geom_point(size = 2) +
    ggplot2::scale_color_manual(values = plot_pattern_colors(data)) +
    ggplot2::labs(title = title, subtitle = subtitle, x = xlab,
      y = if("direction_id" %in% names(data)) "Route | direction" else "Route",
      color = "Service pattern") + theme_gtfswizard()
}
