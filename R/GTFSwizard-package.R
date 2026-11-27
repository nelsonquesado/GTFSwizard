#' GTFSwizard: Create, Explore, and Edit GTFS Feeds
#'
#' @description
#' GTFSwizard creates, reads, validates, analyzes, visualizes, edits, and
#' exports General Transit Feed Specification (GTFS) Schedule feeds.
#'
#' @section Main workflows:
#' Use [create_gtfs()] or [read_gtfs()] to obtain a `wizardgtfs` object,
#' [get_servicepattern()] and the `get_*()` functions to analyze scheduled
#' service, the `filter_*()` and edit functions to construct scenarios, and
#' [explore_gtfs()] for an interactive dashboard. Use [write_gtfs()] to export
#' a standard GTFS zip archive.
#' [validate_gtfs()] can run the external MobilityData Canonical GTFS Schedule
#' Validator, either on an original archive or on an exported feed object.
#'
#' @section Plotting methods:
#' [plot_frequency()] supports system hourly, route-hour, and weekday-hour
#' views through `method`. [plot_durations()] shows route-level boxplots or
#' trip-template histograms. [plot_headways()] supports hourly and route-level
#' views. [plot_fleet()], [plot_speeds()], and [plot_dwelltimes()] are public
#' plotting functions also reused by the dashboard. Fleet counts simultaneous
#' trips, whereas [plot_servicesupply()] measures scheduled vehicle-hours.
#' [plot_routefrequency()], [plot_serviceheatmap()], and [plot_routeduration()]
#' are deprecated wrappers; their help pages identify the replacement calls.
#'
#' @section Example feeds:
#' [for_rail_gtfs] is a compact feed suitable for examples. [for_bus_gtfs]
#' supports larger-network checks and demonstrations.
#' [bcn_bus_gtfs] provides a historical AMB Mobilitat bus feed from Barcelona, Spain.
#'
#' @seealso [wizardgtfs-methods]
#' @md
#' @encoding UTF-8
#' @keywords internal
"_PACKAGE"
