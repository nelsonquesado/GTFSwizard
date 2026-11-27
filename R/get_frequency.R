#' Calculate Scheduled Service Frequency
#'
#' Counts trip departures by route, shape, stop, or hour. Trips referenced by
#' `frequencies.txt` are expanded using the period's inclusive `start_time`,
#' exclusive `end_time`, and `headway_secs`, as required by GTFS.
#'
#' @param gtfs A GTFS object.
#' @param method One of `"by_route"` (the default), `"by_trip"`, `"by_shape"`,
#'   `"by_stop"`, or `"detailed"`. Legacy dotted values remain accepted. An
#'   invalid method warns and falls back to `"by_route"`.
#'
#' @return A tibble whose observational unit depends on `method`:
#'   \describe{
#'     \item{`"by_trip"`}{`route_id`, `trip_id`, optional `direction_id`, `service_pattern`, `pattern_frequency`, and `daily.frequency`.}
#'     \item{`"by_route"`}{`route_id`, optional `direction_id`, `service_pattern`, `pattern_frequency`, and `daily.frequency`.}
#'     \item{`"by_shape"`}{`shape_id`, optional `direction_id`, `service_pattern`, `pattern_frequency`, and `daily.frequency`.}
#'     \item{`"by_stop"`}{`stop_id`, optional `direction_id`, `service_pattern`, `pattern_frequency`, and `daily.frequency`.}
#'     \item{`"detailed"`}{`route_id`, optional `direction_id`, departure `hour`, `service_pattern`, `pattern_frequency`, and `frequency`.}
#'   }
#'
#' @details
#' The default counts daily departures by route, direction (when present), and
#' service pattern. Use `method = "by_trip"` explicitly to count departures per
#' trip template and service pattern. An individually scheduled trip contributes
#' one departure. A trip referenced by `frequencies.txt` can contribute multiple
#' departures. These are nominal departures when `exact_times = 0`.
#'
#' @examples
#' get_frequency(for_rail_gtfs)
#' get_frequency(for_rail_gtfs, "detailed")
#' get_frequency(for_rail_gtfs, "by_trip")
#'
#' @references
#' [GTFS Schedule Reference](https://gtfs.org/documentation/schedule/reference/#frequenciestxt)
#' @seealso [GTFSwizard::get_headways()]
#' @export
get_frequency <- function(gtfs, method = "by_route"){
  choices <- c("by_route", "by_trip", "by_shape", "by_stop", "detailed")
  method <- normalize_method(method, choices, "by_route")
  gtfs <- ensure_wizardgtfs(gtfs)
  starts <- trip_instance_starts(gtfs)
  if(method == "by_stop"){
    direction <- direction_field(gtfs$trips)
    counts <- starts |> dplyr::count(trip_id, name = "departures")
    calls <- gtfs$stop_times |>
      dplyr::distinct(trip_id, stop_id) |>
      dplyr::left_join(counts, by = "trip_id") |>
      dplyr::left_join(
        gtfs$trips[, c("trip_id", "service_id", direction), drop = FALSE], by = "trip_id"
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c("stop_id", direction, "service_id")))) |>
      dplyr::summarise(daily.frequency = sum(.data$departures), .groups = "drop") |>
      dplyr::inner_join(get_servicepattern(gtfs), by = "service_id", relationship = "many-to-many")
    groups <- c("stop_id", direction, "service_pattern", "pattern_frequency")
    return(calls |>
      dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
      dplyr::summarise(daily.frequency = sum(.data$daily.frequency), .groups = "drop"))
  }
  instances <- starts |>
    dplyr::left_join(gtfs$trips, by = "trip_id") |>
    dplyr::inner_join(
      get_servicepattern(gtfs), by = "service_id",
      relationship = "many-to-many"
    )
  direction <- direction_field(instances)

  if(method == "by_shape"){
    if(!"shape_id" %in% names(instances)){
      gw_stop("`by_shape` requires `trips$shape_id`.")
    }
    groups <- c("shape_id", direction, "service_pattern", "pattern_frequency")
    return(instances |>
      dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
      dplyr::summarise(daily.frequency = dplyr::n(), .groups = "drop"))
  }
  if(method == "detailed"){
    instances$hour <- floor(instances$start_seconds / 3600)
    groups <- c(
      "route_id", direction, "hour", "service_pattern", "pattern_frequency"
    )
    return(instances |>
      dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
      dplyr::summarise(frequency = dplyr::n(), .groups = "drop"))
  }
  if(method == "by_trip"){
    groups <- c(
      "route_id", "trip_id", direction,
      "service_pattern", "pattern_frequency"
    )
    return(instances |>
      dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
      dplyr::summarise(daily.frequency = dplyr::n(), .groups = "drop"))
  }
  groups <- c("route_id", direction, "service_pattern", "pattern_frequency")
  instances |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::summarise(daily.frequency = dplyr::n(), .groups = "drop")
}
