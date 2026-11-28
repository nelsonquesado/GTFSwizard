#' Set In-Vehicle Travel Speed
#'
#' Sets an absolute speed for selected stop-to-stop segments, preserving dwell
#' times and shifting all downstream times in each edited trip.
#'
#' @param gtfs A GTFS object.
#' @param speed One finite, positive target speed in kilometres per hour.
#' @param trips Character trip IDs or `"all"`.
#' @param stops Character stop IDs or `"all"`. A segment is edited when either
#'   endpoint is selected, as in [edit_speed()].
#' @param distance_method Either `"shapes"` (default) or `"straight"`, using the
#'   same segment geometry as [get_distances()] and [get_speeds()].
#'
#' @return A modified `wizardgtfs` object.
#'
#' @details
#' Speed excludes dwell time. Each selected segment's running time is calculated
#' from its distance in metres and the target speed, rounded to the nearest
#' second. Positive distances have a minimum running time of one second;
#' zero-distance segments get zero running time. Reported speeds can therefore
#' differ slightly from the target, especially for short segments.
#'
#' The first arrival and departure of each trip are retained. Stop-call order,
#' dwell times and non-selected segment running times are retained during normal
#' downstream propagation. Segments with a missing departure at the previous
#' stop or a missing arrival at the next stop are skipped. Selected segments
#' with known times require finite, non-negative distances and running times.
#'
#' As with [edit_speed()] and [set_dwelltime()], edited times at or beyond
#' 48 hours are wrapped into the next service-day clock range and clamped when
#' necessary to keep times non-decreasing. Extreme adjustments can change dwell
#' and running times during that step, so inspect the resulting timetable.
#'
#' Frequency-based trips are edited as templates; their frequency windows and
#' headways are retained. Missing shapes use straight distances with a warning,
#' following [get_distances()]. The input feed is not modified.
#'
#' @examples
#' fixed_speed <- set_speed(for_rail_gtfs, speed = 30)
#' get_speeds(fixed_speed, method = "detailed")
#' set_speed(for_rail_gtfs, speed = 20,
#'           trips = for_rail_gtfs$trips$trip_id[1:2],
#'           distance_method = "straight")
#'
#' @seealso [edit_speed()], [set_dwelltime()], [edit_dwelltime()],
#'   [get_speeds()], [get_distances()]
#' @md
#' @export
set_speed <- function(gtfs, speed, trips = "all", stops = "all",
                      distance_method = c("shapes", "straight")){
  if(!is.numeric(speed) || is.complex(speed) || length(speed) != 1L ||
     !is.finite(speed) || speed <= 0){
    gw_stop("`speed` must be one finite, positive number in kilometres per hour.")
  }
  distance_method <- match.arg(distance_method)
  gtfs <- ensure_wizardgtfs(gtfs)
  update_speed_times(gtfs, trips, stops, function(travel, calls){
    if(!nrow(calls)) return(numeric())
    # Use complete selected trips to locate calls along their shapes, then
    # match by trip and sequence so repeated stops remain separate segments.
    selected_trips <- unique(calls$trip_id)
    geometry <- gtfs
    geometry$trips <- gtfs$trips[gtfs$trips$trip_id %in% selected_trips, , drop = FALSE]
    geometry$stop_times <- gtfs$stop_times[
      gtfs$stop_times$trip_id %in% selected_trips, , drop = FALSE
    ]
    if("shape_id" %in% names(geometry$trips)){
      geometry$shapes <- filter_table_key(
        geometry$shapes, "shape_id", unique(geometry$trips$shape_id)
      )
    }
    distances <- distance_segments(geometry, distance_method)
    selected <- dplyr::left_join(
      calls, distances, by = c("trip_id", "stop_sequence"), relationship = "many-to-one"
    )
    distance <- selected$distance
    if(any(!is.finite(distance) | distance < 0)){
      gw_stop("selected segments require finite, non-negative distances to set speed.")
    }
    duration <- round(distance * 3.6 / speed)
    if(any(!is.finite(duration))){
      gw_stop("the requested speed yields non-finite segment running times.")
    }
    pmax(duration, ifelse(distance > 0, 1, 0))
  })
}
