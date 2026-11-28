#' Scale In-Vehicle Travel Speed
#'
#' Changes travel time between consecutive stops by dividing it by a speed
#' multiplier. Dwell times are preserved and all downstream times are shifted.
#' Edited times that would move two or more days after midnight are wrapped back
#' to the equivalent time on the next service day while keeping stop times
#' non-decreasing within each trip.
#'
#' @param gtfs A GTFS object.
#' @param trips Character trip IDs or `"all"`.
#' @param stops Character stop IDs or `"all"`. A segment is edited when either
#'   endpoint is selected.
#' @param factor One positive speed multiplier. For example, `2` halves segment
#'   travel times.
#'
#' @return A modified `wizardgtfs` object.
#'
#' @examples
#' edited <- edit_speed(
#'   for_rail_gtfs,
#'   trips = for_rail_gtfs$trips$trip_id[1:2],
#'   stops = "all",
#'   factor = 1.25
#' )
#'
#' @seealso [GTFSwizard::set_speed()], [GTFSwizard::get_speeds()],
#'   [GTFSwizard::get_durations()]
#' @export
edit_speed <- function(gtfs, trips = "all", stops = "all", factor){
  if(!is.numeric(factor) || length(factor) != 1L || is.na(factor) || factor <= 0){
    gw_stop("`factor` must be one positive numeric value.")
  }
  update_speed_times(gtfs, trips, stops, function(travel, calls) round(travel / factor))
}

update_speed_times <- function(gtfs, trips, stops, transform){
  gtfs <- ensure_wizardgtfs(gtfs)
  trips <- resolve_selection_ids(trips, gtfs$trips$trip_id, "trip")
  stops <- resolve_selection_ids(stops, gtfs$stops$stop_id, "stop")

  stop_times <- gtfs$stop_times
  row_order <- order(stop_times$trip_id, stop_times$stop_sequence)
  stop_times <- stop_times[row_order, , drop = FALSE]
  arrival <- gtfs_time_to_seconds(stop_times$arrival_time)
  departure <- gtfs_time_to_seconds(stop_times$departure_time)
  size <- nrow(stop_times)
  from <- if(size >= 2L){
    which(stop_times$trip_id[-size] == stop_times$trip_id[-1L])
  } else integer()
  to <- from + 1L
  travel <- arrival[to] - departure[from]
  selected <- stop_times$trip_id[from] %in% trips &
    (stop_times$stop_id[from] %in% stops | stop_times$stop_id[to] %in% stops) &
    !is.na(travel)
  if(any(selected & travel < 0)){
    gw_stop("selected segments contain arrival before the previous departure.")
  }

  delta <- rep(0, size)
  delta[to[selected]] <- transform(
    travel[selected], stop_times[from[selected], c("trip_id", "stop_sequence"), drop = FALSE]
  ) - travel[selected]
  groups <- split(seq_len(size), stop_times$trip_id)
  edited_trips <- unique(stop_times$trip_id[to[selected]])
  for(index in groups){
    shift <- cumsum(delta[index])
    arrival[index] <- arrival[index] + shift
    departure[index] <- departure[index] + shift
    if(stop_times$trip_id[index[1L]] %in% edited_trips){
      wrapped <- wrap_trip_to_next_service_day(arrival[index], departure[index])
      arrival[index] <- wrapped$arrival
      departure[index] <- wrapped$departure
    }
  }

  valid <- !is.na(arrival)
  stop_times$arrival_time[valid] <- seconds_to_gtfs_time(arrival[valid])
  valid <- !is.na(departure)
  stop_times$departure_time[valid] <- seconds_to_gtfs_time(departure[valid])
  gtfs$stop_times <- tibble::as_tibble(stop_times[order(row_order), , drop = FALSE])
  gtfs
}

wrap_time_to_next_service_day <- function(seconds){
  day <- 24 * 60 * 60
  overflow <- !is.na(seconds) & seconds >= 2 * day
  seconds[overflow] <- day + (seconds[overflow] %% day)
  seconds
}

wrap_trip_to_next_service_day <- function(arrival, departure){
  arrival <- wrap_time_to_next_service_day(arrival)
  departure <- wrap_time_to_next_service_day(departure)

  previous_departure <- NA_real_
  for(i in seq_along(arrival)){
    if(!is.na(previous_departure) && !is.na(arrival[i]) &&
       arrival[i] < previous_departure){
      arrival[i] <- previous_departure
    }
    if(!is.na(arrival[i]) && !is.na(departure[i]) &&
       departure[i] < arrival[i]){
      departure[i] <- arrival[i]
    }
    if(!is.na(departure[i])){
      previous_departure <- departure[i]
    }
  }

  list(arrival = arrival, departure = departure)
}
