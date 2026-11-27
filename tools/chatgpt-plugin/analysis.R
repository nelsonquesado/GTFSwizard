args <- commandArgs(trailingOnly = TRUE)
request <- jsonlite::fromJSON(args[1])
load_feed <- function(path) {
  if (request$sample) return(GTFSwizard::for_rail_gtfs)
  GTFSwizard::read_gtfs(path, quiet = TRUE, repair = "none")
}

page <- function(table) {
  size <- nrow(table)
  indices <- seq_len(size)
  visible <- indices[indices > request$offset & indices <= request$offset + request$limit]
  list(rows = table[visible, , drop = FALSE], total_rows = size,
       offset = request$offset,
       next_offset = if (length(visible) && max(visible) < size) max(visible) else NULL)
}

select_feed <- function(feed) {
  feed <- GTFSwizard::filter_date(feed, request$date)
  if (length(request$route_ids)) feed <- GTFSwizard::filter_route(feed, request$route_ids)
  if (length(request$direction_id)) {
    if (!"direction_id" %in% names(feed$trips)) stop("This feed has no direction_id.")
    ids <- feed$trips$trip_id[which(feed$trips$direction_id == request$direction_id)]
    if (!length(ids)) stop("No trips operate in that direction for the selection.")
    feed <- GTFSwizard::filter_trip(feed, ids)
  }
  feed
}

run <- function() {
  feed <- load_feed(args[3])
  result <- switch(request$operation,
    inspect = {
      dates <- sort(unique(as.character(feed$dates_services$date)))
      list(
        route_count = nrow(feed$routes), trip_template_count = nrow(feed$trips),
        stop_count = nrow(feed$stops), active_date_count = length(dates),
        first_service_date = if (length(dates)) dates[1] else NULL,
        last_service_date = if (length(dates)) tail(dates, 1) else NULL,
        data = switch(request$table,
          routes = page(feed$routes[, intersect(
            c("route_id", "route_short_name", "route_long_name", "route_type"), names(feed$routes)
          ), drop = FALSE]),
          dates = page(data.frame(date = dates)),
          service_patterns = page(GTFSwizard::get_servicepattern(feed))
        )
      )
    },
    analyze = {
      feed <- select_feed(feed)
      method <- request$method
      distance <- request$distance_method
      table <- switch(request$metric,
        headways = GTFSwizard::get_headways(feed, method),
        frequency = GTFSwizard::get_frequency(feed, method),
        duration = GTFSwizard::get_durations(feed, method),
        distance = GTFSwizard::get_distances(feed, method, distance_method = distance),
        speed = GTFSwizard::get_speeds(feed, method, distance_method = distance),
        dwell = GTFSwizard::get_dwelltimes(feed, method = method),
        fleet = GTFSwizard::get_fleet(feed, method),
        first_departures = GTFSwizard::get_1stdeparture(feed)
      )
      list(service_date = request$date, metric = request$metric, method = method,
           route_ids = I(as.character(request$route_ids)), direction_id = request$direction_id,
           data = page(table))
    },
    compare = {
      scenario <- load_feed(args[4])
      list(service_date = request$date, by = request$by,
           distance_method = request$distance_method,
           data = page(GTFSwizard::compare_scenarios(
             feed, scenario, request$date, by = request$by,
             distance_method = request$distance_method)))
    }
  )
  c(list(gtfswizard_version = as.character(utils::packageVersion("GTFSwizard")),
         source = if (request$sample) "Fortaleza rail example" else "uploaded GTFS"), result)
}

warnings <- character()
result <- tryCatch(
  withCallingHandlers(run(), warning = function(w) {
    if (length(warnings) < 10) warnings <<- c(warnings, substr(conditionMessage(w), 1, 350))
    invokeRestart("muffleWarning")
  }),
  error = function(e) list(error = substr(conditionMessage(e), 1, 500))
)
safe_message <- function(message) gsub(dirname(args[1]), "[temporary folder]", message, fixed = TRUE)
if (!is.null(result$error)) result$error <- safe_message(result$error)
result$warnings <- I(safe_message(warnings))
jsonlite::write_json(result, args[2], auto_unbox = TRUE, na = "null", null = "null", dataframe = "rows")
