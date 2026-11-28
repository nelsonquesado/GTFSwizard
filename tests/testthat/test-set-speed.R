speed_test_feed <- function(){
  feed <- minimal_feed()
  feed$stops$stop_lon <- c(0, 0.01, 0.03)
  feed$stops$stop_lat <- 0
  feed$shapes <- NULL
  feed$trips$shape_id <- NULL
  get_shapes(feed)
}

test_that("absolute speed replaces running time and preserves dwell and first departure", {
  feed <- speed_test_feed()
  original <- feed
  result <- set_speed(feed, speed = 36)
  expect_equal(get_durations(result, "detailed")$duration, rep(c(111, 222), 2))
  expect_equal(get_speeds(result, "detailed")$speed, rep(36, 4), tolerance = 0.1)
  expect_equal(get_dwelltimes(result, method = "by_trip"), get_dwelltimes(feed, method = "by_trip"))
  expect_equal(get_1stdeparture(result), get_1stdeparture(feed))
  expect_equal(feed, original)
  expect_equal(result$trips, feed$trips)
  expect_equal(result$shapes, feed$shapes)
})

test_that("speed selections use either segment endpoint and preserve row order", {
  feed <- speed_test_feed()
  feed$stop_times <- feed$stop_times[c(6, 2, 4, 1, 5, 3), ]
  feed$stop_times$.row <- letters[1:6]
  result <- set_speed(feed, speed = 36, trips = "T1", stops = "S3")
  expect_equal(result$stop_times[c("trip_id", "stop_sequence", ".row")],
               feed$stop_times[c("trip_id", "stop_sequence", ".row")])
  expect_equal(result$stop_times[result$stop_times$trip_id == "T2", ],
               feed$stop_times[feed$stop_times$trip_id == "T2", ])
  durations <- get_durations(result, "detailed")
  expect_equal(durations$duration[durations$trip_id == "T1"], c(900, 222))
  result <- set_speed(feed, speed = 36, trips = "T1", stops = "S1")
  durations <- get_durations(result, "detailed")
  expect_equal(durations$duration[durations$trip_id == "T1"], c(111, 840))
  expect_equal(get_dwelltimes(result, method = "by_trip"), get_dwelltimes(feed, method = "by_trip"))
})

test_that("repeated stops and nonconsecutive sequences identify distinct segments", {
  feed <- speed_test_feed()
  calls <- feed$stop_times[1:3, ]
  calls <- calls[c(1, 2, 1, 3), ]
  calls$stop_id <- c("S1", "S2", "S1", "S2")
  calls$stop_sequence <- c(10, 20, 40, 70)
  calls$arrival_time <- calls$departure_time <- c("07:00:00", "07:10:00", "07:20:00", "07:30:00")
  feed$stop_times <- dplyr::bind_rows(calls, feed$stop_times[4:6, ])
  result <- set_speed(feed, 36, trips = "T1", distance_method = "straight")
  durations <- get_durations(result, "detailed")
  expect_equal(durations$duration[durations$trip_id == "T1"], rep(111, 3))
})

test_that("speed setting uses the requested geometry and frequency templates", {
  feed <- speed_test_feed()
  shape <- feed$shapes[1:3, ]
  extra <- shape[1, ]
  extra$shape_pt_lon <- 0.005
  extra$shape_pt_lat <- 0.02
  shape <- dplyr::bind_rows(shape[1, ], extra, shape[2:3, ])
  shape$shape_pt_sequence <- 1:4
  shape$shape_dist_traveled <- NULL
  feed$shapes <- shape
  along <- set_speed(feed, 36)
  straight <- set_speed(feed, 36, distance_method = "straight")
  expect_gt(get_durations(along, "detailed")$duration[1],
            get_durations(straight, "detailed")$duration[1])
  expect_equal(get_speeds(along, "detailed")$speed, rep(36, 4), tolerance = 0.1)
  feed <- frequency_planning_feed()
  result <- set_speed(feed, 30, trips = "T1")
  expect_equal(result$frequencies, feed$frequencies)
  expect_equal(result$calendar, feed$calendar)
  expect_equal(get_1stdeparture(result), get_1stdeparture(feed))
  expect_lt(get_durations(result, "by_trip")$duration[1],
            get_durations(feed, "by_trip")$duration[1])
})

test_that("missing, zero and very short segments have explicit speed-setting behavior", {
  feed <- speed_test_feed()
  feed$stop_times$arrival_time[2] <- ""
  result <- set_speed(feed, 36, trips = "T1")
  expect_equal(result$stop_times$arrival_time[2], "")
  expect_equal(result$stop_times$departure_time[2], feed$stop_times$departure_time[2])
  feed <- speed_test_feed()
  feed$stops$stop_lon[3] <- NA_real_
  expect_error(set_speed(feed, 36, stops = "S3", distance_method = "straight"), "distances")
  expect_no_warning(set_speed(feed, 36, stops = "S1", distance_method = "straight"))
  feed <- speed_test_feed()
  feed$stops$stop_lon[2:3] <- 0
  result <- set_speed(feed, 36, distance_method = "straight")
  expect_equal(get_durations(result, "detailed")$duration, rep(0, 4))
  result <- set_speed(speed_test_feed(), speed = 1e10)
  expect_equal(get_durations(result, "detailed")$duration, rep(1, 4))
})

test_that("speed inputs and negative running times are rejected", {
  feed <- speed_test_feed()
  for(value in list(0, -1, NA_real_, NaN, Inf, -Inf, c(20, 30), numeric(), 1 + 1i, "30")){
    expect_error(set_speed(feed, value), "finite, positive")
  }
  expect_error(set_speed(feed, 30, trips = "absent"), "unknown")
  expect_error(set_speed(feed, 30, stops = "absent"), "unknown")
  expect_error(set_speed(feed, 30, distance_method = "absent"), "arg")
  feed$stop_times$arrival_time[2] <- "23:00:00"
  expect_error(set_speed(feed, 30), "previous departure")
})

test_that("shared speed propagation preserves multiplier and day-wrapping behavior", {
  feed <- speed_test_feed()
  edited <- edit_speed(feed, factor = 2)
  expect_equal(get_durations(edited, "detailed")$duration, rep(c(450, 420), 2))
  expect_equal(get_dwelltimes(edited, method = "by_trip"), get_dwelltimes(feed, method = "by_trip"))
  expect_equal(get_1stdeparture(edited), get_1stdeparture(feed))
  result <- set_speed(feed, speed = 0.001, trips = "T1")
  seconds <- gtfs_time_to_seconds(result$stop_times$arrival_time[1:3])
  expect_true(all(diff(seconds) >= 0))
  expect_lt(max(seconds), 48 * 3600)
  expect_equal(result$stop_times[4:6, ], feed$stop_times[4:6, ])
})
