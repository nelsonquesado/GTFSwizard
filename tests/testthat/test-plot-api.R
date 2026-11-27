test_that("frequency methods preserve their default and compatibility data", {
  g <- minimal_feed()
  expect_equal(plot_frequency(g)$data, plot_frequency(g, method = "by_hour")$data)
  expect_warning(old <- plot_routefrequency(g, route = "R", top_n = 1L, max_patterns = 1L),
                 "deprecated", class = "deprecatedWarning")
  new <- plot_frequency(g, method = "by_route", route = "R", top_n = 1L, max_patterns = 1L)
  expect_equal(old$data, new$data)
  expect_equal(old$labels, new$labels)
  expect_warning(old <- plot_serviceheatmap(g), "deprecated", class = "deprecatedWarning")
  expect_equal(old$data, plot_frequency(g, method = "by_weekday_hour")$data)
  expect_warning(old <- plot_routeduration(g, top_n = 1L, max_patterns = 1L),
                 "deprecated", class = "deprecatedWarning")
  expect_equal(old$data, plot_durations(g, top_n = 1L, max_patterns = 1L)$data)
})

test_that("new plotting methods build without warnings or changing the feed", {
  g <- minimal_feed()
  original <- g
  plots <- list(
    plot_frequency(g),
    plot_frequency(g, method = "by_route"),
    plot_frequency(g, method = "by_weekday_hour", type = "heatmap"),
    plot_durations(g), plot_durations(g, method = "by_trip"),
    plot_headways(g), plot_headways(g, method = "by_route"),
    plot_fleet(g), plot_fleet(g, method = "by_route"), plot_fleet(g, method = "peak"),
    plot_speeds(g), plot_speeds(g, method = "by_trip", distance_method = "straight"),
    plot_dwelltimes(g), plot_dwelltimes(g, method = "by_hour"),
    plot_dwelltimes(g, method = "by_trip")
  )
  for(p in plots){
    expect_s3_class(p, "ggplot")
    expect_no_warning(ggplot2::ggplot_build(p))
  }
  expect_identical(g, original)
})

test_that("histogram units and weights match the selected summaries", {
  g <- minimal_feed()
  hourly <- plot_dwelltimes(g, method = "by_hour")
  expected <- get_dwelltimes(g, method = "by_hour")
  expect_equal(hourly$data$.plot_weight, expected$trips * expected$pattern_frequency)
  expect_match(hourly$labels$subtitle, "hour-service pattern")
  expect_false(grepl("route-hour", hourly$labels$subtitle))
  by_trip <- plot_dwelltimes(g, method = "by_trip")
  expect_equal(by_trip$data$.plot_weight, by_trip$data$pattern_frequency)
  speed <- plot_speeds(g)
  expect_equal(speed$data$.plot_weight, speed$data$trips * speed$data$pattern_frequency)
  duration <- plot_durations(g, method = "by_trip")
  expect_equal(duration$data$duration_minutes, get_durations(g, method = "by_trip")$duration / 60)
})

test_that("simultaneous trips are different from vehicle-hours", {
  g <- minimal_feed()
  fleet <- plot_fleet(g, method = "by_route")
  supply <- plot_servicesupply(g)
  expect_equal(fleet$data$fleet, 1L)
  expect_equal(supply$data$vehicle_hours, 1)
  g$stop_times$arrival_time[4:6] <- g$stop_times$arrival_time[1:3]
  g$stop_times$departure_time[4:6] <- g$stop_times$departure_time[1:3]
  expect_equal(plot_fleet(g, method = "by_route")$data$fleet, 2L)
  expect_equal(plot_servicesupply(g)$data$vehicle_hours, 1)
})

test_that("method, type, and size arguments reject unsupported combinations", {
  g <- minimal_feed()
  expect_error(plot_frequency(g, method = "unknown"), "arg")
  expect_error(plot_frequency(g, type = "heatmap"), "requires")
  expect_error(plot_frequency(g, method = "by_route", type = "line"), "requires")
  expect_error(plot_frequency(g, route = "R"), "only supported")
  expect_error(plot_durations(g, type = "histogram"), "requires")
  expect_error(plot_fleet(g, method = "detailed"), "arg")
  expect_error(plot_speeds(g, type = "line"), "arg")
  expect_error(plot_dwelltimes(g, bins = 0), "bins")
  expect_error(plot_headways(g, method = "by_route", top_n = 0), "top_n")
  expect_error(plot_fleet(g, max_patterns = 0), "max_patterns")
})

test_that("route-direction plots preserve direction and missing direction is supported", {
  g <- minimal_feed()
  g$trips$direction_id <- c(0L, 1L)
  p <- plot_fleet(g, method = "by_route", top_n = 1L)
  expect_equal(length(unique(p$data$route_id)), 1L)
  expect_equal(sort(unique(p$data$direction_id)), c(0L, 1L))
  expect_equal(length(unique(p$data$.plot_group)), 2L)
  g$trips$direction_id <- NULL
  expect_no_warning(ggplot2::ggplot_build(plot_fleet(g, method = "by_route")))
  expect_no_warning(ggplot2::ggplot_build(plot_headways(g, method = "by_route")))
})

test_that("public dashboard charts are used without deprecation warnings", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("leaflet")
  expect_no_warning(shiny::testServer(explore_gtfs(minimal_feed()), {
    for(name in c("frequency_plot", "route_frequency_plot", "service_heatmap_plot",
                  "route_duration_plot", "fleet_plot", "speed_plot", "dwell_plot")){
      expect_true("src" %in% names(output[[name]]))
    }
  }))
})
