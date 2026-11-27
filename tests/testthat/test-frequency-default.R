test_that("frequency defaults to route counts for scheduled and frequency services", {
  scheduled <- minimal_feed()
  expect_equal(get_frequency(scheduled), get_frequency(scheduled, "by_route"))
  expect_equal(get_frequency(scheduled)$daily.frequency, 2L)
  expect_false("trip_id" %in% names(get_frequency(scheduled)))
  expect_equal(get_frequency(scheduled, "by_trip")$daily.frequency, c(1L, 1L))
  frequency <- scheduled
  frequency$frequencies <- tibble::tibble(trip_id = "T1", start_time = "24:00:00",
    end_time = "25:00:00", headway_secs = 1200, exact_times = 0L)
  expect_equal(get_frequency(frequency), get_frequency(frequency, "by_route"))
  expect_equal(get_frequency(frequency)$daily.frequency, 4L)
  trips <- get_frequency(frequency, "by_trip")
  expect_equal(trips$daily.frequency[match(c("T1", "T2"), trips$trip_id)], c(3L, 1L))
  expect_equal(trips, get_frequency(frequency, "by.trip"))
  expect_equal(get_frequency(frequency), get_frequency(frequency, "by.route"))
  expect_warning(fallback <- get_frequency(frequency, "invalid"), 'Using.*by_route')
  expect_equal(fallback, get_frequency(frequency))
})
