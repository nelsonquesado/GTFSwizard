test_that("reading rejects missing stop references unless repair is requested", {
  feed <- minimal_feed()
  feed$stop_times$stop_id[2] <- "missing-stop"
  path <- tempfile(fileext = ".zip")
  on.exit(unlink(path))
  write_gtfs(feed, path)
  original <- tools::md5sum(path)

  expect_error(read_gtfs(path), "stop_id")
  expect_error(read_gtfs(path, repair = "none"), "stop_id")
  expect_warning(repaired <- read_gtfs(path, repair = "legacy"), "removed 1 stop-time")
  expect_equal(nrow(repaired$stop_times), 5L)
  expect_true(any(repair_report(repaired)$action == "remove_row"))
  expect_identical(tools::md5sum(path), original)
})
