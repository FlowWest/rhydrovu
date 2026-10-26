make_csv_rdgs <- function(ts, value, ...) {
  tibble::tibble(location_id = "101", parameter_id = "1", unit_id = "1",
                 timestamp = as.POSIXct(ts, tz = "UTC"), value = value, ...)
}

test_that("hv_write_csv / hv_read_csv round-trip readings", {
  f <- withr::local_tempfile(fileext = ".csv")
  x <- make_csv_rdgs(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1.25, NA),
                     name = "a, b")
  hv_write_csv(x, f)
  out <- hv_read_csv(f)
  expect_equal(out, x)
  expect_type(out$location_id, "character")
  expect_equal(attr(out$timestamp, "tzone"), "UTC")
})

test_that("hv_write_csv writes ISO 8601 UTC timestamps and LF line endings", {
  f <- withr::local_tempfile(fileext = ".csv")
  x <- make_csv_rdgs("2026-06-01 00:15", 2)
  x$timestamp <- lubridate::with_tz(x$timestamp, "America/Los_Angeles")
  hv_write_csv(x, f)
  raw <- readChar(f, file.size(f), useBytes = TRUE)
  expect_false(grepl("\r", raw, fixed = TRUE))
  expect_equal(readLines(f)[2], "101,1,1,2026-06-01T00:15:00Z,2")
})

test_that("hv_write_csv rejects non-data-frames", {
  expect_error(hv_write_csv(list(a = 1), tempfile()), regexp = "data frame")
})
