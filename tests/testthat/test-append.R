make_rdgs <- function(ts, value, loc = "loc1", parm = "1", ...) {
  tibble::tibble(location_id = loc, parameter_id = parm,
                 timestamp = as.POSIXct(ts, tz = "UTC"), value = value, ...)
}

test_that("hv_append combines, dedupes, and lets new rows win", {
  existing <- make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1, 2))
  new      <- make_rdgs(c("2026-06-01 00:15", "2026-06-01 00:30"), c(20, 3))

  out <- hv_append(existing, new)
  expect_equal(nrow(out), 3L)
  expect_equal(out$value, c(1, 20, 3))
  expect_equal(out$timestamp,
               as.POSIXct(c("2026-06-01 00:00", "2026-06-01 00:15",
                            "2026-06-01 00:30"), tz = "UTC"))
})

test_that("hv_append keeps extra columns", {
  existing <- make_rdgs("2026-06-01 00:00", 1, name = "a")
  new      <- make_rdgs("2026-06-01 00:15", 2, name = "a")
  out <- hv_append(existing, new)
  expect_true("name" %in% names(out))
  expect_equal(out$name, c("a", "a"))
})

test_that("hv_append treats NULL existing as empty", {
  new <- make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:00"), c(1, 2))
  out <- hv_append(NULL, new)
  expect_equal(nrow(out), 1L)
  expect_equal(out$value, 1)
})

test_that("hv_append normalises timestamps to UTC", {
  new <- make_rdgs("2026-06-01 00:00", 1)
  new$timestamp <- lubridate::with_tz(new$timestamp, "America/Los_Angeles")
  out <- hv_append(NULL, new)
  expect_equal(attr(out$timestamp, "tzone"), "UTC")
})

test_that("hv_append honours custom unique_cols", {
  new <- make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:00"), c(1, 2),
                   parm = c("1", "2"))
  out <- hv_append(NULL, new, unique_cols = c("location_id", "timestamp"))
  expect_equal(nrow(out), 1L)
})

test_that("hv_append validates its inputs", {
  ok <- make_rdgs("2026-06-01 00:00", 1)
  expect_error(hv_append(ok, list(a = 1)), regexp = "data frame")
  expect_error(hv_append(ok, ok[, c("location_id", "timestamp")]),
               regexp = "parameter_id")
  bad <- ok; bad$location_id <- NA_character_
  expect_error(hv_append(bad, ok), regexp = "existing\\$location_id")
})

test_that("hv_append order = 'time' sorts by timestamp first", {
  existing <- dplyr::bind_rows(
    make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:30"), c(1, 3)),
    make_rdgs("2026-06-01 00:00", 10, parm = "2")
  )
  new <- dplyr::bind_rows(
    make_rdgs(c("2026-06-01 00:45", "2026-06-01 00:30", "2026-06-01 00:15"),
              c(4, 30, 2)),
    make_rdgs("2026-06-01 00:15", 20, parm = "2")
  )

  out <- hv_append(existing, new, order = "time")
  expect_equal(out$value, c(1, 10, 2, 20, 30, 4))
  expect_equal(out$parameter_id, c("1", "2", "1", "2", "1", "1"))
})

test_that("hv_append order = 'time' leaves time-ordered input unchanged", {
  existing <- dplyr::bind_rows(
    make_rdgs("2026-06-01 00:00", 1, parm = c("1", "10", "2")),
    make_rdgs("2026-06-01 00:15", 1, parm = c("1", "10", "2"))
  )
  expect_equal(hv_append(existing, existing[0L, ], order = "time"), existing)
})

# ---- behaviour the dashboards rely on ---------------------------------------

test_that("hv_append is idempotent: appending the same readings again changes nothing", {
  existing <- make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1, 2))
  once  <- hv_append(existing, existing)
  twice <- hv_append(once, existing)
  expect_equal(once, hv_append(NULL, existing))
  expect_equal(twice, once)
})

test_that("hv_append with an empty `new` returns the existing rows", {
  existing <- make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1, 2))
  expect_equal(hv_append(existing, existing[0L, ]), existing)
})

test_that("hv_append with a column only in `new` fills NA for the existing rows", {
  existing <- make_rdgs("2026-06-01 00:00", 1)
  new      <- make_rdgs("2026-06-01 00:15", 2, name = "a")
  out <- hv_append(existing, new)
  expect_equal(out$name, c(NA, "a"))
})

test_that("hv_append keeps a revised value from `new` when it overlaps existing readings", {
  existing <- make_rdgs(c("2026-06-01 00:00", "2026-06-01 00:15", "2026-06-01 00:30"),
                        c(1, 2, 3))
  new <- make_rdgs(c("2026-06-01 00:15", "2026-06-01 00:30"), c(2.5, 3.5))
  expect_equal(hv_append(existing, new)$value, c(1, 2.5, 3.5))
})

test_that("hv_append sorts the default output by the unique columns", {
  existing <- dplyr::bind_rows(make_rdgs("2026-06-01 00:00", 1, loc = "b"),
                               make_rdgs("2026-06-01 00:00", 2, loc = "a"))
  expect_equal(hv_append(existing, existing[0L, ])$location_id, c("a", "b"))
})

test_that("hv_append returns a tibble even when given plain data frames", {
  existing <- as.data.frame(make_rdgs("2026-06-01 00:00", 1))
  expect_s3_class(hv_append(existing, existing), "tbl_df")
})

test_that("hv_append combines a factor column in `existing` with a character column in `new`", {
  # The dashboards store text columns as factors (fast to read) and new fetches
  # arrive as character. Pin the values; the column class is whatever dplyr gives.
  existing <- make_rdgs("2026-06-01 00:00", 1, name = factor("a"))
  new      <- make_rdgs("2026-06-01 00:15", 2, name = "b")
  out <- hv_append(existing, new)
  expect_equal(as.character(out$name), c("a", "b"))
})
