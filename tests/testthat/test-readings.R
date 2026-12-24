# hv_readings() against a mocked API layer: no network, no credentials.

fake_con <- function(locations = NULL) {
  con <- new.env(parent = emptyenv())
  con$base_url  <- "https://example.invalid/public/v1"
  con$locations <- locations
  class(con) <- "hydrovu_connection"
  con
}

fake_reading <- function(ts, value = 1, parm = "1") {
  tibble::tibble(parameter_id = parm, unit_id = "7", parameter_name = "Depth",
                 timestamp = as.POSIXct(ts, tz = "UTC"), value = value)
}

local_fake_api <- function(get_readings, env = parent.frame()) {
  testthat::local_mocked_bindings(
    hv_token      = function(con) "token",
    hv_parameters = function(con, refresh = FALSE) tibble::tibble(parameter_id = "1"),
    get_readings  = get_readings,
    .env = env
  )
}

test_that("hv_readings returns the documented columns, with location_id attached and UTC time", {
  local_fake_api(function(token, loc, parms, s, e, base) {
    fake_reading(c("2026-06-01 00:15", "2026-06-01 00:00"), c(2, 1))
  })
  out <- suppressMessages(hv_readings(fake_con(), c("101", "102"),
                                      "2026-06-01", "2026-06-02"))

  expect_named(out, c("location_id", "parameter_id", "parameter_name",
                      "unit_id", "timestamp", "value"))
  expect_equal(out$location_id, c("101", "101", "102", "102"))
  expect_equal(attr(out$timestamp, "tzone"), "UTC")
  expect_equal(nrow(out), 4L)
})

test_that("hv_readings passes per-location windows through, and recycles a single window", {
  seen <- list()
  local_fake_api(function(token, loc, parms, s, e, base) {
    seen[[loc]] <<- c(s, e)
    NULL
  })

  suppressMessages(hv_readings(fake_con(), c("101", "102"),
                               start = c("2026-06-01", "2026-06-05"),
                               end   = "2026-06-10"))
  expect_equal(as.numeric(seen[["101"]]),
               as.numeric(as.POSIXct(c("2026-06-01", "2026-06-10"), tz = "UTC")))
  expect_equal(as.numeric(seen[["102"]]),
               as.numeric(as.POSIXct(c("2026-06-05", "2026-06-10"), tz = "UTC")))
})

test_that("hv_readings keeps the instant of a POSIXct window in any timezone", {
  seen <- NULL
  local_fake_api(function(token, loc, parms, s, e, base) { seen <<- c(s, e); NULL })
  start <- as.POSIXct("2026-06-01 00:00", tz = "America/Los_Angeles")  # 07:00 UTC
  suppressMessages(hv_readings(fake_con(), "101", start, start + 3600))
  expect_equal(as.numeric(seen[1]), as.numeric(start))
})

test_that("hv_readings drops a failing location with a warning and keeps the others", {
  local_fake_api(function(token, loc, parms, s, e, base) {
    if (loc == "102") stop("boom")
    fake_reading("2026-06-01 00:00")
  })
  expect_warning(
    out <- suppressMessages(hv_readings(fake_con(), c("101", "102", "103"),
                                        "2026-06-01", "2026-06-02")),
    regexp = "readings fetch failed for location 102: boom"
  )
  expect_equal(unique(out$location_id), c("101", "103"))
})

test_that("hv_readings uses the location name in the warning when locations are cached", {
  locs <- tibble::tibble(location_id = "102", name = "2025PZB02")
  local_fake_api(function(token, loc, parms, s, e, base) stop("boom"))
  expect_warning(
    suppressMessages(hv_readings(fake_con(locs), "102", "2026-06-01", "2026-06-02")),
    regexp = "2025PZB02"
  )
})

test_that("hv_readings returns an empty tibble when no location has data", {
  local_fake_api(function(token, loc, parms, s, e, base) NULL)
  out <- suppressMessages(hv_readings(fake_con(), c("101", "102"),
                                      "2026-06-01", "2026-06-02"))
  expect_equal(nrow(out), 0L)

  local_fake_api(function(token, loc, parms, s, e, base) fake_reading(character()))
  out <- suppressMessages(hv_readings(fake_con(), "101", "2026-06-01", "2026-06-02"))
  expect_equal(nrow(out), 0L)
})

test_that("hv_readings rejects NA and unparseable windows", {
  local_fake_api(function(token, loc, parms, s, e, base) NULL)
  expect_error(hv_readings(fake_con(), "101", NA, "2026-06-02"), regexp = "NA")
  expect_error(hv_readings(fake_con(), "101", "not a date", "2026-06-02"),
               regexp = "could not be parsed")
})
