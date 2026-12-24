# hv_sync_file(), hv_factor_strings()/hv_unfactor_strings(), and the warning for
# unknown parameter ids in hv_readings(). No network: hv_readings() is mocked.

fake_con <- function() {
  con <- new.env(parent = emptyenv())
  con$base_url  <- "https://example.invalid/public/v1"
  con$locations <- NULL
  class(con) <- "hydrovu_connection"
  con
}

rd <- function(ts, value, loc = "101", parm = "1", name = "SITE_A", category = "Stage Gage") {
  tibble::tibble(location_id = loc, parameter_id = parm, parameter_name = "Depth",
                 unit_id = "7", timestamp = as.POSIXct(ts, tz = "UTC"), value = value,
                 name = name, category = category)
}

locs <- tibble::tibble(location_id = c("101", "102"), name = c("SITE_A", "SITE_B"))

# A readings fetcher that records the windows it was asked for.
mock_fetch <- function(rows, seen = new.env()) {
  seen$calls <- list()
  testthat::local_mocked_bindings(
    hv_readings = function(con, location_ids, start, end) {
      seen$calls[[length(seen$calls) + 1L]] <- list(ids = location_ids, start = start, end = end)
      rows
    },
    .env = parent.frame()
  )
  seen
}

# ---- string factoring ------------------------------------------------------

test_that("factoring strings round-trips, and only touches character columns", {
  df <- rd(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1.5, 2.5))
  f <- hv_factor_strings(df)
  expect_true(is.factor(f$parameter_name))
  expect_true(is.factor(f$location_id))
  expect_s3_class(f$timestamp, "POSIXct")
  expect_type(f$value, "double")
  expect_equal(hv_unfactor_strings(f), df)
})

test_that("hv_unfactor_strings leaves the `except` columns as factors", {
  f <- hv_factor_strings(rd("2026-06-01 00:00", 1))
  u <- hv_unfactor_strings(f, except = "category")
  expect_true(is.factor(u$category))
  expect_type(u$name, "character")
  expect_type(hv_unfactor_strings(f)$category, "character")
})

test_that("factoring helpers pass NULL through and reject non-data-frames", {
  expect_null(hv_factor_strings(NULL))
  expect_null(hv_unfactor_strings(NULL))
  expect_error(hv_factor_strings(1:3), "data frame")
})

# ---- hv_sync_file ----------------------------------------------------------

test_that("with no stored file, it fetches the fresh-start window and creates the file", {
  path <- file.path(withr::local_tempdir(), "sub", "readings.rds")
  seen <- mock_fetch(rd(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1, 2)))

  out <- suppressMessages(hv_sync_file(fake_con(), path, locs, fresh_start_days = 14))

  expect_true(file.exists(path))
  expect_equal(nrow(out), 2L)
  call <- seen$calls[[1]]
  expect_equal(call$ids, c("101", "102"))
  expect_true(all(abs(as.numeric(difftime(Sys.time(), call$start, units = "days")) - 14) < 0.01))
  # stored with strings as factors, read back identical to what was returned
  stored <- readRDS(path)
  expect_true(is.factor(stored$parameter_name))
  expect_equal(hv_unfactor_strings(stored), out)
})

test_that("with a stored file, windows start at the last reading minus the overlap, and new rows win", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  existing <- dplyr::bind_rows(
    rd(c("2026-06-01 00:00", "2026-06-01 00:15"), c(1, 2), loc = "101"),
    rd("2026-06-01 00:00", 9, loc = "102", name = "SITE_B"))
  saveRDS(hv_factor_strings(existing), path)

  seen <- mock_fetch(rd(c("2026-06-01 00:15", "2026-06-01 00:30"), c(20, 3), loc = "101"))
  out <- suppressMessages(hv_sync_file(fake_con(), path, locs, overlap_days = 2))

  starts <- seen$calls[[1]]$start
  expect_equal(starts[1], as.POSIXct("2026-05-30 00:15", tz = "UTC"))
  expect_equal(starts[2], as.POSIXct("2026-05-30 00:00", tz = "UTC"))

  a <- dplyr::filter(out, location_id == "101")
  expect_equal(a$value, c(1, 20, 3))
  expect_equal(nrow(out), 4L)
  expect_equal(nrow(readRDS(path)), 4L)
  expect_false(anyDuplicated(out[c("location_id", "parameter_id", "timestamp")]) > 0)
})

test_that("stored factors are handed to the hooks and to hv_compute_windows as plain character", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  saveRDS(hv_factor_strings(rd("2026-06-01 00:00", 1)), path)
  mock_fetch(rd("2026-06-01 00:15", 2))

  got <- NULL
  suppressMessages(hv_sync_file(
    fake_con(), path, locs,
    transform_existing = function(x) { got <<- x; x }))
  expect_type(got$parameter_name, "character")
  expect_type(got$name, "character")
})

test_that("`unfactor_except` columns stay factors when the stored file is loaded", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  saveRDS(hv_factor_strings(rd("2026-06-01 00:00", 1)), path)
  mock_fetch(rd("2026-06-01 00:15", 2))

  got <- NULL
  suppressMessages(hv_sync_file(
    fake_con(), path, locs, unfactor_except = "category",
    transform_existing = function(x) { got <<- x; x }))
  expect_true(is.factor(got$category))
  expect_type(got$name, "character")
})

test_that("transform_existing can drop stored rows before windows are computed", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  saveRDS(hv_factor_strings(dplyr::bind_rows(
    rd("2026-06-01 00:00", 1, name = "SITE_A"),
    rd("2026-06-02 00:00", 5, loc = "999", name = "RETIRED"))), path)
  mock_fetch(rd("2026-06-01 00:15", 2))

  out <- suppressMessages(hv_sync_file(
    fake_con(), path, locs,
    transform_existing = function(x) dplyr::filter(x, name != "RETIRED")))
  expect_false("RETIRED" %in% out$name)
  expect_false("RETIRED" %in% as.character(readRDS(path)$name))
})

test_that("transform_new gets the fetched readings and the stored data, and its result is appended", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  saveRDS(hv_factor_strings(rd("2026-06-01 00:00", 1)), path)
  fetched <- rd("2026-06-01 00:15", 2)[c("location_id", "parameter_id", "parameter_name",
                                         "unit_id", "timestamp", "value")]
  mock_fetch(fetched)

  seen_args <- NULL
  out <- suppressMessages(hv_sync_file(
    fake_con(), path, locs,
    transform_new = function(new, existing) {
      seen_args <<- list(new = new, existing = existing)
      dplyr::inner_join(new, locs, by = "location_id") |>
        dplyr::mutate(category = "Stage Gage")
    }))
  expect_equal(seen_args$new, fetched)
  expect_equal(nrow(seen_args$existing), 1L)
  expect_equal(nrow(out), 2L)
  expect_true(all(c("name", "category") %in% names(out)))
})

test_that("full_refresh keeps stored data but refetches every location from the fresh-start window", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  saveRDS(hv_factor_strings(rd("2026-06-01 00:00", 1)), path)
  seen <- mock_fetch(rd("2026-06-01 00:15", 2))

  out <- suppressMessages(hv_sync_file(fake_con(), path, locs,
                                       fresh_start_days = 30, full_refresh = TRUE))
  expect_true(all(abs(as.numeric(difftime(Sys.time(), seen$calls[[1]]$start, units = "days")) - 30) < 0.01))
  expect_equal(nrow(out), 2L)
})

test_that("start_fresh ignores the stored file and replaces it", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  saveRDS(hv_factor_strings(rd("2026-05-01 00:00", 1)), path)
  mock_fetch(rd("2026-06-01 00:15", 2))

  out <- suppressMessages(hv_sync_file(fake_con(), path, locs, start_fresh = TRUE))
  expect_equal(nrow(out), 1L)
  expect_equal(out$value, 2)
  expect_equal(nrow(readRDS(path)), 1L)
})

test_that("arrange_by sorts the saved result", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  mock_fetch(dplyr::bind_rows(rd("2026-06-01 00:15", 2, name = "B", loc = "102"),
                              rd("2026-06-01 00:00", 1, name = "A", loc = "101")))
  out <- suppressMessages(hv_sync_file(fake_con(), path, locs, arrange_by = c("name", "timestamp")))
  expect_equal(out$name, c("A", "B"))
})

test_that("nothing fetched leaves an existing file as it was", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  stored <- hv_factor_strings(rd("2026-06-01 00:00", 1))
  saveRDS(stored, path)
  before <- tools::md5sum(path)
  mock_fetch(tibble::tibble())   # what hv_readings() returns when no location had data

  out <- suppressMessages(hv_sync_file(fake_con(), path, locs))
  expect_equal(nrow(out), 1L)
  expect_equal(unname(tools::md5sum(path)), unname(before))
})

test_that("nothing fetched and no stored file warns and writes nothing", {
  path <- file.path(withr::local_tempdir(), "readings.rds")
  mock_fetch(tibble::tibble())
  expect_warning(out <- suppressMessages(hv_sync_file(fake_con(), path, locs)), "No readings")
  expect_null(out)
  expect_false(file.exists(path))
})

test_that("a failed save leaves the previous file intact and no temp files behind", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "readings.rds")
  saveRDS(hv_factor_strings(rd("2026-06-01 00:00", 1)), path)
  before <- tools::md5sum(path)
  mock_fetch(rd("2026-06-01 00:15", 2))

  expect_error(suppressMessages(hv_sync_file(
    fake_con(), path, locs, transform_new = function(new, existing) stop("boom"))), "boom")
  expect_equal(unname(tools::md5sum(path)), unname(before))
  expect_equal(list.files(dir), "readings.rds")
})

test_that("hv_sync_file validates its inputs", {
  expect_error(hv_sync_file(fake_con(), c("a", "b"), locs), "path")
  expect_error(hv_sync_file(fake_con(), "x.rds", data.frame(a = 1)), "location_id")
  expect_error(hv_sync_file(fake_con(), "x.rds", locs, transform_new = "no"), "transform_new")
})

# ---- unknown parameter ids -------------------------------------------------

test_that("hv_readings warns, once, about parameter ids it cannot name", {
  testthat::local_mocked_bindings(
    hv_token      = function(con) "token",
    hv_parameters = function(con, refresh = FALSE) tibble::tibble(parameter_id = "1", parameter_name = "Depth"),
    get_readings  = function(token, loc, parms, s, e, base) {
      tibble::tibble(parameter_id = c("1", "77", "77", "88"),
                     unit_id = "7", parameter_name = c("Depth", NA, NA, NA),
                     timestamp = as.POSIXct("2026-06-01", tz = "UTC") + 1:4, value = 1)
    })
  expect_warning(
    out <- suppressMessages(hv_readings(fake_con(), c("101", "102"), "2026-06-01", "2026-06-02")),
    "77")
  expect_equal(nrow(out), 8L)   # still returned, with NA names

  w <- tryCatch(
    suppressMessages(hv_readings(fake_con(), "101", "2026-06-01", "2026-06-02")),
    warning = function(w) conditionMessage(w))
  expect_match(w, "88")
  expect_match(w, "refresh")
})

test_that("hv_readings does not warn when every parameter id is known", {
  testthat::local_mocked_bindings(
    hv_token      = function(con) "token",
    hv_parameters = function(con, refresh = FALSE) tibble::tibble(parameter_id = "1", parameter_name = "Depth"),
    get_readings  = function(token, loc, parms, s, e, base) {
      tibble::tibble(parameter_id = "1", unit_id = "7", parameter_name = "Depth",
                     timestamp = as.POSIXct("2026-06-01", tz = "UTC"), value = 1)
    })
  expect_no_warning(suppressMessages(hv_readings(fake_con(), "101", "2026-06-01", "2026-06-02")))
})
