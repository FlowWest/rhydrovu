# Troll (piezometer / stage gage transducer) QA functions.
#
# Two kinds of test:
# * regression: real calls captured from the KuhlaʼNapo dashboard's original
#   implementation (data-raw/troll_cases.R); the package must return the same
#   numbers.
# * behaviour and validation on small synthetic series.

cases <- readRDS(test_path("fixtures", "troll_cases.rds"))

t15 <- function(n, start = "2026-06-01 00:00") {
  as.POSIXct(start, tz = "UTC") + 15 * 60 * (seq_len(n) - 1L)
}
psi_for_ft <- function(ft) ft * 2.99 / 6.894757   # inverse of the kPa-per-ft conversion

# ---- regression against the original implementation -------------------------

test_that("fixture comes from the dashboard's original functions", {
  expect_match(cases$source$commit, "^[0-9a-f]{40}$")
  expect_gt(length(cases$submerged), 0L)
})

test_that("submerged_depth_ft reproduces the original output on real piezometer series", {
  for (i in seq_along(cases$submerged)) {
    cs <- cases$submerged[[i]]
    expect_equal(do.call(submerged_depth_ft, cs$args), cs$result,
                 info = paste("case", i))
  }
})

test_that("clean_piezo_depth reproduces the original output on real series", {
  for (i in seq_along(cases$clean)) {
    cs <- cases$clean[[i]]
    expect_equal(do.call(clean_piezo_depth, cs$args), cs$result, info = paste("case", i))
  }
})

test_that("remove_diurnal reproduces the original output on real series", {
  for (i in seq_along(cases$diurnal)) {
    cs <- cases$diurnal[[i]]
    expect_equal(do.call(remove_diurnal, cs$args), cs$result, info = paste("case", i))
  }
})

# ---- wet_state ---------------------------------------------------------------

test_that("wet_state uses hysteresis: wet above `on`, stays wet until `off` or below", {
  d <- c(0, 0.2, 0.2, 0.2, 0.1, 0.1, 0.1, 0.06, 0, 0, 0.2, 0.2, 0.2, 0.2)
  expect_equal(wet_state(d, on = 0.14, off = 0.07, min_run = 1),
               c(F, T, T, T, T, T, T, F, F, F, T, T, T, T))
})

test_that("wet_state drops wet runs shorter than min_run but keeps short dry runs dry", {
  d <- c(0, 0.5, 0.5, 0, 0.5, 0.5, 0.5, 0.5, 0)
  expect_equal(wet_state(d, 0.14, 0.07, min_run = 4),
               c(F, F, F, F, T, T, T, T, F))
})

test_that("wet_state treats NA as dry and resets the state", {
  expect_equal(wet_state(c(0.5, 0.5, NA, 0.1, 0.1), 0.14, 0.07, min_run = 1),
               c(T, T, F, F, F))
})

test_that("wet_state handles empty input and has KuhlaʼNapo defaults", {
  expect_equal(wet_state(numeric(), 0.14, 0.07), logical())
  expect_equal(wet_state(rep(0.5, 6)), rep(TRUE, 6))
})

# ---- submerged_depth_ft ------------------------------------------------------

make_troll <- function(depth_ft, baro = 14.2) {
  n <- length(depth_ft)
  list(timestamp = t15(n), pressure_psi = psi_for_ft(depth_ft), baro_psi = rep(baro, n))
}

test_that("submerged_depth_ft returns depth over the sensor when wet and NA when dry", {
  x <- make_troll(c(rep(0, 100), rep(3, 200)))
  out <- submerged_depth_ft(x$timestamp, x$pressure_psi, x$baro_psi, z_baro_ft = 1330, z_trans_ft = 1330)
  expect_true(all(is.na(out[1:100])))
  expect_equal(out[101:300], rep(3, 200), tolerance = 0.01)  # air zero is a density-grid mode (~0.0006 ft steps)
})

test_that("submerged_depth_ft masks a field-visit pressure plateau that returns, but not one that doesn't", {
  returns <- make_troll(c(rep(3, 60), rep(3 + 6.9, 20), rep(3, 60)))   # +3 psi step, back after 20 readings
  out <- submerged_depth_ft(returns$timestamp, returns$pressure_psi, returns$baro_psi, 1330, 1330)
  expect_true(all(is.na(out[61:80])))
  expect_equal(out[c(1:60, 81:140)], rep(3, 120), tolerance = 0.01)

  stays <- make_troll(c(rep(3, 60), rep(3 + 6.9, 60)))                  # redeployed deeper, no return
  out2 <- submerged_depth_ft(stays$timestamp, stays$pressure_psi, stays$baro_psi, 1330, 1330)
  expect_false(anyNA(out2))
})

test_that("submerged_depth_ft skips the elevation correction when z_baro_ft is NA", {
  x <- make_troll(rep(3, 60))
  a <- submerged_depth_ft(x$timestamp, x$pressure_psi, x$baro_psi, NA_real_, 1330)
  b <- submerged_depth_ft(x$timestamp, x$pressure_psi, x$baro_psi, 1330, 1330)
  expect_equal(a, b)
})

test_that("submerged_depth_ft validates its inputs", {
  x <- make_troll(rep(3, 10))
  f <- function(...) submerged_depth_ft(x$timestamp, x$pressure_psi, x$baro_psi, 1330, 1330, ...)
  expect_error(submerged_depth_ft(as.character(x$timestamp), x$pressure_psi, x$baro_psi, 1330, 1330),
               "`timestamp` must be a <POSIXct>")
  expect_error(submerged_depth_ft(x$timestamp, "a", x$baro_psi, 1330, 1330),
               "`pressure_psi` must be numeric")
  expect_error(submerged_depth_ft(x$timestamp, x$pressure_psi[-1], x$baro_psi, 1330, 1330),
               "same length")
  expect_error(submerged_depth_ft(x$timestamp, x$pressure_psi, x$baro_psi, 1:3, 1330),
               "`z_baro_ft` must have length 1 or")
  expect_error(f(wet_on_ft = 0.05, wet_off_ft = 0.07), "`wet_off_ft` must not exceed `wet_on_ft`")
  expect_error(f(plateau_step_psi = -1), "`plateau_step_psi` must be a single positive number")
  expect_error(f(min_wet_run = 0), "`min_wet_run` must be a single positive")
})

# ---- clean_piezo_depth -------------------------------------------------------

test_that("clean_piezo_depth removes an isolated spike and keeps the rest", {
  d <- rep(5, 40); d[20] <- 9
  out <- clean_piezo_depth(t15(40), d)
  expect_true(is.na(out[20]))
  expect_equal(out[-20], d[-20])
})

test_that("clean_piezo_depth removes readings above the hard ceiling", {
  d <- rep(5, 40); d[1:3] <- 25
  out <- clean_piezo_depth(t15(40), d, hard_max = 18)
  expect_true(all(is.na(out[1:3])))
})

test_that("clean_piezo_depth keeps a genuine change across a long data gap", {
  ts <- c(t15(20), t15(20, "2026-06-05 00:00"))
  d <- c(rep(5, 20), rep(8, 20))
  expect_equal(clean_piezo_depth(ts, d), d)
})

test_that("clean_piezo_depth validates its inputs", {
  expect_error(clean_piezo_depth(1:5, rep(1, 5)), "`timestamp` must be a <POSIXct>")
  expect_error(clean_piezo_depth(t15(5), letters[1:5]), "`depth` must be numeric")
  expect_error(clean_piezo_depth(t15(5), rep(1, 4)), "same length")
  expect_error(clean_piezo_depth(t15(5), rep(1, 5), jump_thresh = 0), "`jump_thresh` must be a single positive number")
})

# ---- remove_diurnal ----------------------------------------------------------

test_that("remove_diurnal takes out a daily cycle and leaves a real step", {
  n <- 15 * 96                                  # 15 days at 15 minutes
  ts <- t15(n)
  hrs <- seq_len(n) * 0.25
  y <- 10 + 0.3 * sin(2 * pi * hrs / 24) + c(rep(0, 8 * 96), rep(1, n - 8 * 96))
  out <- remove_diurnal(ts, y)
  mid <- 3 * 96 + 1:96                          # one full day away from the step
  expect_lt(diff(range(out[mid])), diff(range(y[mid])) / 5)
  expect_gt(mean(out[(10 * 96):(14 * 96)]) - mean(out[(2 * 96):(6 * 96)]), 0.9)
})

test_that("remove_diurnal returns short series unchanged", {
  y <- rnorm(50)
  expect_equal(remove_diurnal(t15(50), y), y)
})

test_that("remove_diurnal validates its inputs", {
  expect_error(remove_diurnal(1:5, rep(1, 5)), "`timestamp` must be a <POSIXct>")
  expect_error(remove_diurnal(t15(5), rep(1, 4)), "same length")
  expect_error(remove_diurnal(t15(5), rep(1, 5), periods_h = -24), "`periods_h` must be positive numbers")
  expect_error(remove_diurnal(t15(5), rep(1, 5), k = 0), "`k` must be a single positive")
})
