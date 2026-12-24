# Quality control for In-Situ Rugged TROLL transducer data (piezometers and stage
# gages): working out when the sensor was actually under water, removing the
# spikes and dips caused by pulling a troll for a download, and suppressing the
# daily groundwater cycle for display. The values are the ones used by the
# KuhlaʼNapo dashboard, which these functions were moved from.

# ---- argument checks (internal) ---------------------------------------------

check_posixct <- function(x, arg, call = rlang::caller_env()) {
  if (!inherits(x, "POSIXct")) {
    cli::cli_abort("`{arg}` must be a <POSIXct> vector, not {.cls {class(x)[1]}}.",
                   call = call)
  }
}

# numeric, or all-NA (a logical NA column standing in for a missing sensor)
check_numeric <- function(x, arg, call = rlang::caller_env()) {
  if (!(is.numeric(x) || (is.logical(x) && all(is.na(x))))) {
    cli::cli_abort("`{arg}` must be numeric, not {.cls {class(x)[1]}}.", call = call)
  }
}

check_same_length <- function(..., call = rlang::caller_env()) {
  xs <- list(...)
  if (length(unique(lengths(xs))) > 1L) {
    nms <- paste0("`", names(xs), "`")
    cli::cli_abort(
      "{paste(nms, collapse = ', ')} must all have the same length (got {paste(lengths(xs), collapse = ', ')}).",
      call = call)
  }
}

check_length_1_or_n <- function(x, n, arg, call = rlang::caller_env()) {
  if (!length(x) %in% c(1L, n)) {
    cli::cli_abort("`{arg}` must have length 1 or the same length as `timestamp` ({n}), not {length(x)}.",
                   call = call)
  }
}

check_positive <- function(x, arg, whole = FALSE, call = rlang::caller_env()) {
  ok <- is.numeric(x) && length(x) == 1L && !is.na(x) && x > 0 &&
    (!whole || x == round(x))
  if (!ok) {
    cli::cli_abort("`{arg}` must be a single positive {if (whole) 'whole ' else ''}number.",
                   call = call)
  }
}

# ---- wet / dry ---------------------------------------------------------------

#' Wet/dry state of a water-depth series, with hysteresis
#'
#' A reading becomes wet when depth rises above `on` and stays wet until it
#' falls to `off` or below. A single cutoff makes a series that hovers near it
#' flicker in and out; the gap between `on` and `off` stops that. Wet runs
#' shorter than `min_run` readings are then dropped, while short dry runs stay
#' dry, because those are real air readings. `NA` is treated as dry and resets
#' the state.
#'
#' @param depth_ft Numeric vector of depth above the sensor, in feet, in time
#'   order for one sensor.
#' @param on,off Depth thresholds in feet (`off <= on`). Defaults are the
#'   KuhlaʼNapo values.
#' @param min_run Minimum number of consecutive wet readings to count as wet.
#'
#' @return A logical vector the same length as `depth_ft`.
#' @export
#'
#' @examples
#' wet_state(c(0, 0.2, 0.2, 0.2, 0.1, 0.1, 0.1, 0.06, 0), min_run = 1)
wet_state <- function(depth_ft, on = 0.14, off = 0.07, min_run = 4) {
  check_numeric(depth_ft, "depth_ft")
  check_positive(on, "on"); check_positive(off, "off"); check_positive(min_run, "min_run", whole = TRUE)
  if (off > on) cli::cli_abort("`off` must not exceed `on`.")

  n <- length(depth_ft)
  wet <- logical(n)
  state <- FALSE
  for (i in seq_len(n)) {
    d <- depth_ft[i]
    if (is.na(d)) {
      state <- FALSE
    } else if (state) {
      state <- d > off
    } else {
      state <- d > on
    }
    wet[i] <- state
  }
  r <- rle(wet)
  wet & rep(r$lengths, r$lengths) >= min_run
}

#' Depth of water over a troll, masking readings taken while it was not submerged
#'
#' Masks readings taken while the transducer was not submerged (a dry well, or
#' a troll pulled to the surface); both become `NA`, so they aren't told apart.
#'
#' `pressure_psi` is the troll's baromerged (gauge) pressure and `baro_psi` the
#' barometric pressure it was merged against. `(P_trans - P_baro_adj) / kpa_per_ft`
#' is the water depth over the sensor plus a sensor-specific zero offset (the
#' "air zero"). The air zero is estimated per call, so call this once per
#' sensor. Preferred estimate: readings taken at the surface, i.e. a sudden drop
#' to about zero from over 1 ft of water within the previous three readings (a
#' troll pulled). Fallback: the mode of the density of near-zero readings (a dry
#' well's stable plateau). If neither is available no offset is removed.
#'
#' **Elevation correction.** Baro is taken at `z_baro_ft` and the transducer
#' sits at `z_trans_ft` (same vertical datum). Baro is adjusted to the
#' transducer's elevation, `P_baro_adj = P_baro * exp(g dz / (R T))`. This
#' assumes the baromerge itself applied no elevation term. If `z_baro_ft` is
#' `NA` no elevation correction is applied.
#'
#' **Field-visit plateaus.** During a download visit the pressure jumps by
#' several psi in one reading, identically across wells of very different depth
#' and with no temperature change, so it is not a real water column, and holds
#' for hours until the troll is pulled or returns to baseline. A step larger
#' than `plateau_step_psi` that returns within `plateau_max_hr` hours is masked,
#' from the step through the last reading before the return. A step that does
#' not return (troll redeployed after a pull) is left alone.
#'
#' Inputs must be ordered by time within a single sensor.
#'
#' @param timestamp POSIXct vector, in time order.
#' @param pressure_psi Baromerged (gauge) pressure, psi.
#' @param baro_psi Barometric pressure the troll was merged against, psi.
#' @param z_baro_ft Elevation of the barometer, ft (length 1 or `length(timestamp)`).
#' @param z_trans_ft Elevation of the transducer, ft, same datum as `z_baro_ft`.
#' @param plateau_step_psi Pressure step (psi) that starts a field-visit plateau.
#' @param plateau_max_hr Longest a plateau can last and still be treated as one.
#' @param wet_on_ft,wet_off_ft,min_wet_run Hysteresis thresholds passed to [wet_state()].
#' @param air_window_ft Half-width (ft) of the "near zero" cluster used to find
#'   the air zero.
#' @param min_air_n Minimum number of near-zero readings for the density fallback.
#' @param kpa_per_ft Pressure per foot of fresh water, kPa.
#' @param air_temp_k Air temperature (K) used for the elevation correction.
#'
#' @return Numeric vector of water depth over the sensor (ft); `NA` wherever
#'   the sensor was not submerged or the reading is inside a plateau.
#' @export
submerged_depth_ft <- function(timestamp, pressure_psi, baro_psi, z_baro_ft, z_trans_ft,
                               plateau_step_psi = 2, plateau_max_hr = 12,
                               wet_on_ft = 0.14, wet_off_ft = 0.07, min_wet_run = 4,
                               air_window_ft = 0.15, min_air_n = 30,
                               kpa_per_ft = 2.99, air_temp_k = 288.15) {
  check_posixct(timestamp, "timestamp")
  check_numeric(pressure_psi, "pressure_psi"); check_numeric(baro_psi, "baro_psi")
  check_numeric(z_baro_ft, "z_baro_ft"); check_numeric(z_trans_ft, "z_trans_ft")
  check_same_length(timestamp = timestamp, pressure_psi = pressure_psi, baro_psi = baro_psi)
  n <- length(timestamp)
  check_length_1_or_n(z_baro_ft, n, "z_baro_ft"); check_length_1_or_n(z_trans_ft, n, "z_trans_ft")
  for (a in c("plateau_step_psi", "plateau_max_hr", "wet_on_ft", "wet_off_ft",
              "air_window_ft", "kpa_per_ft", "air_temp_k")) check_positive(get(a), a)
  check_positive(min_wet_run, "min_wet_run", whole = TRUE)
  check_positive(min_air_n, "min_air_n", whole = TRUE)
  if (wet_off_ft > wet_on_ft) cli::cli_abort("`wet_off_ft` must not exceed `wet_on_ft`.")

  psi_to_kpa <- 6.894757
  p_gauge <- pressure_psi * psi_to_kpa
  p_baro  <- baro_psi * psi_to_kpa

  # adjust baro to the transducer's elevation (skip if unknown)
  dz_m <- (z_baro_ft - z_trans_ft) * 0.3048
  adj  <- ifelse(is.na(dz_m) | is.na(p_baro), 0,
                 p_baro * (exp(9.80665 * dz_m / (287.05 * air_temp_k)) - 1))
  # (P_trans_abs - P_baro_adj) with P_trans_abs = P_gauge + P_baro
  diff_ft <- (p_gauge - adj) / kpa_per_ft

  # air zero (see Details)
  near_zero <- !is.na(diff_ft) & abs(diff_ft) <= air_window_ft
  prev_hi <- pmax(dplyr::lag(diff_ft, 1), dplyr::lag(diff_ft, 2),
                  dplyr::lag(diff_ft, 3), na.rm = TRUE)
  surface <- diff_ft[near_zero & !is.na(prev_hi) & prev_hi > 1]
  near <- diff_ft[near_zero]
  air_zero <- if (length(surface) >= 1) {
    stats::median(surface)
  } else if (length(near) >= min_air_n) {
    dens <- stats::density(near, bw = 0.01, from = -air_window_ft, to = air_window_ft)
    dens$x[which.max(dens$y)]
  } else 0

  depth_ft <- diff_ft - air_zero
  # readings inside a field-visit plateau (below) are forced dry
  bogus <- rep(FALSE, length(depth_ft))

  # Field-visit plateaus. No real water level rises 2 psi (~4.6 ft) in 15
  # minutes, so a step that RETURNS within `plateau_max_hr` is bogus.
  d_p <- c(NA_real_, diff(pressure_psi))
  for (i in which(!is.na(d_p) & d_p > plateau_step_psi)) {
    p_before <- pressure_psi[i - 1]
    midpoint <- p_before + d_p[i] / 2
    later <- which(seq_len(n) > i & timestamp <= timestamp[i] + plateau_max_hr * 3600 &
                     !is.na(pressure_psi) & pressure_psi < midpoint)
    if (length(later)) bogus[i:(min(later) - 1)] <- TRUE
  }

  depth_ft[bogus] <- NA_real_
  wet <- wet_state(depth_ft, wet_on_ft, wet_off_ft, min_wet_run)

  dplyr::if_else(wet, depth_ft, NA_real_)
}

#' Remove depth readings caused by a troll being pulled from a well
#'
#' Nulls out depth readings that don't line up with their nearest in-time
#' neighbour, as happens when trolls are pulled for periodic data download or
#' recalibration: either a single round-trip dip or spike, or a step change with
#' one bad transition reading. A neighbour only counts if it is within
#' `max_gap_min` minutes, so genuine drift across a real data gap (sensor
#' offline, not just misreading) isn't flagged.
#'
#' A neighbour is only trusted as a reference if it is itself corroborated by
#' the reading one step further out. Without this, two consecutive bad readings
#' that happen to agree with each other (common right after a troll is
#' redeployed) would pass the single-neighbour check. If the corroborating
#' point is unavailable the neighbour is not trusted, which errs towards nulling
#' at a gap boundary.
#'
#' `timestamp` and `depth` must be ordered by time within one piezometer's
#' series.
#'
#' @param timestamp POSIXct vector, in time order.
#' @param depth Numeric depth, ft.
#' @param hard_max Depths above this (ft) are always removed.
#' @param jump_thresh Largest change (ft) between neighbouring readings that
#'   still counts as agreeing.
#' @param max_gap_min Longest gap (minutes) across which a neighbour is a valid
#'   reference.
#'
#' @return `depth` with the bad readings set to `NA`.
#' @export
clean_piezo_depth <- function(timestamp, depth, hard_max = 18,
                              jump_thresh = 1, max_gap_min = 60) {
  check_posixct(timestamp, "timestamp"); check_numeric(depth, "depth")
  check_same_length(timestamp = timestamp, depth = depth)
  check_positive(hard_max, "hard_max"); check_positive(jump_thresh, "jump_thresh")
  check_positive(max_gap_min, "max_gap_min")

  lag <- dplyr::lag; lead <- dplyr::lead
  dt_lag  <- as.numeric(difftime(timestamp, lag(timestamp),  units = "mins"))
  dt_lead <- as.numeric(difftime(lead(timestamp), timestamp, units = "mins"))
  lag_d   <- lag(depth)
  lead_d  <- lead(depth)

  dt_lag2  <- as.numeric(difftime(timestamp, lag(timestamp, 2),  units = "mins"))
  dt_lead2 <- as.numeric(difftime(lead(timestamp, 2), timestamp, units = "mins"))
  lag_d2   <- lag(depth, 2)
  lead_d2  <- lead(depth, 2)

  close_lag  <- !is.na(dt_lag)  & dt_lag  <= max_gap_min
  close_lead <- !is.na(dt_lead) & dt_lead <= max_gap_min

  lag_corroborated  <- !is.na(dt_lag2)  & dt_lag2  <= max_gap_min & !is.na(lag_d2)  & abs(lag_d  - lag_d2)  <= jump_thresh
  lead_corroborated <- !is.na(dt_lead2) & dt_lead2 <= max_gap_min & !is.na(lead_d2) & abs(lead_d - lead_d2) <= jump_thresh

  ok_via_lag  <- close_lag  & !is.na(lag_d)  & lag_d  <= hard_max & abs(depth - lag_d)  <= jump_thresh & lag_corroborated
  ok_via_lead <- close_lead & !is.na(lead_d) & lead_d <= hard_max & abs(depth - lead_d) <= jump_thresh & lead_corroborated
  no_close_neighbor <- !close_lag & !close_lead

  dplyr::case_when(
    depth > hard_max ~ NA_real_,
    no_close_neighbor ~ depth,
    !ok_via_lag & !ok_via_lead ~ NA_real_,
    TRUE ~ depth
  )
}

#' Suppress the daily cycle in a groundwater series, for display
#'
#' High-passes the series (minus its centred 24 h mean, so storm steps don't
#' leak into the fit), fits sine and cosine terms at each period in a rolling
#' window (robust: the worst 10% of residuals are dropped and the fit
#' repeated), interpolates the coefficients between window centres and subtracts
#' the fitted wave from the raw series. Real events pass through untouched,
#' unlike a plain 24 h running mean, which smears them.
#'
#' Assumes a regular series of about 15 minutes, ordered by time within one
#' piezometer. Series with fewer than `min_n` usable readings are returned
#' unchanged.
#'
#' @param timestamp POSIXct vector, in time order.
#' @param y Numeric series (typically depth or elevation).
#' @param periods_h Periods of the cycles to remove, in hours.
#' @param win_h Width of the rolling fit window, hours.
#' @param step_h Spacing of window centres, hours.
#' @param k Width, in readings, of the centred mean used to high-pass the
#'   series (96 readings is 24 h at 15 minutes).
#' @param min_n Minimum number of readings needed in a window to fit it.
#'
#' @return `y` with the cycle removed.
#' @export
remove_diurnal <- function(timestamp, y, periods_h = c(24, 12), win_h = 96,
                           step_h = 12, k = 96L, min_n = 150) {
  check_posixct(timestamp, "timestamp"); check_numeric(y, "y")
  check_same_length(timestamp = timestamp, y = y)
  if (!is.numeric(periods_h) || length(periods_h) < 1L || anyNA(periods_h) || any(periods_h <= 0)) {
    cli::cli_abort("`periods_h` must be positive numbers.")
  }
  check_positive(win_h, "win_h"); check_positive(step_h, "step_h")
  check_positive(k, "k", whole = TRUE); check_positive(min_n, "min_n", whole = TRUE)

  tt <- as.numeric(timestamp) / 3600
  hp <- y - data.table::frollmean(y, k, align = "center", na.rm = TRUE)
  ok <- !is.na(hp)
  if (sum(ok) < min_n) return(y)
  X <- do.call(cbind, lapply(periods_h, \(p) cbind(sin(2 * pi * tt / p), cos(2 * pi * tt / p))))
  cen <- seq(min(tt[ok]), max(tt[ok]), by = step_h)
  lo <- findInterval(cen - win_h / 2, tt) + 1L
  hi <- findInterval(cen + win_h / 2, tt)
  cf <- matrix(NA_real_, length(cen), ncol(X))
  for (i in seq_along(cen)) {
    ii <- lo[i]:hi[i]
    ii <- ii[ok[ii]]
    if (length(ii) < min_n) next
    b <- qr.coef(qr(X[ii, ]), hp[ii])
    r <- abs(hp[ii] - X[ii, ] %*% b)
    keep <- ii[r <= stats::quantile(r, 0.9)]
    cf[i, ] <- qr.coef(qr(X[keep, ]), hp[keep])
  }
  g <- !is.na(cf[, 1])
  if (sum(g) < 2) return(y)
  comp <- rowSums(sapply(seq_len(ncol(X)), \(j) stats::approx(cen[g], cf[g, j], tt, rule = 2)$y * X[, j]))
  y - comp
}
