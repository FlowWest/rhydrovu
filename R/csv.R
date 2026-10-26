#' Read and write readings as CSV
#'
#' Plain-text storage for file-based workflows, as a human-readable,
#' diff-friendly alternative to `.rds`. `hv_write_csv()` writes `timestamp` as
#' ISO 8601 UTC (`2026-06-01T00:15:00Z`), missing values as empty fields, and
#' LF line endings on every platform, so rewriting unchanged rows produces
#' byte-identical lines. Rows are written in the order given; pair with
#' `hv_append(order = "append")` to keep new readings at the bottom.
#'
#' `hv_read_csv()` reads `location_id`, `parameter_id` and `unit_id` as
#' character (they are API IDs, not numbers), `timestamp` as POSIXct in UTC
#' and `value` as numeric. Any other columns are type-guessed.
#'
#' @param readings A data frame of readings.
#' @param file Path to the CSV file.
#'
#' @return `hv_read_csv()` returns a tibble; `hv_write_csv()` returns
#'   `readings` invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' existing <- hv_read_csv("readings.csv")
#' windows  <- hv_compute_windows(existing, locs, overlap_days = 2)
#' new      <- hv_readings(con, windows$location_id,
#'                         windows$start_ts, windows$end_ts)
#' hv_write_csv(hv_append(existing, new, order = "append"), "readings.csv")
#' }
hv_read_csv <- function(file) {
  header <- names(readr::read_csv(file, n_max = 0L, progress = FALSE,
                                  col_types = readr::cols(.default = "c")))
  types <- list(location_id  = readr::col_character(),
                parameter_id = readr::col_character(),
                unit_id      = readr::col_character(),
                timestamp    = readr::col_datetime(),
                value        = readr::col_double())
  types <- types[intersect(names(types), header)]

  out <- readr::read_csv(file, na = "", progress = FALSE,
                         col_types = do.call(readr::cols,
                                             c(types, .default = readr::col_guess())))
  readr::stop_for_problems(out)
  if ("timestamp" %in% names(out)) {
    out$timestamp <- as_utc(out$timestamp, "timestamp")
  }
  attr(out, "spec") <- NULL
  attr(out, "problems") <- NULL
  tibble::as_tibble(out)
}

#' @rdname hv_read_csv
#' @export
hv_write_csv <- function(readings, file) {
  if (!is.data.frame(readings)) {
    stop("`readings` must be a data frame or tibble (got ",
         paste(class(readings), collapse = "/"), ").", call. = FALSE)
  }
  out <- readings
  if ("timestamp" %in% names(out)) {
    out$timestamp <- format(as_utc(out$timestamp, "readings$timestamp"),
                            "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }
  readr::write_csv(out, file, na = "", eol = "\n", progress = FALSE)
  invisible(readings)
}
