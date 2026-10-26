#' Append new readings to an existing readings data frame
#'
#' File-based counterpart to [hv_sync()]: combines `new` with `existing`,
#' keeping one row per `unique_cols`. Where a reading appears in both, the row
#' from `new` wins (like `hv_sync()`'s `ON CONFLICT ... DO UPDATE`), so values
#' revised upstream within an overlap window replace the stored ones.
#'
#' Unlike [hv_validate_readings()], extra columns (e.g. location names or
#' project-specific site metadata) are kept. `timestamp` is normalised to UTC.
#'
#' With `order = "append"`, rows already in `existing` keep their position
#' (revised values are updated in place) and only readings not already stored
#' are added, at the bottom, in time order. This keeps line-based diffs of a
#' text file (e.g. one written by [hv_write_csv()]) to the rows that changed.
#'
#' @param existing Previously stored readings, or `NULL` if there are none.
#' @param new Newly fetched readings, typically from [hv_readings()] (possibly
#'   with extra columns joined on).
#' @param unique_cols Columns identifying a single reading. Must be present
#'   and non-`NA` in both inputs.
#' @param order `"sorted"` (default) sorts the result by `unique_cols`;
#'   `"append"` keeps the row order of `existing` and appends new readings,
#'   sorted by `timestamp` and then `unique_cols`.
#'
#' @return A tibble of the combined readings, ordered as set by `order`.
#' @export
#'
#' @examples
#' \dontrun{
#' existing <- readRDS("readings.rds")
#' windows  <- hv_compute_windows(existing, locs, overlap_days = 2)
#' new      <- hv_readings(con, windows$location_id,
#'                         windows$start_ts, windows$end_ts)
#' saveRDS(hv_append(existing, new), "readings.rds")
#' }
hv_append <- function(existing, new,
                      unique_cols = c("location_id", "parameter_id", "timestamp"),
                      order = c("sorted", "append")) {
  order <- match.arg(order)
  check <- function(df, arg) {
    if (!is.data.frame(df)) {
      stop("`", arg, "` must be a data frame or tibble (got ",
           paste(class(df), collapse = "/"), ").", call. = FALSE)
    }
    missing <- setdiff(unique_cols, names(df))
    if (length(missing) > 0L) {
      stop("`", arg, "` is missing required column(s): ",
           paste(missing, collapse = ", "), ".", call. = FALSE)
    }
    for (col in unique_cols) {
      if (anyNA(df[[col]])) {
        stop("`", arg, "$", col, "` contains NA values.", call. = FALSE)
      }
    }
    if ("timestamp" %in% names(df)) {
      df$timestamp <- as_utc(df$timestamp, paste0(arg, "$timestamp"))
    }
    df
  }

  new <- check(new, "new")
  existing <- if (is.null(existing)) new[0L, ] else check(existing, "existing")

  if (order == "append") {
    # Align columns both ways so rows_upsert() replaces whole rows, as in the
    # sorted path. Updated rows stay in place; inserts go to the bottom.
    existing <- dplyr::bind_rows(existing, new[0L, ]) |>
      dplyr::distinct(dplyr::across(dplyr::all_of(unique_cols)), .keep_all = TRUE)
    new <- dplyr::bind_rows(existing[0L, ], new) |>
      dplyr::distinct(dplyr::across(dplyr::all_of(unique_cols)), .keep_all = TRUE) |>
      dplyr::arrange(dplyr::across(dplyr::all_of(
        union(intersect("timestamp", unique_cols), unique_cols))))
    return(tibble::as_tibble(dplyr::rows_upsert(existing, new, by = unique_cols)))
  }

  dplyr::bind_rows(new, existing) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(unique_cols)), .keep_all = TRUE) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(unique_cols))) |>
    tibble::as_tibble()
}
