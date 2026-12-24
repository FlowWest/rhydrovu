#' Store strings as factors, and back
#'
#' Storage-only compaction for readings files. Repeated strings (location,
#' parameter and unit names and ids) become factors, which is lossless, makes
#' the file a little smaller and makes `readRDS()` of a large readings table
#' several times faster (a factor holds each distinct string once).
#' `hv_unfactor_strings()` reverses it, so the rest of rhydrovu sees the plain
#' character columns it expects. [hv_sync_file()] applies both for you.
#'
#' @param df A data frame, or `NULL` (returned as is).
#' @param except Names of factor columns that `hv_unfactor_strings()` should
#'   leave alone, e.g. a project column with meaningful levels.
#'
#' @return `df` with character columns as factors (`hv_factor_strings()`), or
#'   with factor columns as character (`hv_unfactor_strings()`).
#' @export
#'
#' @examples
#' df <- data.frame(name = c("a", "b", "a"), value = c(1, 2, 3))
#' f <- hv_factor_strings(df)
#' class(f$name)
#' identical(hv_unfactor_strings(f), df)
hv_factor_strings <- function(df) {
  if (is.null(df)) return(NULL)
  check_df(df, "df")
  dplyr::mutate(df, dplyr::across(dplyr::where(is.character), as.factor))
}

#' @rdname hv_factor_strings
#' @export
hv_unfactor_strings <- function(df, except = NULL) {
  if (is.null(df)) return(NULL)
  check_df(df, "df")
  dplyr::mutate(df, dplyr::across(
    dplyr::where(is.factor) & !dplyr::any_of(except), as.character))
}

#' Fetch new readings and sync them into a local file
#'
#' The file-based counterpart to [hv_sync()]: loads the readings stored in an
#' `.rds` file, works out what to fetch, fetches it, merges it in and saves the
#' file again. It wraps the steps that scripts otherwise repeat
#' ([hv_compute_windows()], [hv_readings()], [hv_append()] and the load and
#' save around them).
#'
#' 1. Loads `path` if it exists (strings stored as factors are converted back
#'    to character, see [hv_unfactor_strings()]) and passes it through
#'    `transform_existing`.
#' 2. Computes a window per location: from each location's last stored reading
#'    minus `overlap_days`, or `fresh_start_days` ago if it has none.
#' 3. Fetches with [hv_readings()] and passes the result through
#'    `transform_new`.
#' 4. Merges with [hv_append()] (new rows win), optionally sorts, and saves
#'    with strings as factors.
#'
#' The file is written to a temporary file in the same folder and then
#' renamed, so a failure part-way never leaves a half-written file.
#'
#' If nothing was fetched, an existing file is left untouched. If there is
#' nothing fetched and no existing file, a warning is given and no file is
#' created.
#'
#' @param con A `<hydrovu_connection>`.
#' @param path Path of the `.rds` file. Created, with its folder, if missing.
#' @param locations Tibble with at least a `location_id` column (typically a
#'   filtered copy of `hv_locations(con)`): the locations to fetch.
#' @param overlap_days,fresh_start_days See [hv_compute_windows()].
#' @param full_refresh If `TRUE`, keep the stored data but refetch every
#'   location from `fresh_start_days` ago instead of from its last reading.
#' @param start_fresh If `TRUE`, ignore the stored file entirely; the result
#'   replaces it.
#' @param transform_existing `function(existing)` applied to the stored data
#'   before windows are computed, e.g. to drop retired locations. Not called
#'   when there is no stored data.
#' @param transform_new `function(new, existing)` applied to the fetched
#'   readings before they are merged, e.g. to join site metadata or to add
#'   readings from another source. `existing` is the stored data after
#'   `transform_existing` (or `NULL`). It must return a data frame that
#'   [hv_append()] accepts.
#' @param unique_cols,order Passed to [hv_append()].
#' @param arrange_by Optional columns to sort the final table by, after
#'   merging.
#' @param unfactor_except Columns that stay factors when the file is loaded
#'   (see `except` in [hv_unfactor_strings()]).
#'
#' @return The combined readings tibble, invisibly; `NULL` (with a warning) if
#'   nothing was fetched and there was no stored file.
#' @export
#'
#' @examples
#' \dontrun{
#' con  <- hv_connect()
#' locs <- hv_locations(con) |> dplyr::filter(name %in% my_gages$name)
#' hv_sync_file(
#'   con, "data/gage_data.rds", locs,
#'   transform_new = function(new, existing) {
#'     dplyr::inner_join(new, locs, by = "location_id")
#'   },
#'   arrange_by = c("name", "timestamp")
#' )
#' }
hv_sync_file <- function(con, path, locations,
                         overlap_days       = 2,
                         fresh_start_days   = 14,
                         full_refresh       = FALSE,
                         start_fresh        = FALSE,
                         transform_existing = identity,
                         transform_new      = function(new, existing) new,
                         unique_cols        = c("location_id", "parameter_id", "timestamp"),
                         order              = c("sorted", "time"),
                         arrange_by         = NULL,
                         unfactor_except    = NULL) {
  order <- match.arg(order)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a single file path.", call. = FALSE)
  }
  if (!is.data.frame(locations) || !"location_id" %in% names(locations)) {
    stop("`locations` must be a data frame with a `location_id` column.", call. = FALSE)
  }
  if (!is.function(transform_existing)) stop("`transform_existing` must be a function.", call. = FALSE)
  if (!is.function(transform_new)) stop("`transform_new` must be a function.", call. = FALSE)

  existing <- NULL
  if (!isTRUE(start_fresh) && file.exists(path)) {
    message("Loading existing dataset from ", path, ".")
    existing <- hv_unfactor_strings(readRDS(path), except = unfactor_except) |>
      transform_existing()
  } else {
    message("No existing dataset loaded.")
  }

  windows <- hv_compute_windows(existing, locations,
                                overlap_days     = overlap_days,
                                fresh_start_days = fresh_start_days,
                                start_fresh      = is.null(existing) || isTRUE(full_refresh))

  fetched <- hv_readings(con,
                         location_ids = windows$location_id,
                         start        = windows$start_ts,
                         end          = windows$end_ts)

  if (nrow(fetched) == 0L) {
    if (is.null(existing)) {
      warning("No readings were fetched and there is no stored file; nothing written to ",
              path, ".", call. = FALSE)
      return(invisible(NULL))
    }
    message("No new readings fetched; ", path, " left unchanged.")
    return(invisible(existing))
  }

  new <- transform_new(fetched, existing)
  message("Loaded ", format(nrow(new), big.mark = ","), " new records.")

  combined <- hv_append(existing, new, unique_cols = unique_cols, order = order)
  if (length(arrange_by)) {
    combined <- dplyr::arrange(combined, dplyr::across(dplyr::all_of(arrange_by)))
  }

  save_rds_atomic(hv_factor_strings(combined), path)
  message("Saved ", format(nrow(combined), big.mark = ","), " total records to ", path, ".")
  invisible(combined)
}

# Write to a temp file beside `path`, then rename over it.
save_rds_atomic <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".sync-", tmpdir = dirname(path), fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(x, tmp)
  if (!file.rename(tmp, path)) {
    stop("could not replace `", path, "`.", call. = FALSE)
  }
  invisible(path)
}

check_df <- function(x, arg) {
  if (!is.data.frame(x)) {
    stop("`", arg, "` must be a data frame (got ",
         paste(class(x), collapse = "/"), ").", call. = FALSE)
  }
  invisible(x)
}
