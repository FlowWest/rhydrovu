# Capture real inputs and outputs of the KuhlaʼNapo troll QA functions, to use as
# regression fixtures for R/troll.R (tests/testthat/fixtures/troll_cases.rds).
#
# The functions were moved here from kuhlanapo-gage-dashboard's global.R. This
# script runs the ORIGINAL versions (still in that repo's global.R at the commit
# recorded in the fixture) inside build_df_pivot() on that repo's golden-master
# fixture slice, and records every call made for a piezometer.
#
# Usage, from the rhydrovu root:
#   Rscript data-raw/troll_cases.R <path to kuhlanapo-gage-dashboard checkout>
# Only re-run this on purpose: it redefines what "unchanged behaviour" means.

suppressMessages({library(dplyr); library(tidyr); library(lubridate); library(janitor)})
repo <- commandArgs(TRUE)[1]
stopifnot(dir.exists(repo))
old <- setwd(repo)
source("global.R")
fx <- function(f) readRDS(file.path("tests/testthat/fixtures", f))
ts <- prep_hydrovu(fx("raw_gage_slice.rds"))
ll <- fx("lake_level_slice.rds")

calls <- list(submerged = list(), clean = list(), diurnal = list())
record <- function(kind, fn, keep) {
  force(kind); force(fn); force(keep)
  function(...) {
    out <- fn(...)
    args <- list(...)
    if (keep(args)) {
      calls[[kind]][[length(calls[[kind]]) + 1L]] <<- list(args = args, result = out)
    }
    out
  }
}
orig <- list(sub = submerged_depth_ft, cln = clean_piezo_depth, dia = remove_diurnal)
submerged_depth_ft <- record("submerged", orig$sub, \(a) any(!is.na(a[[2]])))
clean_piezo_depth  <- record("clean", orig$cln, \(a) any(!is.na(a[[2]])))
remove_diurnal     <- record("diurnal", orig$dia, \(a) TRUE)

invisible(build_df_pivot(ts, ll, smooth = FALSE))
n_plain <- lengths(calls)
invisible(build_df_pivot(ts, ll, smooth = TRUE))
# in the smooth = TRUE run remove_diurnal is also called for the one piezometer
# group at a time; keep only calls that did real work (not the stage-gage no-ops)
calls$diurnal <- Filter(\(x) any(!is.na(x$args[[2]])), calls$diurnal)

# keep one call per device for the submerged and clean functions (the smooth run
# repeats them), and name them by piezometer via the pivoted output's first code
pick <- function(lst, n) lst[seq_len(min(n, length(lst)))]
cases <- list(
  submerged = pick(calls$submerged, n_plain[["submerged"]]),
  clean     = pick(calls$clean, n_plain[["clean"]]),
  diurnal   = calls$diurnal,
  source    = list(repo = "FlowWest/kuhlanapo-gage-dashboard",
                   commit = system("git rev-parse HEAD", intern = TRUE),
                   fixture = "tests/testthat/fixtures (T01 golden-master slice)")
)
setwd(old)
out <- "tests/testthat/fixtures/troll_cases.rds"
saveRDS(cases, out, compress = "xz")
cat("submerged/clean/diurnal calls:", length(cases$submerged), length(cases$clean),
    length(cases$diurnal), "\n")
print(file.info(out)[, "size", drop = FALSE])
