# rhydrovu 0.1.0.9000

## New features

* New troll QA functions, moved from the KuhlaʼNapo dashboard: `submerged_depth_ft()`
  (masks readings taken while a transducer was not submerged, including
  field-visit pressure plateaus), `wet_state()`, `clean_piezo_depth()` (removes
  spikes and dips caused by pulling a troll) and `remove_diurnal()` (suppresses
  the daily groundwater cycle for display). Additive; existing functions are
  unchanged. Adds `cli` and `data.table` to Imports.

* New `hv_sync_file()`: the file-based counterpart to `hv_sync()`. Loads a
  readings `.rds`, computes fetch windows, fetches, merges and saves in one
  call, with hooks to adjust stored and fetched data. Replaces the load /
  window / fetch / append / save pattern copied between dashboard scripts. The
  file is written atomically.
* New `hv_factor_strings()` and `hv_unfactor_strings()`: lossless
  strings-as-factors storage for readings files (much faster `readRDS()`).
* `hv_readings()` now warns when readings include a `parameter_id` with no
  known name (its `parameter_name` was already `NA`; this makes it visible).
