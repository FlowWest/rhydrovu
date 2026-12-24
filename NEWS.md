# rhydrovu 0.1.0.9000

## New features

* New troll QA functions, moved from the KuhlaʼNapo dashboard: `submerged_depth_ft()`
  (masks readings taken while a transducer was not submerged, including
  field-visit pressure plateaus), `wet_state()`, `clean_piezo_depth()` (removes
  spikes and dips caused by pulling a troll) and `remove_diurnal()` (suppresses
  the daily groundwater cycle for display). Additive; existing functions are
  unchanged. Adds `cli` and `data.table` to Imports.
