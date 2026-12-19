---
editor_options: 
  markdown: 
    wrap: 72
---

# tabexp 0.3.0

* Added the `by` argument to calculate events, exposure,
  ASFR and TFR for combinations of categorical variables.
* Improved handling of missing values in disaggregation variables.
* Added tests for disaggregated calculations.


# tabexp 0.2.0

## Breaking changes

* Renamed the period option `"YBS"` to `"ybs"`.
  Users should replace `period = "YBS"` with `period = "ybs"`.

## New features

* Added calendar-year (`period = "cy"`) calculations alongside
  the existing years-before-survey (`period = "ybs"`) calculations.
* Added the `period_max` argument to control the observation window
  in both modes.
* Calendar-year mode uses a common observation window based on the
  earliest interview date in the dataset.
* Output now includes the generic `period` and `period_type` variables,
  as well as separate `ybs` and `cy` variables.
* Added the `last_complete_year` attribute to calendar-year results.

## Tests

* Added synthetic tests for calendar-year calculations, exposure,
  age-group boundaries and sampling weights.
* Added comparisons with Stata `tfr2` using DHS data from
  Afghanistan, Benin and Pakistan.


