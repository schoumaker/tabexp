# tabexp

**Creating tables of births and exposure from DHS-like birth histories**

## Installation

Install the package directly from GitHub:

```r
install.packages("devtools")
devtools::install_github("schoumaker/tabexp")
```

## Overview

`tabexp` calculates births and person-year exposure by age group and reference period, using birth histories from Demographic and Health Surveys (DHS) and similar surveys.

Two types of reference periods are available:

- **Years Before Survey (YBS)**: periods are defined relative to each respondent's interview date. This is the default option (`period = "ybs"`).
- **Calendar Years (CY)**: periods are defined by calendar years, using a common observation window based on the earliest interview date in the dataset (`period = "cy"`).

The resulting tables can be used to calculate age-specific fertility rates (ASFRs) and total fertility rates (TFRs).

By default, `tabexp` uses standard DHS variable names, sampling weights and all-women factors. Variable names and weight scales can also be customized.

## Basic usage

```r
library(tabexp)
library(haven)

dhs <- read_dta("AFIR70FL.DTA")

# Years Before Survey (default)
result_ybs <- tabexp(dhs)

# Calendar Years
result_cy <- tabexp(
  data = dhs,
  period = "cy",
  period_max = 3
)
```

The default period is `"ybs"`. The argument `period_max` specifies the maximum number of years in the observation window.

## Calculate fertility rates

The following example calculates ASFRs and the TFR over the entire observation window:

```r
library(data.table)

rates <- result_ybs[
  ,
  .(
    events = sum(events),
    exposure_py = sum(exposure_py)
  ),
  by = age_group
]

rates[, ASFR := events / exposure_py]

TFR <- 5 * sum(rates$ASFR)
```

For calendar-year results, the same calculation can be performed using `result_cy`.

To calculate annual fertility rates in calendar-year mode, aggregate by both `period` and `age_group`:

```r
annual_rates <- result_cy[
  ,
  .(
    events = sum(events),
    exposure_py = sum(exposure_py)
  ),
  by = .(period, age_group)
]

annual_rates[, ASFR := events / exposure_py]
```

## Customization

### Reference period and age groups

For example, to calculate fertility rates for the three years before the survey:

```r
result <- tabexp(
  data = dhs,
  period = "ybs",
  period_max = 3,
  age_bins = seq(15, 50, by = 5)
)
```

To calculate fertility rates for three complete calendar years:

```r
result <- tabexp(
  data = dhs,
  period = "cy",
  period_max = 3,
  age_bins = seq(15, 50, by = 5)
)
```

### Variable names and weights

The function also supports custom variable names for the individual identifier, date of birth, interview date, sampling weight, adjustment factor and birth history variables.

The sampling weight scale can be modified through the `weight_scale` argument. By default, DHS sampling weights are divided by 1,000,000.

## Output

The function returns a `data.table` containing:

| Variable | Description |
|---|---|
| `period` | Reference period (years before survey or calendar year) |
| `period_type` | Type of period (`"ybs"` or `"cy"`) |
| `ybs` | Years Before Survey; `NA` in CY mode |
| `cy` | Calendar year; `NA` in YBS mode |
| `age_group` | Age group |
| `events` | Weighted number of births |
| `exposure_py` | Weighted person-years of exposure |
| `mid_year` | Midpoint of the reference period, expressed as a calendar year |

In calendar-year mode, the result also includes a `last_complete_year` attribute, indicating the last complete calendar year common to all respondents.

## Validation

Results have been validated against Stata's `tfr2` for both reference-period options:

- **Years Before Survey (YBS)**:
  - Afghanistan: AFIR70FL.DTA (3-year reference period)
  - Benin: BJIR71FL.DTA (3-year reference period)
  - Pakistan: PKIR61FL.DTA (5-year reference period)

- **Calendar Years (CY)**:
  - Afghanistan: AFIR70FL.DTA (3-year reference period)
  - Benin: BJIR71FL.DTA (3-year reference period)
  - Pakistan: PKIR61FL.DTA (5-year reference period)

Comparisons cover weighted births, weighted person-years of exposure, age-specific fertility rates (ASFRs) and total fertility rates (TFRs).

The package also includes automated tests for YBS and CY calculations, age-group allocation, custom variable names, sampling weights, adjustment factors and reference period limits.

The DHS datasets used for validation are not distributed with the package.

## Dependencies

- `data.table`
- `haven`

## License

GPL (>= 3).

## Author

Bruno Schoumaker  
UCLouvain, Belgium

GitHub: <https://github.com/schoumaker/tabexp>
