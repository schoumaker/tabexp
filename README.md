# tabexp

**Creating a table of births and exposure from a DHS-like birth history**

## Installation

Install the package directly from GitHub:

```         
install.packages("devtools") devtools::install_github("schoumaker/tabexp")
```

## Overview

`tabexp` calculates births and person-year exposure by age group and years before survey (YBS), using birth histories from Demographic and Health Surveys (DHS) and similar surveys.

The resulting table can be used to calculate age-specific fertility rates (ASFRs) and total fertility rates (TFRs).

By default, `tabexp` uses standard DHS variable names, sampling weights and all-women factors. Variable names and weight scales can also be customized.

## Basic usage

```         
library(tabexp) library(haven)  dhs <- read_dta("AFIR70FL.DTA")  result <- tabexp(dhs)
```

## Calculate fertility rates

```         
library(data.table)  rates <- result[   ,   .(     events = sum(events),     exposure_py = sum(exposure_py)   ),   by = age_group ]  rates[, ASFR := events / exposure_py]  TFR <- 5 * sum(rates$ASFR)
```

## Customization

For example, to calculate fertility rates for the three years preceding the survey:

```         
result <- tabexp(   data = dhs,   ybs_max = 3,   age_bins = seq(15, 50, by = 5) )
```

The function also supports custom variable names and weight scales.

## Validation

Results have been compared with Stata's `tfr2` on three complete DHS datasets:

-   Afghanistan: AFIR70FL.DTA (3-year reference period).

-   Benin: BJIR71FL.DTA (3-year reference period).

-   Pakistan: PKIR61FL.DTA (5-year reference period).

Comparisons cover weighted births, weighted person-years of exposure, ASFRs and TFRs.

The package also includes automated tests for custom variable names, sampling weights, adjustment factors and reference period limits.

The DHS datasets used for validation are not distributed with the package.

## Dependencies

-   `data.table`

-   `haven`

## License

GPL (\>= 3).

## Author

Bruno Schoumaker\
UCLouvain, Belgium

GitHub: <https://github.com/schoumaker/tabexp>
