
test_that("CY: calendar years, events and exposure are correctly computed", {

  # Synthetic data: two respondents interviewed in different years
  # CMC = 1 corresponds to January 1900

  test_data <- data.frame(
    caseid = c(1, 2),

    # Dates of birth
    v011 = c(961, 1021),  # Jan 1980, Jan 1985

    # Interview dates
    v008 = c(1470, 1482), # June 2022, June 2023

    # Sampling weights
    v005 = c(1000000, 1000000),

    # Adjustment factors
    awfactt = c(100, 100),

    # Birth histories
    b3_01 = c(1452, 1453), # Dec 2020, Jan 2021
    b3_02 = c(1453, NA)    # Jan 2021
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 2,
    age_bins = c(0, 100),
    birth_vars = c("b3_01", "b3_02")
  )

  # Expected output structure
  expect_named(
    result,
    c(
      "period", "period_type", "ybs", "cy",
      "age_group", "events", "exposure_py", "mid_year"
    )
  )

  # Last complete calendar year is 2021
  expect_equal(attr(result, "last_complete_year"), 2021L)

  # Calendar years in the output
  expect_equal(sort(unique(result$period)), c(2020L, 2021L))

  # Period variables
  expect_true(all(result$period_type == "cy"))
  expect_true(all(is.na(result$ybs)))
  expect_equal(result$cy, result$period)

  # Birth events: one in 2020, two in 2021
  expect_equal(result$events, c(1, 2))

  # Exposure: two respondents observed for one year each
  # in each calendar year
  expect_equal(result$exposure_py, c(2, 2))

  # Mid-year
  expect_equal(result$mid_year, c(2020.5, 2021.5))

})


### test 2 : expositions partielles


test_that("CY: exposure respects birth and interview dates", {

  test_data <- data.frame(
    caseid = c(1, 2),

    # Respondent 1: born in July 2020, interviewed in June 2022
    # Respondent 2: born in January 1980, interviewed in June 2021
    v011 = c(1447, 961),
    v008 = c(1470, 1458),

    v005 = c(1000000, 1000000),
    awfactt = c(100, 100),

    # No births
    b3_01 = c(NA_real_, NA_real_)
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 2,
    age_bins = c(0, 100),
    birth_vars = "b3_01"
  )

  # Last common complete year: 2020
  expect_equal(
    attr(result, "last_complete_year"),
    2020
  )

  # Observation window: 2019 and 2020
  expect_equal(
    sort(unique(result$period)),
    c(2019L, 2020L)
  )

  # 2019: only respondent 2 contributes a full year
  expect_equal(
    result[period == 2019, exposure_py],
    1
  )

  # 2020:
  # respondent 1: July-December = 0.5 year
  # respondent 2: January-December = 1 year
  # Total = 1.5 person-years
  expect_equal(
    result[period == 2020, exposure_py],
    1.5
  )

  # No births in either year
  expect_equal(
    result$events,
    c(0, 0)
  )

  # Calendar-year midpoint
  expect_equal(
    result$mid_year,
    c(2019.5, 2020.5)
  )

})


## Test 3


test_that("CY: exposure is correctly allocated across age groups", {

  test_data <- data.frame(
    caseid = 1,
    v011 = 1201,       # January 2000
    v008 = 1470,       # June 2022
    v005 = 1000000,
    awfactt = 100,
    b3_01 = NA_real_
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 2,
    age_bins = c(15, 20, 25, 30),
    birth_vars = "b3_01"
  )

  # The observation window is 2020-2021
  expect_equal(
    sort(unique(result$period)),
    c(2020L, 2021L)
  )

  # In 2020:
  # January: the respondent is aged 20
  # The respondent therefore contributes one full year
  # to the 20-25 age group.
  expect_equal(
    result[period == 2020 & age_group == "[20,25)", exposure_py],
    1
  )

  # In 2021: the respondent is aged 21
  # One full year in the 20-25 age group.
  expect_equal(
    result[period == 2021 & age_group == "[20,25)", exposure_py],
    1
  )

})


## test 4 :

test_that("CY: exposure is split at birthdays within calendar years", {

  test_data <- data.frame(
    caseid = 1,
    v011 = 1207,       # July 2000
    v008 = 1470,       # June 2022
    v005 = 1000000,
    awfactt = 100,
    b3_01 = NA_real_
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 2,
    age_bins = c(15, 20, 25, 30),
    birth_vars = "b3_01"
  )

  # In 2020, the respondent turns 20 in July:
  # 6 months in age group 15-20
  # 6 months in age group 20-25

  expect_equal(
    result[period == 2020 & age_group == "[15,20)", exposure_py],
    0.5
  )

  expect_equal(
    result[period == 2020 & age_group == "[20,25)", exposure_py],
    0.5
  )

  # In 2021, one full year in age group 20-25
  expect_equal(
    result[period == 2021 & age_group == "[20,25)", exposure_py],
    1
  )

})



## test 5


test_that("CY: sampling weights and adjustment factors are correctly applied", {

  test_data <- data.frame(
    caseid = 1,
    v011 = 961,        # January 1980
    v008 = 1470,       # June 2022

    v005 = 2000000,    # Sampling weight = 2
    awfactt = 50,      # Adjustment factor = 0.5

    b3_01 = 1453,      # January 2021
    b3_02 = 1464       # December 2021
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 1,
    age_bins = c(0, 100),
    birth_vars = c("b3_01", "b3_02")
  )

  # Two births, each weighted by 2
  # Adjustment factor does not apply to events
  expect_equal(
    sum(result$events),
    4
  )

  # One year of exposure:
  # 1 year * 2 (sampling weight) * 0.5 (adjustment factor)
  expect_equal(
    sum(result$exposure_py),
    1
  )

})


## test 6


test_that("CY: missing adjustment factor defaults to 100", {

  test_data <- data.frame(
    caseid = 1,
    v011 = 961,        # January 1980
    v008 = 1470,       # June 2022

    v005 = 2000000,    # Sampling weight = 2

    # No awfactt variable
    b3_01 = 1453       # January 2021
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 1,
    age_bins = c(0, 100),
    birth_vars = "b3_01"
  )

  # One birth weighted by 2
  expect_equal(
    sum(result$events),
    2
  )

  # One year of exposure * weight 2 * adjustment factor 1
  expect_equal(
    sum(result$exposure_py),
    2
  )

})


## test 7


test_that("CY: custom weight_scale is correctly applied", {

  test_data <- data.frame(
    caseid = 1,
    v011 = 961,
    v008 = 1470,
    v005 = 2000,
    awfactt = 100,
    b3_01 = 1453
  )

  result <- tabexp(
    data = test_data,
    period = "cy",
    period_max = 1,
    age_bins = c(0, 100),
    birth_vars = "b3_01",
    weight_scale = 1000
  )

  # Sampling weight = 2000 / 1000 = 2
  expect_equal(sum(result$events), 2)

  # Exposure = 1 year * weight 2
  expect_equal(sum(result$exposure_py), 2)

})




