
### test par ybs


test_that("tabexp reproduces DHS tfr2 results for AFIR70", {

  # Local DHS file
  file <- Sys.getenv("TABEXP_DHS_FILE")

  # Skip if the file is not available
  skip_if(
    !nzchar(file) || !file.exists(file),
    "AFIR70 DHS file not available"
  )

  dhs <- haven::read_dta(file)

  result <- tabexp(
    data = dhs,
    period_max = 3,
    age_bins = seq(15, 50, by = 5)
  )

  # Aggregate events and exposure by age group
  rates <- result[
    ,
    .(
      events = sum(events),
      exposure_py = sum(exposure_py)
    ),
    by = age_group
  ]

  rates[, ASFR := events / exposure_py]

  # Reference results from Stata tfr2
  expected_events <- 19327.016
  expected_exposure <- 116456.41

  expected_asfr <- c(
    0.0778285,
    0.2609866,
    0.2708043,
    0.2117770,
    0.1440573,
    0.0635560,
    0.0280255
  )

  # Total events and exposure
  expect_equal(
    sum(result$events),
    expected_events,
    tolerance = 0.01
  )

  expect_equal(
    sum(result$exposure_py),
    expected_exposure,
    tolerance = 0.01
  )

  # ASFR by age group
  expect_equal(
    rates$ASFR,
    expected_asfr,
    tolerance = 1e-6
  )

  # Total fertility rate
  expect_equal(
    5 * sum(rates$ASFR),
    5.285176,
    tolerance = 1e-5
  )
})


### test par calendar year


test_that("AFIR70: CY results match Stata tfr2", {

  file <- Sys.getenv("TABEXP_DHS_FILE")

  skip_if(
    !nzchar(file) || !file.exists(file),
    "AFIR70 DHS file not available"
  )

  dhs <- haven::read_dta(file)

  result <- tabexp(
    data = dhs,
    period = "cy",
    period_max = 3,
    age_bins = seq(15, 50, by = 5)
  )

  # Last complete calendar year
  expect_equal(
    attr(result, "last_complete_year"),
    1993
  )

  # Observation period: 1991-1993
  expect_equal(
    sort(unique(result$cy)),
    1991:1993
  )

  # Aggregate events and exposure by age group
  rates <- result[
    ,
    .(
      events = sum(events),
      exposure_py = sum(exposure_py)
    ),
    by = age_group
  ][order(age_group)]

  rates[, ASFR := events / exposure_py]

  # Total weighted events
  expect_equal(
    sum(rates$events),
    19942.227,
    tolerance = 0.01
  )

  # Total weighted person-years
  expect_equal(
    sum(rates$exposure_py),
    112800.32,
    tolerance = 0.01
  )

  # ASFRs from Stata tfr2, cy
  expected_asfr <- c(
    0.0890734,
    0.2755687,
    0.2830086,
    0.2262759,
    0.1486277,
    0.0636593,
    0.0248279
  )

  expect_equal(
    rates$ASFR,
    expected_asfr,
    tolerance = 1e-6
  )

  # Total fertility rate
  expect_equal(
    5 * sum(rates$ASFR),
    5.555208,
    tolerance = 1e-5
  )

})


