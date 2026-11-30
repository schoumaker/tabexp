
### test ybs

test_that("tabexp reproduces DHS tfr2 results for PKIR61", {

  # Local DHS file
  file <- Sys.getenv("TABEXP_PK_DHS_FILE")

  skip_if(
    !nzchar(file) || !file.exists(file),
    "PKIR61 DHS file not available"
  )

  # Read DHS data
  dhs <- haven::read_dta(file)

  # Calculate births and exposure
  # awfactt is detected automatically
  result <- tabexp(
    data = dhs,
    period_max = 5,
    age_bins = seq(15, 50, by = 5)
  )

  # Aggregate by age group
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
  expected_events <- 12098.69
  expected_exposure <- 91332.68

  expected_asfr <- c(
    0.0481378,
    0.1953169,
    0.2381727,
    0.1889956,
    0.0980790,
    0.0339229,
    0.0080207
  )

  # Total events
  expect_equal(
    sum(result$events),
    expected_events,
    tolerance = 0.01
  )

  # Total exposure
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
    4.053228,
    tolerance = 1e-5
  )

})


### test cy


test_that("PKIR61: CY results match Stata tfr2", {

  file <- Sys.getenv("TABEXP_PK_DHS_FILE")

  skip_if(
    !nzchar(file) || !file.exists(file),
    "PKIR61 DHS file not available"
  )

  dhs <- haven::read_dta(file)

  result <- tabexp(
    data = dhs,
    period = "cy",
    period_max = 5,
    age_bins = seq(15, 50, by = 5)
  )

  # Last complete calendar year
  expect_equal(
    attr(result, "last_complete_year"),
    2011
  )

  # Observation period: 2007-2011
  expect_equal(
    sort(unique(result$cy)),
    2007:2011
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
    12019.597,
    tolerance = 0.01
  )

  # Total weighted person-years
  expect_equal(
    sum(rates$exposure_py),
    87028.195,
    tolerance = 0.01
  )

  # ASFRs from Stata tfr2, len(5) cy
  expected_asfr <- c(
    0.0514980,
    0.1977309,
    0.2491467,
    0.1909970,
    0.0992475,
    0.0394777,
    0.0096673
  )

  expect_equal(
    rates$ASFR,
    expected_asfr,
    tolerance = 1e-6
  )

  # Total fertility rate
  expect_equal(
    5 * sum(rates$ASFR),
    4.188825,
    tolerance = 1e-5
  )

})


