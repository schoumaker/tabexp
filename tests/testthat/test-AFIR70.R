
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
    ybs_max = 3,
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
