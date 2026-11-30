
test_that("tabexp reproduces DHS tfr2 results for BJIR71", {

  # Local DHS file
  file <- Sys.getenv("TABEXP_BJ_DHS_FILE")

  skip_if(
    !nzchar(file) || !file.exists(file),
    "BJIR71 DHS file not available"
  )

  # Read DHS data
  dhs <- haven::read_dta(file)

  # Check whether awfactt is present
  message(
    "awfactt present in file: ",
    "awfactt" %in% names(dhs)
  )

  # Calculate births and exposure
  # awfactt is detected automatically
  result <- tabexp(
    data = dhs,
    ybs_max = 3,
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
  expected_events <- 8262.834
  expected_exposure <- 44487.18

  expected_asfr <- c(
    0.1084191,
    0.2558864,
    0.2846341,
    0.2340047,
    0.1549241,
    0.0748160,
    0.0244064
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
    5.685454,
    tolerance = 1e-5
  )

})
