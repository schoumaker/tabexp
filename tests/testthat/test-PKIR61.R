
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
    ybs_max = 5,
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
