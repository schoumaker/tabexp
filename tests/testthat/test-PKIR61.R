# DHS integration tests: PKIR61
# Run only when RUN_DHS_TESTS=true.

run_dhs_tests <- identical(Sys.getenv("RUN_DHS_TESTS"), "true")
dhs_file <- Sys.getenv("TABEXP_PK_DHS_FILE")

dhs <- if (run_dhs_tests && nzchar(dhs_file) && file.exists(dhs_file)) {
  haven::read_dta(dhs_file)
} else {
  NULL
}

test_that("tabexp reproduces DHS tfr2 results for PKIR61", {
  skip_if(!run_dhs_tests, "DHS integration tests not requested")
  skip_if(is.null(dhs), "PKIR61 DHS file not available")

  result <- tabexp(
    data = dhs,
    period_max = 5,
    age_bins = seq(15, 50, by = 5)
  )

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
    0.0481378, 0.1953169, 0.2381727, 0.1889956,
    0.0980790, 0.0339229, 0.0080207
  )

  expect_equal(sum(result$events), expected_events, tolerance = 0.01)
  expect_equal(sum(result$exposure_py), expected_exposure, tolerance = 0.01)
  expect_equal(rates$ASFR, expected_asfr, tolerance = 1e-6)
  expect_equal(5 * sum(rates$ASFR), 4.053228, tolerance = 1e-5)
})

test_that("PKIR61: CY results match Stata tfr2", {
  skip_if(!run_dhs_tests, "DHS integration tests not requested")
  skip_if(is.null(dhs), "PKIR61 DHS file not available")

  result <- tabexp(
    data = dhs,
    period = "cy",
    period_max = 5,
    age_bins = seq(15, 50, by = 5)
  )

  # Last complete calendar year and observation period
  expect_equal(attr(result, "last_complete_year"), 2011)
  expect_equal(sort(unique(result$cy)), 2007:2011)

  rates <- result[
    ,
    .(
      events = sum(events),
      exposure_py = sum(exposure_py)
    ),
    by = age_group
  ][order(age_group)]
  rates[, ASFR := events / exposure_py]

  expect_equal(sum(rates$events), 12019.597, tolerance = 0.01)
  expect_equal(sum(rates$exposure_py), 87028.195, tolerance = 0.01)

  expected_asfr <- c(
    0.0514980, 0.1977309, 0.2491467, 0.1909970,
    0.0992475, 0.0394777, 0.0096673
  )

  expect_equal(rates$ASFR, expected_asfr, tolerance = 1e-6)
  expect_equal(5 * sum(rates$ASFR), 4.188825, tolerance = 1e-5)
})
