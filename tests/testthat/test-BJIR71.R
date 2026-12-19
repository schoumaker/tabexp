# DHS integration tests: BJIR71
# Run only when RUN_DHS_TESTS=true.

run_dhs_tests <- identical(Sys.getenv("RUN_DHS_TESTS"), "true")
dhs_file <- Sys.getenv("TABEXP_BJ_DHS_FILE")

dhs <- if (run_dhs_tests && nzchar(dhs_file) && file.exists(dhs_file)) {
  haven::read_dta(dhs_file)
} else {
  NULL
}

test_that("tabexp reproduces DHS tfr2 results for BJIR71", {
  skip_if(!run_dhs_tests, "DHS integration tests not requested")
  skip_if(is.null(dhs), "BJIR71 DHS file not available")

  result <- tabexp(
    data = dhs,
    period_max = 3,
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
  expected_events <- 8262.834
  expected_exposure <- 44487.18
  expected_asfr <- c(
    0.1084191, 0.2558864, 0.2846341, 0.2340047,
    0.1549241, 0.0748160, 0.0244064
  )

  expect_equal(sum(result$events), expected_events, tolerance = 0.01)
  expect_equal(sum(result$exposure_py), expected_exposure, tolerance = 0.01)
  expect_equal(rates$ASFR, expected_asfr, tolerance = 1e-6)
  expect_equal(5 * sum(rates$ASFR), 5.685454, tolerance = 1e-5)
})

test_that("BJIR71: CY results match Stata tfr2", {
  skip_if(!run_dhs_tests, "DHS integration tests not requested")
  skip_if(is.null(dhs), "BJIR71 DHS file not available")

  result <- tabexp(
    data = dhs,
    period = "cy",
    period_max = 3,
    age_bins = seq(15, 50, by = 5)
  )

  expect_equal(attr(result, "last_complete_year"), 2016)
  expect_equal(sort(unique(result$cy)), 2014:2016)

  rates <- result[
    ,
    .(
      events = sum(events),
      exposure_py = sum(exposure_py)
    ),
    by = age_group
  ][order(age_group)]
  rates[, ASFR := events / exposure_py]

  expect_equal(sum(rates$events), 7929.6362, tolerance = 0.01)
  expect_equal(sum(rates$exposure_py), 42483.84, tolerance = 0.01)

  expected_asfr <- c(
    0.1060349, 0.2533991, 0.2804773, 0.2300139,
    0.1572494, 0.0792419, 0.0231307
  )

  expect_equal(rates$ASFR, expected_asfr, tolerance = 1e-6)
  expect_equal(5 * sum(rates$ASFR), 5.647736, tolerance = 1e-5)
})



#### test par education


test_that("BJIR71: ASFR by education level match Stata tfr2", {

  skip_if(
    !run_dhs_tests,
    "DHS integration tests not requested"
  )

  skip_if(
    is.null(dhs),
    "BJIR71 DHS file not available"
  )

  # Calculate ASFR by education level
  result <- tabexp(
    data = dhs,
    period_max = 3,
    age_bins = seq(15, 50, by = 5),
    by = "v106"
  )

  # Aggregate events and exposure by education and age
  rates <- result[
    ,
    .(
      events = sum(events),
      exposure_py = sum(exposure_py)
    ),
    by = .(v106, age_group)
  ]

  rates[, ASFR := events / exposure_py]

  rates[, .(
    events = sum(events),
    exposure_py = sum(exposure_py),
    TFR = 5 * sum(ASFR)
  ), by = v106][order(v106)]

  rates[as.numeric(v106) == 3,
        .(
          age_group,
          events,
          exposure_py,
          ASFR
        )]

  # Diagnostic : événements, expositions et ASFR
  # pour le niveau d'éducation supérieur (v106 = 3)
  cat("\n--- Totaux par niveau d'éducation ---\n")

  print(
    rates[, .(
      events = sum(events),
      exposure_py = sum(exposure_py),
      TFR = 5 * sum(ASFR)
    ), by = v106][order(v106)]
  )

  cat("\n--- Fin des totaux ---\n")


  setorder(rates, v106, age_group)

  # Aggregate results by education level
  education <- rates[
    ,
    .(
      events = sum(events),
      exposure_py = sum(exposure_py),
      TFR = 5 * sum(ASFR)
    ),
    by = v106
  ]

  setorder(education, v106)

  # Stata tfr2 reference results
  expected_events <- c(
    5235.9224,  # No education
    1532.8527,  # Primary
    1355.4553,  # Secondary
    128.67439   # Higher
  )

  expected_exposure <- c(
    25468.699,
    8281.752,
    9649.7568,
    1093.9205
  )

  expected_tfr <- c(
    6.364267,
    5.397884,
    4.330541,
    3.183425
  )

  expected_asfr <- rbind(
    c(0.1545359, 0.2965454, 0.2982025,
      0.2410961, 0.1671058, 0.0861551, 0.0292127),

    c(0.1166539, 0.2794352, 0.2779060,
      0.2262698, 0.1209547, 0.0479791, 0.0103782),

    c(0.0706265, 0.1966702, 0.2574837,
      0.2040158, 0.1133460, 0.0195077, 0.0044584),

    c(0.0109134, 0.0757091, 0.2051911,
      0.2137098, 0.1129053, 0.0182564, 0.000000018)
  )

  # Number of education categories
  expect_equal(nrow(education), 4L)

  # Total weighted events
  expect_equal(
    education$events,
    expected_events,
    tolerance = 0.01
  )

  # Total weighted person-years
  expect_equal(
    education$exposure_py,
    expected_exposure,
    tolerance = 0.01
  )

  # ASFRs by education level
  observed_asfr <- matrix(
    rates$ASFR,
    nrow = 4,
    byrow = TRUE
  )

  expect_equal(
    observed_asfr,
    expected_asfr,
    tolerance = 1e-6
  )

  # Total fertility rates by education level
  expect_equal(
    education$TFR,
    expected_tfr,
    tolerance = 1e-5
  )

})



