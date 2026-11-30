
test_that("tabexp returns the expected columns", {

  data_test <- data.frame(
    caseid = c("A", "B"),
    v011 = c(1000, 1000),
    v008 = c(1240, 1240),
    v005 = c(1000000, 1000000),
    awfactt = c(100, 100),
    b3_01 = c(1180, 1200),
    b3_02 = c(NA_real_, NA_real_)
  )

  result <- tabexp(data_test)

  expect_named(result, c(
    "period", "period_type", "ybs", "cy",
    "age_group", "events", "exposure_py", "mid_year"
  ))

  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
  expect_true(all(result$events >= 0))
  expect_true(all(result$exposure_py >= 0))
})

## test 2

test_that("tabexp calculates events and exposure correctly", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 1000000,
    awfactt = 100,
    b3_01 = 1180,
    b3_02 = 1200
  )

  result <- tabexp(data_test)

  # Total number of births
  expect_equal(sum(result$events), 2)

  # Total exposure between ages 10 and 20
  expect_equal(sum(result$exposure_py), 10)

})


## test 3

test_that("tabexp applies sampling weights correctly", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 2000000,
    awfactt = 100,
    b3_01 = 1180,
    b3_02 = 1200
  )

  result <- tabexp(data_test)

  expect_equal(sum(result$events), 4)
  expect_equal(sum(result$exposure_py), 20)
})


test_that("tabexp applies adjustment factors correctly", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 1000000,
    awfactt = 50,
    b3_01 = 1180,
    b3_02 = 1200
  )

  result <- tabexp(data_test)

  expect_equal(sum(result$events), 2)
  expect_equal(sum(result$exposure_py), 5)
})



## test 4

test_that("tabexp works without adjustment factor", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 1000000,
    b3_01 = 1180,
    b3_02 = 1200
  )

  result <- tabexp(
    data_test,
    adjustment_var = NULL
  )

  expect_equal(sum(result$events), 2)
  expect_equal(sum(result$exposure_py), 10)
})

# test 5

test_that("tabexp accepts a custom weight scale", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 2,
    awfactt = 100,
    b3_01 = 1180,
    b3_02 = 1200
  )

  result <- tabexp(
    data_test,
    weight_scale = 1
  )

  expect_equal(sum(result$events), 4)
  expect_equal(sum(result$exposure_py), 20)
})

### test 6

test_that("tabexp accepts custom variable names", {

  data_test <- data.frame(
    id = "A",
    dob = 1000,
    interview = 1240,
    sample_weight = 1000000,
    adjustment = 100,
    child1 = 1180,
    child2 = 1200
  )

  result <- tabexp(
    data_test,
    id_var = "id",
    dob_var = "dob",
    interview_var = "interview",
    weight_var = "sample_weight",
    adjustment_var = "adjustment",
    birth_vars = c("child1", "child2")
  )

  expect_equal(sum(result$events), 2)
  expect_equal(sum(result$exposure_py), 10)
})

### test 7


test_that("tabexp allocates births and exposure to the correct age groups", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 1000000,
    awfactt = 100,
    b3_01 = 1120,
    b3_02 = 1180
  )

  result <- tabexp(
    data_test,
    age_bins = c(10, 15, 20)
  )

  # Births by age group
  expect_equal(
    sum(result[as.character(age_group) == "[10,15)", events]),
    1
  )

  expect_equal(
    sum(result[as.character(age_group) == "[15,20)", events]),
    1
  )

  # Exposure by age group
  expect_equal(
    sum(result[as.character(age_group) == "[10,15)", exposure_py]),
    5
  )

  expect_equal(
    sum(result[as.character(age_group) == "[15,20)", exposure_py]),
    5
  )
})

### test 8



test_that("tabexp respects period_max", {

  data_test <- data.frame(
    caseid = "A",
    v011 = 1000,
    v008 = 1240,
    v005 = 1000000,
    awfactt = 100,
    b3_01 = 1180,
    b3_02 = 1200
  )

  result <- tabexp(
    data_test,
    period_max = 5
  )

  expect_true(all(result$ybs <= 5))
  expect_equal(sum(result$exposure_py), 5)
})

