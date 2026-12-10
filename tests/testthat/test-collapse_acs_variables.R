test_that("multiplication works", {
  edu_data <- get_acs_tables(
    "county",
    table = "B15003",
    state = "MD",
    county = "Baltimore city"
  )

  table_vars <- acs_table_variables("B15003")

  edu_collapse_data <- collapse_acs_variables(
    edu_data,
    "Total" = table_vars[1],
    "5th Grade or less" = table_vars[5:9],
    "6th to 8th Grade" = table_vars[10:12],
    "9th to 11th Grade" = table_vars[13:15],
    other_level = "Other"
  )

  expect_snapshot(edu_collapse_data)
})

test_that("moe_sum_safe() honors na.rm when some MOEs are missing", {
  expect_equal(moe_sum_safe(c(3, 4, NA), c(1, 2, 3), digits = 0), 5)
  expect_true(is.na(moe_sum_safe(c(3, 4, NA), c(1, 2, 3), na.rm = FALSE)))
})

test_that("moe_sum_safe() returns NA when all MOEs are NA or (with na_zero) all 0", {
  expect_true(is.na(moe_sum_safe(c(NA_real_, NA_real_), c(1, 2))))
  expect_true(is.na(moe_sum_safe(c(0, 0), c(1, 2))))
  expect_true(is.na(moe_sum_safe(c(0, NA), c(1, 2))))
  expect_equal(moe_sum_safe(c(0, 0), c(1, 2), na_zero = FALSE), 0)
})

test_that("collapse_acs_variables() keeps the MOE when only some inputs have one", {
  data <- data.frame(
    NAME = "a",
    variable = c("B1_001", "B1_002", "B1_003"),
    estimate = c(10, 20, 30),
    moe = c(3, 4, NA)
  )

  out <- collapse_acs_variables(
    data,
    "Group" = c("B1_001", "B1_002", "B1_003")
  )

  expect_equal(out$estimate, 60)
  expect_equal(out$moe, 5)
})

test_that("collapse_acs_variables() only supports extensive variables", {
  data <- data.frame(
    NAME = "a",
    variable = c("B1_001", "B1_002"),
    estimate = c(10, 20),
    moe = c(3, 4)
  )

  expect_error(
    collapse_acs_variables(data, "Group" = c("B1_001", "B1_002"), extensive = FALSE),
    "extensive"
  )
  expect_error(
    collapse_acs_variables(data, "Group" = c("B1_001", "B1_002"), extensive = NA),
    "extensive"
  )
})
