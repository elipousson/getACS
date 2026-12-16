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

# Percent columns after collapsing ------------------------------------------

make_perc_data <- function() {
  data.frame(
    NAME = "a",
    variable = c("T_001", "T_002", "T_003"),
    estimate = c(100, 20, 30),
    moe = c(10, 5, 6),
    perc_estimate = c(1, 0.2, 0.3),
    perc_moe = c(0, 0.05, 0.06),
    denominator_estimate = 100,
    denominator_moe = 10
  )
}

test_that("collapsed percents use the proportion formula, not summed percent MOEs", {
  out <- collapse_acs_variables(
    make_perc_data(),
    "Parts" = c("T_002", "T_003"),
    "Total" = "T_001"
  )

  parts <- out[out$label == "Parts", ]
  moe_parts <- sqrt(5^2 + 6^2)

  expect_equal(parts$estimate, 50)
  expect_equal(parts$perc_estimate, 0.5)
  # Handbook formula (6): sqrt(MOE(X)^2 - p^2 * MOE(Y)^2) / Y
  expect_equal(
    parts$perc_moe,
    round(sqrt(moe_parts^2 - 0.5^2 * 10^2) / 100, 2)
  )
})

test_that("a collapsed group that is its own denominator has percent 1", {
  out <- collapse_acs_variables(
    make_perc_data(),
    "Parts" = c("T_002", "T_003"),
    "Total" = "T_001"
  )

  total <- out[out$label == "Total", ]

  expect_equal(total$perc_estimate, 1)
  # The MOE of a proportion of 1 is 0, which na_zero replaces with NA
  expect_true(is.na(total$perc_moe))

  out <- collapse_acs_variables(
    make_perc_data(),
    "Total" = "T_001",
    "Parts" = c("T_002", "T_003"),
    na_zero = FALSE
  )
  expect_equal(out$perc_moe[out$label == "Total"], 0)
})

test_that("percents are NA, not 0, without a single denominator", {
  data <- make_perc_data()
  data$denominator_estimate <- NA_real_
  data$denominator_moe <- NA_real_

  out <- collapse_acs_variables(data, "Parts" = c("T_002", "T_003"))

  expect_true(is.na(out$perc_estimate[out$label == "Parts"]))
  expect_true(is.na(out$perc_moe[out$label == "Parts"]))

  data <- make_perc_data()
  data$denominator_estimate <- c(100, 100, 200)

  out <- collapse_acs_variables(data, "Parts" = c("T_002", "T_003"))

  expect_true(is.na(out$perc_estimate[out$label == "Parts"]))
})

test_that("a missing MOE gives a missing percent MOE", {
  data <- make_perc_data()
  data$moe <- NA_real_

  out <- collapse_acs_variables(data, "Parts" = c("T_002", "T_003"))

  expect_equal(out$perc_estimate[out$label == "Parts"], 0.5)
  expect_true(is.na(out$perc_moe[out$label == "Parts"]))
})

test_that("data without denominator columns keeps only counts", {
  data <- make_perc_data()[c("NAME", "variable", "estimate", "moe")]

  out <- collapse_acs_variables(data, "Parts" = c("T_002", "T_003"))

  expect_false(any(c("perc_estimate", "perc_moe") %in% names(out)))
  expect_equal(out$estimate[out$label == "Parts"], 50)
})

test_that("collapsed percents use the unrounded sum and round last", {
  # Small interpolated counts: rounding the sum (0.008) to 2 digits first
  # would give 0.01 / 0.01 = 1 instead of 0.8
  data <- data.frame(
    NAME = "a",
    variable = c("T_001", "T_002", "T_003"),
    estimate = c(0.01, 0.004, 0.004),
    moe = c(0.01, 0.01, 0.01),
    perc_estimate = c(1, 0.4, 0.4),
    perc_moe = NA_real_,
    denominator_estimate = 0.01,
    denominator_moe = 0.01
  )

  out <- collapse_acs_variables(data, "Parts" = c("T_002", "T_003"))
  parts <- out[out$label == "Parts", ]

  expect_equal(parts$perc_estimate, 0.8)
  expect_equal(parts$estimate, 0.01)
})

test_that("collapse_acs_variables() collapses within each year and geography", {
  data <- data.frame(
    NAME = "A",
    geography = "county",
    year = rep(c(2019, 2024), each = 3),
    variable = rep(c("B1_001", "B1_002", "B1_003"), 2),
    estimate = c(100, 40, 60, 200, 90, 110),
    moe = c(5, 4, 3, 6, 5, 4)
  )

  out <- collapse_acs_variables(
    data,
    "Total" = "B1_001",
    "Owner" = "B1_002",
    other_level = "Other"
  )

  expect_equal(out$year, rep(c(2019, 2024), each = 3))
  expect_type(out$geography, "character")
  expect_equal(out$estimate, c(100, 40, 60, 200, 90, 110))

  # label is a factor in category order, not an ordered factor
  expect_s3_class(out$label, "factor", exact = TRUE)
  expect_equal(levels(out$label), c("Total", "Owner", "Other"))

  # Grouping by year already gives the same result
  grouped <- collapse_acs_variables(
    dplyr::group_by(data, year),
    "Total" = "B1_001",
    "Owner" = "B1_002",
    other_level = "Other",
    .add = TRUE
  )
  expect_equal(
    dplyr::arrange(grouped, year, label)$estimate,
    dplyr::arrange(out, year, label)$estimate
  )
})
