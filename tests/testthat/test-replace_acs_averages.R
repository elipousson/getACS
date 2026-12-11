make_area <- function(name, pop, hh, avg_wrong = 99, pop_weight = "population") {
  data.frame(
    geography = "neighborhood",
    NAME = name,
    year = 2024,
    variable = c("B25010_001", "B25026_001", "B25003_001"),
    estimate = c(avg_wrong, pop, hh),
    moe = c(1, 30, 10),
    perc_estimate = c(0.5, NA, NA),
    perc_moe = c(0.1, NA, NA),
    weight = c("housing", pop_weight, "housing")
  )
}

replace_mixed <- function(data, ...) {
  suppressMessages(replace_acs_averages(data, allow_mixed_weights = TRUE, ...))
}

test_that("acs_average_specs() lists averages with their numerator and denominator", {
  specs <- acs_average_specs()

  expect_named(specs, c("average_var", "numerator", "denominator"))
  expect_true("B25010_001" %in% specs$average_var)
})

test_that("average household size is recomputed as persons over households", {
  out <- replace_mixed(make_area("a", pop = 1000, hh = 400))

  avg <- out[out$variable == "B25010_001", ]

  expect_equal(avg$estimate, 2.5)
  expect_equal(avg$estimate_method, "ratio")
  # Ratio formula: persons are not a subset of households
  expect_equal(avg$moe, round(tidycensus::moe_ratio(1000, 400, 30, 10), 2))
  # An average is not a share
  expect_true(is.na(avg$perc_estimate))
  expect_true(is.na(avg$perc_moe))
  # Count rows are untouched
  expect_equal(out$estimate[out$variable == "B25026_001"], 1000)
  expect_true(is.na(out$estimate_method[out$variable == "B25026_001"]))
})

test_that("small or missing denominators give NA with a reason", {
  data <- rbind(
    make_area("small", pop = 38, hh = 5),
    make_area("zero", pop = 38, hh = 0),
    make_area("ok", pop = 100, hh = 30)
  )

  out <- replace_mixed(data)
  avg <- out[out$variable == "B25010_001", ]
  avg <- avg[order(avg$NAME), ]

  expect_equal(avg$NAME, c("ok", "small", "zero"))
  expect_equal(
    avg$estimate_method,
    c("ratio", "suppressed_small_n", "unavailable")
  )
  expect_equal(avg$estimate, c(3.33, NA, NA))
  expect_true(all(is.na(avg$moe[2:3])))

  out0 <- replace_mixed(data, min_denominator = 1)
  expect_equal(
    out0$estimate[out0$NAME == "small" & out0$variable == "B25010_001"],
    7.6
  )
})

test_that("numerator and denominator are matched by area and year", {
  a <- make_area("a", pop = 1000, hh = 400)
  b <- make_area("b", pop = 600, hh = 300)
  b$year <- 2019

  out <- replace_mixed(rbind(a, b))
  avg <- out[out$variable == "B25010_001", ]

  expect_equal(avg$estimate[avg$NAME == "a"], 2.5)
  expect_equal(avg$estimate[avg$NAME == "b"], 2)
})

test_that("mixed interpolation weights are an error unless allowed", {
  data <- make_area("a", pop = 1000, hh = 400)

  expect_error(replace_acs_averages(data), "different interpolation weights")
  expect_message(
    replace_acs_averages(data, allow_mixed_weights = TRUE),
    "different interpolation weights"
  )
})

test_that("matching weights pass without a message", {
  data <- make_area("a", pop = 1000, hh = 400, pop_weight = "housing")

  expect_no_message(out <- replace_acs_averages(data))
  expect_equal(out$estimate[out$variable == "B25010_001"], 2.5)
})

test_that("a missing weight column can't be verified", {
  data <- make_area("a", pop = 1000, hh = 400)
  data$weight <- NULL

  expect_error(replace_acs_averages(data), "no .*weight")
  expect_equal(replace_mixed(data)$estimate[1], 2.5)
})

test_that("data without the average variables is returned unchanged", {
  data <- make_area("a", pop = 1000, hh = 400)
  data <- data[data$variable != "B25010_001", ]

  expect_equal(replace_acs_averages(data)[names(data)], data, ignore_attr = TRUE)
})

test_that("custom specs and column names can be used", {
  data <- data.frame(
    geography = "area",
    NAME = "a",
    year = 2024,
    variable = c("avg", "num", "den"),
    value = c(99, 300, 100),
    error = c(1, 20, 5),
    weight = "housing"
  )
  specs <- data.frame(average_var = "avg", numerator = "num", denominator = "den")

  out <- replace_acs_averages(
    data,
    specs = specs,
    value_col = "value",
    moe_col = "error",
    min_denominator = 10
  )

  expect_equal(out$value[out$variable == "avg"], 3)
  expect_equal(
    out$error[out$variable == "avg"],
    round(tidycensus::moe_ratio(300, 100, 20, 5), 2)
  )
})

test_that("the default by works without a year column", {
  # use_area_xwalk() output has geography and NAME but no year
  data <- make_area("a", pop = 1000, hh = 400, pop_weight = "housing")
  data$year <- NULL

  out <- replace_acs_averages(data)
  expect_equal(out$estimate[out$variable == "B25010_001"], 2.5)
})

test_that("explicit by columns must be in the data", {
  data <- make_area("a", pop = 1000, hh = 400)

  expect_error(replace_mixed(data, by = c("NAME", "vintage")), "vintage")
})

test_that("stacked rows that by can't tell apart are an error", {
  a <- make_area("a", pop = 1000, hh = 400)
  b <- make_area("a", pop = 600, hh = 300)
  b$year <- 2019

  expect_error(
    replace_mixed(rbind(a, b), by = c("geography", "NAME")),
    "must identify each row"
  )
})

test_that("grouping columns are added to by and the groups are kept", {
  a <- make_area("a", pop = 1000, hh = 400)
  b <- make_area("a", pop = 600, hh = 300)
  b$year <- NULL
  a$year <- NULL
  a$vintage <- "2024"
  b$vintage <- "2019"

  data <- dplyr::group_by(rbind(a, b), vintage)
  out <- replace_mixed(data)

  expect_equal(dplyr::group_vars(out), "vintage")
  avg <- out[out$variable == "B25010_001", ]
  expect_equal(avg$estimate[avg$vintage == "2024"], 2.5)
  expect_equal(avg$estimate[avg$vintage == "2019"], 2)
})
