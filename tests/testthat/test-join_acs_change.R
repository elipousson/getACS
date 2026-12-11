# Area "a": 100 -> 120 over 5 years (significant), "b": 100 -> 105
# (not significant), "c": 0 earlier estimate, "d": only the later year exists.
change_data <- data.frame(
  geography = "neighborhood",
  NAME = rep(c("a", "b", "c", "d"), c(2, 2, 2, 1)),
  variable = "v1",
  year = c(2019, 2024, 2019, 2024, 2019, 2024, 2024),
  estimate = c(100, 120, 100, 105, 0, 10, 50),
  moe = c(12, 5, 12, 5, 4, 3, 6),
  perc_estimate = NA_real_
)

test_that("change columns are added without moe or significance", {
  out <- join_acs_change(change_data, n_years = 5)

  expect_equal(
    names(out)[!names(out) %in% names(change_data)],
    c(
      "estimate_5yr",
      "perc_estimate_5yr",
      "estimate_5yr_change",
      "perc_5yr_change"
    )
  )

  a <- out[out$NAME == "a" & out$year == 2024, ]
  expect_equal(a$estimate_5yr_change, 20)
  expect_equal(a$perc_5yr_change, 0.2)

  # moe is not needed when both are off
  expect_no_error(
    join_acs_change(change_data[names(change_data) != "moe"], n_years = 5)
  )
})

test_that("rows keep their order and the data is not otherwise changed", {
  shuffled <- change_data[c(4, 1, 7, 3, 2, 6, 5), ]

  out <- join_acs_change(shuffled, n_years = 5)

  expect_equal(out$NAME, shuffled$NAME)
  expect_equal(out$year, shuffled$year)
  expect_equal(out[names(shuffled)], shuffled, ignore_attr = TRUE)
})

test_that("a missing earlier year or a zero earlier estimate gives NA", {
  out <- join_acs_change(change_data, n_years = 5)

  d <- out[out$NAME == "d", ]
  expect_true(is.na(d$estimate_5yr))
  expect_true(is.na(d$estimate_5yr_change))

  # 10 / 0 - 1 is infinite
  c_row <- out[out$NAME == "c" & out$year == 2024, ]
  expect_equal(c_row$estimate_5yr_change, 10)
  expect_true(is.na(c_row$perc_5yr_change))
})

test_that("perc_estimate columns are optional", {
  out <- join_acs_change(change_data[names(change_data) != "perc_estimate"], 5)

  expect_false(any(grepl("perc_estimate", names(out))))
  expect_true("perc_5yr_change" %in% names(out))
})

test_that("moe = TRUE adds the margins of error of the change", {
  out <- join_acs_change(change_data, n_years = 5, moe = TRUE)

  expect_true(all(
    c("moe_5yr", "estimate_5yr_change_moe", "perc_5yr_change_moe") %in%
      names(out)
  ))
  expect_false("estimate_5yr_change_significant" %in% names(out))

  a <- out[out$NAME == "a" & out$year == 2024, ]
  expect_equal(a$moe_5yr, 12)
  # sqrt(5^2 + 12^2) = 13
  expect_equal(a$estimate_5yr_change_moe, 13)
  # Ratio formula (7) in Chapter 8 of the ACS General Handbook
  expect_equal(
    a$perc_5yr_change_moe,
    round(tidycensus::moe_ratio(120, 100, 5, 12), 4)
  )

  # Zero earlier estimate: the percent change margin of error is undefined
  c_row <- out[out$NAME == "c" & out$year == 2024, ]
  expect_true(is.na(c_row$perc_5yr_change_moe))
  expect_equal(c_row$estimate_5yr_change_moe, 5)

  # No earlier estimate
  d <- out[out$NAME == "d", ]
  expect_true(is.na(d$estimate_5yr_change_moe))
})

test_that("a missing margin of error gives a missing margin of error of change", {
  data <- change_data
  data$moe[data$NAME == "a" & data$year == 2019] <- NA

  out <- join_acs_change(data, n_years = 5, moe = TRUE)

  a <- out[out$NAME == "a" & out$year == 2024, ]
  expect_true(is.na(a$estimate_5yr_change_moe))
})

test_that("digits set the rounding of the margins of error of change", {
  out <- join_acs_change(
    change_data,
    n_years = 5,
    moe = TRUE,
    digits = 0,
    perc_digits = 2
  )

  a <- out[out$NAME == "a" & out$year == 2024, ]
  expect_equal(
    a$perc_5yr_change_moe,
    round(tidycensus::moe_ratio(120, 100, 5, 12), 2)
  )
})

test_that("significance = TRUE flags changes larger than their margin of error", {
  out <- join_acs_change(change_data, n_years = 5, significance = TRUE)

  expect_true("estimate_5yr_change_significant" %in% names(out))
  # Only the flag is added, not the margin of error columns
  expect_false(any(c("moe_5yr", "estimate_5yr_change_moe") %in% names(out)))

  sig <- function(nm) {
    out$estimate_5yr_change_significant[out$NAME == nm & out$year == 2024]
  }
  expect_true(sig("a")) # 20 > 13
  expect_false(sig("b")) # 5 < 13
  expect_true(is.na(sig("d")))
})

test_that("both options work for several periods and keep columns grouped", {
  more <- rbind(
    change_data,
    transform(
      change_data[change_data$NAME == "a" & change_data$year == 2019, ],
      year = 2014,
      estimate = 90
    )
  )

  out <- join_acs_change(
    more,
    n_years = c(5, 10),
    moe = TRUE,
    significance = TRUE
  )

  expect_true(all(
    c(
      "estimate_10yr_change_moe",
      "estimate_10yr_change_significant",
      "moe_10yr"
    ) %in%
      names(out)
  ))

  new_cols <- names(out)[seq(which(names(out) == "estimate") + 1, length.out = 7)]
  expect_equal(
    new_cols,
    c(
      "estimate_5yr",
      "perc_estimate_5yr",
      "estimate_5yr_change",
      "perc_5yr_change",
      "moe_5yr",
      "estimate_5yr_change_moe",
      "perc_5yr_change_moe"
    )
  )
})

test_that("margin of error and significance need independent samples", {
  expect_error(
    join_acs_change(change_data, n_years = c(1, 5), significance = TRUE),
    "below 5"
  )
  expect_error(join_acs_change(change_data, n_years = 1, moe = TRUE), "below 5")
  # 5-year estimates 3 years apart overlap
  expect_error(
    join_acs_change(change_data, n_years = 3, moe = TRUE, survey = "acs5"),
    "below 5"
  )
  # Plain change for overlapping samples is still allowed
  expect_no_error(join_acs_change(change_data, n_years = 1))
  expect_error(
    join_acs_change(
      change_data[names(change_data) != "moe"],
      n_years = 5,
      moe = TRUE
    ),
    "moe"
  )
})

test_that("the survey sets the shortest independent comparison", {
  # 1-year estimates one year apart do not overlap
  out <- join_acs_change(
    change_data,
    n_years = 5,
    moe = TRUE,
    significance = TRUE,
    survey = "acs1"
  )
  expect_true("estimate_5yr_change_significant" %in% names(out))
  expect_no_error(
    join_acs_change(change_data, n_years = 1, moe = TRUE, survey = "acs1")
  )

  # 3-year estimates: 3 years apart is fine, 2 is not
  expect_no_error(
    join_acs_change(change_data, n_years = 3, moe = TRUE, survey = "acs3")
  )
  expect_error(
    join_acs_change(
      change_data,
      n_years = 2,
      significance = TRUE,
      survey = "acs3"
    ),
    "below 3"
  )
  expect_error(
    join_acs_change(change_data, n_years = 5, moe = TRUE, survey = "acs2")
  )

  # Without moe or significance the survey is not used
  expect_no_error(join_acs_change(change_data, n_years = 1, survey = "acs5"))
})

test_that("by columns and duplicate keys are checked", {
  expect_error(
    join_acs_change(change_data, by = c("GEOID", "variable")),
    "GEOID"
  )
  expect_error(
    join_acs_change(change_data[names(change_data) != "year"]),
    "year"
  )

  duplicated_data <- rbind(change_data, change_data[1, ])
  expect_error(join_acs_change(duplicated_data), "unique")
})

test_that("by, year_col, value_col and moe_col can be set", {
  renamed <- change_data
  names(renamed)[names(renamed) == "NAME"] <- "area"
  names(renamed)[names(renamed) == "year"] <- "period"
  names(renamed)[names(renamed) == "estimate"] <- "value"
  names(renamed)[names(renamed) == "moe"] <- "error"
  names(renamed)[names(renamed) == "perc_estimate"] <- "perc_value"

  out <- join_acs_change(
    renamed,
    n_years = 5,
    by = c("geography", "area", "variable"),
    year_col = "period",
    value_col = "value",
    moe_col = "error",
    moe = TRUE
  )
  expected <- join_acs_change(change_data, n_years = 5, moe = TRUE)

  a <- out[out$area == "a" & out$period == 2024, ]
  expect_equal(a$value_5yr_change, 20)
  expect_equal(
    a$value_5yr_change_moe,
    expected$estimate_5yr_change_moe[
      expected$NAME == "a" & expected$year == 2024
    ]
  )
})

test_that("metadata_cols gives the same result and column order", {
  meta_data <- change_data
  meta_data$table_title <- "Table 1"
  meta_data$column_title <- "Total"
  meta_data$overlap <- FALSE

  expected <- join_acs_change(
    meta_data,
    n_years = 5,
    moe = TRUE,
    significance = TRUE
  )
  out <- join_acs_change(
    meta_data,
    n_years = 5,
    moe = TRUE,
    significance = TRUE,
    metadata_cols = c("table_title", "column_title")
  )

  expect_identical(out, expected)
})

test_that("metadata_cols must be constant within a variable and year", {
  meta_data <- change_data
  meta_data$table_title <- c("a", "b", rep("c", 5))

  expect_error(
    join_acs_change(meta_data, n_years = 5, metadata_cols = "table_title"),
    "must not vary"
  )
  expect_error(
    join_acs_change(change_data, n_years = 5, metadata_cols = "table_title"),
    "must have"
  )
})

test_that("a non-numeric year column is a clear error", {
  char_years <- change_data
  char_years$year <- as.character(char_years$year)

  expect_error(join_acs_change(char_years, n_years = 5), "must be a numeric")
})
