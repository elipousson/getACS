test_that("acs_survey works", {
  expect_identical(
    acs_survey_match("acs1"),
    "acs1"
  )

  expect_identical(
    acs_survey_sample("acs3"),
    "3"
  )

  expect_identical(
    acs_survey_ts("acs5", 2020),
    c(2020, 2015, 2010)
  )

  expect_identical(
    acs_survey_label(),
    "2020-2024 ACS 5-year Estimates"
  )

  expect_identical(
    acs_survey_label_table(table = c("B19013", "B01003"), oxford_comma = FALSE),
    "2020-2024 ACS 5-year Estimates, Tables B19013 and B01003."
  )
})

test_that("acs_default_year() uses the getACS.year option", {
  withr::local_options(getACS.year = NULL)
  expect_identical(acs_default_year(), 2024)

  withr::local_options(getACS.year = 2022)
  expect_identical(acs_default_year(), 2022)
  expect_identical(acs_survey_label(), "2018-2022 ACS 5-year Estimates")

  withr::local_options(getACS.year = "2022")
  expect_snapshot(acs_default_year(), error = TRUE)
})

test_that("acs_survey_ts() steps back by the survey length or `by`", {
  # Same years as the earlier while loop
  expect_identical(
    acs_survey_ts("acs5", 2022),
    c(2022, 2017, 2012)
  )
  expect_identical(acs_survey_ts("acs5", 2009), 2009)
  expect_identical(acs_survey_ts("acs1", 2007), c(2007, 2006, 2005))
  expect_identical(acs_survey_ts("acs1", 2005), 2005)

  expect_identical(
    acs_survey_ts("acs5", 2024, by = 1),
    as.numeric(2024:2009)
  )
  expect_identical(acs_survey_ts("acs5", 2024, by = 10), c(2024, 2014))

  expect_snapshot(acs_survey_ts("acs5", 2024, by = 0), error = TRUE)
})
