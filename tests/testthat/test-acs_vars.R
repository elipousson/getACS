test_that("load_acs_vars works", {
  vars_data <- load_acs_vars(year = 2022)

  expect_s3_class(
    vars_data,
    "data.frame"
  )

  # expect_snapshot(
  #   vars_data
  # )
})

test_that("load_acs_vars() deprecates cache and doesn't pass it on", {
  passed <- new.env()

  local_mocked_bindings(
    load_variables = function(year, dataset, ...) {
      passed$args <- names(list(...))
      tibble::tibble(
        name = "B01003_001",
        label = "Estimate!!Total",
        concept = "Total Population",
        geography = "tract"
      )
    },
    .package = "tidycensus"
  )
  local_mocked_bindings(label_acs_table_metadata = function(data, ...) data)

  lifecycle::expect_deprecated(load_acs_vars(year = 2022, cache = TRUE))
  expect_false("cache" %in% passed$args)

  expect_no_warning(vars_data <- load_acs_vars(year = 2022))
  expect_equal(vars_data$variable, "B01003_001")
})
