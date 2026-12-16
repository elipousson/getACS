local_decennial_vars_mock <- function(env = parent.frame()) {
  passed <- new.env()
  passed$args <- character()

  local_mocked_bindings(
    load_variables = function(year, dataset, ...) {
      passed$args <- c(passed$args, names(list(...)))
      tibble::tibble(
        name = c("P1_001N", "P1_002N"),
        label = c(" !!Total:", " !!Total:!!Male:"),
        concept = "SEX"
      )
    },
    .package = "tidycensus",
    .env = env
  )

  passed
}

test_that("load_decennial_vars() deprecates cache and doesn't pass it on", {
  passed <- local_decennial_vars_mock()

  lifecycle::expect_deprecated(
    load_decennial_vars(2020, dataset = "pl", cache = TRUE, quiet = TRUE)
  )
  expect_false("cache" %in% passed$args)

  expect_no_warning(
    vars <- load_decennial_vars(2020, dataset = "pl", quiet = TRUE)
  )
  expect_equal(vars$variable, c("P1_001N", "P1_002N"))
  expect_equal(vars$column_title, c("Total", "Male"))
})

test_that("load_decennial_vars() warns once for several datasets", {
  passed <- local_decennial_vars_mock()
  withr::local_options(lifecycle_verbosity = "warning")

  warnings <- 0
  vars <- withCallingHandlers(
    load_decennial_vars(
      2020,
      dataset = c("pl", "dhc"),
      cache = TRUE,
      quiet = TRUE
    ),
    warning = function(cnd) {
      warnings <<- warnings + 1
      invokeRestart("muffleWarning")
    }
  )

  expect_equal(warnings, 1)
  expect_setequal(vars$dataset, c("pl", "dhc"))
  expect_false("cache" %in% passed$args)
})

test_that("load_decennial_vars() warns for failed years and errors if all fail", {
  local_mocked_bindings(
    load_variables = function(year, dataset, ...) {
      if (year == 2010) {
        stop("API endpoint not found.")
      }
      tibble::tibble(name = "P1_001N", label = " !!Total:", concept = "SEX")
    },
    .package = "tidycensus"
  )

  expect_snapshot(
    vars <- load_decennial_vars(c(2020, 2010), dataset = "pl")
  )
  expect_identical(unique(vars$year), "2020")

  expect_no_warning(
    load_decennial_vars(c(2020, 2010), dataset = "pl", quiet = TRUE)
  )

  expect_snapshot(
    load_decennial_vars(2010, dataset = "pl", quiet = TRUE),
    error = TRUE
  )
})

test_that("get_decennial_ts() reports geography errors from the caller", {
  expect_snapshot(
    get_decennial_ts(geography = c("county", "state"), variables = "P1_001N"),
    error = TRUE
  )
})

test_that("get_decennial_ts() errors on output values other than tidy", {
  expect_snapshot(
    get_decennial_ts("state", variables = "P1_001N", output = "wide"),
    error = TRUE
  )
})
