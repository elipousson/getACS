test_that("get_acs_tables works", {
  acs_data <- get_acs_tables(
    geography = "county",
    county = "Baltimore city",
    state = "MD",
    table = c("B01003", "B19013"),
    quiet = TRUE,
    reliability = TRUE
  )

  expect_s3_class(
    acs_data,
    "data.frame"
  )

  expect_identical(
    unique(acs_data[["table_id"]]),
    c("B01003", "B19013")
  )

  expect_named(
    acs_data,
    c(
      "GEOID",
      "NAME",
      "variable",
      "column_id",
      "table_id",
      "estimate",
      "moe",
      "cv",
      "reliability",
      "perc_estimate",
      "perc_moe",
      "geography",
      "county",
      "state",
      "table_title",
      "simple_table_title",
      "subject_area",
      "universe",
      "denominator_column_id",
      "topics",
      "line_number",
      "column_title",
      "indent",
      "parent_column_id",
      "denominator_estimate",
      "denominator_moe",
      "denominator_column_title"
    )
  )

  acs_geo_data <- get_acs_geographies(
    geography = c("county", "state"),
    county = "Baltimore city",
    state = "MD",
    table = "B01003",
    quiet = TRUE
  )

  expect_s3_class(
    acs_geo_data,
    "data.frame"
  )

  expect_identical(
    acs_geo_data[["geography"]],
    c("county", "state")
  )

  expect_identical(
    acs_geo_data[["county"]],
    c("Baltimore city", NA_character_)
  )

  # FIXME: Figure out how to get this test working
  # acs_multistate_data <- get_acs_geographies(
  #   geography = c("county", "state"),
  #   # county = "Baltimore city",
  #   state = c("VT", "RI"),
  #   table = "B01003",
  #   quiet = TRUE
  # )

  acs_ts_data <- get_acs_ts(
    geography = "state",
    county = "Baltimore city",
    state = "MD",
    table = "B01003",
    year = 2021,
    quiet = TRUE
  )

  expect_s3_class(
    acs_ts_data,
    "data.frame"
  )

  expect_identical(
    acs_ts_data[["year"]],
    c(2021, 2016, 2011)
  )

  expect_identical(
    acs_ts_data[["variable"]],
    rep("B01003_001", 3)
  )
})

# Checking tables against the variable metadata ---------------------------

# Mock tidycensus: `load_variables()` lists B01003 and S1701 and
# `get_acs()` records the tables requested.
local_table_mocks <- function(env = parent.frame(), fail_metadata = FALSE) {
  # Cache table IDs in a temporary directory, not the user cache
  cache_dir <- withr::local_tempdir(.local_envir = env)
  local_mocked_bindings(acs_cache_dir = function(...) cache_dir, .env = env)

  requested <- new.env()
  requested$table <- character()
  requested$datasets <- character()

  local_mocked_bindings(
    load_variables = function(year, dataset, ...) {
      if (fail_metadata) {
        stop("no metadata")
      }
      requested$datasets <- c(requested$datasets, dataset)
      tibble::tibble(
        name = c("B01003_001", "S1701_C01_001"),
        label = "x",
        concept = "x"
      )
    },
    get_acs = function(geography, table = NULL, ...) {
      requested$table <- c(requested$table, table)
      tibble::tibble(
        GEOID = "24510",
        NAME = "Baltimore city, Maryland",
        variable = paste0(table, "_001"),
        estimate = 1,
        moe = 1
      )
    },
    .package = "tidycensus",
    .env = env
  )

  requested
}

get_tables <- function(..., quiet = TRUE) {
  get_acs_tables(
    geography = "county",
    year = 2022,
    label = FALSE,
    keep_geography = FALSE,
    quiet = quiet,
    ...
  )
}

test_that("get_acs_tables() skips tables missing from the variable metadata", {
  requested <- local_table_mocks()

  expect_warning(
    data <- get_tables(table = c("B01003", "B99999")),
    "B99999"
  )

  expect_equal(requested$table, "B01003")
  expect_equal(unique(data$variable), "B01003_001")
})

test_that("table IDs are cached for each dataset and year", {
  requested <- local_table_mocks()

  get_tables(table = "B01003")
  get_tables(table = "B01003")

  # Variable metadata is downloaded once
  expect_equal(requested$datasets, "acs5")
})

test_that("get_acs_tables() returns an empty tibble if no table is available", {
  requested <- local_table_mocks()

  expect_warning(
    expect_warning(data <- get_tables(table = "B99999"), "B99999"),
    "empty tibble"
  )

  expect_equal(nrow(data), 0)
  expect_length(requested$table, 0)
})

test_that("subject tables are checked against the subject dataset", {
  requested <- local_table_mocks()

  expect_no_warning(get_tables(table = c("B01003", "S1701")))

  expect_setequal(requested$datasets, c("acs5", "acs5/subject"))
  expect_equal(requested$table, c("B01003", "S1701"))
})

test_that("tables are downloaded unchecked if the metadata can't be loaded", {
  requested <- local_table_mocks(fail_metadata = TRUE)

  expect_message(get_tables(table = "B99999", quiet = FALSE), "not checked")
  expect_equal(requested$table, "B99999")
})

test_that("check_table = FALSE skips the check", {
  requested <- local_table_mocks()

  expect_no_warning(get_tables(table = "B99999", check_table = FALSE))
  expect_equal(requested$table, "B99999")
  expect_length(requested$datasets, 0)
})

test_that("cache_table is deprecated and not passed to tidycensus", {
  requested <- local_table_mocks()
  passed <- new.env()

  local_mocked_bindings(
    get_acs = function(geography, table = NULL, ...) {
      passed$args <- c(passed$args, names(list(...)))
      tibble::tibble(
        GEOID = "24510",
        NAME = "Baltimore city, Maryland",
        variable = paste0(table, "_001"),
        estimate = 1,
        moe = 1
      )
    },
    .package = "tidycensus"
  )

  lifecycle::expect_deprecated(get_tables(table = "B01003", cache_table = TRUE))
  lifecycle::expect_deprecated(
    get_acs_geographies(
      geography = "county",
      table = "B01003",
      year = 2022,
      cache_table = TRUE,
      label = FALSE,
      quiet = TRUE
    )
  )

  expect_false("cache_table" %in% passed$args)

  # No warning without cache_table
  expect_no_warning(get_tables(table = "B01003"))
})
