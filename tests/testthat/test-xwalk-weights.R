# Two tracts, two weights. Tract A has more population than housing weight in
# area n1 so the choice of weight changes the result.
weight_xwalk <- data.frame(
  GEOID = c("A", "B"),
  name = c("n1", "n1"),
  perc_HOUSING20 = c(1, 0.5),
  perc_POP20 = c(1, 0.1)
)

weight_data <- data.frame(
  GEOID = rep(c("A", "B"), each = 2),
  variable = rep(c("B25003_001", "B01003_001"), 2),
  universe = rep(c("Households", "Total population"), 2),
  estimate = c(10, 100, 20, 200),
  moe = c(3, 10, 4, 20)
)

run_weights <- function(data = weight_data, ...) {
  suppressMessages(
    use_area_xwalk(
      data,
      weight_xwalk,
      name_col = "name",
      perc = FALSE,
      digits = 2,
      moe_scale = "none",
      ...
    )
  )
}

weights <- c(housing = "perc_HOUSING20", population = "perc_POP20")

test_that("acs_universe_weights() returns the shipped table", {
  table <- acs_universe_weights()

  expect_named(table, c("universe", "weight", "notes"))
  expect_true(all(table$weight %in% c("housing", "population")))
  expect_false(anyDuplicated(table$universe) > 0)
  expect_equal(table$universe, tolower(table$universe))
})

test_that("a named weight_col picks the weight for each universe", {
  out <- run_weights(weight_col = weights)

  households <- out[out$variable == "B25003_001", ]
  population <- out[out$variable == "B01003_001", ]

  # Households: housing weights 1 and 0.5
  expect_equal(households$estimate, 10 * 1 + 20 * 0.5)
  # Population: population weights 1 and 0.1
  expect_equal(population$estimate, 100 * 1 + 200 * 0.1)
  expect_equal(households$weight, "housing")
  expect_equal(population$weight, "population")
})

test_that("a single weight_col is unchanged and adds no weight column", {
  out <- run_weights(weight_col = "perc_HOUSING20")

  expect_false("weight" %in% names(out))
  expect_equal(out$estimate, c(10 + 10, 100 + 100))
})

test_that("universe weights need a universe column and a weight for every universe", {
  expect_error(
    run_weights(weight_data[names(weight_data) != "universe"], weight_col = weights),
    "universe"
  )

  unknown <- weight_data
  unknown$universe[1:2] <- "Left-handed people"
  expect_error(run_weights(unknown, weight_col = weights), "Left-handed people")

  missing_weight <- weight_data
  missing_weight$universe[1:2] <- NA_character_
  expect_error(run_weights(missing_weight, weight_col = weights), "universe")
})

test_that("universe_weights can be replaced and its weights must be in weight_col", {
  custom <- data.frame(
    universe = c("households", "total population"),
    weight = c("population", "population")
  )

  out <- run_weights(weight_col = weights, universe_weights = custom)
  expect_equal(out$estimate[out$variable == "B25003_001"], 10 * 1 + 20 * 0.1)

  bad <- data.frame(
    universe = c("households", "total population"),
    weight = c("land", "population")
  )
  expect_error(
    run_weights(weight_col = weights, universe_weights = bad),
    "land"
  )
})

test_that("extensive can be a logical vector for mixed data", {
  data <- weight_data
  data$variable <- rep(c("count", "median"), 2)
  data$universe <- "Households"

  out <- run_weights(
    data,
    weight_col = "perc_HOUSING20",
    extensive = data$variable == "count"
  )

  count <- out[out$variable == "count", ]
  median <- out[out$variable == "median", ]

  expect_equal(count$estimate, 10 + 20 * 0.5)
  # Weighted mean of 100 and 200 with weights 1 and 0.5
  expect_equal(median$estimate, round((100 * 1 + 200 * 0.5) / 1.5, 2))
  expect_false(is.na(count$moe))
  expect_false("moe" %in% names(median) && !is.na(median$moe))
})

test_that("extensive can be a function of the data", {
  data <- weight_data
  data$variable <- rep(c("count", "median"), 2)

  out <- run_weights(
    data,
    weight_col = "perc_HOUSING20",
    extensive = \(x) x$variable == "count"
  )

  expect_equal(out$estimate[out$variable == "count"], 10 + 20 * 0.5)
})

test_that("extensive must be TRUE, FALSE, or match the rows of data", {
  expect_error(
    run_weights(weight_col = "perc_HOUSING20", extensive = c(TRUE, FALSE)),
    "extensive"
  )
  expect_error(
    run_weights(weight_col = "perc_HOUSING20", extensive = "yes"),
    "extensive"
  )
})

test_that("use_area_xwalk() warns when summing intensive variables", {
  data <- weight_data
  data$simple_table_title <- rep(
    c("Tenure", "Median Household Income in the Past 12 Months"),
    2
  )

  expect_warning(
    run_weights(data, weight_col = "perc_HOUSING20"),
    "Median Household Income"
  )

  # No warning when the user says which variables are extensive
  expect_no_warning(
    run_weights(
      data,
      weight_col = "perc_HOUSING20",
      extensive = !grepl("^Median", data$simple_table_title)
    )
  )
  expect_no_warning(
    run_weights(data, weight_col = "perc_HOUSING20", extensive = FALSE)
  )
  # No title columns to check
  expect_no_warning(run_weights(weight_col = "perc_HOUSING20"))
})

test_that("use_area_xwalk() warns when a denominator is in another weight group", {
  data <- data.frame(
    GEOID = rep(c("A", "B"), each = 2),
    variable = rep(c("B25003_001", "B25003_002"), 2),
    column_id = rep(c("B25003001", "B25003002"), 2),
    denominator_column_id = rep(c(NA, "B25003001"), 2),
    column_title = rep(c("Total:", "Owner occupied"), 2),
    indent = rep(c(0, 1), 2),
    universe = rep(c("Households", "Owner-occupied housing units"), 2),
    estimate = c(10, 6, 20, 12),
    moe = c(3, 2, 4, 3)
  )

  split_weights <- data.frame(
    universe = c("households", "owner-occupied housing units"),
    weight = c("housing", "population")
  )

  run_perc <- function(universe_weights) {
    suppressMessages(
      use_area_xwalk(
        data,
        weight_xwalk,
        name_col = "name",
        weight_col = weights,
        universe_weights = universe_weights
      )
    )
  }

  expect_warning(run_perc(split_weights), "B25003_002")

  same_weights <- split_weights
  same_weights$weight <- "housing"
  expect_no_warning(run_perc(same_weights))
})

test_that("use_area_xwalk() gives weighted means an NA margin of error", {
  run_means <- function(extensive) {
    use_area_xwalk(
      weight_data,
      weight_xwalk,
      name_col = "name",
      weight_col = "perc_HOUSING20",
      perc = FALSE,
      digits = 2,
      extensive = extensive
    )
  }

  # All rows are weighted means: the moe column is kept, not dropped
  expect_message(
    means <- run_means(FALSE),
    "Margins of error are NA for weighted means"
  )
  expect_true(has_name(means, "moe"))
  expect_true(all(is.na(means$moe)))

  # Mixed: only the weighted means are NA, with one message
  mixed_extensive <- weight_data$variable == "B01003_001"
  msgs <- testthat::capture_messages(mixed <- run_means(mixed_extensive))
  expect_identical(sum(grepl("Margins of error are NA", msgs)), 1L)
  expect_true(all(is.na(mixed$moe[mixed$variable == "B25003_001"])))
  expect_false(anyNA(mixed$moe[mixed$variable == "B01003_001"]))

  # No message when every row is summed
  msgs <- testthat::capture_messages(run_means(TRUE))
  expect_false(any(grepl("Margins of error are NA", msgs)))
})

test_that("strip_race_iteration() removes the race or ethnicity group", {
  expect_identical(
    strip_race_iteration(c(
      "Households with a householder who is White alone",
      "White alone, not Hispanic or Latino population",
      "People who are Black or African American alone",
      "Population in households who are Asian alone",
      "Civilian employed Two or more races population 16 years and over",
      "Grandparents (Hispanic or Latino) living with own grandchildren under 18 years",
      "Some other race alone, population 3 years and over",
      "Households"
    )),
    c(
      "households",
      "total population",
      "total population",
      "population in households",
      "civilian employed population 16 years and over",
      "grandparents living with own grandchildren under 18 years",
      "population 3 years and over",
      NA
    )
  )
})

test_that("use_area_xwalk() weights race-iteration tables by their base universe", {
  race_data <- data.frame(
    GEOID = rep(c("A", "B"), each = 2),
    variable = rep(c("B19001B_001", "B01001H_001"), 2),
    universe = rep(
      c(
        "Households with a householder who is Black or African American alone",
        "White alone, not Hispanic or Latino population"
      ),
      2
    ),
    estimate = c(10, 10, 20, 20),
    moe = c(1, 1, 1, 1)
  )

  out <- run_weights(race_data, weight_col = weights)
  out <- out[order(out$variable), ]

  # Housing: 10 * 1 + 20 * 0.5; population: 10 * 1 + 20 * 0.1
  expect_identical(out$weight, c("population", "housing"))
  expect_equal(out$estimate, c(12, 20))

  # A row for the full race-iteration universe overrides the base universe
  override <- rbind(
    acs_universe_weights()[c("universe", "weight")],
    data.frame(
      universe = "households with a householder who is black or african american alone",
      weight = "population"
    )
  )
  out <- run_weights(race_data, weight_col = weights, universe_weights = override)
  expect_identical(sort(unique(out$weight)), "population")

  # Base universe missing from the table: fall back with a message
  only_population <- data.frame(universe = "total population", weight = "population")
  expect_snapshot(
    out <- use_area_xwalk(
      race_data,
      weight_xwalk,
      name_col = "name",
      perc = FALSE,
      digits = 2,
      weight_col = weights,
      universe_weights = only_population
    ) |>
      suppressMessages(classes = "cliMessage")
  )
  expect_identical(
    out$weight[out$variable == "B19001B_001"],
    "housing"
  )

  # Universes that name no race group still error
  expect_error(
    run_weights(
      data.frame(
        GEOID = "A",
        variable = "B99999_001",
        universe = "Veterans",
        estimate = 1,
        moe = 1
      ),
      weight_col = weights
    ),
    "no weight"
  )
})
