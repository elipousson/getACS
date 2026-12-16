test_that("xwalk functions work", {
  skip_if_not_installed("sf")

  # Cached with fixtures/make-xwalk-fixtures.R (Kent County, Maryland; ACS 5-year
  # 2022 table B02001) so the test doesn't depend on the Census APIs
  block_xwalk <- readRDS(test_path("fixtures", "xwalk-block_xwalk.rds"))
  acs_data <- readRDS(test_path("fixtures", "xwalk-acs_data.rds"))

  expect_s3_class(block_xwalk, "sf")

  area <- sf::st_buffer(block_xwalk[1, ], dist = 10000) |>
    dplyr::mutate(
      NAME = "Area name"
    ) |>
    dplyr::select(NAME)

  area_xwalk <- make_area_xwalk(
    area = area,
    block_xwalk = block_xwalk,
    coverage = TRUE
  )

  expect_s3_class(area_xwalk, "tbl_df")

  acs_data_interp <- use_area_xwalk(
    data = acs_data,
    area_xwalk = area_xwalk
  )

  expect_snapshot(
    acs_data_interp
  )
})

test_that("make_area_xwalk() reports errors without the map() wrapper", {
  skip_if_not_installed("sf")

  block_xwalk <- readRDS(test_path("fixtures", "xwalk-block_xwalk.rds"))
  area <- sf::st_buffer(block_xwalk[1, ], dist = 10000) |>
    dplyr::mutate(NAME = "Area name") |>
    dplyr::select(NAME)

  local_mocked_bindings(
    summarise_area_weight = function(...) {
      cli::cli_abort("Bad weight.", class = "getACS_test_error")
    }
  )

  err <- expect_error(
    suppressMessages(make_area_xwalk(area = area, block_xwalk = block_xwalk)),
    class = "getACS_test_error"
  )
  expect_false(inherits(err, "purrr_error_indexed"))
})

test_that("summarise_weighted_sum() tests zero estimates per row, not on the rounded total", {
  # Weighted estimates 0.2 and 0.2 round to a total of 0 at digits = 0, yet
  # neither row is a zero estimate, so MOEs 30 and 40 must combine to 50, not
  # the largest (40).
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(2, 2),
    moe = c(30, 40),
    perc_HOUSING20 = c(0.1, 0.1)
  )

  out <- summarise_weighted_sum(area_data, digits = 0, moe_scale = "none")

  expect_equal(out$estimate, 0)
  expect_equal(out$moe, 50)
})

test_that("summarise_weighted_sum() counts only the largest MOE among true zero estimates", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(0, 0, 10),
    moe = c(5, 8, 3),
    perc_HOUSING20 = c(1, 1, 1)
  )

  out <- summarise_weighted_sum(area_data, digits = 0)

  expect_equal(out$estimate, 10)
  expect_equal(out$moe, sqrt(8^2 + 3^2), tolerance = 0.5)
})

test_that("summarise_weighted_sum() drops the zero-estimate term when its MOEs are all NA", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(0, 0, 10),
    moe = c(NA, NA, 3),
    perc_HOUSING20 = c(1, 1, 1)
  )

  expect_no_warning(out <- summarise_weighted_sum(area_data, digits = 0))
  expect_equal(out$moe, 3)
})

test_that("summarise_weighted_sum() ignores the MOE of rows with a zero or missing weight", {
  # The second tract has no weight in the area, so its large MOE is not part
  # of the area estimate.
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(10, 10, 10),
    moe = c(5, 100, 100),
    perc_HOUSING20 = c(1, 0, NA)
  )

  out <- summarise_weighted_sum(area_data, digits = 0)

  expect_equal(out$estimate, 10)
  expect_equal(out$moe, 5)
})

test_that("summarise_weighted_sum() has no MOE when no row has a weight", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(10, 10),
    moe = c(5, 6),
    perc_HOUSING20 = c(0, NA)
  )

  out <- summarise_weighted_sum(area_data, digits = 0)

  expect_true(is.na(out$moe))
})

test_that("make_area_xwalk() rounds tract shares to five digits by default", {
  # Area a holds two of the three blocks with housing: shares of 2/3 and 1/3
  blocks <- make_blocks()
  blocks$HOUSING20 <- c(1, 1, 1, 0)
  areas <- make_areas(c(0, 2), nm = c("a", "b"))

  xwalk <- suppressMessages(
    make_area_xwalk(
      areas,
      block_xwalk = blocks,
      name_col = "NAME",
      coverage = FALSE
    )
  )

  expect_equal(xwalk$perc_HOUSING20[xwalk$NAME == "a"], 0.66667)
  expect_equal(xwalk$perc_HOUSING20[xwalk$NAME == "b"], 0.33333)
})

test_that("make_area_xwalk() gives a zero weight, not NA, when a tract has one weight but not the other", {
  blocks <- make_blocks()
  blocks$POP20 <- c(5, 5, 5, 5)
  # b3 and b4 (area b) have population but no housing
  blocks$HOUSING20 <- c(10, 10, 0, 0)
  areas <- make_areas(c(0, 2), nm = c("a", "b"))

  xwalk <- suppressMessages(
    make_area_xwalk(
      areas,
      block_xwalk = blocks,
      name_col = "NAME",
      weight_col = c("HOUSING20", "POP20"),
      coverage = FALSE
    )
  )

  area_b <- xwalk[xwalk$NAME == "b", ]
  expect_equal(area_b$HOUSING20, 0)
  expect_equal(area_b$perc_HOUSING20, 0)
  expect_false(anyNA(xwalk))
})

test_that("summarise_weighted_sum() scales each MOE by its weight by default", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(10, 10),
    moe = c(30, 40),
    perc_HOUSING20 = c(0.5, 0.1)
  )

  scaled <- summarise_weighted_sum(area_data, digits = 2)
  sqrt_scaled <- summarise_weighted_sum(
    area_data,
    digits = 2,
    moe_scale = "sqrt_weight"
  )
  unscaled <- summarise_weighted_sum(area_data, digits = 2, moe_scale = "none")

  expect_equal(scaled$estimate, 6)
  expect_equal(sqrt_scaled$estimate, 6)
  expect_equal(scaled$moe, round(sqrt((0.5 * 30)^2 + (0.1 * 40)^2), 2))
  expect_equal(
    sqrt_scaled$moe,
    round(sqrt(0.5 * 30^2 + 0.1 * 40^2), 2)
  )
  expect_equal(unscaled$moe, 50)
})

test_that("a tract entirely within an area keeps its full MOE when scaled", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(10, 20),
    moe = c(3, 4),
    perc_HOUSING20 = c(1, 1)
  )

  expect_equal(summarise_weighted_sum(area_data)$moe, 5)
})

test_that("scaled zero estimates contribute their largest scaled MOE once", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(0, 0, 10),
    moe = c(10, 20, 3),
    perc_HOUSING20 = c(0.5, 0.5, 1)
  )

  out <- summarise_weighted_sum(area_data, digits = 2)

  expect_equal(out$moe, round(sqrt(10^2 + 3^2), 2))
})

test_that("use_area_xwalk() passes moe_scale to the summary", {
  area_xwalk <- data.frame(
    GEOID = c("A", "B"),
    name = c("n1", "n1"),
    perc_population = c(1, 0.5)
  )
  data <- data.frame(
    GEOID = c("A", "B"),
    variable = "v1",
    estimate = c(10, 20),
    moe = c(3, 8)
  )

  run <- function(...) {
    suppressMessages(
      use_area_xwalk(
        data,
        area_xwalk,
        name_col = "name",
        weight_col = "perc_population",
        perc = FALSE,
        ...
      )
    )
  }

  expect_equal(run()$moe, round(sqrt(3^2 + (0.5 * 8)^2)))
  expect_equal(
    run(moe_scale = "sqrt_weight")$moe,
    round(sqrt(3^2 + 0.5 * 8^2))
  )
  expect_equal(run(moe_scale = "none")$moe, round(sqrt(3^2 + 8^2)))
  expect_error(run(moe_scale = "scaled"), "moe_scale")
})

test_that("summarise_weighted_sum() matches the per-group reference", {
  data <- random_area_data()

  for (moe_scale in c("weight", "sqrt_weight", "none")) {
    for (digits in list(0, 2, NULL)) {
      expected <- reference_weighted_sum(
        data,
        moe_scale = moe_scale,
        digits = digits
      )
      out <- summarise_weighted_sum(
        data,
        moe_scale = moe_scale,
        digits = digits
      )

      expect_equal(
        as.data.frame(out),
        expected,
        ignore_attr = TRUE,
        info = paste("moe_scale", moe_scale, "digits", digits)
      )
    }
  }
})

test_that("summarise_weighted_sum() with digits = NULL does not round", {
  area_data <- data.frame(
    NAME = "a",
    variable = "v",
    estimate = c(1, 1),
    moe = c(1, 1),
    perc_HOUSING20 = c(1 / 3, 1 / 3)
  )

  out <- summarise_weighted_sum(area_data, digits = NULL)

  expect_equal(out$estimate, 2 / 3)
  expect_equal(out$moe, sqrt(2) / 3)
})

test_that("summarise_weighted_sum() keeps first-appearance order and columns", {
  area_data <- data.frame(
    NAME = c("b", "a", "b", "a"),
    variable = c("v2", "v1", "v1", "v2"),
    estimate = 1:4,
    moe = 1,
    perc_HOUSING20 = 1
  )

  out <- summarise_weighted_sum(area_data)

  expect_named(out, c("NAME", "variable", "estimate", "moe"))
  expect_equal(out$NAME, c("b", "a", "b", "a"))
  expect_equal(out$variable, c("v2", "v1", "v1", "v2"))
})

test_that("summarise_weighted_mean() matches the per-group reference", {
  data <- random_area_data(seed = 2)

  for (digits in list(0, 2, NULL)) {
    expected <- reference_weighted_mean(data, digits = digits)
    out <- summarise_weighted_mean(data, digits = digits)

    expect_equal(
      as.data.frame(out)[c("NAME", "variable", "estimate")],
      expected,
      ignore_attr = TRUE,
      info = paste("digits", digits)
    )
  }
})

test_that("use_area_xwalk() calculates percents from unrounded sums, then rounds", {
  # Weighted estimates are 0.4 * 7 = 2.8 (total) and 0.4 * 3 = 1.2 (part).
  # The percent from unrounded sums is 1.2 / 2.8 = 0.43. From the rounded sums
  # (1 and 3) it would be 0.33.
  area_xwalk <- data.frame(GEOID = "A", name = "n1", perc_population = 0.4)
  data <- data.frame(
    GEOID = "A",
    variable = c("T_001", "T_002"),
    estimate = c(7, 3),
    moe = c(2, 1),
    column_id = c("T001", "T002"),
    column_title = c("Total", "Part"),
    denominator_column_id = c(NA, "T001"),
    indent = c(0, 1)
  )
  out <- suppressMessages(
    use_area_xwalk(
      data,
      area_xwalk,
      name_col = "name",
      weight_col = "perc_population",
      digits = 0
    )
  )
  part <- out[out$variable == "T_002", ]

  expect_equal(part$estimate, 1)
  expect_equal(part$denominator_estimate, 3)
  expect_equal(part$perc_estimate, 0.43)
})

test_that("use_area_xwalk() drops percents where the denominator rounds to 0", {
  # Weighted estimates are 0.001 * 300 = 0.3 (total) and 0.001 * 100 = 0.1
  # (part). Both round to 0, so the percent (0.33) and its margin of error
  # would describe a fraction of a person.
  area_xwalk <- data.frame(
    GEOID = c("A", "B"),
    name = c("sliver", "whole"),
    perc_population = c(0.001, 1)
  )
  data <- data.frame(
    GEOID = rep(c("A", "B"), each = 2),
    variable = rep(c("T_001", "T_002"), 2),
    estimate = c(300, 100, 300, 100),
    moe = c(50, 40, 50, 40),
    column_id = rep(c("T001", "T002"), 2),
    column_title = rep(c("Total", "Part"), 2),
    denominator_column_id = rep(c(NA, "T001"), 2),
    indent = rep(c(0, 1), 2)
  )
  interpolate <- function(digits) {
    suppressMessages(
      use_area_xwalk(
        data,
        area_xwalk,
        name_col = "name",
        weight_col = "perc_population",
        digits = digits
      )
    )
  }

  out <- interpolate(digits = 0)
  out <- out[out$variable == "T_002", ]
  sliver <- out[out$name == "sliver", ]
  whole <- out[out$name == "whole", ]

  expect_equal(sliver$estimate, 0)
  expect_equal(sliver$denominator_estimate, 0)
  expect_true(is.na(sliver$perc_estimate))
  expect_true(is.na(sliver$perc_moe))
  expect_equal(whole$perc_estimate, 0.33)
  expect_false(is.na(whole$perc_moe))

  # With more digits the denominator no longer rounds to 0
  sliver_2 <- interpolate(digits = 2)
  sliver_2 <- sliver_2[sliver_2$name == "sliver" & sliver_2$variable == "T_002", ]
  expect_equal(sliver_2$perc_estimate, 0.33)
})
