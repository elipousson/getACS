test_that("xwalk functions work", {
  skip_if_not_installed("sf")

  block_xwalk <- make_block_xwalk(
    state = "MD",
    county = "Kent County"
  )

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

  acs_data <- get_acs_tables(
    geography = "tract",
    state = "MD",
    county = "Kent County",
    table = "B02001",
    year = 2022
  )

  acs_data_interp <- use_area_xwalk(
    data = acs_data,
    area_xwalk = area_xwalk
  )

  expect_snapshot(
    acs_data_interp
  )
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

  out <- summarise_weighted_sum(area_data, digits = 0, scale_moe = FALSE)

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
  unscaled <- summarise_weighted_sum(area_data, digits = 2, scale_moe = FALSE)

  expect_equal(scaled$estimate, 6)
  expect_equal(scaled$moe, round(sqrt((0.5 * 30)^2 + (0.1 * 40)^2), 2))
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

test_that("use_area_xwalk() passes scale_moe to the summary", {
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
  expect_equal(run(scale_moe = FALSE)$moe, round(sqrt(3^2 + 8^2)))
})
