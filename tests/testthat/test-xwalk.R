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

  out <- summarise_weighted_sum(area_data, digits = 0)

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
