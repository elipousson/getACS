# Eight 1 x 1 blocks side by side from x = 0 to 8 in one county: two tracts
# (x 0-4 and 4-8), each with two block groups of two blocks, 10 units each.
assess_blocks <- function() {
  sf::st_sf(
    GEOID20 = c(
      "245100001001000",
      "245100001001001",
      "245100001002000",
      "245100001002001",
      "245100002001000",
      "245100002001001",
      "245100002002000",
      "245100002002001"
    ),
    HOUSING20 = 10,
    geometry = sf::st_sfc(lapply(0:7, \(x) square(x, size = 1)), crs = 2804)
  )
}

assess_rects <- function(x, nm) {
  sf::st_sf(
    NAME = nm,
    geometry = sf::st_sfc(
      lapply(x, \(v) {
        sf::st_polygon(list(rbind(
          c(v[[1]], 0),
          c(v[[2]], 0),
          c(v[[2]], 1),
          c(v[[1]], 1),
          c(v[[1]], 0)
        )))
      }),
      crs = 2804
    )
  )
}

# Overlapping areas are fine: each area is assessed on its own
assess_areas <- function() {
  assess_rects(
    list(c(0, 8), c(0, 4), c(0, 2), c(0, 1), c(0, 3)),
    c("county", "tract", "block group", "block", "tract and a half")
  )
}

run_assess <- function(areas = assess_areas(), ...) {
  suppressMessages(assess_area_xwalk(areas, block_xwalk = assess_blocks(), ...))
}

recommended <- function(x) {
  x <- x[x$recommended, ]
  rlang::set_names(x$geography, x$NAME)
}

test_that("assess_area_xwalk() measures exposure to partial units", {
  x <- run_assess()

  expect_named(
    x,
    c(
      "NAME",
      "geography",
      "weight",
      "n_units",
      "n_partial",
      "exposure",
      "unit_share",
      "available",
      "recommended"
    )
  )
  expect_equal(nrow(x), 5 * 3)

  get <- function(area, geo, col) x[[col]][x$NAME == area & x$geography == geo]

  # Whole units have an exposure of 0
  expect_equal(get("county", "county", "exposure"), 0)
  expect_equal(get("tract", "tract", "exposure"), 0)
  expect_equal(get("block group", "block group", "exposure"), 0)

  # Coarser units are partial
  expect_equal(get("tract", "county", "exposure"), 1)
  expect_equal(get("tract", "county", "unit_share"), 0.5)
  expect_equal(get("block group", "tract", "unit_share"), 0.5)
  expect_equal(get("block", "block group", "exposure"), 1)

  # x 0-3: the first block group is whole and the second is half inside
  expect_equal(get("tract and a half", "block group", "n_units"), 2)
  expect_equal(get("tract and a half", "block group", "n_partial"), 1)
  expect_equal(get("tract and a half", "block group", "exposure"), 1 / 3)
  expect_equal(get("tract and a half", "block group", "weight"), 30)
})

test_that("assess_area_xwalk() recommends the coarsest geography of whole units", {
  expect_equal(
    recommended(run_assess()),
    c(
      "county" = "county",
      "tract" = "tract",
      "block group" = "block group",
      # No geography has whole units: the finest is recommended
      "block" = "block group",
      "tract and a half" = "block group"
    )
  )

  # x 0-4.1: the first tract plus a tenth of a block in the second (1 of 41
  # units from partial tracts or block groups)
  sliver <- assess_rects(list(c(0, 4.1)), "sliver")
  x <- run_assess(sliver)
  expect_equal(x$exposure[x$geography == "tract"], 1 / 41)
  expect_equal(recommended(x)[["sliver"]], "tract")
  expect_equal(
    recommended(run_assess(sliver, max_exposure = 0.01))[["sliver"]],
    "block group"
  )
  # Slivers smaller than min_block_share are dropped
  x <- run_assess(sliver, min_block_share = 0.2)
  expect_equal(x$exposure[x$geography == "tract"], 0)

  expect_equal(
    recommended(run_assess(geography = c("county", "tract")))[["block group"]],
    "tract"
  )
})

test_that("assess_area_xwalk() checks that tables are published", {
  # B17001 is published for tracts but not block groups in 2020
  x <- run_assess(table = "B17001", acs_year = 2020)
  expect_false(any(x$available[x$geography == "block group"]))
  expect_equal(recommended(x)[["block group"]], "tract")

  # B19001 is published for block groups
  x <- run_assess(table = c("B19001", "B17001"), acs_year = 2020)
  expect_equal(recommended(x)[["block group"]], "tract")
  x <- run_assess(table = "B19001", acs_year = 2020)
  expect_equal(recommended(x)[["block group"]], "block group")

  expect_error(run_assess(table = "B19001"), "acs_year")
  expect_error(run_assess(table = "B99999X", acs_year = 2020), "not in the")
  expect_error(run_assess(table = "B19001", acs_year = 2005), "not known")
})

test_that("assess_area_xwalk() checks block GEOIDs and weights", {
  blocks <- assess_blocks()
  blocks$GEOID20 <- substr(blocks$GEOID20, 1, 11)
  expect_error(
    assess_area_xwalk(assess_areas(), block_xwalk = blocks),
    "15-character"
  )

  # Blocks with no weight are ignored
  blocks <- assess_blocks()
  blocks$HOUSING20[c(2, 4)] <- c(0, NA)
  x <- suppressMessages(
    assess_area_xwalk(
      assess_rects(list(c(0, 1)), "a"),
      block_xwalk = blocks
    )
  )
  # Block 1 is the whole of block group 1's weight
  expect_equal(x$exposure[x$geography == "block group"], 0)

  # Areas with no weight are reported
  expect_warning(
    suppressMessages(
      assess_area_xwalk(
        assess_rects(list(c(1, 2), c(4, 5)), c("empty", "full")),
        block_xwalk = blocks
      )
    ),
    "empty"
  )
})
