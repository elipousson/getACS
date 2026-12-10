test_that("measure_area_overlap() reports the share of area covered more than once", {
  # Two 2 x 2 squares sharing a 1 x 2 strip: 2 of 6 units of union area
  result <- measure_area_overlap(make_areas(c(0, 1)))

  expect_equal(result$overlap_share, 1 / 3)
  expect_equal(result$overlap_area, 2)
  expect_equal(result$max_overlaps, 2)
  expect_setequal(result$largest_overlap, c("a", "b"))
})

test_that("measure_area_overlap() finds no overlap for touching or distant areas", {
  expect_equal(measure_area_overlap(make_areas(c(0, 2)))$overlap_share, 0)
  expect_equal(measure_area_overlap(make_areas(c(0, 5)))$overlap_share, 0)
  expect_null(measure_area_overlap(make_areas(c(0, 5)))$largest_overlap)
})

test_that("measure_area_overlap() does not count same-name duplicates as overlap", {
  areas <- make_areas(c(0, 0, 5), nm = c("a", "a", "b"))

  result <- measure_area_overlap(areas)

  expect_equal(result$n_features, 3)
  expect_equal(result$n_names, 2)
  expect_equal(result$overlap_share, 0)
})

test_that("measure_area_overlap() handles a single feature", {
  expect_equal(measure_area_overlap(make_areas(0, "a"))$overlap_share, 0)
})

test_that("check_area_overlap() errors, warns, or ignores overlap above the tolerance", {
  areas <- make_areas(c(0, 1))

  expect_error(check_area_overlap(areas), "overlapping features")
  expect_warning(
    check_area_overlap(areas, overlap = "warn"),
    "overlapping features"
  )
  expect_no_condition(check_area_overlap(areas, overlap = "ignore"))
})

test_that("check_area_overlap() treats overlap within the tolerance as slivers", {
  # Strip of 0.01 x 2 shared by squares: share is 0.02 / 3.98
  areas <- make_areas(c(0, 1.99))

  expect_no_condition(check_area_overlap(areas, overlap_tolerance = 0.01))
  expect_error(check_area_overlap(areas, overlap_tolerance = 0.001))
})

test_that("check_area_overlap() validates its arguments", {
  areas <- make_areas(c(0, 5))

  expect_error(check_area_overlap(areas, overlap = "drop"))
  expect_error(check_area_overlap(areas, overlap_tolerance = 2))
})

test_that("make_area_xwalk() errors on overlapping areas by default", {
  areas <- make_areas(c(0, 1.5), nm = c("a", "b"))

  expect_error(
    make_area_xwalk(areas, block_xwalk = make_blocks(), name_col = "NAME"),
    "overlapping features"
  )
})

test_that("make_area_xwalk() proceeds when overlap is a warning or ignored", {
  areas <- make_areas(c(0, 1.5), nm = c("a", "b"))

  expect_warning(
    warned <- suppressMessages(
      make_area_xwalk(
        areas,
        block_xwalk = make_blocks(),
        name_col = "NAME",
        overlap = "warn"
      )
    ),
    "overlapping features"
  )

  expect_gt(nrow(warned), 0)
})

test_that("make_area_xwalk() runs without overlap errors for separate areas", {
  areas <- make_areas(c(0, 2.5), nm = c("a", "b"))

  xwalk <- suppressMessages(
    make_area_xwalk(areas, block_xwalk = make_blocks(), name_col = "NAME")
  )

  expect_setequal(xwalk$NAME, c("a", "b"))
})

# make_area_xwalk() block assignment --------------------------------------

# make_blocks(): four 1 x 1 blocks side by side from x = 0 to 4 in one tract,
# each with 1 unit of housing (set below) so shares are easy to read.
xwalk_blocks <- function() {
  blocks <- make_blocks()
  blocks$HOUSING20 <- c(1, 1, 1, 1)
  blocks
}

run_xwalk <- function(areas, blocks = xwalk_blocks(), ...) {
  suppressMessages(
    make_area_xwalk(areas, block_xwalk = blocks, name_col = "NAME", ...)
  )
}

rect <- function(x0, x1, y0 = 0, y1 = 1) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
}

make_rects <- function(x, nm) {
  sf::st_sf(
    NAME = nm,
    geometry = sf::st_sfc(
      lapply(x, \(v) rect(v[[1]], v[[2]])),
      crs = 2804
    )
  )
}

test_that("make_area_xwalk() uses a surface point for each block by default", {
  expect_equal(eval(formals(make_area_xwalk)$placement)[[1]], "surface")

  # Area a covers 0 to 2.6: blocks 1 and 2 fully, and block 3 (2 to 3) by 60%
  # of its width but its surface point (2.5) is inside, so it goes to a.
  areas <- make_rects(list(c(0, 2.6), c(2.6, 4)), c("a", "b"))

  xwalk <- run_xwalk(areas, coverage = FALSE)

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 3)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 1)
})

test_that("placement = 'largest' is deprecated and works like 'surface'", {
  areas <- make_rects(list(c(0, 2), c(2, 4)), c("a", "b"))

  lifecycle::expect_deprecated(
    old <- run_xwalk(areas, coverage = FALSE, placement = "largest")
  )
  expect_equal(old, run_xwalk(areas, coverage = FALSE))
})

test_that("coverage = TRUE counts blocks outside every area in each tract share", {
  areas <- make_rects(list(c(0, 2)), "a")

  covered <- run_xwalk(areas, coverage = TRUE)
  uncovered <- run_xwalk(areas, coverage = FALSE)

  expect_equal(covered$perc_HOUSING20, 0.5)
  expect_equal(uncovered$perc_HOUSING20, 1)
})

test_that("coverage can be a geometry limiting which outside blocks count", {
  areas <- make_rects(list(c(0, 2)), "a")
  coverage <- sf::st_sfc(rect(0, 3), crs = 2804)

  xwalk <- run_xwalk(areas, coverage = coverage)

  expect_equal(xwalk$perc_HOUSING20, round(2 / 3, 5))
})

test_that("overlap = 'ignore' assigns a shared block to the first area only", {
  # Block 2 (1 to 2, surface point 1.5) is inside both areas
  areas <- make_rects(list(c(0, 2), c(1.2, 3)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "ignore")

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 2)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 1)
})

test_that("overlap = 'all' assigns a shared block to every area containing it", {
  areas <- make_rects(list(c(0, 2), c(1.2, 3)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "all")

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 2)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 2)
  # Shares add to more than the share of blocks inside any area (3 of 4)
  expect_gt(sum(xwalk$perc_HOUSING20), 3 / 4)
})

test_that("overlap = 'all' flags results that can't be summed across areas", {
  areas <- make_rects(list(c(0, 2), c(1.2, 3)), c("a", "b"))

  expect_message(
    xwalk <- make_area_xwalk(
      areas,
      block_xwalk = xwalk_blocks(),
      name_col = "NAME",
      overlap = "all"
    ),
    "overlap"
  )
  expect_true(attr(xwalk, "area_overlap")$overlap_share > 0.001)

  separate <- make_rects(list(c(0, 2), c(2, 4)), c("a", "b"))
  expect_null(attr(run_xwalk(separate, overlap = "all"), "area_overlap"))
})

test_that("same-name features are one area even when overlap = 'all'", {
  one <- make_rects(list(c(0, 2)), "a")
  twice <- make_rects(list(c(0, 2), c(0, 2)), c("a", "a"))

  expect_equal(run_xwalk(twice, overlap = "all"), run_xwalk(one))
})
