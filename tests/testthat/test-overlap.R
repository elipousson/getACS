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
