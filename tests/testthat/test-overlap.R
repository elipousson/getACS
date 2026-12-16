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

test_that("placement = 'surface' gives a block to the area containing its surface point", {
  expect_equal(eval(formals(make_area_xwalk)$placement)[[1]], "split")

  # Area a covers 0 to 2.6: blocks 1 and 2 fully, and block 3 (2 to 3) by 60%
  # of its width but its surface point (2.5) is inside, so it goes to a.
  areas <- make_rects(list(c(0, 2.6), c(2.6, 4)), c("a", "b"))

  xwalk <- run_xwalk(areas, coverage = FALSE, placement = "surface")

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 3)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 1)
})

test_that("placement = 'largest' is deprecated and works like 'split'", {
  # Block 3 is 60% in a: "split" and "surface" differ here
  areas <- make_rects(list(c(0, 2.6), c(2.6, 4)), c("a", "b"))

  lifecycle::expect_deprecated(
    old <- run_xwalk(
      areas,
      coverage = FALSE,
      placement = "largest"
    )
  )
  expect_equal(old, run_xwalk(areas, coverage = FALSE, placement = "split"))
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

  xwalk <- run_xwalk(areas, overlap = "ignore", placement = "surface")

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 2)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 1)
})

test_that("overlap = 'all' assigns a shared block to every area containing it", {
  areas <- make_rects(list(c(0, 2), c(1.2, 3)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "all", placement = "surface")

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

# Splitting boundary blocks ------------------------------------------------

test_that("a block cut by an area boundary is split by its share of the block", {
  # Block 3 (2 to 3) is 60% in a and 40% in b. Its surface point (2.5) is in a.
  areas <- make_rects(list(c(0, 2.6), c(2.6, 4)), c("a", "b"))

  split <- run_xwalk(areas)
  point <- run_xwalk(areas, placement = "surface")

  expect_equal(split$HOUSING20[split$NAME == "a"], 2.6)
  expect_equal(split$HOUSING20[split$NAME == "b"], 1.4)
  expect_equal(split$perc_HOUSING20[split$NAME == "a"], 0.65)
  expect_equal(split$perc_HOUSING20[split$NAME == "b"], 0.35)
  expect_equal(point$HOUSING20[point$NAME == "a"], 3)
})

test_that("splitting gives the same weights when boundaries follow block edges", {
  areas <- make_rects(list(c(0, 2), c(2, 4)), c("a", "b"))

  expect_equal(run_xwalk(areas), run_xwalk(areas, placement = "surface"))
})

test_that("split shares never add to more than one block for separate areas", {
  areas <- make_rects(list(c(0, 1.3), c(1.3, 2.7), c(2.7, 4)), c("a", "b", "c"))

  xwalk <- run_xwalk(areas)

  expect_equal(sum(xwalk$HOUSING20), 4)
  expect_lte(sum(xwalk$perc_HOUSING20), 1)
})

test_that("shares below min_block_share are dropped", {
  # Block 3 is 0.5% in b
  areas <- make_rects(list(c(0, 2.995), c(2.995, 4)), c("a", "b"))

  dropped <- run_xwalk(areas)
  kept <- run_xwalk(areas, min_block_share = 0)

  expect_equal(dropped$HOUSING20[dropped$NAME == "b"], 1)
  expect_equal(kept$HOUSING20[kept$NAME == "b"], 1.005)
})

test_that("coverage = FALSE uses the share of each block inside any area", {
  # Area a covers blocks 1 and 2 and 60% of block 3
  areas <- make_rects(list(c(0, 2.6)), "a")

  inside <- run_xwalk(areas, coverage = FALSE)
  all_blocks <- run_xwalk(areas, coverage = TRUE)

  expect_equal(inside$HOUSING20, 2.6)
  expect_equal(inside$perc_HOUSING20, 1)
  expect_equal(all_blocks$perc_HOUSING20, 0.65)
})

test_that("overlap = 'all' gives each area its own share of a shared block", {
  # Block 3 (2 to 3) is 60% in a (0 to 2.6) and 60% in b (2.4 to 4)
  areas <- make_rects(list(c(0, 2.6), c(2.4, 4)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "all")

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 2.6)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 1.6)
})

test_that("overlap = 'ignore' never gives a block more than its full weight", {
  areas <- make_rects(list(c(0, 2.6), c(2.4, 4)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "ignore")

  expect_lte(sum(xwalk$HOUSING20), 4)
})

make_boxes <- function(boxes, nm) {
  sf::st_sf(
    NAME = nm,
    geometry = sf::st_sfc(
      lapply(boxes, \(v) rect(v[[1]], v[[2]], v[[3]], v[[4]])),
      crs = 2804
    )
  )
}

test_that("overlap = 'ignore' gives the overlapping part of a split block to the first area", {
  # Areas cover the bottom half of the blocks and overlap from 1 to 2, so
  # block 2 is half inside both areas and half outside every area
  areas <- make_boxes(list(c(0, 2, 0, 0.5), c(1, 3, 0, 0.5)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "ignore", coverage = FALSE)

  # Half of blocks 1 and 2 to a; half of block 3 to b; none of block 2 to b
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 1)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 0.5)
  # Total weight is the weight inside the areas (1.5), not counted twice
  expect_equal(sum(xwalk$HOUSING20), 1.5)
})

test_that("overlap = 'ignore' gives the first area its part of a block inside a later area", {
  # Block 2 (1 to 2) is inside b and half inside a, which comes first
  areas <- make_rects(list(c(0, 1.5), c(1, 4)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "ignore")

  expect_equal(xwalk$HOUSING20[xwalk$NAME == "a"], 1.5)
  expect_equal(xwalk$HOUSING20[xwalk$NAME == "b"], 2.5)
})

test_that("an area entirely inside an earlier area gets no blocks", {
  areas <- make_rects(list(c(0, 4), c(1, 2)), c("a", "b"))

  xwalk <- run_xwalk(areas, overlap = "ignore")

  expect_equal(xwalk$NAME, "a")
  expect_equal(xwalk$HOUSING20, 4)
})

test_that("a block with no area is not split", {
  areas <- make_rects(list(c(0, 1), c(1, 2)), c("a", "b"))
  blocks <- sf::st_sfc(
    rect(0.5, 1.5),
    # Degenerate: a line drawn as a polygon across the boundary
    sf::st_polygon(list(rbind(c(0.9, 0.5), c(1.1, 0.5), c(0.9, 0.5)))),
    crs = 2804
  )

  shares <- split_blocks_by_area(blocks, areas, make_valid = FALSE)

  expect_false(anyNA(shares))
  expect_equal(shares$.row, c(1, 1))
  expect_equal(shares$.share, c(0.5, 0.5))
})

test_that("placement and min_block_share are validated", {
  areas <- make_rects(list(c(0, 2)), "a")

  expect_error(run_xwalk(areas, placement = "nearest"), "placement")
  expect_error(run_xwalk(areas, min_block_share = 2), "min_block_share")
})

# Checking the share of block weight assigned ------------------------------

test_that("min_weight_share passes when areas cover every block", {
  areas <- make_rects(list(c(0, 2), c(2, 4)), c("a", "b"))

  expect_no_error(run_xwalk(areas, min_weight_share = 0.99))
})

test_that("min_weight_share errors when areas miss block weight", {
  # Only blocks 1 and 2: half the housing weight
  areas <- make_rects(list(c(0, 2)), "a")

  expect_error(
    run_xwalk(areas, min_weight_share = 0.99),
    "HOUSING20.*50%"
  )
  # Off by default: partial coverage is normal
  expect_no_error(run_xwalk(areas))
  expect_no_error(run_xwalk(areas, min_weight_share = 0.5))
})

test_that("min_weight_share checks every weight_col", {
  blocks <- xwalk_blocks()
  # Population is all in block 4, outside the area
  blocks$POP20 <- c(0, 0, 0, 10)
  areas <- make_rects(list(c(0, 3)), "a")

  expect_error(
    run_xwalk(
      areas,
      blocks = blocks,
      weight_col = c("HOUSING20", "POP20"),
      min_weight_share = 0.7
    ),
    "POP20"
  )
})

test_that("min_weight_share is validated", {
  areas <- make_rects(list(c(0, 2)), "a")

  expect_error(run_xwalk(areas, min_weight_share = 2), "min_weight_share")
})

test_that("check_block_geometry() repairs only invalid blocks or warns", {
  skip_if_not_installed("sf")

  blocks <- make_blocks()
  # Self-intersecting "bowtie" in the first block: st_area() gives 0
  bowtie <- sf::st_polygon(list(rbind(
    c(0, 0), c(1, 1), c(1, 0), c(0, 1), c(0, 0)
  )))
  sf::st_geometry(blocks)[[1]] <- bowtie
  expect_false(sf::st_is_valid(blocks)[[1]])

  expect_message(
    repaired <- check_block_geometry(blocks),
    "Repairing 1 invalid block geometry"
  )
  expect_true(all(sf::st_is_valid(repaired)))
  expect_equal(as.numeric(sf::st_area(repaired))[[1]], 0.5)
  # Valid blocks are unchanged
  expect_identical(
    sf::st_geometry(repaired)[2:4],
    sf::st_geometry(blocks)[2:4]
  )

  expect_snapshot(
    unrepaired <- check_block_geometry(blocks, make_valid = FALSE)
  )
  expect_identical(unrepaired, blocks)

  expect_no_message(check_block_geometry(make_blocks()))
})

test_that("make_area_xwalk() repairs invalid blocks before assigning them", {
  skip_if_not_installed("sf")

  blocks <- make_blocks()
  sf::st_geometry(blocks)[[1]] <- sf::st_polygon(list(rbind(
    c(0, 0), c(1, 1), c(1, 0), c(0, 1), c(0, 0)
  )))

  expect_message(
    xwalk <- make_area_xwalk(
      make_areas(c(0, 2)),
      block_xwalk = blocks,
      weight_col = "HOUSING20"
    ),
    "Repairing 1 invalid block geometry"
  )
  expect_equal(sum(xwalk$perc_HOUSING20), 1)

  # Unrepaired (make_valid = FALSE), the bowtie makes the GEOS intersection
  # fail after the warning from check_block_geometry() (tested above); sf's
  # error handler then errors again, so that path isn't tested here.
})
