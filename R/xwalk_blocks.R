#' Assign blocks to areas using each block's surface point
#'
#' A block belongs to an area if its surface point (a point guaranteed to lie
#' inside the block) or centroid is within the area. This is a plain
#' point-in-polygon join, which is much faster than finding the area that
#' covers the largest part of each block.
#'
#' @param block_xwalk A sf object of blocks.
#' @param area A sf object with a `name_col` column and one row per area.
#' @param placement "surface" or "centroid".
#' @param all_areas If `TRUE`, a block is assigned to every area containing its
#'   point. If `FALSE`, a block is assigned to the first area containing it.
#' @param coverage `TRUE`, `FALSE`, or a sf or sfc object. If `TRUE`, every
#'   block counts toward the denominator of its tract share. If `FALSE`, only
#'   blocks assigned to an area count. If a sf or sfc object, blocks assigned to
#'   an area and blocks with a point inside the object count.
#' @returns A list with `area_blocks`, one row for each block and area (without
#'   geometry), and `denominator_blocks`, one row for each block that counts
#'   toward its tract's weight (without geometry).
#' @noRd
assign_blocks_to_areas <- function(
  block_xwalk,
  area,
  name_col = "NAME",
  placement = c("surface", "centroid"),
  all_areas = FALSE,
  coverage = TRUE,
  call = caller_env()
) {
  placement <- arg_match(placement, error_call = call)

  block_xwalk[[".row"]] <- seq_len(nrow(block_xwalk))
  block_points <- sf::st_geometry(block_xwalk)

  block_points <- suppressWarnings(
    switch(
      placement,
      surface = sf::st_point_on_surface(block_points),
      centroid = sf::st_centroid(block_points)
    )
  )

  block_points <- sf::st_sf(
    .row = block_xwalk[[".row"]],
    geometry = block_points
  )

  # One row for every block and area containing the point
  joined <- sf::st_drop_geometry(
    suppressWarnings(
      sf::st_join(
        block_points,
        area[name_col],
        join = sf::st_intersects,
        left = TRUE
      )
    )
  )

  if (!all_areas) {
    joined <- joined[!duplicated(joined[[".row"]]), , drop = FALSE]
  }

  joined <- joined[!is.na(joined[[name_col]]), , drop = FALSE]

  blocks <- sf::st_drop_geometry(block_xwalk)
  # The area name replaces any column of the same name from the blocks
  blocks[[name_col]] <- NULL

  in_area <- blocks[[".row"]] %in% joined[[".row"]]

  if (is_true(coverage)) {
    in_denominator <- rep(TRUE, nrow(blocks))
  } else if (is_false(coverage)) {
    in_denominator <- in_area
  } else {
    coverage <- sf::st_transform(
      sf::st_union(sf::st_geometry(coverage)),
      sf::st_crs(area)
    )

    in_coverage <- lengths(sf::st_intersects(block_points, coverage)) > 0
    in_denominator <- in_area | in_coverage
  }

  list(
    area_blocks = dplyr::left_join(joined, blocks, by = ".row"),
    denominator_blocks = blocks[in_denominator, , drop = FALSE]
  )
}

#' Summarise the share of each tract's weight in each area
#'
#' @param area_blocks,denominator_blocks Data frames from
#'   [assign_blocks_to_areas()].
#' @noRd
summarise_area_weight <- function(
  area_blocks,
  denominator_blocks,
  name_col = "NAME",
  weight_col = "HOUSING20",
  geoid_col = "GEOID",
  tract_col = "TRACTCE20",
  digits = 5,
  call = caller_env()
) {
  check_has_name(
    area_blocks,
    c(weight_col, geoid_col, tract_col, name_col),
    call = call
  )

  has_weight <- !is.na(area_blocks[[weight_col]]) & area_blocks[[weight_col]] > 0

  area_weight <- dplyr::as_tibble(area_blocks[has_weight, , drop = FALSE])
  area_weight <- dplyr::summarise(
    area_weight,
    "{weight_col}" := sum(.data[[weight_col]], na.rm = TRUE),
    .by = all_of(c(geoid_col, tract_col, name_col))
  )

  tract_weight <- dplyr::summarise(
    denominator_blocks,
    .tract_weight = sum(.data[[weight_col]], na.rm = TRUE),
    .by = all_of(c(geoid_col, tract_col))
  )

  area_weight <- dplyr::left_join(
    area_weight,
    tract_weight,
    by = c(geoid_col, tract_col)
  )

  dplyr::mutate(
    area_weight,
    "perc_{weight_col}" := round(
      .data[[weight_col]] / .data[[".tract_weight"]],
      digits = digits
    ),
    .tract_weight = NULL
  )
}
