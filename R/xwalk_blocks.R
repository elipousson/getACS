#' Assign blocks to areas
#'
#' By default (`placement = "split"`), a block entirely inside an area is assigned to
#' that area. A block that crosses an area boundary is split: each area gets
#' the share of the block's weight equal to the share of the block's area inside
#' the area. This assumes the block's weight is spread evenly over its area.
#' Only blocks that cross a boundary need to be intersected with the areas.
#'
#' If `placement` is "surface" or "centroid", a block belongs to the area
#' containing its surface point or centroid: a plain point-in-polygon join.
#'
#' @param block_xwalk A sf object of blocks.
#' @param area A sf object with a `name_col` column and one row per area.
#' @param placement "split" to split blocks that cross area boundaries between
#'   the areas, or "surface" or "centroid" to use a block's point.
#' @param min_share Smallest share of a block (0 to 1) to assign to an area when
#'   splitting (`placement = "split"`). Smaller shares are dropped as slivers.
#' @param all_areas If `TRUE`, a block is assigned to every area it is in. If
#'   `FALSE`, a block (or, when splitting, each part of a block) is assigned
#'   only to the first area covering it, so shares of a block add up to the
#'   share of the block inside the areas.
#' @param coverage `TRUE`, `FALSE`, or a sf or sfc object. If `TRUE`, every
#'   block counts toward the denominator of its tract share. If `FALSE`, only
#'   the share of each block inside an area counts. If a sf or sfc object, a
#'   block also counts fully if its point is inside the object.
#' @returns A list with `area_blocks`, one row for each block and area (without
#'   geometry) with the share of the block (`.share`) in the area, and
#'   `denominator_blocks`, one row for each block that counts toward its
#'   tract's weight with the share (`.share`) that counts.
#' @noRd
assign_blocks_to_areas <- function(
  block_xwalk,
  area,
  name_col = "NAME",
  placement = c("split", "surface", "centroid"),
  min_share = 0.01,
  all_areas = FALSE,
  coverage = TRUE,
  make_valid = TRUE,
  call = caller_env()
) {
  placement <- arg_match(placement, error_call = call)
  split <- placement == "split"

  block_xwalk <- check_block_geometry(
    block_xwalk,
    make_valid = make_valid,
    call = call
  )

  block_xwalk[[".row"]] <- seq_len(nrow(block_xwalk))
  block_geometry <- sf::st_geometry(block_xwalk)

  block_points <- suppressWarnings(
    switch(
      placement,
      split = ,
      surface = sf::st_point_on_surface(block_geometry),
      centroid = sf::st_centroid(block_geometry)
    )
  )

  if (split) {
    area_blocks <- split_blocks_by_area(
      block_geometry,
      area = area,
      name_col = name_col,
      min_share = min_share,
      all_areas = all_areas,
      make_valid = make_valid
    )
  } else {
    area_blocks <- point_blocks_by_area(
      block_points,
      area = area,
      name_col = name_col,
      all_areas = all_areas
    )
  }

  blocks <- sf::st_drop_geometry(block_xwalk)
  # The area name replaces any column of the same name from the blocks
  blocks[[name_col]] <- NULL

  # Share of each block inside any area (at most 1)
  block_share <- tapply(area_blocks[[".share"]], area_blocks[[".row"]], sum)
  inside_share <- pmin(
    unname(block_share[match(blocks[[".row"]], as.integer(names(block_share)))]),
    1
  )
  inside_share[is.na(inside_share)] <- 0

  if (is_true(coverage)) {
    denominator_share <- rep(1, nrow(blocks))
  } else if (is_false(coverage)) {
    denominator_share <- inside_share
  } else {
    coverage <- sf::st_transform(
      sf::st_union(sf::st_geometry(coverage)),
      sf::st_crs(area)
    )

    in_coverage <- lengths(sf::st_intersects(block_points, coverage)) > 0
    denominator_share <- pmax(inside_share, as.numeric(in_coverage))
  }

  denominator_blocks <- blocks
  denominator_blocks[[".share"]] <- denominator_share
  denominator_blocks <- denominator_blocks[denominator_share > 0, , drop = FALSE]

  list(
    area_blocks = dplyr::left_join(area_blocks, blocks, by = ".row"),
    denominator_blocks = denominator_blocks
  )
}

#' Place each block in the area containing its point
#' @param block_points A sfc of points, one for each block.
#' @returns A data frame with `.row`, the area name, and `.share` (always 1).
#' @noRd
point_blocks_by_area <- function(
  block_points,
  area,
  name_col = "NAME",
  all_areas = FALSE
) {
  block_points <- sf::st_sf(
    .row = seq_along(block_points),
    geometry = block_points
  )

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
  joined[[".share"]] <- 1
  joined
}

#' Split each block between the areas it is in
#'
#' @param block_geometry A sfc of block polygons.
#' @inheritParams assign_blocks_to_areas
#' @returns A data frame with `.row` (position in `block_geometry`), the area
#'   name, and `.share`, the share of the block's area in the area.
#' @noRd
split_blocks_by_area <- function(
  block_geometry,
  area,
  name_col = "NAME",
  min_share = 0.01,
  all_areas = FALSE,
  make_valid = TRUE
) {
  area_names <- area[[name_col]]
  area_geometry <- sf::st_geometry(area)

  # Without `all_areas`, the part of a block where areas overlap belongs to
  # the first area. Removing earlier areas from later ones does this for
  # blocks inside one area and for the pieces of boundary blocks alike.
  if (!all_areas) {
    area_geometry <- make_areas_disjoint(area_geometry)
  }

  covered_by <- sf::st_covered_by(block_geometry, area_geometry)
  intersects <- sf::st_intersects(block_geometry, area_geometry)

  # Blocks entirely inside an area: the whole block (to the first area if
  # areas overlap and `all_areas` is `FALSE`)
  whole <- lapply(
    covered_by,
    function(i) if (all_areas) i else utils::head(i, 1)
  )

  whole_blocks <- data.frame(
    .row = rep(seq_along(whole), lengths(whole)),
    .area = unlist(whole, use.names = FALSE),
    .share = rep(1, sum(lengths(whole)))
  )

  # Areas a block is in part, but not entirely. If `all_areas` is `FALSE`, a
  # block entirely inside an area does not need splitting.
  partial <- Map(setdiff, intersects, covered_by)

  if (!all_areas) {
    partial[lengths(covered_by) > 0] <- list(integer())
  }

  boundary_rows <- which(lengths(partial) > 0)

  split_blocks <- data.frame(
    .row = integer(),
    .area = integer(),
    .share = numeric()
  )

  if (length(boundary_rows) > 0) {
    boundary <- sf::st_sf(
      .row = boundary_rows,
      geometry = block_geometry[boundary_rows]
    )

    if (make_valid) {
      boundary <- sf::st_make_valid(boundary)
    }

    boundary_area <- as.numeric(sf::st_area(boundary))
    area_ids <- sf::st_sf(.area = seq_along(area_geometry), geometry = area_geometry)

    pieces <- suppressWarnings(sf::st_intersection(boundary, area_ids))
    piece_share <- as.numeric(sf::st_area(pieces)) /
      boundary_area[match(pieces[[".row"]], boundary[[".row"]])]

    split_blocks <- data.frame(
      .row = pieces[[".row"]],
      .area = pieces[[".area"]],
      .share = piece_share
    )

    # Keep only areas the block is in part (not those it is entirely in)
    keep <- paste(split_blocks$.row, split_blocks$.area) %in%
      paste(
        rep(seq_along(partial), lengths(partial)),
        unlist(partial, use.names = FALSE)
      )

    # A block with no area (e.g. degenerate geometry) has no share to split
    split_blocks <- split_blocks[
      keep &
        is.finite(split_blocks$.share) &
        split_blocks$.share >= min_share,
      ,
      drop = FALSE
    ]

    # Disjoint areas give shares that add to at most 1 (up to rounding)
    if (!all_areas && nrow(split_blocks) > 0) {
      total <- stats::ave(split_blocks$.share, split_blocks$.row, FUN = sum)
      split_blocks$.share <- split_blocks$.share / pmax(total, 1)
    }
  }

  out <- rbind(whole_blocks, split_blocks)
  out[[name_col]] <- area_names[out$.area]
  out[[".area"]] <- NULL
  out[order(out[[".row"]]), c(".row", name_col, ".share"), drop = FALSE]
}

#' Remove from each area the parts covered by an earlier area
#'
#' Only areas whose interiors overlap an earlier area are changed, so areas
#' that only share a boundary are left as they are.
#'
#' @param geometry A sfc of area polygons.
#' @returns A sfc the same length as `geometry`. An area entirely inside
#'   earlier areas becomes empty.
#' @noRd
make_areas_disjoint <- function(geometry) {
  # The pattern tests whether interiors overlap (planar for lon/lat data)
  overlaps <- suppressMessages(
    sf::st_relate(geometry, geometry, pattern = "2********")
  )

  original <- geometry

  for (i in seq_along(geometry)) {
    earlier <- overlaps[[i]][overlaps[[i]] < i]

    if (length(earlier) == 0) {
      next
    }

    remainder <- suppressWarnings(
      sf::st_difference(original[i], sf::st_union(original[earlier]))
    )

    # st_difference() drops an empty result
    if (length(remainder) == 0) {
      remainder <- sf::st_sfc(sf::st_polygon(), crs = sf::st_crs(geometry))
    }

    geometry[i] <- remainder
  }

  geometry
}

#' Summarise the share of each tract's weight in each area
#'
#' @param area_blocks,denominator_blocks Data frames from
#'   `assign_blocks_to_areas()`.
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

  # Each block counts for the share of it that is in the area
  area_weight <- dplyr::as_tibble(area_blocks[has_weight, , drop = FALSE])
  area_weight <- dplyr::summarise(
    area_weight,
    "{weight_col}" := sum(.data[[weight_col]] * .data[[".share"]], na.rm = TRUE),
    .by = all_of(c(geoid_col, tract_col, name_col))
  )

  tract_weight <- dplyr::summarise(
    dplyr::as_tibble(denominator_blocks),
    .tract_weight = sum(.data[[weight_col]] * .data[[".share"]], na.rm = TRUE),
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

#' Repair or flag invalid block geometry
#'
#' Invalid blocks (such as self-intersecting polygons) can give wrong areas,
#' intersections, and points, so their weights can be too low or too high.
#' With `make_valid = TRUE` only the invalid blocks are repaired.
#'
#' @param block_xwalk A sf object of blocks.
#' @param make_valid If `TRUE`, repair invalid blocks with
#'   [sf::st_make_valid()] and say how many. If `FALSE`, warn instead.
#' @returns `block_xwalk`, with invalid geometry repaired if `make_valid` is
#'   `TRUE`.
#' @noRd
check_block_geometry <- function(
  block_xwalk,
  make_valid = TRUE,
  call = caller_env()
) {
  is_valid <- sf::st_is_valid(block_xwalk)
  # st_is_valid() is NA for geometry it can't check (corrupt geometry)
  invalid <- is.na(is_valid) | !is_valid
  n_invalid <- sum(invalid)

  if (n_invalid == 0) {
    return(block_xwalk)
  }

  if (!make_valid) {
    cli::cli_warn(
      c(
        "{.arg block_xwalk} has {n_invalid} invalid block geometr{?y/ies}.",
        "i" = "Their weights can be too low or too high. Set {.code make_valid
        = TRUE} or repair them with {.fn sf::st_make_valid} first."
      ),
      call = call
    )
    return(block_xwalk)
  }

  cli::cli_inform(
    "Repairing {n_invalid} invalid block geometr{?y/ies} in {.arg block_xwalk}
    with {.fn sf::st_make_valid}."
  )

  geometry <- sf::st_geometry(block_xwalk)
  geometry[invalid] <- sf::st_make_valid(geometry[invalid])
  sf::st_geometry(block_xwalk) <- geometry

  block_xwalk
}
