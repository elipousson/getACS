#' Assess which Census geography to interpolate ACS data from
#'
#' @description
#' `assess_area_xwalk()` measures how much of each area in `area` would come
#' from partial counties, tracts, or block groups if ACS data were interpolated
#' to it with [make_area_xwalk()] and [use_area_xwalk()], and recommends a
#' source geography for each area.
#'
#' Interpolation assumes that the part of a source unit inside an area has the
#' same mix (income, tenure, age) as the whole unit. That assumption is not
#' needed for whole units: block groups add up to tracts and tracts add up to
#' counties, so an area made of whole units gets the published estimate from
#' any source. The assumption matters for partial units, and the error it
#' causes (allocation error) grows with the share of the area that comes from
#' them. That share, `exposure`, is what this function reports. It depends on
#' how the area's boundaries line up with Census boundaries, not on the size of
#' the area: an area built from whole tracts has an exposure of 0 for tracts
#' however small it is.
#'
#' The recommendation is the coarsest geography whose exposure is at most
#' `max_exposure`, because coarser geographies publish more tables and years
#' and have smaller margins of error. If no geography meets it, the finest
#' geography is recommended. Finer sources still reduce allocation error but
#' expect larger errors for these areas, which are not reflected in the margins
#' of error from [use_area_xwalk()] unless `moe_scale = "sqrt_weight"`.
#'
#' Exposure measures how much an estimate relies on the allocation
#' assumption, not how wrong the assumption is. That depends on how much the
#' source units differ inside. For example, in Baltimore City, the medians for
#' areas made of whole block groups but partial tracts differed from the
#' tract-based medians by a median of 6 to 8% and by about a third at the 90th
#' percentile.
#'
#' @inheritParams make_area_xwalk
#' @param weight_col Column in `block_xwalk` to weight blocks by, such as
#'   "HOUSING20" (default) for tables of households or housing units or "POP20"
#'   for tables of people. Blocks with a missing or zero weight are ignored.
#' @param block_col Column in `block_xwalk` with the 15-character block GEOID
#'   (default "GEOID20"). The first 5, 11, and 12 characters identify the
#'   county, tract, and block group.
#' @param geography Census geographies to assess. One or more of "county",
#'   "tract", and "block group" (all by default).
#' @param whole_share Share (0 to 1) of a source unit's weight that must be
#'   inside an area for the unit to count as whole. Defaults to 0.99, so units
#'   with only slivers outside the area are treated as whole.
#' @param max_exposure Largest exposure (0 to 1) at which a geography is
#'   recommended over finer ones. Defaults to 0.05.
#' @param table Optional ACS table IDs (such as "B19001"). If supplied,
#'   geographies smaller than the smallest one published for every table in the
#'   5-year ACS for `acs_year` are not recommended. Availability comes from
#'   [tidycensus::acs5_geography] (2011 and later; block groups from 2013).
#' @param acs_year Last year of the 5-year ACS, required if `table` is
#'   supplied.
#' @returns A tibble with one row for each area and geography, with columns:
#'   - The `name_col` column and `geography`.
#'   - `weight`: the weight in the area (from `weight_col`).
#'   - `n_units` and `n_partial`: the number of source units the area takes
#'     weight from, and how many of them are partial (less than `whole_share`
#'     of the unit is inside the area).
#'   - `exposure`: the share of the area's weight that comes from partial
#'     units (0 to 1).
#'   - `unit_share`: the average share of each source unit inside the area,
#'     weighted by the weight the area takes from it.
#'   - `available`: whether the geography is published for `table` (`TRUE` if
#'     `table` is `NULL`).
#'   - `recommended`: `TRUE` for one geography for each area.
#' @seealso [make_area_xwalk()], [use_area_xwalk()]
#' @examples
#' # Four blocks in a row, two in each block group of one tract
#' square <- function(x0) {
#'   sf::st_polygon(list(rbind(
#'     c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0)
#'   )))
#' }
#' blocks <- sf::st_sf(
#'   GEOID20 = c(
#'     "245100001001000", "245100001001001",
#'     "245100001002000", "245100001002001"
#'   ),
#'   HOUSING20 = 10,
#'   geometry = sf::st_sfc(lapply(0:3, square), crs = 2804)
#' )
#' area <- sf::st_sf(
#'   NAME = "First block group",
#'   geometry = sf::st_sfc(
#'     sf::st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 1), c(0, 1), c(0, 0)))),
#'     crs = 2804
#'   )
#' )
#'
#' assess_area_xwalk(area, block_xwalk = blocks)
#' @export
assess_area_xwalk <- function(
  area,
  block_xwalk = NULL,
  state = NULL,
  county = NULL,
  year = 2020,
  name_col = "NAME",
  weight_col = "HOUSING20",
  block_col = "GEOID20",
  geography = c("county", "tract", "block group"),
  placement = c("split", "surface", "centroid"),
  min_block_share = 0.01,
  whole_share = 0.99,
  max_exposure = 0.05,
  table = NULL,
  acs_year = NULL,
  crs = NULL,
  make_valid = TRUE,
  ...
) {
  check_sf(area)
  check_string(name_col, allow_empty = FALSE)
  check_string(weight_col, allow_empty = FALSE)
  check_string(block_col, allow_empty = FALSE)
  geography <- arg_match(geography, multiple = TRUE)
  placement <- arg_match(placement)
  check_number_decimal(min_block_share, min = 0, max = 1)
  check_number_decimal(whole_share, min = 0, max = 1)
  check_number_decimal(max_exposure, min = 0, max = 1)
  check_character(table, allow_null = TRUE)

  if (!has_name(area, name_col)) {
    cli_abort(
      "{.arg area} is missing the supplied {.arg name_col}: {.val {name_col}}"
    )
  }

  # Coarsest first: the recommendation is the first geography that passes
  geography <- intersect(c("county", "tract", "block group"), geography)
  available <- acs_table_geography_available(geography, table, acs_year)

  block_xwalk <- block_xwalk %||%
    make_block_xwalk(state = state, county = county, year = year, ...)

  check_sf(block_xwalk)
  check_has_name(block_xwalk, c(block_col, weight_col))

  block_id <- as.character(block_xwalk[[block_col]])
  if (!all(nchar(block_id) == 15, na.rm = TRUE) || anyNA(block_id)) {
    cli_abort(
      "{.arg block_col} must be a 15-character block GEOID for every block in
      {.arg block_xwalk}."
    )
  }

  if (make_valid) {
    area <- sf::st_make_valid(area)
  }

  if (!is.null(crs)) {
    area <- sf::st_transform(area, crs = crs)
  }

  block_xwalk <- sf::st_transform(block_xwalk, crs = sf::st_crs(area))

  # Each area is assessed on its own, so overlapping areas are fine
  if (anyDuplicated(area[[name_col]]) > 0) {
    area <- dissolve_area_by_name(area, name_col = name_col)
  }

  weight <- block_xwalk[[weight_col]]
  block_xwalk <- block_xwalk[!is.na(weight) & weight > 0, , drop = FALSE]

  blocks <- sf::st_sf(
    .block = as.character(block_xwalk[[block_col]]),
    .weight = block_xwalk[[weight_col]],
    geometry = sf::st_geometry(block_xwalk)
  )

  assignment <- assign_blocks_to_areas(
    blocks,
    area,
    name_col = name_col,
    placement = placement,
    min_share = min_block_share,
    all_areas = TRUE,
    coverage = TRUE,
    make_valid = make_valid
  )

  area_blocks <- dplyr::as_tibble(assignment[["area_blocks"]])
  area_blocks[[".area_weight"]] <- area_blocks[[".weight"]] *
    area_blocks[[".share"]]

  blocks <- sf::st_drop_geometry(blocks)
  nchar_unit <- c("county" = 5, "tract" = 11, "block group" = 12)

  assessment <- with_purrr_parent_error(
    purrr::map(
      geography,
      \(geo) {
        n <- nchar_unit[[geo]]
        # Weight of each whole unit, from every block in block_xwalk
        unit_weight <- tapply(
          blocks[[".weight"]],
          substr(blocks[[".block"]], 1, n),
          sum
        )

        area_units <- dplyr::summarise(
          dplyr::mutate(area_blocks, .unit = substr(.data[[".block"]], 1, n)),
          .area_weight = sum(.data[[".area_weight"]]),
          .by = all_of(c(name_col, ".unit"))
        )

        area_units[[".unit_share"]] <- pmin(
          area_units[[".area_weight"]] /
            unname(unit_weight[area_units[[".unit"]]]),
          1
        )
        area_units[[".partial"]] <- area_units[[".unit_share"]] < whole_share

        area_units <- dplyr::summarise(
          area_units,
          weight = sum(.data[[".area_weight"]]),
          n_units = dplyr::n(),
          n_partial = sum(.data[[".partial"]]),
          exposure = sum(.data[[".area_weight"]][.data[[".partial"]]]) /
            sum(.data[[".area_weight"]]),
          unit_share = sum(.data[[".area_weight"]] * .data[[".unit_share"]]) /
            sum(.data[[".area_weight"]]),
          .by = all_of(name_col)
        )

        area_units[["geography"]] <- geo
        area_units[["available"]] <- available[[geo]]
        area_units
      }
    )
  )

  assessment <- purrr::list_rbind(assessment)
  assessment <- dplyr::relocate(
    assessment,
    "geography",
    .after = all_of(name_col)
  )

  # Areas with no weight have no rows; keep them so every area is reported
  missing_areas <- setdiff(area[[name_col]], assessment[[name_col]])
  if (length(missing_areas) > 0) {
    cli::cli_warn(
      "{length(missing_areas)} area{?s} in {.arg area} ha{?s/ve} no
      {.field {weight_col}} weight and {?is/are} left out:
      {.val {missing_areas}}"
    )
  }

  assessment[["recommended"]] <- recommend_area_source(
    assessment,
    name_col = name_col,
    max_exposure = max_exposure
  )

  # Order areas as in `area` and geographies from coarsest to finest
  assessment[
    order(
      match(assessment[[name_col]], area[[name_col]]),
      match(assessment[["geography"]], geography)
    ),
    ,
    drop = FALSE
  ]
}

#' Pick one source geography for each area
#'
#' Rows must be ordered from coarsest to finest geography within each area.
#' @returns A logical vector, `TRUE` for the recommended row of each area.
#' @noRd
recommend_area_source <- function(assessment, name_col, max_exposure) {
  rank <- match(assessment[["geography"]], c("county", "tract", "block group"))
  rows <- split(seq_len(nrow(assessment)), assessment[[name_col]])
  recommended <- rep(FALSE, nrow(assessment))

  for (i in rows) {
    i <- i[assessment[["available"]][i]]
    if (length(i) == 0) {
      next
    }
    i <- i[order(rank[i])]
    passes <- i[assessment[["exposure"]][i] <= max_exposure]
    # The coarsest geography that passes, or else the finest available
    pick <- if (length(passes) > 0) passes[[1]] else i[[length(i)]]
    recommended[pick] <- TRUE
  }

  recommended
}

#' Check which geographies are published for ACS tables
#'
#' @returns A named logical vector, one value for each geography.
#' @noRd
acs_table_geography_available <- function(
  geography,
  table = NULL,
  acs_year = NULL,
  call = caller_env()
) {
  available <- rlang::set_names(rep(TRUE, length(geography)), geography)

  if (is.null(table)) {
    return(available)
  }

  check_number_whole(acs_year, call = call)

  levels <- c("block group", "tract", "county", "state", "us")
  lookup <- tidycensus::acs5_geography
  lookup <- lookup[lookup[["year"]] == acs_year, , drop = FALSE]

  if (nrow(lookup) == 0) {
    cli::cli_abort(
      c(
        "Geography availability is not known for {.arg acs_year} {acs_year}.",
        "i" = "{.code tidycensus::acs5_geography} covers
          {min(tidycensus::acs5_geography$year)} to
          {max(tidycensus::acs5_geography$year)}."
      ),
      call = call
    )
  }

  smallest <- lookup[["geography"]][match(table, lookup[["table"]])]

  if (anyNA(smallest)) {
    cli::cli_abort(
      "{.arg table} {.val {table[is.na(smallest)]}} {?is/are} not in the
      {acs_year} 5-year ACS.",
      call = call
    )
  }

  # The smallest geography published for every table
  smallest <- levels[max(match(smallest, levels))]

  if (match(smallest, levels) > match("county", levels)) {
    cli::cli_warn(
      "{.arg table} is not published for counties or smaller geographies in
      {acs_year}, so no geography is recommended.",
      call = call
    )
  }

  available[] <- match(geography, levels) >= match(smallest, levels)
  available
}
