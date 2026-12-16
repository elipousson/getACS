#' Make crosswalk data for U.S. Census blocks and tracts
#'
#' [make_block_xwalk()] joined U.S. Census blocks data from [tigris::blocks()]
#' to a data frame from [tigris::tracts()] to provide a crosswalk between both
#' geographies. If `year = 2020`, the suffix parameter is not used. If year is
#' any other year than 2020, the by parameter must be changed from the default
#' value of `c("TRACTCE20" = "TRACTCE")`. 2020 is also the only year where
#' [tigris::blocks()] includes the population and household count data required
#' to use this crosswalk data frame with [make_area_xwalk()].
#'
#' @inheritParams tigris::blocks
#' @param area A sf object. Required if `type` is  "block-to-area-join or
#' "block-to-area-intersection".
#' @param by Specification of join variables in the format of c("block column
#'   name for tract" = "tract column name"). Passed to [dplyr::left_join()].
#' @param suffix Suffixes added to the output to disambiguate column names from
#'   the block and tract data. Unused for 2020 data.
#' @param type One of three types of `"block-to-tract"`, `"block-to-area-join"`, or `"block-to-area-intersection"`
#' @param keep_zipped_shapefile Passed to [tigris::blocks()] and
#'   [tigris::tracts()] to keep and re-use the zipped shapefile.
#' @param crs Coordinate reference system to return.
#' @param ... Additional parameters passed to [tigris::blocks()] and
#'   [tigris::tracts()].
#' @inheritParams sf::st_join
#' @export
#' @importFrom cli cli_progress_step
#' @importFrom tigris blocks tracts
#' @importFrom dplyr left_join
#' @importFrom sf st_drop_geometry st_make_valid st_crs st_transform
make_block_xwalk <- function(
  state,
  county = NULL,
  year = 2020,
  area = NULL,
  type = c(
    "block-to-tract",
    "block-to-area-join",
    "block-to-area-intersection"
  ),
  by = c("TRACTCE20" = "TRACTCE"),
  suffix = c("_block", "_tract"),
  crs = NULL,
  join = sf::st_intersects,
  left = TRUE,
  largest = FALSE,
  keep_zipped_shapefile = TRUE,
  ...
) {
  cli::cli_progress_step(
    "Downloading blocks"
  )

  block_sf <- tigris::blocks(
    state = state,
    county = county,
    year = year,
    keep_zipped_shapefile = keep_zipped_shapefile,
    ...
  )

  type <- arg_match(type)

  if (type == "block-to-tract") {
    cli::cli_progress_step(
      "Downloading tracts"
    )

    tract_sf <- tigris::tracts(
      state = state,
      county = county,
      year = year,
      keep_zipped_shapefile = keep_zipped_shapefile,
      ...
    )

    block_xwalk <- dplyr::left_join(
      x = block_sf,
      y = sf::st_drop_geometry(tract_sf),
      by = by,
      suffix = suffix
    )
  } else {
    check_sf(area)
    area <- sf::st_transform(area, sf::st_crs(block_sf))

    if (identical(suffix, c("_block", "_tract"))) {
      cli::cli_alert_info(
        'Replacing default suffix with {.str {c("_block", "_area")}}'
      )
      suffix <- c("_block", "_area")
    }

    if (type == "block-to-area-intersection") {
      block_xwalk <- sf::st_intersection(
        block_xwalk,
        area
      )

      block_xwalk <- block_xwalk |>
        dplyr::mutate(
          area_size = sf::st_area(geometry)
        ) |>
        dplyr::summarise(
          .by = dplyr::all_of(names(block_sf))
        )
    } else {
      block_xwalk <- sf::st_join(
        x = block_sf,
        y = area,
        join = join,
        suffix = suffix,
        left = left,
        largest = largest
      )
    }
  }

  block_xwalk <- sf::st_make_valid(block_xwalk)

  if (is.null(crs)) {
    return(block_xwalk)
  }

  sf::st_transform(block_xwalk, crs = sf::st_crs(crs))
}

#' Make and use crosswalk data based on U.S. Census block-level weights for U.S.
#' Census tracts and non-Census geographic areas
#'
#' `make_area_xwalk()` creates a crosswalk data frame based on the `weight_col`
#' parameter (if `year = 2020`, use "POP20" for population, "HOUSING20" for
#' households, or "ALAND20" for land area). Using this function with other
#' years, requires users to add population data to the block_xwalk as the
#' [tigris::blocks()] function only includes population and household count data
#' for the 2020 year. Blocks entirely inside an area are assigned to it. By
#' default (`placement = "split"`), a block that crosses an area boundary is
#' split between the areas by the share of the block's area in each, which
#' assumes its weight is spread evenly over the block. By default, the function
#' errors if more than slivers of `area` overlap (see `overlap` and
#' `overlap_tolerance`).
#'
#' @inheritParams make_block_xwalk
#' @param area A sf object with an arbitrary geography overlapping with the
#'   block_xwalk. Required. If area only partly overlaps with block_xwalk,
#'   coverage should be set to `TRUE` (default).
#' @param block_xwalk Block-tract crosswalk sf object. If `NULL`, state is
#'   required to create a crosswalk using [make_block_xwalk()]
#' @param weight_col Column name or names in input block_xwalk to use for
#'   weighting. Generated weight_col used by [use_area_xwalk()] should be the
#'   same as the weight_col for [make_area_xwalk()] but include the "perc_"
#'   prefix. Defaults to "HOUSING20" for [make_block_xwalk()] and
#'   "perc_HOUSING20" for [use_area_xwalk()]. In [use_area_xwalk()], a named
#'   character vector such as `c(housing = "perc_HOUSING20", population =
#'   "perc_POP20")` chooses the weight for each variable from the universe of
#'   its table (see [acs_universe_weights()]). The data must have a `universe`
#'   column and the output has a `weight` column with the name of the weight.
#' @param name_col Name column in area.
#' @param geoid_col,tract_col GeoID for Census tract and Census tract ID column
#'   in block_xwalk
#' @param digits Digits to use for the share of each tract's weight (default 5).
#'   Rounding to fewer digits can set small shares to 0 or distort them by a
#'   large proportion, and shares then no longer sum to 1 within a tract.
#'   In [use_area_xwalk()], `digits` rounds the estimates and margins of error
#'   after any percentages are calculated, so percentages are based on the
#'   unrounded weighted sums.
#' @param coverage If `TRUE` (default), the share of each tract's weight is
#'   calculated using all blocks in the tract, including blocks outside every
#'   feature in `area`. Use this when `area` does not cover the full extent of
#'   `block_xwalk` so the shares reflect the part of the tract inside `area`. If
#'   `FALSE`, only the part of each block inside `area` is used so shares add to
#'   1 for every tract in `area`. `coverage` can also be a `sf` or `sfc` object. Blocks
#'   inside `area` or inside this geometry are used, which may be useful in some
#'   limited cases.
#' @param erase If `TRUE`, apply [tigris::erase_water()] to input area and
#'   block_xwalk before joining. Defaults to `FALSE`. If `erase` is a sf object,
#'   the geometry of the input sf is erased from area and block_xwalk. This
#'   option is intended to support erasing open space or other non-developed
#'   land as well as water areas.
#' @param placement String with the method used to place each block in `area`:
#'   "split" (default), "surface", or "centroid". "split" gives a block that
#'   crosses an area boundary to each area in proportion to the share of the
#'   block's area inside it. "surface" and "centroid" give each block entirely
#'   to the area containing its point ([sf::st_point_on_surface()], a point
#'   guaranteed to be inside the block, or [sf::st_centroid()]), which is faster
#'   but gives the whole weight of a boundary block to one area. "largest",
#'   which assigned each block to the area with the largest overlap, is
#'   deprecated and uses "split", which divides a boundary block by area
#'   share instead.
#' @param min_block_share Smallest share of a block (0 to 1) to assign to an
#'   area when `placement = "split"`. Smaller shares are dropped as slivers.
#'   Defaults to 0.01.
#' @inheritParams tigris::erase_water
#' @param keep_geometry If `TRUE`, area_xwalk is a sf object with the same
#'   geometry as the input area. Defaults to `FALSE`.
#' @param crs Coordinate reference system to use for input data. Recommended to
#'   set to a projected CRS if input area data is in a geographic CRS.
#' @param make_valid Default `TRUE`. If `TRUE`, apply [sf::st_make_valid()] to
#'   the input area geometry, to any sf or sfc object passed to the `erase`
#'   parameter, and to invalid blocks in `block_xwalk` (with a message giving
#'   the number repaired). Invalid blocks can give wrong areas and
#'   intersections, so their weights can be too low or too high. If `FALSE`,
#'   invalid blocks are left as they are with a warning. If repairing has any
#'   unexpected results, set `make_valid = FALSE` and prepare any invalid
#'   geometry before passing to this function.
#' @param overlap One of "error" (default), "warn", "ignore", or "all". If more
#'   than `overlap_tolerance` of the total area is covered by more than one
#'   feature in `area`, "error" and "warn" report the overlap and "ignore"
#'   assigns each block (or, with `placement = "split"`, each part of a block)
#'   to the first area containing it. With "warn" or "ignore" the estimates for
#'   later overlapping areas are too low. "all" assigns each block
#'   to every area containing it (with the share of the block in each area if
#'   `placement = "split"`), so the estimates for each area are valid but must
#'   not be summed across areas. The result has an "area_overlap"
#'   attribute with the overlap measurements. Features with the same `name_col`
#'   value are dissolved first so duplicates are never counted as overlaps.
#' @param overlap_tolerance Share of the total area (0 to 1) that may be covered
#'   by more than one feature before `overlap` applies. Defaults to 0.001 so
#'   boundary slivers are ignored.
#' @param min_weight_share Optional share (0 to 1) of the total block weight
#'   that must be assigned to `area`, for example `0.99` when `area` covers the
#'   whole extent of `block_xwalk` (such as planning districts covering a
#'   city). If `NULL` (default), no check is done. If any `weight_col` falls
#'   short, the function errors: a lower share means area was lost, for example
#'   to invalid geometry, and every estimate would be too low without any other
#'   warning. Shares just under 1 are expected with `placement = "split"`
#'   because pieces smaller than `min_block_share` are dropped. Don't use it
#'   when `area` covers only part of `block_xwalk`. With `overlap = "all"`,
#'   blocks in more than one area are counted in each, so lost area can be
#'   hidden.
#' @param ... Passed to [make_block_xwalk()].
#' @inheritParams rlang::args_error_context
#' @returns A tibble or a sf object.
#' @seealso [tidycensus::interpolate_pw()], `areal::aw_interpolate()`
#' @export
#' @importFrom dplyr select filter group_by summarise across mutate ungroup
#'   left_join
#' @importFrom tigris erase_water
#' @importFrom cli cli_progress_step
#' @importFrom vctrs vec_rbind
#' @importFrom sf st_make_valid st_as_sf st_transform st_crs st_join
#'   st_drop_geometry
make_area_xwalk <- function(
  area,
  block_xwalk = NULL,
  state = NULL,
  county = NULL,
  year = 2020,
  name_col = "NAME",
  weight_col = "HOUSING20",
  geoid_col = "GEOID",
  tract_col = "TRACTCE20",
  by = c("TRACTCE20" = "TRACTCE"),
  suffix = c("_block", "_tract"),
  placement = c("split", "surface", "centroid"),
  min_block_share = 0.01,
  digits = 5,
  extensive = TRUE,
  coverage = TRUE,
  erase = FALSE,
  area_threshold = 0.75,
  keep_geometry = FALSE,
  crs = NULL,
  make_valid = TRUE,
  overlap = c("error", "warn", "ignore", "all"),
  overlap_tolerance = 0.001,
  min_weight_share = NULL,
  ...
) {
  check_string(name_col, allow_empty = FALSE)
  check_string(tract_col, allow_empty = FALSE)
  check_character(weight_col)
  check_character(by)
  check_sf(area)

  if (identical(placement, "largest")) {
    lifecycle::deprecate_warn(
      when = "0.1.1.9004",
      what = I("`placement = \"largest\"`"),
      details = "Blocks that cross an area boundary are now split between the
        areas by area share. Using `placement = \"split\"`."
    )
    placement <- "split"
  }

  placement <- arg_match(placement)
  overlap <- arg_match(overlap)
  check_number_decimal(min_block_share, min = 0, max = 1)
  check_number_decimal(min_weight_share, min = 0, max = 1, allow_null = TRUE)

  if (!has_name(area, name_col)) {
    cli_abort(
      "{.arg area} is missing the supplied {.arg name_col}: {.val {name_col}}"
    )
  }

  block_xwalk <- block_xwalk %||%
    make_block_xwalk(
      state = state,
      county = county,
      year = year,
      by = by,
      suffix = suffix,
      ...
    )

  check_sf(block_xwalk)

  if (make_valid) {
    area <- sf::st_make_valid(area)
  }

  if (!is.null(crs)) {
    area <- sf::st_transform(area, crs = crs)
  }

  block_xwalk <- sf::st_transform(block_xwalk, crs = sf::st_crs(area))

  overlap_result <- check_area_overlap(
    area,
    name_col = name_col,
    overlap = overlap,
    overlap_tolerance = overlap_tolerance
  )

  # Features with the same name are one area (e.g. a layer that repeats a
  # feature), so blocks are never assigned to the same area twice
  if (anyDuplicated(area[[name_col]]) > 0) {
    area <- dissolve_area_by_name(area, name_col = name_col)
  }

  # Check if the geometry of area and block_xwalk intersects
  if (is_empty(unlist(sf::st_intersects(area, block_xwalk)))) {
    cli::cli_abort(
      "{.arg area} and {.arg block_xwalk} must intersect."
    )
  }

  if (keep_geometry) {
    area_geometry <- dplyr::select(area, all_of(name_col))
  }

  # Optionally erase water area or provided sf/sfc geometry from area and block_xwalk
  if (is_true(erase) || inherits_any(erase, c("sfc", "sf"))) {
    what <- "geometry"
    if (is_true(erase)) {
      what <- "water areas"
    }

    cli::cli_progress_step("Erasing {what} from {.arg area}")

    area <- erase_input_sf(
      area,
      erase = erase,
      area_threshold = area_threshold,
      year = year,
      make_valid = make_valid
    )

    cli::cli_progress_step("Erasing {what} from {.arg block_xwalk}")

    block_xwalk <- erase_input_sf(
      block_xwalk,
      erase = erase,
      area_threshold = area_threshold,
      year = year,
      make_valid = make_valid
    )
  }

  cli::cli_progress_step("Assigning blocks in {.arg block_xwalk} to {.arg area}")

  block_assignment <- assign_blocks_to_areas(
    block_xwalk,
    area,
    name_col = name_col,
    placement = placement,
    min_share = min_block_share,
    all_areas = overlap == "all",
    coverage = coverage,
    make_valid = make_valid
  )

  # Loop over weight_col values
  area_xwalk_list <- with_purrr_parent_error(
    purrr::map(
      weight_col,
      \(wcol) {
        cli::cli_progress_step(
          "Summarizing {wcol} by {tract_col} and {name_col}"
        )

        summarise_area_weight(
          area_blocks = block_assignment$area_blocks,
          denominator_blocks = block_assignment$denominator_blocks,
          name_col = name_col,
          weight_col = wcol,
          geoid_col = geoid_col,
          tract_col = tract_col,
          digits = digits
        )
      }
    )
  )

  if (length(area_xwalk_list) > 1) {
    # Join by id columns to flatten list back into a data frame
    area_xwalk <- purrr::reduce(
      area_xwalk_list,
      \(x, y) {
        dplyr::full_join(
          x,
          y,
          by = c(geoid_col, tract_col, name_col)
        )
      }
    )
  } else {
    # Extract area_xwalk if area_xwalk_list is a single element list
    area_xwalk <- area_xwalk_list[[1]]
  }

  # A tract and area with one weight but not another (e.g. population but no
  # housing) is missing from the other weight's table so the join leaves `NA`.
  # That is a zero weight: an `NA` weight is not recognized as zero when using
  # the crosswalk.
  weight_cols <- c(weight_col, paste0("perc_", weight_col))
  area_xwalk[weight_cols] <- lapply(
    area_xwalk[weight_cols],
    function(x) dplyr::coalesce(x, 0)
  )

  if (!is.null(min_weight_share)) {
    check_area_weight_share(
      area_xwalk,
      block_xwalk,
      weight_col = weight_col,
      min_weight_share = min_weight_share
    )
  }

  # Join area_geometry geometry to area
  if (keep_geometry) {
    area_xwalk <- dplyr::left_join(area_xwalk, area_geometry, by = name_col)
    area_xwalk <- sf::st_as_sf(area_xwalk)
  }

  if (overlap == "all" && overlap_result$overlap_share > overlap_tolerance) {
    cli::cli_inform(
      c(
        "!" = "Areas overlap so blocks in more than one area are counted in
          each.",
        "i" = "Estimates for each area are valid on their own but must not be
          summed across areas."
      )
    )

    attr(area_xwalk, "area_overlap") <- overlap_result
  }

  area_xwalk
}

#' Check that the areas are assigned enough of the block weight
#'
#' Compares the weight assigned to the areas (the sum of `weight_col` in the
#' crosswalk) to the total weight of the blocks. Two sums, so the check has no
#' noticeable cost.
#'
#' @param area_xwalk,block_xwalk The crosswalk and the blocks used to make it.
#' @returns Invisibly, a named numeric vector with the share for each weight.
#' @noRd
check_area_weight_share <- function(
  area_xwalk,
  block_xwalk,
  weight_col = "HOUSING20",
  min_weight_share = 0.99,
  call = caller_env()
) {
  share <- vapply(
    weight_col,
    function(wcol) {
      sum(area_xwalk[[wcol]], na.rm = TRUE) /
        sum(block_xwalk[[wcol]], na.rm = TRUE)
    },
    numeric(1)
  )

  short <- !is.finite(share) | share < min_weight_share

  if (any(short)) {
    short_share <- set_names(
      paste0(
        "{.field ", weight_col[short], "}: ",
        round(100 * share[short], 2), "%"
      ),
      rep("x", sum(short))
    )

    cli_abort(
      c(
        "{.arg area} is assigned less than {100 * min_weight_share}% of the
        block weight.",
        short_share,
        "i" = "Check for invalid or missing geometry in {.arg area} (see
        {.arg make_valid}) or set {.code min_weight_share = NULL} if
        {.arg area} covers only part of {.arg block_xwalk}."
      ),
      call = call
    )
  }

  invisible(share)
}

#' @noRd
erase_input_geometry <- function(input_sf, erase_sf, make_valid = TRUE) {
  if (make_valid) {
    input_sf <- sf::st_make_valid(input_sf)
    erase_sf <- sf::st_make_valid(erase_sf)
  }

  erase_sf <- sf::st_transform(erase_sf, crs = sf::st_crs(input_sf))

  output_sf <- sf::st_difference(
    input_sf,
    sf::st_union(erase_sf)
  )

  if (make_valid) {
    output_sf <- sf::st_make_valid(output_sf)
  }

  output_sf
}

#' @noRd
erase_input_sf <- function(
  input_sf,
  area_threshold = 0.75,
  year = NULL,
  erase = FALSE,
  make_valid = TRUE,
  call = caller_env()
) {
  if (inherits_any(erase, c("sf", "sfc"))) {
    input_sf <- erase_input_geometry(
      input_sf = input_sf,
      erase_sf = erase,
      make_valid = make_valid
    )

    return(input_sf)
  }

  check_logical(erase, call = call)

  if (!erase) {
    return(input_sf)
  }

  suppressMessages(
    tigris::erase_water(
      input_sf,
      area_threshold = area_threshold,
      year = year
    )
  )
}

#' @details Using an area crosswalk
#'
#' After creating an area crosswalk with [make_area_xwalk()], you can pass the
#' crosswalk to [use_area_xwalk()] along with a data frame from
#' [tidycensus::get_acs()] or [get_acs_tables()]. At a minimum, the data must
#' have a column with the same name as geoid_col along with columns named
#' "variable", "estimate", and "moe".
#'
#' Please note that this approach to aggregation does *not* work well if your
#' data contains "jam" values, e.g. the substitution of 0 for "1939 or older"
#' for the Median Year Built variable. Ideally, the weight used for aggregation
#' should be based on household counts when aggregating a household-level
#' variable and population counts when aggregating a individual-level variable.
#'
#' @section Percentages:
#'
#' With `perc = TRUE`, percentages and their margins of error are calculated
#' with [join_acs_percent()] from the unrounded weighted sums, before the
#' estimates are rounded to `digits`. Where the denominator rounds to 0 (an
#' area with only a tiny share of a tract, such as a park or an industrial
#' area), the percentage and its margin of error are `NA`: a percentage of a
#' fraction of a person can't be checked against the rounded estimates and is
#' not meaningful.
#'
#' @section Margins of error:
#'
#' Aggregated estimates are weighted sums of the tract estimates. Margins of
#' error follow the Census Bureau's method for aggregated counts: the square
#' root of the sum of the squared margins of error (formula 1 in Chapter 8 of
#' the ACS General Handbook, U.S. Census Bureau 2020). When several component
#' estimates are zero, only the largest margin of error among them is included
#' once (see [tidycensus::moe_sum()]). Tract estimates with a zero or missing
#' weight do not contribute.
#'
#' `moe_scale` sets what each tract's margin of error is multiplied by before
#' they are combined. The ACS handbook and worked examples do not address
#' tracts that are only partly within an area, so none of the options is a
#' Census Bureau method:
#'
#' - `"weight"` (default): the tract's weight (the share of the tract assigned
#'   to the area). The standard error of a constant multiple of an estimate is
#'   the constant times the standard error, so this is the sampling error of
#'   the weighted estimate. It is the approach for split tracts in the Civic
#'   Data Atlas methods and the catchmentACS package (see references). It
#'   treats the weights as exact, so it leaves out allocation error: the
#'   difference between a share of the tract estimate and the true value for
#'   the part of the tract in the area (the area's population is not a random
#'   share of the tract's). For small shares of tracts this understates the
#'   error.
#' - `"sqrt_weight"`: the square root of the weight. For a direct estimate from
#'   the share of the sample in part of a tract, the variance is about the
#'   share times the tract's variance (domain estimation), so the margin of
#'   error is about the square root of the share times the tract's. Used here
#'   as an empirical approximation of sampling plus allocation error, checked
#'   against block groups interpolated from tracts in Baltimore City,
#'   Philadelphia, and Richmond, Virginia (7 tables, 2015 and 2024 5-year
#'   estimates). The margin of error implied by the difference from the
#'   published block group estimates was 1.1 to 2.5 times the `"weight"`
#'   margin of error, rising as the block group's share of the tract falls.
#'   The `"sqrt_weight"` margin of error, 1 to 2.5 times, was within about 20%
#'   of it for every range of shares in all three places, sometimes above and
#'   sometimes below (below in every range in Baltimore). This was checked for single parts of tracts: for areas made of
#'   parts of several tracts, allocation errors partly cancel and it is likely
#'   conservative.
#' - `"none"`: each tract's full margin of error, as if the whole tract were in
#'   the area. Conservative: in the same check it was about 6 times the
#'   `"weight"` margin of error for block groups with less than 20% of a
#'   tract, 2.4 to 3 times the implied margin of error.
#'
#' For tracts entirely within an area (weight 1) all three are the same.
#'
#' With `extensive = FALSE` (weighted means, e.g. of tract medians) the margin
#' of error is `NA`, with a message. A weighted mean of medians is not a median of the
#' combined area, and the Census Bureau does not provide a formula for the
#' margin of error of an aggregated median. Approximating the median of a
#' combined area from the counts in each bin of the underlying table, as the
#' Python library census-data-aggregator does (see references), is a better
#' approach than a weighted mean of medians.
#'
#' The formula is an approximation that treats the tract estimates as
#' independent. It ignores covariance between estimates and may over- or
#' underestimate the true margin of error. The Variance Replicate Tables
#' described in the handbook are the Census Bureau's method for including
#' covariance.
#'
#' @references
#' U.S. Census Bureau (2020). *Understanding and Using American Community
#' Survey Data: What All Data Users Need to Know*. Chapter 8, "Calculating
#' Measures of Error for Derived Estimates," pp. 59-67.
#' <https://www.census.gov/content/dam/Census/library/publications/2020/acs/acs_general_handbook_2020_ch08.pdf>
#'
#' U.S. Census Bureau (2019). *Worked Examples for Approximating Standard
#' Errors Using American Community Survey Data*.
#' <https://www2.census.gov/programs-surveys/acs/tech_docs/accuracy/2019_ACS_Accuracy_Document_Worked_Examples.pdf>
#'
#' Civic Data Atlas. "MOE computation" (scaling the margin of error of split
#' tracts by their weight). <https://civicdataatlas.org/moe-computation>
#'
#' catchmentACS. "MOE propagation" (margin of error of weighted sums of tract
#' estimates).
#' <https://joonho112.github.io/catchmentACS/articles/theory-moe-propagation.html>
#'
#' L.A. Times Data Desk. census-data-aggregator (approximating medians and
#' other measures from aggregated census data).
#' <https://github.com/datadesk/census-data-aggregator>
#'
#' @param area_xwalk A area crosswalk data frame created with
#'   [make_area_xwalk()]. Required for [use_area_xwalk()].
#' @param geography A character string used as general description for area
#'   geography type. Defaults to "area" but typical values could include
#'   "neighborhood", "planning district", or "service area".
#' @param value_col,moe_col Value and margin of error column names (defaults to
#'   "estimate" and "moe").
#' @param extensive If `TRUE` (default) calculate new estimate values as
#'   weighted sums and re-calculate margin of error with
#'   [tidycensus::moe_sum()]. If `FALSE`, calculate new estimate values as
#'   weighted means (appropriate for ACS median variables) and drop the margin
#'   of error. `perc` is also always set to `FALSE` if extensive is `FALSE`.
#'   `extensive` can also be a logical vector with one value for each row of
#'   `data` or a function that takes `data` and returns one, to combine
#'   variables that can be summed (counts) and variables that can't (medians,
#'   averages) in the same data. With the default `TRUE`, the function warns if
#'   the table title of any variable starts with "Median", "Average", "Mean",
#'   "Per capita", or "Gini".
#' @param universe_weights Data frame with the `universe` of each table and the
#'   `weight` to use for it. Only used if `weight_col` is named. Defaults to
#'   [acs_universe_weights()].
#' @param moe_scale What to multiply each tract's margin of error by before
#'   combining margins of error with `extensive = TRUE`: `"weight"` (default),
#'   the tract's weight (`weight_col`); `"sqrt_weight"`, the square root of the
#'   weight; or `"none"`, to use each tract's full margin of error. See the
#'   "Margins of error" section. `weight_col` must be a share between 0 and 1.
#' @rdname make_area_xwalk
#' @inheritParams label_acs_metadata
#' @export
#' @importFrom cli cli_progress_step
#' @importFrom dplyr select all_of left_join summarise
#' @importFrom tidycensus moe_sum
use_area_xwalk <- function(
  data,
  area_xwalk,
  geography = "area",
  name_col = "NAME",
  geoid_col = "GEOID",
  suffix = c("_area", ""),
  weight_col = "perc_HOUSING20",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  digits = 0,
  perc = TRUE,
  extensive = TRUE,
  moe_scale = c("weight", "sqrt_weight", "none"),
  reliability = FALSE,
  moe_level = 90,
  universe_weights = acs_universe_weights(),
  call = caller_env()
) {
  moe_scale <- arg_match(moe_scale, error_call = call)
  check_data_frame(data, call = call)
  check_character(weight_col, call = call)

  extensive_rows <- resolve_extensive(extensive, data, call = call)

  if (is_true(extensive)) {
    warn_summed_intensive(data, variable_col = variable_col, call = call)
  }

  if (!all(extensive_rows)) {
    cli::cli_inform(
      c(
        "Margins of error are {.val {NA}} for weighted means
        ({.code extensive = FALSE}).",
        "i" = "A weighted mean of tract medians has no valid margin of error.
        Use {.fn replace_acs_medians} to recalculate medians and their margins
        of error from binned counts."
      )
    )
  }

  weight_by_universe <- !is.null(names(weight_col))

  row_weight <- rep(NA_character_, nrow(data))

  if (weight_by_universe) {
    row_weight <- lookup_universe_weights(
      data,
      weight_col = weight_col,
      universe_weights = universe_weights,
      call = call
    )
  }

  group <- paste(row_weight, extensive_rows)
  groups <- unique(group)

  if (length(groups) == 1 && !weight_by_universe) {
    return(
      use_area_xwalk_one(
        data = data,
        area_xwalk = area_xwalk,
        geography = geography,
        name_col = name_col,
        geoid_col = geoid_col,
        suffix = suffix,
        weight_col = weight_col,
        variable_col = variable_col,
        value_col = value_col,
        moe_col = moe_col,
        digits = digits,
        perc = perc,
        extensive = extensive_rows[[1]],
        moe_scale = moe_scale,
        reliability = reliability,
        moe_level = moe_level,
        call = call
      )
    )
  }

  if (perc) {
    warn_split_denominators(
      data,
      group = group,
      extensive_rows = extensive_rows,
      variable_col = variable_col,
      call = call
    )
  }

  area_data <- lapply(
    groups,
    function(group_i) {
      rows <- group == group_i
      weight_i <- row_weight[rows][[1]]
      extensive_i <- extensive_rows[rows][[1]]

      area_data_i <- use_area_xwalk_one(
        data = data[rows, , drop = FALSE],
        area_xwalk = area_xwalk,
        geography = geography,
        name_col = name_col,
        geoid_col = geoid_col,
        suffix = suffix,
        weight_col = if (weight_by_universe) {
          unname(weight_col[[weight_i]])
        } else {
          weight_col
        },
        variable_col = variable_col,
        value_col = value_col,
        moe_col = moe_col,
        digits = digits,
        # Percentages are only for extensive variables
        perc = perc && extensive_i,
        extensive = extensive_i,
        moe_scale = moe_scale,
        reliability = reliability && extensive_i,
        moe_level = moe_level,
        call = call
      )

      if (weight_by_universe) {
        area_data_i[["weight"]] <- weight_i
      }

      area_data_i
    }
  )

  dplyr::bind_rows(area_data)
}

#' Warn if a variable and its denominator are summarised in different groups
#'
#' [use_area_xwalk()] calculates percentages within each group of rows with
#' the same weight and value of `extensive`. A denominator in another group
#' is not found, so the percentage is `NA`.
#'
#' @param group Group of each row of `data`.
#' @param extensive_rows Logical vector: is each row extensive?
#' @noRd
warn_split_denominators <- function(
  data,
  group,
  extensive_rows,
  variable_col = "variable",
  call = caller_env()
) {
  if (!all(has_name(data, c("column_id", "denominator_column_id")))) {
    return(invisible(NULL))
  }

  denominator_row <- match(data[["denominator_column_id"]], data[["column_id"]])

  # Only extensive variables get percentages
  split <- extensive_rows &
    !is.na(denominator_row) &
    group != group[denominator_row]

  if (!any(split)) {
    return(invisible(NULL))
  }

  cli::cli_warn(
    c(
      "Some variables and their denominators use different weights or values
      of {.arg extensive}, so their percentages are {.val NA}.",
      "x" = "{.field {variable_col}}: {.val {unique(data[[variable_col]][split])}}.",
      "i" = "Use the same weight for a table and its denominator (see
      {.fn acs_universe_weights}) or calculate the percentages after
      interpolation with {.fn join_acs_percent}."
    ),
    call = call
  )
}

#' Resolve `extensive` to a logical vector with one value for each row
#' @noRd
resolve_extensive <- function(extensive, data, call = caller_env()) {
  if (is_function(extensive)) {
    extensive <- extensive(data)
  }

  if (is_bool(extensive)) {
    return(rep(extensive, nrow(data)))
  }

  if (!is.logical(extensive) || anyNA(extensive)) {
    cli_abort(
      "{.arg extensive} must be {.code TRUE}, {.code FALSE}, a logical vector
      without missing values, or a function that returns one.",
      call = call
    )
  }

  if (length(extensive) != nrow(data)) {
    cli_abort(
      "{.arg extensive} must have one value for each row of {.arg data}
      ({nrow(data)}), not {length(extensive)}.",
      call = call
    )
  }

  extensive
}

#' Warn if variables that can't be summed are summed
#'
#' Medians, averages, means, per capita values and indexes are intensive: they
#' can't be summed across tracts. This checks the start of the table title, so
#' it can miss some intensive variables.
#' @noRd
warn_summed_intensive <- function(
  data,
  variable_col = "variable",
  call = caller_env()
) {
  title_col <- intersect(c("simple_table_title", "table_title"), names(data))

  if (length(title_col) == 0) {
    return(invisible(NULL))
  }

  title <- data[[title_col[[1]]]]

  intensive <- !is.na(title) &
    grepl("^(median|average|mean|per capita|gini)", title, ignore.case = TRUE)

  if (!any(intensive)) {
    return(invisible(NULL))
  }

  cli::cli_warn(
    c(
      "{.arg extensive} is {.code TRUE} but {.arg data} has variables that
      can't be summed: {.val {unique(title[intensive])}}.",
      "i" = "Set {.arg extensive} to a logical vector (or a function that
      returns one) with {.code FALSE} for medians, averages, and other
      intensive variables.",
      "i" = "Intensive variables are combined with a weighted mean and have no
      margin of error."
    ),
    call = call
  )
}

#' Get the interpolation weight for each row from the universe of its table
#' @returns A character vector with the name of the weight for each row of
#'   `data`.
#' @noRd
lookup_universe_weights <- function(
  data,
  weight_col,
  universe_weights = acs_universe_weights(),
  call = caller_env()
) {
  if (!has_name(data, "universe")) {
    cli_abort(
      c(
        "{.arg data} must have a {.field universe} column to choose a weight
        for each table.",
        "i" = "Use {.fn get_acs_tables} or {.fn label_acs_metadata} to add
        table metadata."
      ),
      call = call
    )
  }

  check_data_frame(universe_weights, call = call)
  check_has_name(universe_weights, c("universe", "weight"), call = call)

  clean_universe <- function(x) tolower(stringr::str_squish(x))
  table_universe <- clean_universe(universe_weights[["universe"]])

  row_weight <- universe_weights[["weight"]][match(
    clean_universe(data[["universe"]]),
    table_universe
  )]

  # Race iterations ("Households with a householder who is White alone") use
  # the weight of the universe without the race group ("households")
  base_universe <- strip_race_iteration(data[["universe"]])
  use_base <- is.na(row_weight) & !is.na(base_universe)
  row_weight[use_base] <- universe_weights[["weight"]][match(
    base_universe[use_base],
    table_universe
  )]

  fallback <- is.na(row_weight) & !is.na(base_universe)

  if (any(fallback)) {
    is_housing <- stringr::str_detect(
      data[["universe"]][fallback],
      stringr::regex(
        "householder|households|housing units|famil",
        ignore_case = TRUE
      )
    )
    row_weight[fallback] <- ifelse(is_housing, "housing", "population")

    fallback_universe <- unique(data[["universe"]][fallback])
    cli::cli_inform(
      c(
        "{cli::qty(fallback_universe)}{?A/Some} race-iteration universe{?s}
        {?has/have} no weight in {.arg universe_weights}, so the weight is
        {.val housing} for a universe about householders or housing units and
        {.val population} for others:",
        "*" = "{.val {fallback_universe}}"
      )
    )
  }

  if (anyNA(row_weight)) {
    missing_universe <- unique(data[["universe"]][is.na(row_weight)])
    missing_universe[is.na(missing_universe)] <- "<missing>"

    cli_abort(
      c(
        "{cli::qty(missing_universe)}{?A/Some} universe{?s} in {.arg data}
        {?has/have} no weight in {.arg universe_weights}.",
        "x" = "{.val {missing_universe}}",
        "i" = "Add the universe to {.arg universe_weights} (see
        {.fn acs_universe_weights}) or use a single {.arg weight_col}."
      ),
      call = call
    )
  }

  unknown_weight <- setdiff(unique(row_weight), names(weight_col))

  if (length(unknown_weight) > 0) {
    cli_abort(
      c(
        "{.arg universe_weights} has {cli::qty(unknown_weight)}weight{?s}
        missing from the names of {.arg weight_col}.",
        "x" = "{.val {unknown_weight}}",
        "i" = "Names of {.arg weight_col}: {.val {names(weight_col)}}."
      ),
      call = call
    )
  }

  row_weight
}

#' Remove the race or ethnicity group from a race-iteration universe
#'
#' @param universe Character vector of table universes, such as "Households
#'   with a householder who is White alone" or "Black or African American alone
#'   population 25 years and over".
#' @returns A lower case character vector of universes without the group
#'   ("households", "population 25 years and over"), `NA` where `universe`
#'   doesn't name a group in [race_iteration].
#' @noRd
strip_race_iteration <- function(universe) {
  groups <- race_iteration[["group"]]
  # Longest first so "White alone, not Hispanic or Latino" is removed whole,
  # not as "White alone" with ", not Hispanic or Latino" left over
  groups <- groups[order(nchar(groups), decreasing = TRUE)]
  race <- paste0("(", paste(groups, collapse = "|"), ")")
  race_regex <- \(pattern) stringr::regex(pattern, ignore_case = TRUE)

  has_race <- stringr::str_detect(universe, race_regex(race))

  base <- stringr::str_remove_all(
    universe,
    race_regex(paste0("\\s+(with a householder who is|who are)\\s+", race))
  )
  # "Grandparents (White alone) living with ..."
  base <- stringr::str_remove_all(base, race_regex(paste0("\\(", race, "\\)")))
  # "White alone population ...", "White alone, population 3 years and over"
  base <- stringr::str_remove_all(base, race_regex(paste0(race, ",?")))
  base <- tolower(stringr::str_squish(base))

  # "People who are White alone", "White alone, not Hispanic or Latino
  # population"
  base[base %in% c("people", "population")] <- "total population"
  base[!has_race] <- NA_character_
  base
}

#' Weights for each table universe
#'
#' [acs_universe_weights()] returns the weight to use when interpolating
#' variables from a table with [use_area_xwalk()]: "housing" for tables with a
#' universe of households or housing units, and "population" for tables with a
#' population universe. Pass the names of the weights as the names of
#' `weight_col` in [use_area_xwalk()], for example `weight_col = c(housing =
#' "perc_HOUSING20", population = "perc_POP20")`.
#'
#' The table covers the universes of the tables used in the Baltimore
#' neighborhood profiles and the universes of the race and ethnicity
#' iterations of tables (such as B19001A to B19001I), without the race or
#' ethnicity group. [use_area_xwalk()] looks up a race-iteration universe such
#' as "Households with a householder who is White alone" as "households" if it
#' has no row of its own. If that has no row either, it uses the housing weight
#' for universes about householders, households, families, or housing units
#' and the population weight for others, with a message. Other universes that
#' are not in the table are an error until you add them. Use
#' `universe_weights` in [use_area_xwalk()] to supply a different table. A few universes use the
#' housing weight although they describe people, such as population in
#' households, so averages derived from those counts and household counts
#' share a basis (see [replace_acs_averages()]).
#'
#' @returns A data frame with the lower case table `universe`, the `weight`
#'   ("housing" or "population"), and `notes`.
#' @examples
#' acs_universe_weights()
#' @export
acs_universe_weights <- function() {
  weights <- utils::read.csv(
    system.file("extdata", "acs_universe_weights.csv", package = "getACS"),
    stringsAsFactors = FALSE
  )

  tibble::as_tibble(weights)
}


#' Calculate area estimates for one weight and one value of `extensive`
#' @inheritParams use_area_xwalk
#' @noRd
use_area_xwalk_one <- function(
  data,
  area_xwalk,
  geography = "area",
  name_col = "NAME",
  geoid_col = "GEOID",
  suffix = c("_area", ""),
  weight_col = "perc_HOUSING20",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  digits = 0,
  perc = TRUE,
  extensive = TRUE,
  moe_scale = c("weight", "sqrt_weight", "none"),
  reliability = FALSE,
  moe_level = 90,
  call = caller_env()
) {
  moe_scale <- arg_match(moe_scale, error_call = call)
  check_data_frame(area_xwalk, call = call)
  check_data_frame(data, call = call)
  check_has_name(area_xwalk, c(geoid_col, weight_col), call = call)
  check_has_name(
    data,
    c(geoid_col, variable_col, value_col, moe_col),
    call = call
  )

  input_metadata <- dplyr::distinct(
    data,
    dplyr::pick(
      tidyselect::any_of(
        c(
          variable_col,
          "table_id",
          "table_title",
          "simple_table_title",
          "subject_area",
          "universe",
          "denominator_column_id",
          "topics",
          "line_number",
          "column_id",
          "column_title",
          "indent",
          "parent_column_id"
        )
      )
    )
  )

  cli::cli_progress_step("Joining {.arg data} to {.arg area_xwalk}")

  area_data <- join_area_xwalk(
    data = data,
    area_xwalk = area_xwalk,
    geoid_col = geoid_col,
    variable_col = variable_col,
    value_col = value_col,
    moe_col = moe_col,
    suffix = suffix
  )

  cli::cli_progress_step("Summarizing {.arg data} by {geography}")

  # `extensive` is a single value here: use_area_xwalk() splits rows by it
  if (is_true(extensive)) {
    area_data <- summarise_weighted_sum(
      area_data,
      weight_col = weight_col,
      variable_col = variable_col,
      value_col = value_col,
      moe_col = moe_col,
      name_col = name_col,
      digits = NULL,
      moe_scale = moe_scale
    )
  } else if (is_false(extensive)) {
    area_data <- summarise_weighted_mean(
      area_data,
      weight_col = weight_col,
      variable_col = variable_col,
      value_col = value_col,
      moe_col = moe_col,
      name_col = name_col,
      digits = NULL
    )

    if (perc) {
      perc <- FALSE
      cli_alert_warning(
        "{.arg perc} must be {.code FALSE} if {.arg extensive} is {.code FALSE}"
      )
    }
  }

  check_string(geography, allow_empty = FALSE, allow_null = TRUE)

  area_data[["geography"]] <- geography

  area_data <- dplyr::left_join(
    area_data,
    input_metadata,
    by = variable_col
  )

  if (perc && all(has_name(area_data, c(name_col, "denominator_column_id")))) {
    area_data <- join_acs_percent(area_data, geoid_col = name_col)
    area_data <- drop_zero_denominator_perc(
      area_data,
      value_col = value_col,
      moe_col = moe_col,
      digits = digits
    )
  }

  if (reliability) {
    area_data <- assign_acs_reliability(area_data, moe_level = moe_level)
  }

  # Percentages and reliability are calculated from the unrounded sums so
  # rounding the estimate first can't move them (by several points for small
  # counts). Estimates and margins of error are rounded last so every value in
  # a row is consistent.
  round_cols <- intersect(
    c(
      value_col,
      moe_col,
      paste0("denominator_", value_col),
      paste0("denominator_", moe_col)
    ),
    names(area_data)
  )

  area_data[round_cols] <- lapply(
    area_data[round_cols],
    round_if,
    digits = digits
  )

  area_data
}

#' Join ACS data to an area crosswalk data frame
#' @noRd
join_area_xwalk <- function(
  data,
  area_xwalk,
  geoid_col = "GEOID",
  suffix = c("_area", ""),
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  call = caller_env()
) {
  data <- dplyr::select(
    data,
    all_of(c(geoid_col, variable_col, value_col, moe_col))
  )

  # Check to make sure GEOID columns match (e.g. both are for tracts)
  stopifnot(
    nchar(data[[geoid_col]][[1]]) == nchar(area_xwalk[[geoid_col]][[1]])
  )

  dplyr::left_join(
    x = area_xwalk,
    y = data,
    by = geoid_col,
    suffix = suffix,
    relationship = "many-to-many",
    na_matches = "never"
  )
}

#' Sum `x` within each group
#'
#' [rowsum()] sums every group in one pass in compiled code. This is much
#' faster than calling [sum()] once per group when there are many groups.
#'
#' @param x Numeric vector.
#' @param group_id Integer group ids from [vctrs::vec_group_id()]. Groups come
#'   back in `group_id` order (1, 2, ...).
#' @returns An unnamed numeric vector with one value per group.
#' @noRd
group_sum <- function(x, group_id) {
  unname(rowsum(x, group_id)[, 1])
}

#' Is every value of `x` missing within each group?
#' @inheritParams group_sum
#' @param group_size Number of rows in each group.
#' @returns A logical vector with one value per group.
#' @noRd
group_all_na <- function(x, group_id, group_size) {
  group_sum(as.numeric(is.na(x)), group_id) == group_size
}

#' Largest value of `x` within each group
#'
#' Sorting by group and then by value (`NA` first) puts each group's maximum in
#' the last row of that group's block. Groups with only `NA` return `NA`.
#'
#' @inheritParams group_all_na
#' @returns A numeric vector with one value per group.
#' @noRd
group_max <- function(x, group_id, group_size) {
  sorted <- x[order(group_id, x, na.last = FALSE)]
  sorted[cumsum(group_size)]
}

#' Group ids for each combination of name and variable
#' @returns A list with `group_id`, `first_row` (the first row of each group),
#'   and `group_size`.
#' @noRd
make_area_groups <- function(area_name, variable) {
  group_id <- vctrs::vec_group_id(dplyr::tibble(area_name, variable))
  n_group <- attr(group_id, "n")

  list(
    group_id = group_id,
    first_row = match(seq_len(n_group), group_id),
    group_size = tabulate(group_id, n_group)
  )
}

#' Drop percents where the rounded denominator is zero
#'
#' Percents are calculated from unrounded weighted sums. An area with a tiny
#' weight from a tract (for example a sliver of a tract in a park) can have a
#' denominator of a fraction of a person, which gives a percent such as 0.2 /
#' 0.2 = 100% next to an estimate and denominator that both round to 0. Those
#' percents and their margins of error are set to `NA`, as
#' [join_acs_percent()] gives for a zero denominator.
#'
#' @param digits Digits the estimates are rounded to. If `NULL`, only
#'   denominators that are exactly zero are dropped.
#' @noRd
drop_zero_denominator_perc <- function(
  data,
  value_col = "estimate",
  moe_col = "moe",
  digits = NULL,
  denominator_prefix = "denominator_"
) {
  perc_cols <- intersect(
    acs_perc_cols(value_col = value_col, moe_col = moe_col),
    names(data)
  )
  denominator_col <- paste0(denominator_prefix, value_col)

  if (length(perc_cols) == 0 || !has_name(data, denominator_col)) {
    return(data)
  }

  denominator <- round_if(data[[denominator_col]], digits = digits)
  is_zero <- !is.na(denominator) & denominator == 0

  data[perc_cols] <- lapply(data[perc_cols], function(x) {
    x[is_zero] <- NA_real_
    x
  })

  data
}

#' Round unless `digits` is `NULL`
#' @noRd
round_if <- function(x, digits = NULL) {
  if (is.null(digits)) {
    return(x)
  }

  round(x, digits = digits)
}

#' Summarise ACS data using a weighted sum
#'
#' Weighted sums and margins of error for each name and variable. Weighted
#' estimates and margins of error are calculated once for the whole data frame
#' and then every group is aggregated at once with [rowsum()].
#'
#' Margins of error follow [tidycensus::moe_sum()]: margins of error of nonzero
#' weighted estimates are squared and summed; among zero estimates only the
#' largest margin of error counts, once, and it is dropped if all of them are
#' missing. Rows with a zero or missing weight do not contribute. Each margin
#' of error is first multiplied by its weight (`moe_scale = "weight"`), the
#' square root of its weight (`"sqrt_weight"`), or not at all (`"none"`).
#'
#' @param digits Digits to round the estimate and margin of error to. Use
#'   `NULL` to skip rounding, for example to calculate percentages from
#'   unrounded sums.
#' @returns A data frame with one row per name and variable, in order of first
#'   appearance.
#' @noRd
summarise_weighted_sum <- function(
  data,
  weight_col = "perc_HOUSING20",
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  digits = 2,
  moe_scale = c("weight", "sqrt_weight", "none")
) {
  moe_scale <- arg_match(moe_scale)
  estimate <- data[[value_col]]
  weight <- data[[weight_col]]
  weighted_estimate <- estimate * weight

  # A row with a zero or missing weight is not part of the area so its MOE
  # does not count (not even as a "zero estimate" MOE).
  has_weight <- !is.na(weight) & weight > 0
  moe <- data[[moe_col]]

  # The standard error of a constant multiple of an estimate is the constant
  # times the standard error, so the MOE of a weighted estimate is the MOE
  # times the weight. Squares of the scaled MOEs are then summed (the Census
  # Bureau's formula for aggregated counts). The ACS handbook and worked
  # examples do not cover tracts that are only partly within an area, but
  # other tools that apportion tract data scale each tract's MOE by its weight
  # in the same way:
  # - Civic Data Atlas, "MOE computation" (split tracts):
  #   https://civicdataatlas.org/moe-computation
  # - catchmentACS, "MOE propagation" (weighted sums; also states that
  #   the weights are treated as fixed and tracts as independent):
  #   https://joonho112.github.io/catchmentACS/articles/theory-moe-propagation.html
  # See also tidycensus::moe_sum() for the zero-estimate rule, and:
  # - ACS General Handbook, Chapter 8, formula (1), p. 59:
  #   https://www.census.gov/content/dam/Census/library/publications/2020/acs/acs_general_handbook_2020_ch08.pdf
  # - Worked Examples for Approximating Standard Errors, "Sums and
  #   Differences of Direct Standard Errors":
  #   https://www2.census.gov/programs-surveys/acs/tech_docs/accuracy/2019_ACS_Accuracy_Document_Worked_Examples.pdf
  # "sqrt_weight" is an approximation that includes allocation error, checked
  # against published block group estimates in Baltimore City, Philadelphia,
  # and Richmond; see the "Margins of error" section of ?use_area_xwalk.
  moe <- switch(
    moe_scale,
    weight = moe * weight,
    sqrt_weight = moe * sqrt(weight),
    none = moe
  )

  moe[!has_weight] <- NA_real_

  groups <- make_area_groups(data[[name_col]], data[[variable_col]])
  group_id <- groups$group_id
  group_size <- groups$group_size

  estimate_sum <- group_sum(dplyr::coalesce(weighted_estimate, 0), group_id)
  # Preserve NA values if value_col is all NA
  estimate_sum[group_all_na(estimate, group_id, group_size)] <- NA_real_

  # Zero estimates are tested per row on the weighted estimate (not the group
  # total). Rows with a missing weighted estimate are not zero estimates.
  zero_estimate <- !is.na(weighted_estimate) & weighted_estimate == 0

  moe_squared_sum <- group_sum(
    dplyr::if_else(zero_estimate, 0, dplyr::coalesce(moe, 0)^2),
    group_id
  )
  moe_zero_max <- group_max(
    dplyr::if_else(zero_estimate, moe, NA_real_),
    group_id,
    group_size
  )
  moe_sum <- sqrt(moe_squared_sum + dplyr::coalesce(moe_zero_max, 0)^2)
  # Preserve NA values if there is no MOE to sum (e.g. county or state data or
  # no row with a weight)
  moe_sum[group_all_na(moe, group_id, group_size)] <- NA_real_

  first_row <- groups$first_row

  dplyr::tibble(
    "{name_col}" := data[[name_col]][first_row],
    "{variable_col}" := data[[variable_col]][first_row],
    "{value_col}" := round_if(estimate_sum, digits),
    "{moe_col}" := round_if(moe_sum, digits)
  )
}

#' Summarise ACS data using a weighted mean
#'
#' Weighted means for each name and variable. No margin of error is returned.
#' Rows with a missing estimate or weight are left out. A group with no rows
#' left or with weights that sum to zero is `NA`.
#'
#' @inheritParams summarise_weighted_sum
#' @noRd
summarise_weighted_mean <- function(
  data,
  weight_col = "perc_HOUSING20",
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  digits = 2
) {
  estimate <- data[[value_col]]
  weight <- data[[weight_col]]
  has_values <- !is.na(estimate) & !is.na(weight)

  groups <- make_area_groups(data[[name_col]], data[[variable_col]])
  group_id <- groups$group_id

  numerator <- group_sum(dplyr::if_else(has_values, estimate * weight, 0), group_id)
  denominator <- group_sum(dplyr::if_else(has_values, weight, 0), group_id)

  mean_estimate <- dplyr::if_else(denominator > 0, numerator / denominator, NA_real_)
  first_row <- groups$first_row

  # A weighted mean of medians has no valid margin of error (see the "Margins
  # of error" section of `use_area_xwalk()`), so it is NA. `replace_acs_medians()`
  # approximates medians and margins of error from binned counts. A possible
  # opt-in for tables without bins is the delta-method formula at
  # https://civicdataatlas.org/moe-computation (see TODO.md).
  dplyr::tibble(
    "{name_col}" := data[[name_col]][first_row],
    "{variable_col}" := data[[variable_col]][first_row],
    "{value_col}" := round_if(mean_estimate, digits),
    "{moe_col}" := NA_real_
  )
}


#' Check if object is a sf object
#' @noRd
check_sf <- function(
  x,
  allow_null = FALSE,
  arg = caller_arg(x),
  call = caller_env()
) {
  if (inherits(x, "sf")) {
    return(invisible(NULL))
  }

  stop_input_type(
    x,
    what = "sf",
    allow_null = allow_null,
    call = call
  )
}
