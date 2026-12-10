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
#' @inheritDotParams tigris::blocks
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
#' for the 2020 year. Each block is assigned to a single area so results are
#' invalid for areas that overlap. By default, the function errors if more than
#' slivers of `area` overlap (see `overlap` and `overlap_tolerance`).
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
#'   "perc_HOUSING20" for [use_area_xwalk()].
#' @param name_col Name column in area.
#' @param geoid_col,tract_col GeoID for Census tract and Census tract ID column
#'   in block_xwalk
#' @param digits Digits to use for the share of each tract's weight (default 5).
#'   Rounding to fewer digits can set small shares to 0 or distort them by a
#'   large proportion, and shares then no longer sum to 1 within a tract.
#' @param coverage If `TRUE` (default), it is assumed that area does not cover
#'   the full extent of the block_xwalk and an additional feature is added with
#'   the difference between the unioned area geometry and unioned block_xwalk
#'   geometry. This additional coverage ensures that blocks are accurately
#'   assigned to this alternate geography but it is excluded from the returned
#'   data frame. If `coverage` is `TRUE` and all features in area overlap with
#'   block_xwalk, the function issues a warning and then resets coverage to
#'   `FALSE`. The reverse option is applied if any features from area do not
#'   overlap. `coverage` can also be a `sf` or `sfc` object which may be useful
#'   in some limited cases.
#' @param erase If `TRUE`, apply [tigris::erase_water()] to input area and
#'   block_xwalk before joining. Defaults to `FALSE`. If `erase` is a sf object,
#'   the geometry of the input sf is erased from area and block_xwalk. This
#'   option is intended to support erasing open space or other non-developed
#'   land as well as water areas.
#' @param placement String with option for joining `area` and `block_xwalk`:
#'   "largest", "surface", or "centroid". "largest" joins the two using
#'   [sf::st_join()] with largest set to `TRUE`. "surface" first transforms
#'   block_xwalk using [sf::st_point_on_surface()] and "centroid" uses
#'   [sf::st_centroid()].
#' @inheritParams tigris::erase_water
#' @param keep_geometry If `TRUE`, area_xwalk is a sf object with the same
#'   geometry as the input area. Defaults to `FALSE`.
#' @param crs Coordinate reference system to use for input data. Recommended to
#'   set to a projected CRS if input area data is in a geographic CRS.
#' @param make_valid Default `TRUE`. If `TRUE`, apply [sf::st_make_valid()] to
#'   the input area geometry and to any sf or sfc object passed to the `erase`
#'   parameter. If this has any unexpected results, set `make_valid = FALSE` and
#'   prepare any invalid geometry before passing to this function.
#' @param overlap One of "error" (default), "warn", or "ignore". Each block is
#'   assigned to a single area, so if features in `area` overlap, the estimates
#'   for every area involved are too low. Features with the same `name_col`
#'   value are dissolved before checking so duplicates are not counted as
#'   overlaps. If more than `overlap_tolerance` of the total area is covered by
#'   more than one feature, `overlap` sets whether to error, warn, or continue.
#' @param overlap_tolerance Share of the total area (0 to 1) that may be covered
#'   by more than one feature before `overlap` applies. Defaults to 0.001 so
#'   boundary slivers are ignored.
#' @param ... Passed to [make_block_xwalk()].
#' @inheritParams rlang::args_error_context
#' @returns A tibble or a sf object.
#' @seealso [tidycensus::interpolate_pw()], [areal::aw_interpolate()]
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
  placement = c("largest", "surface", "centroid"),
  digits = 5,
  extensive = TRUE,
  coverage = TRUE,
  erase = FALSE,
  area_threshold = 0.75,
  keep_geometry = FALSE,
  crs = NULL,
  make_valid = TRUE,
  overlap = c("error", "warn", "ignore"),
  overlap_tolerance = 0.001,
  ...
) {
  check_string(name_col, allow_empty = FALSE)
  check_string(tract_col, allow_empty = FALSE)
  check_character(weight_col)
  check_character(by)
  check_sf(area)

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

  check_area_overlap(
    area,
    name_col = name_col,
    overlap = overlap,
    overlap_tolerance = overlap_tolerance
  )

  # Check if the geometry of area and block_xwalk intersects
  if (is_empty(unlist(sf::st_intersects(area, block_xwalk)))) {
    cli::cli_abort(
      "{.arg area} and {.arg block_xwalk} must intersect."
    )
  }

  if (keep_geometry) {
    area_geometry <- dplyr::select(area, all_of(name_col))
  }

  cli::cli_progress_step("Checking {.arg block_xwalk} and {.arg area} geometry")

  area_coverage <- NULL

  # Use coverage as area_coverage if it is a sf or sfc object
  if (!is.logical(coverage) && inherits_any(coverage, c("sf", "sfc"))) {
    area_coverage <- coverage
    coverage <- TRUE
  }

  if (is_true(coverage) && all(st_is_predicate(block_xwalk, area))) {
    cli::cli_bullets(
      c(
        "!" = "All features in {.arg block_xwalk} already
        intersect with {.arg area}",
        "*" = "Setting {.arg coverage} to {.code FALSE} to
        avoid inaccurate results."
      )
    )

    coverage <- FALSE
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
      year = year
    )
  }

  # Bind coverage geometry to area
  if (rlang::is_true(coverage)) {
    cli::cli_progress_step("Adding coverage for {.arg block_xwalk}")

    coverage_name <- tempfile(tmpdir = "")

    area <- rbind_area_coverage(
      area = area,
      coverage_name = coverage_name,
      name_col = name_col,
      block_xwalk = block_xwalk,
      area_coverage = area_coverage,
      make_valid = make_valid
    )
  }

  cli::cli_progress_step("Joining {.arg block_xwalk} to {.arg area}")

  area_xwalk <- use_block_xwalk(block_xwalk, area, placement)

  area_xwalk <- sf::st_drop_geometry(area_xwalk)

  # Loop over weight_col values
  area_xwalk_list <- purrr::map(
    weight_col,
    \(wcol) {
      cli::cli_progress_step(
        "Summarizing {wcol} by {tract_col} and {name_col}"
      )

      summarise_area_weight(
        area_xwalk = area_xwalk,
        name_col = name_col,
        weight_col = wcol,
        geoid_col = geoid_col,
        tract_col = tract_col,
        digits = digits
      )
    }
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

  # Remove coverage geometry from area_xwalk
  if (is_true(coverage)) {
    area_xwalk <- dplyr::filter(area_xwalk, .data[[name_col]] != coverage_name)
  }

  # Join area_geometry geometry to area
  if (keep_geometry) {
    area_xwalk <- dplyr::left_join(area_xwalk, area_geometry, by = name_col)
    area_xwalk <- sf::st_as_sf(area_xwalk)
  }

  area_xwalk
}

#' @noRd
erase_input_geometry <- function(input_sf, erase_sf, make_valid = FALSE) {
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

#' @noRd
use_block_xwalk <- function(
  block_xwalk,
  area,
  placement = c("largest", "surface", "centroid"),
  error_call = caller_env()
) {
  placement <- arg_match(placement, error_call = error_call)

  if (placement == "surface") {
    block_xwalk <- suppressWarnings(sf::st_point_on_surface(block_xwalk))
  } else if (placement == "centroid") {
    block_xwalk <- suppressWarnings(sf::st_centroid(block_xwalk))
  }

  suppressWarnings(sf::st_join(
    block_xwalk,
    area,
    left = FALSE,
    largest = TRUE,
    suffix = c("_block", "")
  ))
}

#' @noRd
summarise_area_weight <- function(
  area_xwalk,
  name_col = "NAME",
  weight_col = "HOUSING20",
  geoid_col = "GEOID",
  tract_col = "TRACTCE20",
  digits = 2
) {
  # Add check
  # check_name(area_xwalk, nm = c(weight_col, geoid_col, tract_col, name_col))

  area_xwalk <- dplyr::filter(
    area_xwalk,
    .data[[weight_col]] > 0
  )

  area_xwalk <- dplyr::group_by(
    area_xwalk,
    .data[[geoid_col]],
    .data[[tract_col]],
    .data[[name_col]]
  )

  area_xwalk <- dplyr::summarise(
    area_xwalk,
    dplyr::across(
      all_of(weight_col),
      function(x) {
        sum(x, na.rm = TRUE)
      }
    ),
    .groups = "drop_last"
  )

  area_xwalk <- dplyr::mutate(
    area_xwalk,
    "perc_{weight_col}" := round(
      .data[[weight_col]] / sum(.data[[weight_col]], na.rm = TRUE),
      digits = digits
    )
  )

  dplyr::ungroup(area_xwalk)
}

#' @noRd
rbind_area_coverage <- function(
  area,
  coverage_name,
  name_col = "NAME",
  block_xwalk,
  area_coverage = NULL,
  make_valid = FALSE,
  is_coverage = TRUE,
  error_call = caller_env()
) {
  if (is.null(area_coverage)) {
    area_coverage <- try_fetch(
      st_make_valid_coverage(
        block_xwalk,
        area,
        is_coverage = is_coverage
      ),
      error = function(cnd) {
        cli_abort(
          c(
            "Valid spatial coverage for the area of {.arg block_xwalk}
          outside the {.arg area_xwalk} can't be created.",
            "*" = "Set {.code coverage = FALSE} and try again."
          ),
          parent = cnd,
          call = error_call
        )
      }
    )
  } else {
    stopifnot(
      inherits_any(area_coverage, c("sf", "sfc"))
    )

    if (inherits(area_coverage, "sf")) {
      area_coverage <- sf::st_geometry(area_coverage)
    }

    area_coverage <- erase_input_geometry(
      area_coverage,
      area,
      make_valid = make_valid
    )
  }

  if (is_empty(area_coverage)) {
    cli_abort(
      c(
        "{.arg area} is not covered by {.arg block_xwalk}",
        "i" = "Supply a {.arg block_xwalk} covering the full geometry of
          {.arg area} or set {.arg coverage} to {.code FALSE}"
      ),
      call = error_call
    )
  }

  area_coverage <- set_names(
    data.frame(
      coverage_name,
      area_coverage
    ),
    c(name_col, attr(area, "sf_column"))
  )

  area <- vctrs::vec_rbind(area, area_coverage, .error_call = error_call)

  sf::st_make_valid(sf::st_as_sf(area))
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
#' By default (`scale_moe = TRUE`) the margin of error of each tract is first
#' multiplied by the tract's weight (the share of the tract assigned to the
#' area). This follows from the standard error of a constant multiple of an
#' estimate being the constant times the standard error. It is also the
#' approach used by other tools that apportion tract data, but the ACS handbook
#' and worked examples do not address tracts that are only partly within an
#' area. Set `scale_moe = FALSE` to use each tract's full margin of error, which
#' gives larger margins of error when areas include small shares of many
#' tracts. The weights themselves are treated as fixed, so uncertainty in how
#' much of a tract's population lies within the area is not included.
#'
#' With `extensive = FALSE` (weighted means, e.g. of tract medians) the margin
#' of error is dropped. A weighted mean of medians is not a median of the
#' combined area, and the Census Bureau does not provide a formula for the
#' margin of error of an aggregated median.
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
#' @param scale_moe If `TRUE` (default) and `extensive = TRUE`, multiply each
#'   tract's margin of error by its weight (`weight_col`) before combining
#'   margins of error. If `FALSE`, use each tract's full margin of error. See
#'   the "Margins of error" section. `weight_col` must be a share between 0
#'   and 1.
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
  scale_moe = TRUE,
  reliability = FALSE,
  moe_level = 90,
  call = caller_env()
) {
  check_bool(scale_moe, call = call)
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

  # TODO: Add support for extensive being a logical vector/predicate
  if (is_true(extensive)) {
    area_data <- summarise_weighted_sum(
      area_data,
      weight_col = weight_col,
      variable_col = variable_col,
      value_col = value_col,
      moe_col = moe_col,
      name_col = name_col,
      digits = digits,
      scale_moe = scale_moe
    )
  } else if (is_false(extensive)) {
    area_data <- summarise_weighted_mean(
      area_data,
      weight_col = weight_col,
      variable_col = variable_col,
      value_col = value_col,
      moe_col = moe_col,
      name_col = name_col,
      digits = digits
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
  }

  if (reliability) {
    area_data <- assign_acs_reliability(area_data, moe_level = moe_level)
  }

  area_data
  # suppressMessages(
  #   label_acs_metadata(
  #     area_data,
  #     perc = perc,
  #     reliability = reliability,
  #     moe_level = moe_level,
  #     geoid_col = name_col
  #   )
  # )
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

#' Summarise ACS data using a weighted sum
#' @noRd
summarise_weighted_sum <- function(
  data,
  weight_col = "perc_HOUSING20",
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  na.rm = TRUE,
  digits = 2,
  scale_moe = TRUE
) {
  # Weighted estimates are made per row before summarising. Inside
  # `summarise()`, `.data[[value_col]]` refers to the group total once it has
  # been created, which would make zero-estimate detection depend on the
  # rounded group total instead of each row.
  weighted_col <- ".weighted_estimate"
  moe_input_col <- ".moe_input"
  data[[weighted_col]] <- data[[value_col]] * data[[weight_col]]

  # A row with a zero or missing weight is not part of the area so its MOE
  # does not count (not even as a "zero estimate" MOE).
  has_weight <- !is.na(data[[weight_col]]) & data[[weight_col]] > 0
  moe_input <- data[[moe_col]]

  # The standard error of a constant multiple of an estimate is the constant
  # times the standard error, so the MOE of a weighted estimate is the MOE
  # times the weight.
  if (scale_moe) {
    moe_input <- moe_input * data[[weight_col]]
  }

  data[[moe_input_col]] <- dplyr::if_else(has_weight, moe_input, NA_real_)

  dplyr::summarise(
    data,
    # Preserve NA values if value_col is all NA
    "{value_col}" := if_else(
      all(is.na(.data[[value_col]])),
      NA_real_,
      round(
        sum(.data[[weighted_col]], na.rm = na.rm),
        digits = digits
      )
    ),
    "{moe_col}" := if_else(
      # Preseve NA values if there is no MOE to sum (e.g. county or state data
      # or no row with a weight)
      all(is.na(.data[[moe_input_col]])),
      NA_real_,
      round(
        tidycensus::moe_sum(
          moe = .data[[moe_input_col]],
          estimate = .data[[weighted_col]],
          na.rm = na.rm
        ),
        digits = digits
      )
    ),
    .by = all_of(c(name_col, variable_col))
  )
}

#' Summarise ACS data using a weighted mean
#' @noRd
#' @importFrom stats weighted.mean
summarise_weighted_mean <- function(
  data,
  weight_col = "perc_HOUSING20",
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  na.rm = TRUE,
  digits = 2
) {
  dplyr::summarise(
    data,
    "{value_col}" := if_else(
      all(is.na(.data[[value_col]])),
      NA_real_,
      round(
        stats::weighted.mean(
          x = .data[[value_col]],
          w = .data[[weight_col]],
          na.rm = na.rm
        ),
        digits = digits
      )
    ),
    # FIXME: Explore options to calculate an interpolated MOE per this method:
    # https://github.com/datadesk/census-data-aggregator#approximating-medians
    # "{moe_col}" := round(
    #   weighted.mean(.data[[moe_col]], w = data[[paste0("perc_", weight_col)]], na.rm = na.rm),
    #   digits = digits
    # ),
    .by = all_of(c(name_col, variable_col))
  )
}


#' @noRd
st_is_predicate <- function(
  x,
  y,
  .f_x = sf::st_point_on_surface,
  .f_y = sf::st_union,
  .predicate = sf::st_intersects
) {
  if (is_function(.f_x)) {
    x <- suppressWarnings(.f_x(x))
  }

  if (is_function(.f_y)) {
    y <- suppressWarnings(.f_y(y))
  }

  as.logical(.predicate(x, y, sparse = FALSE))
}

#' @noRd
#' @importFrom sf st_make_valid st_difference
st_make_valid_coverage <- function(x, y, is_coverage = TRUE) {
  sf::st_make_valid(
    sf::st_difference(
      st_make_valid_union(x, is_coverage),
      st_make_valid_union(y, is_coverage)
    )
  )
}

#' @noRd
#' @importFrom sf st_make_valid st_union
st_make_valid_union <- function(x, is_coverage = TRUE) {
  x_union <- try_fetch(
    sf::st_union(x, is_coverage = is_coverage),
    error = \(cnd) {
      cli::cli_warn(
        c(
          "Can't union geometry as coverage due to error.",
          "Using {.code is_coverage = FALSE}"
        )
      )

      NULL
    }
  )

  # Handle cases that error TopologyException: CoverageUnion cannot process overlapping inputs
  if (is.null(x_union)) {
    x_union <- sf::st_union(x, is_coverage = FALSE)
  }

  sf::st_make_valid(x_union)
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
