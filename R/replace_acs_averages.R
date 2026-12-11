#' Replace summed averages with ratios of counts
#'
#' Averages such as average household size can't be summed or averaged across
#' areas (for example by [use_area_xwalk()]). [replace_acs_averages()]
#' recalculates them from the counts they are based on: for example, average
#' household size (B25010) is the population in occupied housing units (B25026)
#' divided by households (B25003). Count variables must be interpolated first
#' and be in the same data.
#'
#' The margin of error uses the ratio formula ([tidycensus::moe_ratio()]; see
#' formula 7 in Chapter 8 of the ACS General Handbook) because the numerator
#' (persons) is not a subset of the denominator (households). The formula
#' assumes the two estimates are independent but persons and households in the
#' same tract are positively correlated, so the margin of error may be larger
#' (about 1.5 to 2 times for tract B25010 in one comparison) than the published
#' margin of error.
#'
#' @param data Data with the average variables and the count variables they are
#'   based on in `variable_col`.
#' @param specs A data frame with the columns `average_var`, `numerator`, and
#'   `denominator` with variable names. Defaults to [acs_average_specs()].
#' @param by Columns identifying one area and year (or vintage). Numerator and
#'   denominator rows are matched to each average row on these columns. If
#'   `NULL` (default), `name_col` and the "geography" and "year" columns if
#'   `data` has them. If `data` is a grouped data frame, the grouping columns
#'   are added to `by`. `by` must identify each row of a variable: add a
#'   column such as `weight` if `data` stacks the same variable more than once
#'   for an area.
#' @param name_col Name column used for the default `by`, Default: 'NAME'.
#' @param variable_col,value_col,moe_col Variable, estimate, and margin of error
#'   column names.
#' @param weight_col Name of a column with the weight used to interpolate each
#'   row (for example the `weight` column from [use_area_xwalk()] with a named
#'   `weight_col`). The numerator and denominator should have the same weight,
#'   otherwise they describe different bases and the ratio is unreliable in
#'   areas with few housing units.
#' @param digits Digits to round the average and its margin of error to.
#' @param min_denominator Minimum denominator (for example households) required.
#'   Below it the average is `NA`. Numerator and denominator are interpolated
#'   from block shares so in areas with very few housing units the ratio is
#'   mostly noise.
#' @param allow_mixed_weights If `FALSE` (default), error if the numerator and
#'   denominator have different weights or `weight_col` is missing. If `TRUE`,
#'   continue and print a message.
#' @returns `data` with the average rows recomputed and an `estimate_method`
#'   column set to `"ratio"`, `"suppressed_small_n"` (denominator below
#'   `min_denominator`), or `"unavailable"` (numerator or denominator missing
#'   or zero). The estimate and margin of error are `NA` in the last two
#'   cases. `perc_estimate` and `perc_moe` are set to `NA` for these rows
#'   because an average is not a share. The column is `NA` for other rows.
#' @references
#' U.S. Census Bureau (2020). *Understanding and Using American Community
#' Survey Data: What All Data Users Need to Know*. Chapter 8, "Calculating
#' Measures of Error for Derived Estimates," pp. 59-67.
#' <https://www.census.gov/content/dam/Census/library/publications/2020/acs/acs_general_handbook_2020_ch08.pdf>
#' @seealso [use_area_xwalk()], [acs_universe_weights()]
#' @examples
#' data <- data.frame(
#'   geography = "area",
#'   NAME = "Area 1",
#'   year = 2022,
#'   variable = c("B25010_001", "B25026_001", "B25003_001"),
#'   estimate = c(NA, 1000, 400),
#'   moe = c(NA, 30, 10),
#'   weight = "housing"
#' )
#'
#' replace_acs_averages(data)
#' @export
replace_acs_averages <- function(
  data,
  specs = acs_average_specs(),
  by = NULL,
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  weight_col = "weight",
  digits = 2,
  min_denominator = 30,
  allow_mixed_weights = FALSE,
  call = caller_env()
) {
  check_data_frame(data, call = call)
  check_data_frame(specs, call = call)
  check_has_name(specs, c("average_var", "numerator", "denominator"), call = call)
  by <- resolve_acs_by(data, by = by, name_col = name_col, call = call)
  check_has_name(data, c(variable_col, value_col, moe_col), call = call)
  check_bool(allow_mixed_weights, call = call)
  check_number_decimal(min_denominator, min = 0, call = call)

  groups <- dplyr::group_vars(data)
  data <- dplyr::ungroup(data)

  if (!has_name(data, "estimate_method")) {
    data[["estimate_method"]] <- NA_character_
  }

  perc_cols <- intersect(
    acs_perc_cols(value_col = value_col, moe_col = moe_col),
    names(data)
  )

  variable <- data[[variable_col]]

  for (i in seq_len(nrow(specs))) {
    rows <- which(variable == specs$average_var[[i]])

    if (length(rows) == 0) {
      next
    }

    numerator_rows <- which(variable == specs$numerator[[i]])
    denominator_rows <- which(variable == specs$denominator[[i]])

    check_unique_by(
      data,
      by = by,
      rows = c(rows, numerator_rows, denominator_rows),
      variable_col = variable_col,
      call = call
    )

    check_ratio_weights(
      data,
      numerator_rows,
      denominator_rows,
      numerator = specs$numerator[[i]],
      denominator = specs$denominator[[i]],
      weight_col = weight_col,
      allow_mixed_weights = allow_mixed_weights,
      call = call
    )

    average_by <- data[rows, by, drop = FALSE]

    numerator_row <- numerator_rows[
      vctrs::vec_match(average_by, data[numerator_rows, by, drop = FALSE])
    ]
    denominator_row <- denominator_rows[
      vctrs::vec_match(average_by, data[denominator_rows, by, drop = FALSE])
    ]

    numerator <- data[[value_col]][numerator_row]
    denominator <- data[[value_col]][denominator_row]

    available <- !is.na(numerator) & !is.na(denominator) & denominator > 0
    enough <- available & denominator >= min_denominator

    estimate <- rep(NA_real_, length(rows))
    moe <- rep(NA_real_, length(rows))

    estimate[enough] <- numerator[enough] / denominator[enough]
    moe[enough] <- tidycensus::moe_ratio(
      num = numerator[enough],
      denom = denominator[enough],
      moe_num = data[[moe_col]][numerator_row][enough],
      moe_denom = data[[moe_col]][denominator_row][enough]
    )

    data[[value_col]][rows] <- round(estimate, digits)
    data[[moe_col]][rows] <- round(moe, digits)
    data[["estimate_method"]][rows] <- dplyr::case_when(
      enough ~ "ratio",
      available ~ "suppressed_small_n",
      .default = "unavailable"
    )

    for (col in perc_cols) {
      data[[col]][rows] <- NA_real_
    }
  }

  regroup_data(data, groups)
}

#' Averages and the counts they can be recalculated from
#'
#' [acs_average_specs()] returns the variables used by
#' [replace_acs_averages()] by default: average household size of occupied
#' housing units (B25010) in total, owner-occupied, and renter-occupied units
#' as the population in those units (B25026) over the households (B25003). The
#' variables have the same line numbers in every 5-year ACS vintage from 2010
#' to 2024.
#'
#' @returns A data frame with the columns `average_var`, `numerator`, and
#'   `denominator`.
#' @examples
#' acs_average_specs()
#' @export
acs_average_specs <- function() {
  data.frame(
    average_var = c("B25010_001", "B25010_002", "B25010_003"),
    numerator = c("B25026_001", "B25026_002", "B25026_009"),
    denominator = c("B25003_001", "B25003_002", "B25003_003")
  )
}

#' Check that a ratio's numerator and denominator share an interpolation weight
#' @noRd
check_ratio_weights <- function(
  data,
  numerator_rows,
  denominator_rows,
  numerator,
  denominator,
  weight_col = "weight",
  allow_mixed_weights = FALSE,
  call = caller_env()
) {
  if (length(numerator_rows) == 0 || length(denominator_rows) == 0) {
    return(invisible(NULL))
  }

  if (!has_name(data, weight_col)) {
    if (allow_mixed_weights) {
      return(invisible(NULL))
    }

    cli_abort(
      c(
        "Can't verify the interpolation weights for {.val {numerator}} /
        {.val {denominator}}.",
        "i" = "{.arg data} has no {.field {weight_col}} column.",
        "i" = "Add it (see {.fn use_area_xwalk}), or set
        {.code allow_mixed_weights = TRUE}."
      ),
      call = call
    )
  }

  numerator_weight <- sort(unique(stats::na.omit(data[[weight_col]][numerator_rows])))
  denominator_weight <- sort(unique(stats::na.omit(data[[weight_col]][denominator_rows])))

  if (setequal(numerator_weight, denominator_weight)) {
    return(invisible(NULL))
  }

  if (allow_mixed_weights) {
    cli::cli_inform(
      c(
        "{.val {numerator}} ({.val {numerator_weight}} weight) and
        {.val {denominator}} ({.val {denominator_weight}} weight) use different
        interpolation weights.",
        "i" = "Ratios are unreliable for areas with very few housing units."
      )
    )

    return(invisible(NULL))
  }

  cli_abort(
    c(
      "{.val {numerator}} and {.val {denominator}} use different interpolation
      weights.",
      "x" = "Numerator weight: {.val {numerator_weight}}; denominator weight:
      {.val {denominator_weight}}.",
      "i" = "Ratios of differently weighted counts are unreliable in small
      areas.",
      "i" = "Use the same weight for both (see {.fn acs_universe_weights}) or
      set {.code allow_mixed_weights = TRUE}."
    ),
    call = call
  )
}
