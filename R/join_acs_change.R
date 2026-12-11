#' Join estimates from earlier ACS years and calculate the change
#'
#' [join_acs_change()] adds `estimate_{n}yr`, `perc_estimate_{n}yr`,
#' `estimate_{n}yr_change`, and `perc_{n}yr_change` columns for each value of
#' `n_years`. Earlier estimates are matched on `by` and `year - n` (not row
#' position) so a missing year results in `NA` values instead of a comparison
#' to the wrong year. Rows keep their order.
#'
#' @param data A data frame with one row for each combination of the `by`
#'   columns and `year_col`, and `value_col` (and `moe_col` if `moe` or
#'   `significance` is `TRUE`). If `data` has a `perc_{value_col}` column (for
#'   example from [join_acs_percent()]) the earlier percent is joined too.
#' @param n_years Years between the compared estimates. The default (5, 10)
#'   suits `survey = "acs5"`; use for example `c(1, 5)` with `"acs1"`.
#' @param by Columns identifying one area and variable. Defaults to
#'   `c("geography", "NAME", "variable")`.
#' @param year_col Year column name, Default: 'year' (as added by
#'   [get_acs_ts()]).
#' @param value_col,moe_col Value and margin of error column names (default to
#'   "estimate" and "moe").
#' @param survey Survey the data comes from, as in [tidycensus::get_acs()]:
#'   `"acs5"` (default), `"acs3"`, or `"acs1"`. Sets the shortest `n_years`
#'   for which the margin of error and significance can be calculated, the
#'   number of years each estimate covers (5, 3 or 1).
#' @param moe If `TRUE`, also add `moe_{n}yr` (margin of error of the earlier
#'   estimate), `estimate_{n}yr_change_moe`, and `perc_{n}yr_change_moe`.
#'   Defaults to `FALSE`. The margin of error of the difference is
#'   `sqrt(moe^2 + moe_{n}yr^2)`; the margin of error of the percent change
#'   uses the ratio formula, [tidycensus::moe_ratio()], for the current over
#'   the earlier estimate (the two estimates are independent, and the earlier
#'   one is not a subset of the current one so the proportion formula does not
#'   apply). `NA` if either margin of error is `NA`.
#' @param significance If `TRUE`, add `estimate_{n}yr_change_significant`:
#'   `TRUE` when the absolute change is larger than the margin of error of the
#'   difference (the standard ACS test, equivalent to a z-score above 1.645 at
#'   90 percent confidence). Defaults to `FALSE`. It is computed on the
#'   difference, so it also applies to `perc_{n}yr_change`. The test is at the
#'   confidence level of the input `moe` column (ACS default 90 percent), so
#'   there is no separate level argument.
#' @param digits,perc_digits Digits to round the margin of error of the change
#'   in the estimate (`digits`, Default: 2) and of the percent change
#'   (`perc_digits`, Default: 4) to. Percent change is a proportion, so it
#'   needs more digits.
#' @param metadata_cols Columns that depend only on `variable` and `year` (for
#'   example `table_title` or `column_title`). If given, they are set aside
#'   during the calculation and joined back at the end, which lowers peak memory
#'   for long data. The result is the same as without `metadata_cols`. Errors if
#'   the columns differ between rows with the same `variable` and `year`.
#' @param variable_col Variable column name used with `metadata_cols`, Default:
#'   'variable'.
#'
#' @details
#' With `moe` or `significance`, every value in `n_years` must be at least the
#' number of years the survey covers (5, 3 or 1): estimates from overlapping
#' periods share survey responses, so they are not independent and these
#' formulas do not apply. For example 5-year estimates 3 years apart overlap,
#' but 1-year estimates for consecutive years do not. The handbook notes the
#' formulas do not account for correlation between overlapping periods and
#' points to the Census Bureau's guidance on statistical testing for
#' overlapping multiyear estimates.
#'
#' The margin of error of a percent change is the ratio formula (formula 8
#' reduces to formula 7 in Chapter 8 of the ACS General Handbook, p. 65).
#' @references
#' U.S. Census Bureau (2020). *Understanding and Using American Community
#' Survey Data: What All Data Users Need to Know*. Chapter 8, "Calculating
#' Measures of Error for Derived Estimates," pp. 59-67.
#' <https://www.census.gov/content/dam/Census/library/publications/2020/acs/acs_general_handbook_2020_ch08.pdf>
#' @returns `data` with the new columns placed after `value_col`.
#' @examples
#' data <- data.frame(
#'   geography = "tract",
#'   NAME = c("Tract 1", "Tract 1", "Tract 2", "Tract 2"),
#'   variable = "B01003_001",
#'   year = c(2017, 2022, 2017, 2022),
#'   estimate = c(1000, 1200, 800, 810),
#'   moe = c(100, 120, 90, 90)
#' )
#'
#' join_acs_change(data, n_years = 5, moe = TRUE, significance = TRUE)
#' @export
join_acs_change <- function(
  data,
  n_years = c(5, 10),
  by = c("geography", "NAME", "variable"),
  year_col = "year",
  value_col = "estimate",
  moe_col = "moe",
  moe = FALSE,
  significance = FALSE,
  survey = c("acs5", "acs3", "acs1"),
  digits = 2,
  perc_digits = 4,
  metadata_cols = NULL,
  variable_col = "variable",
  call = caller_env()
) {
  check_data_frame(data, call = call)
  check_character(by, call = call)
  check_bool(moe, call = call)
  check_bool(significance, call = call)
  survey <- arg_match(survey, error_call = call)

  if (!is.numeric(n_years) || length(n_years) == 0 || anyNA(n_years)) {
    cli_abort("{.arg n_years} must be a numeric vector.", call = call)
  }

  survey_years <- c(acs5 = 5, acs3 = 3, acs1 = 1)[[survey]]
  use_moe <- moe || significance

  check_has_name(data, c(by, year_col, value_col), call = call)

  # Earlier years are found by subtracting n from the year
  if (!is.numeric(data[[year_col]])) {
    cli_abort(
      c(
        "{.field {year_col}} must be a numeric column, not
        {.obj_type_friendly {data[[year_col]]}}.",
        "i" = "Convert it, for example with {.code as.integer()}."
      ),
      call = call
    )
  }

  if (use_moe && !has_name(data, moe_col)) {
    cli_abort(
      "{.arg data} needs a {.field {moe_col}} column when {.arg moe} or
      {.arg significance} is {.code TRUE}.",
      call = call
    )
  }

  if (vctrs::vec_duplicate_any(data[c(by, year_col)])) {
    cli_abort(
      c(
        "Each row of {.arg data} must have a unique {.arg by} and
        {.arg year_col}.",
        "i" = "Columns: {.field {c(by, year_col)}}."
      ),
      call = call
    )
  }

  if (use_moe && any(n_years < survey_years)) {
    cli_abort(
      c(
        "Can't calculate the margin of error or significance of change for
        {.arg n_years} below {survey_years} with
        {.code survey = {.val {survey}}}.",
        "x" = "{.arg n_years} is {.val {n_years}}.",
        "i" = "Estimates from periods less than {survey_years} year{?s} apart
        share survey responses, so they are not independent."
      ),
      call = call
    )
  }

  if (length(metadata_cols) > 0) {
    aside <- set_aside_variable_metadata(
      data,
      metadata_cols,
      variable_col = variable_col,
      year_col = year_col,
      call = call
    )

    change <- join_acs_change(
      aside[["data"]],
      n_years = n_years,
      by = by,
      year_col = year_col,
      value_col = value_col,
      moe_col = moe_col,
      moe = moe,
      significance = significance,
      survey = survey,
      digits = digits,
      perc_digits = perc_digits,
      variable_col = variable_col,
      call = call
    )

    return(
      restore_variable_metadata(
        change,
        lookup = aside[["lookup"]],
        original_names = names(data),
        value_col = value_col,
        variable_col = variable_col,
        year_col = year_col
      )
    )
  }

  perc_col <- paste0("perc_", value_col)
  has_perc <- has_name(data, perc_col)

  for (n in n_years) {
    cols <- acs_change_col_names(n, value_col, moe_col)

    prior_cols <- c(by, year_col, value_col)

    if (has_perc) {
      prior_cols <- c(prior_cols, perc_col)
    }

    if (use_moe) {
      prior_cols <- c(prior_cols, moe_col)
    }

    prior_data <- data[prior_cols]
    prior_data[[year_col]] <- prior_data[[year_col]] + n

    prior_names <- c(
      set_names(cols[["value"]], value_col),
      set_names(cols[["perc_value"]], perc_col),
      set_names(cols[["moe"]], moe_col)
    )
    prior_names <- prior_names[names(prior_names) %in% prior_cols]
    names(prior_data)[match(names(prior_names), names(prior_data))] <-
      unname(prior_names)

    data <- dplyr::left_join(
      data,
      prior_data,
      by = c(by, year_col),
      na_matches = "never"
    )

    value <- data[[value_col]]
    earlier <- data[[cols[["value"]]]]

    percent_change <- (value / earlier) - 1
    # A zero earlier estimate has no percent change
    percent_change[!is.finite(percent_change)] <- NA_real_

    data[[cols[["value_change"]]]] <- value - earlier
    data[[cols[["perc_change"]]]] <- percent_change

    if (use_moe) {
      change <- data[[cols[["value_change"]]]]
      change_moe <- sqrt(data[[moe_col]]^2 + data[[cols[["moe"]]]]^2)

      if (moe) {
        # Handbook formula (8) reduces to the ratio formula (7)
        perc_moe <- tidycensus::moe_ratio(
          num = value,
          denom = earlier,
          moe_num = data[[moe_col]],
          moe_denom = data[[cols[["moe"]]]]
        )
        # Zero or missing earlier estimates give Inf/NaN
        perc_moe[!is.finite(perc_moe)] <- NA_real_

        data[[cols[["value_change_moe"]]]] <- round(change_moe, digits)
        data[[cols[["perc_change_moe"]]]] <- round(perc_moe, perc_digits)
      }

      if (significance) {
        data[[cols[["significant"]]]] <- abs(change) > change_moe
      }

      if (!moe) {
        # The earlier moe was only needed for the significance test
        data[[cols[["moe"]]]] <- NULL
      }
    }
  }

  # Keep each value of `n_years` together: its base columns, then the optional
  # margin of error and significance columns that exist
  change_cols <- unlist(
    lapply(n_years, acs_change_col_names, value_col = value_col, moe_col = moe_col),
    use.names = FALSE
  )

  dplyr::relocate(
    data,
    dplyr::any_of(change_cols),
    .after = dplyr::all_of(value_col)
  )
}

#' Set aside columns that depend only on the variable and year
#'
#' Long ACS data repeats columns such as `table_title` on every row. Setting
#' them aside before a memory-heavy step and restoring them from a small lookup
#' afterward lowers peak memory. See [join_acs_change()].
#'
#' @inheritParams join_acs_change
#' @returns A list with `data` (without `metadata_cols`) and `lookup` (one row
#'   per `variable_col` and `year_col`).
#' @noRd
set_aside_variable_metadata <- function(
  data,
  metadata_cols,
  variable_col = "variable",
  year_col = "year",
  call = caller_env()
) {
  key_cols <- c(variable_col, year_col)
  missing_cols <- setdiff(c(key_cols, metadata_cols), names(data))

  if (length(missing_cols) > 0) {
    cli_abort(
      "{.arg data} must have {.field {missing_cols}} column{?s}.",
      call = call
    )
  }

  lookup <- vctrs::vec_unique(data[c(key_cols, metadata_cols)])

  if (nrow(lookup) != vctrs::vec_unique_count(data[key_cols])) {
    cli_abort(
      c(
        "{.arg metadata_cols} must not vary within a {.field {variable_col}}
        and {.field {year_col}}.",
        "i" = "Columns: {.field {metadata_cols}}."
      ),
      call = call
    )
  }

  list(
    data = data[setdiff(names(data), metadata_cols)],
    lookup = lookup
  )
}

#' Join columns set aside by `set_aside_variable_metadata()` back to the data
#'
#' @param data Data with `variable_col` and `year_col` columns.
#' @param lookup The `lookup` from `set_aside_variable_metadata()`.
#' @param original_names Column names of the data before columns were set aside.
#'   Columns added since then are placed after `value_col`.
#' @inheritParams join_acs_change
#' @returns `data` with the set aside columns restored.
#' @noRd
restore_variable_metadata <- function(
  data,
  lookup,
  original_names,
  value_col = "estimate",
  variable_col = "variable",
  year_col = "year"
) {
  key_cols <- c(variable_col, year_col)
  lookup_row <- vctrs::vec_match(data[key_cols], lookup[key_cols])

  for (col in setdiff(names(lookup), key_cols)) {
    data[[col]] <- lookup[[col]][lookup_row]
  }

  added_cols <- setdiff(names(data), original_names)
  n_before <- match(value_col, original_names)

  data[c(
    original_names[seq_len(n_before)],
    added_cols,
    original_names[-seq_len(n_before)]
  )]
}

#' Names of the columns [join_acs_change()] adds for `n` years
#'
#' The order of the result is the order of the columns in the output.
#'
#' @param n Number of years between the compared estimates.
#' @inheritParams join_acs_change
#' @returns A named character vector.
#' @noRd
acs_change_col_names <- function(n, value_col = "estimate", moe_col = "moe") {
  c(
    value = paste0(value_col, "_", n, "yr"),
    perc_value = paste0("perc_", value_col, "_", n, "yr"),
    value_change = paste0(value_col, "_", n, "yr_change"),
    perc_change = paste0("perc_", n, "yr_change"),
    moe = paste0(moe_col, "_", n, "yr"),
    value_change_moe = paste0(value_col, "_", n, "yr_change_moe"),
    perc_change_moe = paste0("perc_", n, "yr_change_moe"),
    significant = paste0(value_col, "_", n, "yr_change_significant")
  )
}
