#' Collapse variables into a new label column using `forcats::fct_collapse()`
#'
#' [collapse_acs_variables()] uses [forcats::fct_collapse()] to aggregate
#' variables while creating a new label column. Variables are collapsed within
#' each value of `name_col` and, if `data` has them, each `geography` and
#' `year`, so data stacked across years or geographies (such as the output of
#' [get_acs_ts()]) is not summed across them. Other columns are retained in
#' list columns of unique values. If the data has percent columns
#' (`perc_estimate` and `perc_moe`) and denominator columns, the percents are
#' calculated again from the collapsed estimates. To group by additional
#' variables, pass a grouped data frame to data and set `.add = TRUE`.
#'
#' @section Margins of error:
#'
#' Margins of error of collapsed estimates are calculated as the square root of
#' the sum of the squared margins of error of the component estimates (formula 1
#' in Chapter 8 of the ACS General Handbook, U.S. Census Bureau 2020), with only
#' the largest margin of error counted once among zero estimates (see
#' [tidycensus::moe_sum()]). This assumes the component estimates are
#' independent.
#'
#' Percent margins of error use the handbook's formula for proportions (formula
#' 6), with the collapsed estimate as the numerator and the denominator from the
#' denominator columns. If the value under the square root is negative the ratio
#' formula (formula 7) is used instead. The percent is `NA` if the variables in
#' a group do not all have the same denominator, or if the denominator is
#' missing or zero.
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
#' @returns A tibble with one row for each group and label:
#'   - The grouping columns: `name_col`, `geography` and `year` if `data` has
#'     them, and the groups of `data` if `.add = TRUE`.
#'   - `label_col`: a factor (not an ordered factor) with levels in the order
#'     the collapsed categories first appear in `data`, and `other_level`
#'     last. Plots such as [plot_acs_col()] use this order.
#'   - `variable_col`: a list column of the variables in each label.
#'   - `value_col` and `moe_col`: the collapsed estimate and margin of error
#'     (see "Margins of error"), rounded to `digits`.
#'   - `perc_estimate` and `perc_moe`, if `data` has percent and denominator
#'     columns.
#'   - Reliability columns from [assign_acs_reliability()], if `reliability =
#'     TRUE`.
#'   - Every other column of `data` as a list column of its unique values in
#'     the group.
#' @param data ACS data frame input.
#' @inheritParams forcats::fct_collapse
#' @param name_col Name column name, Default: 'NAME'
#' @param variable_col Variable column name, Default: 'variable'
#' @param label_col Label column name, Default: 'label'. Label is a factor
#'   column added to the returned data frame.
#' @param value_col,moe_col Value and margin of error column names (default to
#'   "estimate" and "moe").
#' @param na.rm Passed to [sum()], Default: `TRUE`
#' @param na_zero If `TRUE`, and the collapsed sum of a MOE is 0, replaced MOE
#'   value with `NA`. This also applies to the percent margin of error, which
#'   is beneficial for percent estimates when the margin of error falls below
#'   1% and is rounded to 0 with the default number of digits.
#' @param digits Passed to [round()], Default: 2
#' @param extensive Must be `TRUE`. Collapsing intensive variables such as
#'   medians or averages is not supported and `FALSE` is an error.
#' @examples
#' \dontrun{
#' if (interactive()) {
#'   edu_data <- get_acs_tables(
#'     "county",
#'     table = "B15003",
#'     state = "MD",
#'     county = "Baltimore city"
#'   )
#'
#'   table_vars <- acs_table_variables("B15003")
#'
#'   collapse_acs_variables(
#'     edu_data,
#'     "Total" = table_vars[1],
#'     "5th Grade or less" = table_vars[5:9],
#'     "6th to 8th Grade" = table_vars[10:12],
#'     "9th to 11th Grade" = table_vars[13:15],
#'     other_level = "Other"
#'   )
#' }
#' }
#' @seealso
#'  [forcats::fct_collapse()], `camiller::add_grps()`
#' @rdname collapse_acs_variables
#' @inheritParams dplyr::group_by
#' @param reliability If `TRUE`, use [assign_acs_reliability()] to assign a
#'   reliability value to estimate values based on the specified `moe_level`.
#' @inheritParams assign_acs_reliability
#' @export
#' @importFrom dplyr group_by mutate all_of
collapse_acs_variables <- function(
  data,
  ...,
  other_level = NULL,
  name_col = "NAME",
  variable_col = "variable",
  label_col = "label",
  value_col = "estimate",
  moe_col = "moe",
  moe_level = 90,
  reliability = FALSE,
  na.rm = TRUE,
  na_zero = TRUE,
  digits = 2,
  .add = FALSE,
  extensive = TRUE
) {
  check_has_name(data, c(variable_col, value_col, moe_col))
  check_installed("forcats")

  if (has_name(data, name_col)) {
    check_string(name_col, allow_empty = FALSE)
    data <- dplyr::group_by(data, .data[[name_col]], .add = .add)
  }

  # Collapse within each geography and year, as replace_acs_medians() does,
  # so stacked data is not summed across them
  by_cols <- intersect(c("geography", "year"), names(data))
  data <- dplyr::group_by(data, dplyr::across(all_of(by_cols)), .add = TRUE)

  data <- dplyr::mutate(
    data,
    "{label_col}" := forcats::fct_inorder(.data[[variable_col]]),
    "{label_col}" := forcats::fct_collapse(
      .f = .data[[label_col]],
      ...,
      other_level = other_level
    ),
    .after = all_of(variable_col)
  )

  data <- dplyr::group_by(data, .data[[label_col]], .add = TRUE)

  if (!is_true(extensive)) {
    cli_abort(
      c(
        "{.arg extensive} must be {.code TRUE}.",
        "x" = "Collapsing intensive variables (e.g. medians or averages) is
          not supported.",
        "i" = "A sum of intensive variables is not meaningful."
      )
    )
  }

  summarise_acs_extensive(
    data = data,
    name_col = name_col,
    variable_col = variable_col,
    label_col = label_col,
    value_col = value_col,
    moe_col = moe_col,
    moe_level = moe_level,
    reliability = reliability,
    na.rm = na.rm,
    na_zero = na_zero,
    digits = digits
  )
}

#' @noRd
moe_sum_safe <- function(
  moe,
  estimate,
  na.rm = TRUE,
  na_zero = TRUE,
  digits = 2
) {
  # `sum()` needs `na.rm` too: otherwise one missing MOE makes the test `NA`
  # and the whole group's MOE is lost even when `na.rm = TRUE`.
  all_missing <- all(is.na(moe))
  all_zero <- na_zero && isTRUE(sum(moe, na.rm = na.rm) == 0)

  if (all_missing || all_zero) {
    return(NA_real_)
  }

  round_if(
    tidycensus::moe_sum(
      moe,
      estimate = estimate,
      na.rm = na.rm
    ),
    digits = digits
  )
}

#' Calculate percent columns from collapsed estimates
#'
#' Percents and their margins of error can't be summed, so they are calculated
#' from the collapsed estimate and the denominator. The percent margin of error
#' uses the handbook's formula for proportions (formula 6 in Chapter 8 of the
#' ACS General Handbook, p. 64, falling back to the ratio formula 7 on p. 65 if
#' the value under the root is negative; see also "Proportions/Percents" in the
#' Worked Examples for Approximating Standard Errors). A denominator is only
#' used if every variable in the group has the same one. Otherwise the percent
#' is `NA`.
#'
#' - <https://www.census.gov/content/dam/Census/library/publications/2020/acs/acs_general_handbook_2020_ch08.pdf>
#' - <https://www2.census.gov/programs-surveys/acs/tech_docs/accuracy/2019_ACS_Accuracy_Document_Worked_Examples.pdf>
#'
#' @param data Collapsed data with list columns of the unique denominator
#'   estimate and margin of error.
#' @noRd
collapse_acs_percent <- function(
  data,
  value_col = "estimate",
  moe_col = "moe",
  perc_cols = acs_perc_cols(value_col, moe_col),
  denominator_cols = paste0("denominator_", c(value_col, moe_col)),
  na_zero = TRUE,
  digits = 2
) {
  single_value <- function(x) {
    x <- unique(unlist(x))
    x <- x[!is.na(x)]
    if (length(x) == 1) x else NA_real_
  }

  denominator <- vapply(data[[denominator_cols[[1]]]], single_value, numeric(1))
  denominator_moe <- vapply(
    data[[denominator_cols[[2]]]],
    single_value,
    numeric(1)
  )

  # A zero denominator has no percent
  denominator[denominator == 0] <- NA_real_

  perc_estimate <- round(data[[value_col]] / denominator, digits = digits)

  perc_moe <- round(
    moe_prop_handbook(
      data[[value_col]],
      denominator,
      data[[moe_col]],
      denominator_moe
    ),
    digits = digits
  )

  if (na_zero) {
    perc_moe[!is.na(perc_moe) & perc_moe == 0] <- NA_real_
  }

  dplyr::mutate(
    data,
    "{perc_cols[[1]]}" := perc_estimate,
    "{perc_cols[[2]]}" := perc_moe,
    .after = dplyr::all_of(moe_col)
  )
}

#' Summarise ACS data assuming extensive variables
#'
#' @importFrom dplyr summarise across
#' @importFrom tidycensus moe_sum
#' @noRd
summarise_acs_extensive <- function(
  data,
  name_col = "NAME",
  variable_col = "variable",
  label_col = "label",
  value_col = "estimate",
  moe_col = "moe",
  moe_level = 90,
  reliability = FALSE,
  na.rm = TRUE,
  na_zero = TRUE,
  digits = 2
) {
  perc_cols <- acs_perc_cols(
    value_col = value_col,
    moe_col = moe_col
  )

  denominator_cols <- paste0("denominator_", c(value_col, moe_col))
  has_perc <- all(has_name(data, c(perc_cols, denominator_cols)))

  # Sums are left unrounded until percents and reliability are calculated
  data <- dplyr::summarise(
    data,
    "{variable_col}" := list(unique(.data[[variable_col]])),
    "{value_col}" := sum(.data[[value_col]], na.rm = na.rm),
    "{moe_col}" := moe_sum_safe(
      .data[[moe_col]],
      .data[[value_col]],
      na.rm = na.rm,
      na_zero = na_zero,
      digits = NULL
    ),
    dplyr::across(
      -any_of(
        c(name_col, label_col, variable_col, value_col, moe_col, perc_cols)
      ),
      function(x) {
        list(unique(x))
      }
    ),
    .groups = "drop"
  )

  if (has_perc) {
    data <- collapse_acs_percent(
      data,
      value_col = value_col,
      moe_col = moe_col,
      perc_cols = perc_cols,
      denominator_cols = denominator_cols,
      na_zero = na_zero,
      digits = digits
    )
  }

  if (reliability) {
    data <- data |>
      assign_acs_reliability(
        value_col = value_col,
        moe_col = moe_col,
        moe_level = moe_level
      )
  }

  data[[value_col]] <- round(data[[value_col]], digits = digits)
  data[[moe_col]] <- round(data[[moe_col]], digits = digits)

  data
}
