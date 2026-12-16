#' Approximate a median and its margin of error from binned ACS counts
#'
#' Counts are additive across tracts but medians are not, so the median of an
#' area built from tracts (for example with [use_area_xwalk()]) should be
#' recalculated from the interpolated counts in each bin of a table such as
#' household income (B19001), not averaged from tract medians.
#' [approx_acs_median()] interpolates the median from the bins and calculates
#' a margin of error using the method in the Census Bureau's accuracy
#' statements for PUMS data. [replace_acs_medians()] does this for the median
#' variables in [acs_median_specs()] in long ACS data.
#'
#' These functions are an R port of the approach in the
#' [census-data-aggregator](https://github.com/datadesk/census-data-aggregator#approximating-medians)
#' Python package (`approximate_median()`) by the Los Angeles Times Data Desk
#' (MIT license; see `inst/COPYRIGHTS`). Differences from the original:
#' - Bins are continuous intervals `[lower, upper)` and bounds are parsed from
#'   ACS column titles, so "$10,000 to $14,999" becomes `[10000, 15000)`.
#' - An open-ended bin has an `NA` upper bound (or `-Inf` lower bound) rather
#'   than an arbitrary maximum. If the median falls in it, the estimate and
#'   margin of error are `NA` and `open_ended` is `TRUE`. If the median can be
#'   interpolated but either bound of its margin of error falls in an
#'   open-ended bin, the estimate is kept, the margin of error is `NA`, and
#'   `moe_open_ended` is `TRUE`.
#' - `method = "pareto"` offers Pareto interpolation within a bin (the original
#'   only offers it for means).
#'
#' @details
#' The margin of error is `qnorm(0.5 + level / 200)` times the standard error,
#' with the standard error found by interpolating the values at the 50th
#' percentile plus and minus the standard error of the percentile
#' (`design_factor * sqrt((100 - p) / (n * p) * 50^2) / 100`, with `p` the
#' sampling percentage and `n` the total count), following the Census Bureau's
#' PUMS accuracy statement.
#'
#' @param n Counts in each bin (without the table total).
#' @param lower,upper Bin bounds. `upper` is `NA` for an open-ended top bin
#'   and `lower` is `-Inf` for an open-ended bottom bin.
#' @param sampling_percentage Percent of the universe sampled. For example,
#'   [acs_sampling_percentage()] returns the realized interview rate in the
#'   county. The Data Desk lists 2.5 (1-year ACS) and 12.5 (5-year ACS). If
#'   `NULL`, no margin of error is returned.
#' @param design_factor Design factor, Default: 1 (no adjustment). The Census
#'   Bureau publishes design factors for PUMS characteristics, not for tables.
#'   With the realized interview rate, a design factor of 1 gave margins of
#'   error close to published tract margins of error in four counties (see
#'   [acs_sampling_percentage()]).
#' @param method Interpolation within bins, `"linear"` (default, uniform within
#'   a bin) or `"pareto"` (falls back to linear where undefined, such as when
#'   `lower` is 0).
#' @param level Confidence level of the margin of error in percent, Default: 90
#'   (the ACS level).
#' @returns A one row data frame with `estimate`, `moe`, `se`, `total` (the sum
#'   of `n`), `open_ended` (`TRUE` when the median is in a bin open at either
#'   end), and `moe_open_ended` (`TRUE` when the median is interpolated but a
#'   bound of its margin of error is in an open-ended bin).
#' @references
#' Los Angeles Times Data Desk. *census-data-aggregator*.
#' <https://github.com/datadesk/census-data-aggregator>
#'
#' U.S. Census Bureau. *PUMS Accuracy of the Data* (statement for each year),
#' "Standard errors of medians". <https://www.census.gov/programs-surveys/acs/microdata/documentation.html>
#' @examples
#' approx_acs_median(
#'   n = c(10, 20, 10),
#'   lower = c(0, 10, 20),
#'   upper = c(10, 20, 30),
#'   sampling_percentage = 12.5
#' )
#' @export
approx_acs_median <- function(
  n,
  lower,
  upper,
  sampling_percentage = NULL,
  design_factor = 1,
  method = c("linear", "pareto"),
  level = 90
) {
  method <- arg_match(method)

  ord <- order(lower)
  n <- n[ord]
  lower <- lower[ord]
  upper <- upper[ord]

  total <- sum(n)
  estimate <- interp_quantile(0.5, n, lower, upper, method)
  # With counts, a missing median can only be in an open-ended bin
  open_ended <- is.na(estimate) && !anyNA(n) && isTRUE(total > 0)
  moe_open_ended <- FALSE

  moe <- se <- NA_real_

  if (!is.null(sampling_percentage) && !is.na(estimate)) {
    se_p <- design_factor *
      sqrt((100 - sampling_percentage) / (total * sampling_percentage) * 50^2) /
      100

    bounds <- interp_quantile(
      c(max(0, 0.5 - se_p), min(1, 0.5 + se_p)),
      n,
      lower,
      upper,
      method
    )

    # Counts are complete here, so a missing bound is in an open-ended bin
    moe_open_ended <- anyNA(bounds)
    se <- (bounds[2] - bounds[1]) / 2
    moe <- stats::qnorm(0.5 + level / 200) * se
  }

  data.frame(
    estimate = estimate,
    moe = moe,
    se = se,
    total = total,
    open_ended = open_ended,
    moe_open_ended = moe_open_ended
  )
}

#' Value at a cumulative proportion of a binned distribution
#'
#' @param p Cumulative proportion(s) between 0 and 1.
#' @param n Bin counts, ordered by `lower`.
#' @inheritParams approx_acs_median
#' @returns A numeric vector the length of `p`; `NA` if the value falls in an
#'   open-ended bin or counts are missing or zero.
#' @noRd
interp_quantile <- function(
  p,
  n,
  lower,
  upper,
  method = c("linear", "pareto")
) {
  method <- arg_match(method)
  total <- sum(n)

  if (anyNA(n) || !is.finite(total) || total <= 0) {
    return(rep(NA_real_, length(p)))
  }

  cum <- cumsum(n)

  vapply(
    p,
    function(p_i) {
      target <- p_i * total
      idx <- which(cum >= target & n > 0)[1]

      # A bin open at either end can't be interpolated
      if (is.na(idx) || is.na(upper[idx]) || !is.finite(lower[idx])) {
        return(NA_real_)
      }

      lo <- lower[idx]
      hi <- upper[idx]
      below <- cum[idx] - n[idx]

      if (method == "pareto" && lo > 0 && cum[idx] < total && p_i < 1) {
        f_a <- below / total
        f_b <- cum[idx] / total
        theta <- log((1 - f_a) / (1 - f_b)) / log(hi / lo)

        if (is.finite(theta) && theta > 0) {
          return(lo * ((1 - f_a) / (1 - p_i))^(1 / theta))
        }
      }

      lo + (target - below) / n[idx] * (hi - lo)
    },
    numeric(1)
  )
}

#' Parse bin bounds from ACS column titles
#'
#' [parse_acs_bin_bounds()] turns the column titles of a binned ACS table into
#' the `lower` and `upper` bounds used by [approx_acs_median()]. Bins are
#' intervals `[lower, upper)`. A closed range such as "$10,000 to $14,999"
#' covers values up to the next value at the precision of its upper bound, so
#' it becomes `[10000, 15000)`, "10.0 to 14.9 percent" becomes `[10, 15)`, and
#' ".50 to .99" becomes `[0.5, 1)`.
#'
#' @param title Character vector of ACS column titles, for example "Less than
#'   $10,000", "$10,000 to $14,999", "$200,000 or more", "5 to 9 years",
#'   "20 years", "85 years and over", "1.51 or more occupants per room".
#' @returns A data frame with `lower` and `upper` columns. `upper` is `NA` for
#'   open-ended top bins; `lower` is `-Inf` for open-ended bottom bins such as
#'   "Built 1939 or earlier". Titles without numbers (totals) get `NA`.
#' @examples
#' parse_acs_bin_bounds(
#'   c("Less than $10,000", "$10,000 to $14,999", "$200,000 or more")
#' )
#'
#' parse_acs_bin_bounds(c("Under .50", ".50 to .99", "2.00 and over"))
#' @export
parse_acs_bin_bounds <- function(title) {
  check_character(title)

  # Numbers as text so the precision of each bound is kept; ".50" has no
  # leading digit in ratio of income to poverty level tables
  num_text <- stringr::str_extract_all(
    stringr::str_remove_all(title, ","),
    "[0-9]*\\.?[0-9]+"
  )
  nums <- lapply(num_text, as.numeric)
  has_nums <- lengths(nums) > 0

  # The open-ended phrase follows the number, with at most one word between
  # ("85 years and over", "50.0 percent or more"), and may be followed by
  # more words ("1.51 or more occupants per room")
  after_number <- function(phrase) {
    stringr::regex(
      paste0("[0-9](\\s+[a-z]+)?\\s+(", phrase, ")\\b"),
      ignore_case = TRUE
    )
  }

  # "Less than $10,000", "Under 5 years", "Under .50": [0, X)
  is_less <- stringr::str_detect(
    title,
    stringr::regex("^(less than|under)\\b", ignore_case = TRUE)
  )
  # "$200,000 or more", "85 years and over", "Built 2020 or later": [X, Inf)
  is_more <- stringr::str_detect(title, after_number("or more|and over|or later")) |
    stringr::str_detect(title, "\\+$")
  # "Built 1939 or earlier", "0.50 or less occupants per room": (-Inf, X]
  is_earlier <- stringr::str_detect(title, after_number("or earlier|or less"))

  first <- vapply(nums, \(x) if (length(x)) min(x) else NA_real_, numeric(1))

  # A closed upper bound B covers values up to the next value at the precision
  # of B: "$14,999" -> 15000, "14.9" -> 15, ".99" -> 1
  next_after_last <- vapply(
    num_text,
    function(x) {
      if (!length(x)) {
        return(NA_real_)
      }
      last <- x[[which.max(as.numeric(x))]]
      decimals <- nchar(stringr::str_extract(last, "(?<=\\.)[0-9]+"))
      decimals <- if (is.na(decimals)) 0 else decimals
      round(as.numeric(last) + 10^-decimals, decimals)
    },
    numeric(1)
  )
  last <- vapply(nums, \(x) if (length(x)) max(x) else NA_real_, numeric(1))

  lower <- dplyr::case_when(
    !has_nums ~ NA_real_,
    is_earlier ~ -Inf,
    is_less ~ 0,
    .default = first
  )

  upper <- dplyr::case_when(
    !has_nums | is_more ~ NA_real_,
    is_less ~ last,
    .default = next_after_last
  )

  data.frame(lower = lower, upper = upper)
}

#' Approximate medians for each group of a long data frame of bin counts
#'
#' [approx_acs_median_by()] calls [approx_acs_median()] for each group of a
#' long data frame with one row per group and bin, such as interpolated bin
#' counts from [use_area_xwalk()] with bounds from [parse_acs_bin_bounds()].
#' [replace_acs_medians()] uses it to replace median variables in ACS data.
#'
#' @param data Long data frame with one row per group and bin.
#' @param .by Character vector of grouping columns. Groups with missing values
#'   in these columns are kept.
#' @param n_col,lower_col,upper_col Columns with bin counts and bounds.
#' @param sampling_percentage `NULL`, a single percentage, or one percentage
#'   for each row of `data` (the first row of each group is used). Groups with
#'   a missing percentage get no margin of error.
#' @param ... Passed to [approx_acs_median()].
#' @inheritParams rlang::args_error_context
#' @returns One row per group with the `.by` columns and the
#'   [approx_acs_median()] columns.
#' @examples
#' bins <- data.frame(
#'   NAME = rep(c("Area A", "Area B"), each = 3),
#'   estimate = c(10, 20, 10, 5, 5, 30),
#'   lower = c(0, 10, 20),
#'   upper = c(10, 20, 30)
#' )
#'
#' approx_acs_median_by(bins, .by = "NAME", sampling_percentage = 12.5)
#' @export
approx_acs_median_by <- function(
  data,
  .by,
  n_col = "estimate",
  lower_col = "lower",
  upper_col = "upper",
  sampling_percentage = NULL,
  ...,
  call = caller_env()
) {
  check_data_frame(data, call = call)
  check_character(.by, call = call)
  check_has_name(data, c(.by, n_col, lower_col, upper_col), call = call)

  if (
    !is.null(sampling_percentage) &&
      !length(sampling_percentage) %in% c(1, nrow(data))
  ) {
    cli_abort(
      "{.arg sampling_percentage} must have length 1 or {nrow(data)} (one value
      for each row of {.arg data}), not {length(sampling_percentage)}.",
      call = call
    )
  }

  if (length(sampling_percentage) == 1) {
    sampling_percentage <- rep(sampling_percentage, nrow(data))
  }

  # vec_split() keeps groups with NA keys (split() drops them)
  pieces <- vctrs::vec_split(seq_len(nrow(data)), data[.by])

  medians <- lapply(pieces[["val"]], function(rows) {
    rate <- sampling_percentage[rows[[1]]]

    approx_acs_median(
      n = data[[n_col]][rows],
      lower = data[[lower_col]][rows],
      upper = data[[upper_col]][rows],
      sampling_percentage = if (is.null(rate) || is.na(rate)) NULL else rate,
      ...
    )
  })

  vctrs::vec_cbind(
    pieces[["key"]],
    vctrs::vec_rbind(!!!medians)
  )
}

#' ACS sample sizes and sampling percentages for the margin of error of a median
#'
#' [get_acs_sample_size()] downloads the ACS sample size (table B98001) and the
#' number of housing units (B25001) with [tidycensus::get_acs()] and calculates
#' the share of housing units in the sample. [acs_sampling_percentage()] looks
#' up the percentage for a place and year in that table, for use as the
#' `sampling_percentage` of [approx_acs_median()] and [replace_acs_medians()].
#'
#' The *realized* interview rate (`pct_interviews`: final housing unit
#' interviews divided by housing units) is the default. It was compared with
#' published tract margins of error for median household income (B19013 from
#' B19001), home value (B25077 from B25075), and age (B01002 from B01001) in
#' Baltimore City, Baltimore County, Philadelphia, and Richmond in the 2015,
#' 2019, 2022, and 2024 5-year ACS (`dev/benchmark-median-moe.R` in the
#' package source). With a design factor of 1, the median ratio of
#' approximate to published margin of error was closer to 1 with the realized
#' interview rate than with the initial addresses selected rate
#' (`pct_initial`) or the nominal 12.5 percent in 44 of 48 places, years, and
#' medians (the others: home value in 2015 and 2019, where the realized rate
#' gave ratios of 1.16 to 1.18). Median ratios with the realized rate were
#' 0.96 to 1.18 for home value, 0.75 to 1.06 for income, and 0.76 to 1.00 for
#' age. For income and age they were lower in 2022 and 2024 (0.75 to 0.85)
#' than in 2015 and 2019 (0.80 to 1.06) in every place, so approximate margins
#' of error for those medians are likely too small in recent years. Ratios
#' for single tracts vary (10th to 90th percentile about 0.45 to 1.8).
#' B98001 is not published below the county level so the county rate applies
#' to all tracts and areas in the county.
#'
#' @param geography Geography of the sample size: `"county"` (default),
#'   `"state"`, or `"us"`.
#' @param state,county Passed to [tidycensus::get_acs()].
#' @param year ACS end year(s), Default: [acs_default_year()].
#' @param survey Passed to [tidycensus::get_acs()], Default: `"acs5"`.
#' @param ... Additional parameters passed to [tidycensus::get_acs()]. `output`
#'   must be `"tidy"` (the default) if supplied.
#' @returns [get_acs_sample_size()] returns a tibble with one row per place and
#'   year: `geoid`, `name`, `year`, `housing_units`, `initial_addresses`,
#'   `final_interviews`, `pct_initial`, and `pct_interviews`.
#' @examples
#' \dontrun{
#' sample_size <- get_acs_sample_size(state = "MD", county = "Baltimore city", year = 2022)
#' acs_sampling_percentage(2022, geoid = "24510", sample_size = sample_size)
#' }
#' @export
get_acs_sample_size <- function(
  geography = "county",
  state = NULL,
  county = NULL,
  year = acs_default_year(),
  survey = "acs5",
  ...
) {
  geography <- arg_match0(geography, c("county", "state", "us"))
  if (
    !is.numeric(year) ||
      length(year) == 0 ||
      anyNA(year) ||
      any(year != trunc(year))
  ) {
    cli_abort("{.arg year} must be one or more whole numbers.")
  }
  dots <- tidy_output_params(...)

  variables <- c(
    initial_addresses = "B98001_001",
    final_interviews = "B98001_002",
    housing_units = "B25001_001"
  )

  sample_size <- with_purrr_parent_error(
    purrr::map(
      year,
      \(year_i) {
        data <- exec(
          tidycensus::get_acs,
          geography = geography,
          variables = variables,
          state = state,
          county = county,
          year = year_i,
          survey = survey,
          !!!dots
        )

        data <- tidyr::pivot_wider(
          data[c("GEOID", "NAME", "variable", "estimate")],
          names_from = "variable",
          values_from = "estimate"
        )

        tibble::tibble(
          geoid = data[["GEOID"]],
          name = data[["NAME"]],
          year = year_i,
          housing_units = data[["housing_units"]],
          initial_addresses = data[["initial_addresses"]],
          final_interviews = data[["final_interviews"]]
        )
      }
    )
  )

  sample_size <- purrr::list_rbind(sample_size)
  sample_size[["pct_initial"]] <- sample_size[["initial_addresses"]] /
    sample_size[["housing_units"]] *
    100
  sample_size[["pct_interviews"]] <- sample_size[["final_interviews"]] /
    sample_size[["housing_units"]] *
    100

  sample_size
}

#' @rdname get_acs_sample_size
#' @param geoid GEOID of the place (for example a county), one value or one
#'   for each `year`. Required: the rate differs between places.
#' @param sample_size Data frame with `geoid`, `year`, and the rate column
#'   (`pct_interviews` or `pct_initial`), such as the output of
#'   [get_acs_sample_size()].
#' @param type `"interviews"` (default, the realized rate) or `"initial"`.
#' @returns [acs_sampling_percentage()] returns a numeric vector of
#'   percentages the length of `year` (`NA` where `sample_size` has no row for
#'   the place and year).
#' @export
acs_sampling_percentage <- function(
  year,
  geoid,
  sample_size,
  type = c("interviews", "initial"),
  call = caller_env()
) {
  type <- arg_match(type, error_call = call)
  col <- switch(type, interviews = "pct_interviews", initial = "pct_initial")

  if (missing(geoid) || is.null(geoid)) {
    cli_abort(
      c(
        "{.arg geoid} is required.",
        "i" = "The sampling percentage differs between places, so a rate for
        another place gives the wrong margin of error."
      ),
      call = call
    )
  }

  check_data_frame(sample_size, call = call)
  check_has_name(sample_size, c("geoid", "year", col), call = call)

  if (!length(geoid) %in% c(1, length(year))) {
    cli_abort(
      "{.arg geoid} must have one value or one for each {.arg year}.",
      call = call
    )
  }

  key <- paste(as.character(geoid), year)
  table_key <- paste(as.character(sample_size[["geoid"]]), sample_size[["year"]])

  sample_size[[col]][match(key, table_key)]
}

#' Median variables that can be recalculated from a binned count table
#'
#' [acs_median_specs()] is the default `specs` for [replace_acs_medians()].
#' `ids` are the line numbers of the bins in `bin_table`, or `NULL` to use every
#' row of the table whose title parses as a bin, which skips totals, subtotals,
#' and "No cash rent". Bin line numbers change between ACS vintages for the
#' rent, value, and year built tables so `NULL` is preferred. The total median
#' age (B01002_001) adds the male and female bins in B01001.
#'
#' Median gross rent by bedrooms (B25031_002 to B25031_004) uses table B25068
#' (bedrooms by gross rent) with explicit line numbers (the same in every
#' 5-year vintage from 2010 to 2024: bedroom groups of 9 lines with the six
#' rent bins at lines 4-9, 13-18, 22-27). B25031_001 is the same median as
#' B25064_001 so it uses the finer B25063 bins. B25068 has no groups for 3, 4
#' and 5 or more bedrooms so B25031_005-007 can't be recalculated. Its six bins
#' are coarse: against published tract medians the error is about 4-5 percent
#' (median) and 10-18 percent (90th percentile), and the median falls in the
#' open-ended top bin in 12-26 percent of tract-years.
#'
#' @returns A data frame with `median_var`, `bin_table`, and the list column
#'   `ids`.
#' @examples
#' acs_median_specs()
#' @export
acs_median_specs <- function() {
  tibble::tribble(
    ~median_var,  ~bin_table, ~ids,
    "B19013_001", "B19001",   NULL,
    "B25077_001", "B25075",   NULL,
    "B25064_001", "B25063",   NULL,
    "B25035_001", "B25034",   NULL,
    "B01002_001", "B01001",   c(3:25, 27:49),
    "B01002_002", "B01001",   3:25,
    "B01002_003", "B01001",   27:49,
    "B25031_001", "B25063",   NULL,
    "B25031_002", "B25068",   4:9,
    "B25031_003", "B25068",   13:18,
    "B25031_004", "B25068",   22:27
  )
}

#' Replace weighted-mean medians with medians approximated from bin counts
#'
#' [replace_acs_medians()] takes data that has been interpolated with
#' [use_area_xwalk()] and, for each median variable in `specs` with bin counts
#' in the data, recalculates the median and margin of error with
#' [approx_acs_median()] from the interpolated (summed) bin counts. Bins are
#' combined within each combination of the `by` columns, so the data can stack
#' several years or geographies. Other `Median ...` rows keep the weighted mean
#' of tract medians with no margin of error. See [approx_acs_median()] for the
#' method and credit.
#'
#' Adds (or updates) an `estimate_method` column:
#' - `"bin_interpolation"`: median and margin of error from interpolated bin
#'   counts. The margin of error is `NA` if there is no sampling percentage.
#' - `"open_ended_moe"`: median from interpolated bin counts, but a bound of
#'   its margin of error falls in a bin open at either end, so the margin of
#'   error is `NA`.
#' - `"open_ended_bin"`: the median falls in a bin open at either end (for
#'   example "$200,000 or more"); the estimate and margin of error are `NA`.
#' - `"weighted_mean"`: no bin table in the data; weighted mean of tract
#'   medians with no margin of error.
#' - Other rows keep their existing value (`NA` if the column is new).
#'
#' @param data Interpolated data with `variable_col`, `value_col`, `moe_col`,
#'   `title_col` (the column title, to read the bin bounds), and
#'   `table_title_col` columns and the `by` columns.
#' @param year ACS end year, used with [acs_sampling_percentage()] if `data`
#'   has no `year_col` column. If it does, the year of each row is used.
#' @param geoid GEOID of the place (usually the county) the data is in, used
#'   with [acs_sampling_percentage()]. Required with `sample_size`.
#' @param specs Median variables and their bin tables, Default:
#'   [acs_median_specs()].
#' @param by Columns identifying one area (and year). Bins are combined and
#'   medians matched on these columns. If `NULL` (default), `name_col` and the
#'   "geography" and "year" columns if `data` has them. If `data` is a grouped
#'   data frame, the grouping columns are added to `by`.
#' @param sample_size Data frame passed to [acs_sampling_percentage()], such as
#'   the output of [get_acs_sample_size()]. If neither `sample_size` nor
#'   `sampling_percentage` is supplied, or there is no sampling percentage for
#'   a year, a warning is issued and the margin of error is `NA`.
#' @param sampling_percentage A single sampling percentage to use instead of
#'   `sample_size`.
#' @param name_col,variable_col,value_col,moe_col,title_col,table_title_col,year_col
#'   Column names.
#' @param digits Digits to round the median and margin of error to.
#' @returns `data` with medians replaced.
#' @inheritParams approx_acs_median
#' @references
#' Los Angeles Times Data Desk. *census-data-aggregator*.
#' <https://github.com/datadesk/census-data-aggregator>
#' @seealso [use_area_xwalk()], [approx_acs_median()], [get_acs_sample_size()]
#' @export
replace_acs_medians <- function(
  data,
  year = NULL,
  geoid = NULL,
  specs = acs_median_specs(),
  by = NULL,
  sample_size = NULL,
  sampling_percentage = NULL,
  method = "linear",
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  title_col = "column_title",
  table_title_col = "simple_table_title",
  year_col = "year",
  digits = 2,
  call = caller_env()
) {
  check_data_frame(data, call = call)
  check_data_frame(specs, call = call)
  check_has_name(specs, c("median_var", "bin_table", "ids"), call = call)
  by <- resolve_acs_by(data, by = by, name_col = name_col, call = call)
  check_has_name(
    data,
    c(variable_col, value_col, moe_col, title_col),
    call = call
  )
  check_number_decimal(
    sampling_percentage,
    min = 0,
    max = 100,
    allow_null = TRUE,
    call = call
  )

  groups <- dplyr::group_vars(data)
  data <- dplyr::ungroup(data)

  if (!has_name(data, "estimate_method")) {
    data[["estimate_method"]] <- NA_character_
  }

  if (has_name(data, table_title_col)) {
    is_median <- stringr::str_detect(data[[table_title_col]], "^Median")
    data[["estimate_method"]][which(is_median)] <- "weighted_mean"
  }

  row_rate <- resolve_sampling_percentage(
    data,
    year = year,
    geoid = geoid,
    sample_size = sample_size,
    sampling_percentage = sampling_percentage,
    year_col = year_col,
    call = call
  )

  for (i in seq_len(nrow(specs))) {
    median_rows <- which(data[[variable_col]] == specs$median_var[[i]])

    if (length(median_rows) == 0) {
      next
    }

    bin_rows <- which_acs_bin_rows(
      data[[variable_col]],
      bin_table = specs$bin_table[[i]],
      ids = specs$ids[[i]]
    )

    if (length(bin_rows) == 0) {
      next
    }

    check_unique_by(
      data,
      by = by,
      rows = c(median_rows, bin_rows),
      variable_col = variable_col,
      call = call
    )

    bins <- get_acs_bin_counts(
      data[bin_rows, , drop = FALSE],
      by = by,
      value_col = value_col,
      title_col = title_col,
      rate = row_rate[bin_rows]
    )

    if (is.null(bins)) {
      next
    }

    new <- approx_acs_median_by(
      bins,
      .by = by,
      n_col = value_col,
      sampling_percentage = bins[[".rate"]],
      method = method
    )

    data <- write_median_rows(
      data,
      median_rows = median_rows,
      new = new,
      by = by,
      value_col = value_col,
      moe_col = moe_col,
      digits = digits
    )
  }

  regroup_data(data, groups)
}

#' Sampling percentage for each row of the data
#'
#' @inheritParams replace_acs_medians
#' @returns `NULL` (no margin of error) or a numeric vector with one
#'   percentage per row of `data` (`NA` where there is none).
#' @noRd
resolve_sampling_percentage <- function(
  data,
  year = NULL,
  geoid = NULL,
  sample_size = NULL,
  sampling_percentage = NULL,
  year_col = "year",
  call = caller_env()
) {
  if (!is.null(sampling_percentage)) {
    return(rep(sampling_percentage, nrow(data)))
  }

  if (is.null(sample_size)) {
    cli::cli_warn(
      c(
        "No {.arg sample_size} or {.arg sampling_percentage}; margins of error
        will be {.val NA}.",
        "i" = "Use {.fn get_acs_sample_size} to get the sampling percentage for
        the county."
      ),
      call = call
    )

    return(NULL)
  }

  if (has_name(data, year_col)) {
    year <- data[[year_col]]
  } else if (is.null(year)) {
    cli_abort(
      "{.arg year} is required if {.arg data} has no {.field {year_col}}
      column.",
      call = call
    )
  }

  years <- unique(year)

  rate <- acs_sampling_percentage(
    years,
    geoid = geoid,
    sample_size = sample_size,
    call = call
  )

  if (anyNA(rate)) {
    cli::cli_warn(
      "No ACS sample size for {.val {geoid}} in {years[is.na(rate)]}; margins
      of error will be {.val NA}.",
      call = call
    )
  }

  rate[match(rep_len(year, nrow(data)), years)]
}

#' Rows of the bins for one median variable
#'
#' @param variable Variable names.
#' @param bin_table,ids One row of [acs_median_specs()].
#' @returns Row numbers.
#' @noRd
which_acs_bin_rows <- function(variable, bin_table, ids = NULL) {
  if (is.null(ids)) {
    return(which(stringr::str_starts(variable, paste0(bin_table, "_"))))
  }

  which(variable %in% sprintf("%s_%03d", bin_table, ids))
}

#' Get the bin counts and bounds for one median variable
#'
#' @param data The bin rows of the data.
#' @param rate Sampling percentage for each row of `data`, or `NULL`.
#' @returns A data frame with one row per `by` group and bin (the `by`
#'   columns, `lower`, `upper`, `value_col`, and `.rate`), or `NULL` if the
#'   data has no usable bins. Bins with the same lower bound (for example male
#'   and female) are summed.
#' @noRd
get_acs_bin_counts <- function(
  data,
  by = "NAME",
  value_col = "estimate",
  title_col = "column_title",
  rate = NULL
) {
  bins <- vctrs::vec_cbind(
    data[c(by, value_col)],
    parse_acs_bin_bounds(data[[title_col]])
  )
  bins[[".rate"]] <- rate %||% NA_real_

  # Totals and subtotals do not parse as bins
  bins <- bins[!is.na(bins[["lower"]]), , drop = FALSE]

  if (nrow(bins) == 0) {
    return(NULL)
  }

  # Bins with the same lower bound have the same upper bound
  dplyr::summarise(
    bins,
    "{value_col}" := sum(.data[[value_col]]),
    upper = .data[["upper"]][[1]],
    .rate = .data[[".rate"]][[1]],
    .by = dplyr::all_of(c(by, "lower"))
  )
}

#' Write recalculated medians into the matching rows of the data
#'
#' @param median_rows Row numbers of `data` for one median variable.
#' @param new Output of `approx_acs_median_by()` with one row per `by` group.
#' @noRd
write_median_rows <- function(
  data,
  median_rows,
  new,
  by = "NAME",
  value_col = "estimate",
  moe_col = "moe",
  digits = 2
) {
  idx <- vctrs::vec_match(
    data[median_rows, by, drop = FALSE],
    new[by]
  )
  has_new <- !is.na(idx)
  estimate <- new[["estimate"]][idx]
  moe_open_ended <- new[["moe_open_ended"]][idx]

  use_bin <- has_new & !is.na(estimate)
  use_top <- has_new & is.na(estimate) & new[["open_ended"]][idx]

  rows <- median_rows[use_bin]
  data[[value_col]][rows] <- round(estimate[use_bin], digits)
  data[[moe_col]][rows] <- round(new[["moe"]][idx][use_bin], digits)
  data[["estimate_method"]][rows] <- dplyr::if_else(
    moe_open_ended[use_bin],
    "open_ended_moe",
    "bin_interpolation"
  )

  rows <- median_rows[use_top]
  data[[value_col]][rows] <- NA_real_
  data[[moe_col]][rows] <- NA_real_
  data[["estimate_method"]][rows] <- "open_ended_bin"

  data
}
