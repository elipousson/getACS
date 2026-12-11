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
#' - An open-ended bin has an `NA` upper bound (or `-Inf` lower bound). If the
#'   median or either bound of its margin of error falls in it, the result is
#'   `NA` and `top_coded` is `TRUE`, rather than using an arbitrary maximum.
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
#' @param design_factor Design factor, Default: 1 (the value for ACS tables).
#' @param method Interpolation within bins, `"linear"` (default, uniform within
#'   a bin) or `"pareto"` (falls back to linear where undefined, such as when
#'   `lower` is 0).
#' @param level Confidence level of the margin of error in percent, Default: 90
#'   (the ACS level).
#' @returns A one row data frame with `estimate`, `moe`, `se`, `total` (the sum
#'   of `n`), and `top_coded` (`TRUE` when the median is in an open-ended bin).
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
  # A median in an open-ended bin is top-coded, not an estimate
  top_coded <- is.na(estimate) && !anyNA(n) && isTRUE(total > 0)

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

    se <- (bounds[2] - bounds[1]) / 2
    moe <- stats::qnorm(0.5 + level / 200) * se
  }

  data.frame(
    estimate = estimate,
    moe = moe,
    se = se,
    total = total,
    top_coded = top_coded
  )
}

#' Value at a cumulative proportion of a binned distribution
#'
#' @param p Cumulative proportion(s) in [0, 1].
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
#' @param title Character vector of ACS column titles, for example "Less than
#'   $10,000", "$10,000 to $14,999", "$200,000 or more", "5 to 9 years",
#'   "20 years", "85 years and over".
#' @returns A data frame with `lower` and `upper` columns. `upper` is `NA` for
#'   open-ended top bins; `lower` is `-Inf` for open-ended bottom bins such as
#'   "Built 1939 or earlier". Titles without numbers (totals) get `NA`.
#' @noRd
parse_acs_bin_bounds <- function(title) {
  nums <- stringr::str_extract_all(
    stringr::str_remove_all(title, ","),
    "[0-9]+(\\.[0-9]+)?"
  )
  nums <- lapply(nums, as.numeric)
  has_nums <- lengths(nums) > 0

  # "Less than $10,000", "Under 5 years": [0, X)
  is_less <- stringr::str_detect(
    title,
    stringr::regex("^(less than|under)", ignore_case = TRUE)
  )
  # "$200,000 or more", "85 years and over", "Built 2020 or later": [X, Inf)
  is_more <- stringr::str_detect(
    title,
    stringr::regex("(or more|and over|or later|\\+)$", ignore_case = TRUE)
  )
  # "Built 1939 or earlier": (-Inf, X]
  is_earlier <- stringr::str_detect(
    title,
    stringr::regex("(or earlier|or less)$", ignore_case = TRUE)
  )

  first <- vapply(nums, \(x) if (length(x)) min(x) else NA_real_, numeric(1))
  last <- vapply(nums, \(x) if (length(x)) max(x) else NA_real_, numeric(1))

  lower <- dplyr::case_when(
    !has_nums ~ NA_real_,
    is_earlier ~ -Inf,
    is_less ~ 0,
    .default = first
  )

  # An integer valued closed range "A to B" (or "B or earlier") covers up to B + 1
  upper <- dplyr::case_when(
    !has_nums | is_more ~ NA_real_,
    is_less ~ last,
    .default = last + 1
  )

  data.frame(lower = lower, upper = upper)
}

#' Approximate medians for each group of a long data frame of bin counts
#'
#' @param data Long data frame with one row per group and bin.
#' @param .by Character vector of grouping columns.
#' @param n_col,lower_col,upper_col Columns with bin counts and bounds.
#' @param ... Passed to [approx_acs_median()].
#' @returns One row per group with the [approx_acs_median()] columns.
#' @noRd
approx_acs_median_by <- function(
  data,
  .by,
  n_col = "estimate",
  lower_col = "lower",
  upper_col = "upper",
  ...
) {
  pieces <- split(data, data[.by], drop = TRUE)

  out <- lapply(pieces, function(piece) {
    cbind(
      piece[1, .by, drop = FALSE],
      approx_acs_median(
        n = piece[[n_col]],
        lower = piece[[lower_col]],
        upper = piece[[upper_col]],
        ...
      )
    )
  })

  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' Sampling percentage for the margin of error of an ACS 5-year median
#'
#' [acs_sampling_percentage()] returns the *realized* interview rate (final
#' housing unit interviews from table B98001 divided by total housing units)
#' for the ACS 5-year estimates ending in `year`, for use as the
#' `sampling_percentage` of [approx_acs_median()]. In a comparison with
#' published tract margins of error for Baltimore City, the nominal 12.5
#' percent and the initial addresses selected rate both understated the margin
#' of error (median ratio of approximate to published 0.57 to 0.75); the
#' realized interview rate brought the ratio to about 0.8 to 1.1. B98001 is not
#' published below the county level so the county rate applies to all tracts
#' and areas in the county.
#'
#' The bundled table (`acs_sample_size.csv`) only covers Baltimore city, Maryland, the state
#' of Maryland, and the United States. Use `sample_size` for other places.
#'
#' @param year ACS 5-year end year(s).
#' @param geography Geography of the rate: `"county"` (default), `"state"`, or
#'   `"us"`.
#' @param type `"interviews"` (default, the realized rate) or `"initial"`.
#' @param sample_size Data frame with `geography`, `year`, and the rate
#'   columns `pct_interviews` and `pct_initial`. Defaults to the bundled table.
#' @returns A numeric vector of percentages the length of `year` (`NA` for
#'   years not in the table).
#' @examples
#' acs_sampling_percentage(2019:2022)
#' @export
acs_sampling_percentage <- function(
  year,
  geography = "county",
  type = c("interviews", "initial"),
  sample_size = NULL
) {
  type <- arg_match(type)
  col <- switch(type, interviews = "pct_interviews", initial = "pct_initial")

  sample_size <- sample_size %||%
    utils::read.csv(
      system.file("extdata", "acs_sample_size.csv", package = "getACS"),
      stringsAsFactors = FALSE
    )

  check_data_frame(sample_size)
  check_has_name(sample_size, c("geography", "year", col))

  geography_rows <- sample_size[sample_size[["geography"]] == geography, ]

  geography_rows[[col]][match(year, geography_rows[["year"]])]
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
#' [replace_acs_medians()] takes data for one year (and one weight) that has
#' been interpolated with [use_area_xwalk()] and, for each median variable in
#' `specs` with bin counts in the data, recalculates the median and margin of
#' error with [approx_acs_median()] from the interpolated (summed) bin counts.
#' Other `Median ...` rows keep the weighted mean of tract medians with no
#' margin of error. See [approx_acs_median()] for the method and credit.
#'
#' Adds (or updates) an `estimate_method` column:
#' - `"bin_interpolation"`: median and margin of error from interpolated bin
#'   counts.
#' - `"open_ended_bin"`: the median falls in a bin open at either end (for
#'   example "$200,000 or more"); the estimate and margin of error are `NA`.
#' - `"weighted_mean"`: no bin table in the data; weighted mean of tract
#'   medians with no margin of error.
#' - Other rows keep their existing value (`NA` if the column is new).
#'
#' @param data Interpolated data with `name_col`, `variable_col`, `value_col`,
#'   `moe_col`, `title_col` (the column title, to read the bin bounds), and
#'   `table_title_col` columns.
#' @param year ACS 5-year end year, used with [acs_sampling_percentage()].
#' @param specs Median variables and their bin tables, Default:
#'   [acs_median_specs()].
#' @param sample_size Passed to [acs_sampling_percentage()]. If there is no
#'   sampling percentage for `year` a warning is issued and the margin of error
#'   is `NA`.
#' @param sampling_percentage Overrides the sampling percentage for `year`.
#' @param name_col,variable_col,value_col,moe_col,title_col,table_title_col
#'   Column names.
#' @param digits Digits to round the median and margin of error to.
#' @returns `data` with medians replaced.
#' @inheritParams approx_acs_median
#' @references
#' Los Angeles Times Data Desk. *census-data-aggregator*.
#' <https://github.com/datadesk/census-data-aggregator>
#' @seealso [use_area_xwalk()], [approx_acs_median()]
#' @export
replace_acs_medians <- function(
  data,
  year,
  specs = acs_median_specs(),
  sample_size = NULL,
  sampling_percentage = NULL,
  method = "linear",
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  moe_col = "moe",
  title_col = "column_title",
  table_title_col = "simple_table_title",
  digits = 2,
  call = caller_env()
) {
  check_data_frame(data, call = call)
  check_data_frame(specs, call = call)
  check_has_name(specs, c("median_var", "bin_table", "ids"), call = call)
  check_has_name(
    data,
    c(name_col, variable_col, value_col, moe_col, title_col),
    call = call
  )

  if (!has_name(data, "estimate_method")) {
    data[["estimate_method"]] <- NA_character_
  }

  if (has_name(data, table_title_col)) {
    is_median <- stringr::str_detect(data[[table_title_col]], "^Median")
    data[["estimate_method"]][which(is_median)] <- "weighted_mean"
  }

  sampling_percentage <- sampling_percentage %||%
    acs_sampling_percentage(year, sample_size = sample_size)

  if (length(sampling_percentage) != 1 || is.na(sampling_percentage)) {
    cli::cli_warn(
      "No ACS sample size for {year}; margin of error will be {.val NA}.",
      call = call
    )
    sampling_percentage <- NULL
  }

  for (i in seq_len(nrow(specs))) {
    median_rows <- which(data[[variable_col]] == specs$median_var[[i]])

    if (length(median_rows) == 0) {
      next
    }

    bins <- get_acs_bin_counts(
      data,
      bin_table = specs$bin_table[[i]],
      ids = specs$ids[[i]],
      name_col = name_col,
      variable_col = variable_col,
      value_col = value_col,
      title_col = title_col
    )

    if (is.null(bins)) {
      next
    }

    new <- approx_acs_median_by(
      bins,
      .by = name_col,
      n_col = value_col,
      sampling_percentage = sampling_percentage,
      method = method
    )

    data <- write_median_rows(
      data,
      median_rows = median_rows,
      new = new,
      name_col = name_col,
      value_col = value_col,
      moe_col = moe_col,
      digits = digits
    )
  }

  data
}

#' Get the bin counts and bounds for one median variable
#'
#' @param bin_table,ids One row of [acs_median_specs()].
#' @returns A data frame with one row per name and bin (`name_col`, `lower`,
#'   `upper`, and `value_col`), or `NULL` if the data has no usable bins. Bins
#'   with the same lower bound (for example male and female) are summed.
#' @noRd
get_acs_bin_counts <- function(
  data,
  bin_table,
  ids,
  name_col = "NAME",
  variable_col = "variable",
  value_col = "estimate",
  title_col = "column_title"
) {
  if (is.null(ids)) {
    is_bin <- stringr::str_starts(data[[variable_col]], paste0(bin_table, "_"))
  } else {
    is_bin <- data[[variable_col]] %in% sprintf("%s_%03d", bin_table, ids)
  }

  if (!any(is_bin)) {
    return(NULL)
  }

  bins <- data[is_bin, c(name_col, variable_col, value_col, title_col)]
  bins <- cbind(bins, parse_acs_bin_bounds(bins[[title_col]]))

  # Totals and subtotals do not parse as bins
  bins <- bins[!is.na(bins[["lower"]]), ]

  if (nrow(bins) == 0) {
    return(NULL)
  }

  # Aggregate on `lower` (never NA) and look `upper` up afterwards:
  # `aggregate()` drops groups with an NA key, which would lose the open-ended
  # top bin.
  summed <- stats::aggregate(
    bins[value_col],
    by = bins[c(name_col, "lower")],
    FUN = sum
  )
  summed[["upper"]] <- bins[["upper"]][match(
    summed[["lower"]],
    bins[["lower"]]
  )]

  summed
}

#' Write recalculated medians into the matching rows of the data
#'
#' @param median_rows Row numbers of `data` for one median variable.
#' @param new Output of [approx_acs_median_by()] with one row per name.
#' @noRd
write_median_rows <- function(
  data,
  median_rows,
  new,
  name_col = "NAME",
  value_col = "estimate",
  moe_col = "moe",
  digits = 2
) {
  idx <- match(data[[name_col]][median_rows], new[[name_col]])
  has_new <- !is.na(idx)
  estimate <- new[["estimate"]][idx]

  use_bin <- has_new & !is.na(estimate)
  use_top <- has_new & is.na(estimate) & new[["top_coded"]][idx]

  rows <- median_rows[use_bin]
  data[[value_col]][rows] <- round(estimate[use_bin], digits)
  data[[moe_col]][rows] <- round(new[["moe"]][idx][use_bin], digits)
  data[["estimate_method"]][rows] <- "bin_interpolation"

  rows <- median_rows[use_top]
  data[[value_col]][rows] <- NA_real_
  data[[moe_col]][rows] <- NA_real_
  data[["estimate_method"]][rows] <- "open_ended_bin"

  data
}
