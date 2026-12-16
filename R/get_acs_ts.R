#' Get multiple years of ACS data for time series analysis
#'
#' [get_acs_ts()] is a variant on [get_acs_geographies()] that supports
#' downloading data for multiple years in addition to multiple tables or
#' multiple geographies. The year is appended as an additional column in the
#' returned data frame. The intended use is to provide the latest year needed
#' and the function will download data for all non-overlapping survey periods.
#' For example, 2021 ACS data using the 5-year sample can be compared to 5-year
#' data from 2016 and 2011. Not all variables can be compared across different
#' years and caution is recommended when using ACS data for time series
#' analysis.
#'
#' A year that can't be downloaded (for example a year that isn't released
#' yet) is skipped with a warning that includes the error. If no year can be
#' downloaded, [get_acs_ts()] errors instead.
#'
#' @inheritParams get_acs_geographies
#' @param year A numeric vector of years, Default: [acs_default_year()]. If
#'   length 1, the function uses [acs_survey_ts()] to get data for all
#'   comparable survey years back to the start of the ACS. This is the
#'   recommended approach for using [get_acs_ts()]. If length is greater than
#'   1, return the selected years even if those years may not be valid to
#'   compare.
#' @param by Passed to [acs_survey_ts()] if `year` is length 1: the number of
#'   years between the years downloaded. If `NULL` (default), the length of
#'   the survey, so the samples don't overlap. `by = 1` downloads every year,
#'   but overlapping 5-year estimates share sample years and are not
#'   comparable. Ignored if `year` has more than one value.
#' @inheritParams cli_quiet
#' @inheritParams rlang::args_error_context
#' @returns A data frame or sf object.
#' @export
#' @importFrom rlang try_fetch
#' @importFrom tidycensus get_acs
get_acs_ts <- function(
  geography,
  variables = NULL,
  table = NULL,
  cache_table = deprecated(),
  year = acs_default_year(),
  state = NULL,
  county = NULL,
  survey = "acs5",
  ...,
  by = NULL,
  quiet = FALSE,
  call = caller_env()
) {
  if (lifecycle::is_present(cache_table)) {
    deprecate_cache_table("get_acs_ts")
  }

  cli_quiet(quiet)
  tidy_output_params(..., call = call)

  years <- year

  if (has_length(year, 1)) {
    years <- acs_survey_ts(survey, year, by = by, call = call)
  }

  acs_data <- map(
    seq_along(years),
    function(i) {
      rlang::try_fetch(
        list_cbind(
          list(
            get_acs_geographies(
              geography = geography,
              variables = variables,
              table = table,
              year = years[[i]],
              state = state,
              county = county,
              survey = survey,
              ...,
              call = call
            ),
            data.frame("year" = years[[i]])
          )
        ),
        error = function(cnd) cnd
      )
    }
  )

  failed <- vapply(acs_data, \(x) inherits(x, "error"), logical(1))

  # When every year fails the cause is usually the input (such as a
  # misspelled geography), not a missing year
  if (all(failed)) {
    cli_abort(
      "Can't download ACS data for any year: {years}.",
      parent = acs_data[[1]],
      call = call
    )
  }

  for (i in which(failed)) {
    cli_warn(
      "Data unavailable for year {years[[i]]}.",
      parent = acs_data[[i]]
    )
  }

  acs_data <- list_rbind(acs_data[!failed])

  if (is_true(list2(...)[["geometry"]])) {
    check_installed("sf")
    acs_data <- sf::st_as_sf(acs_data)
  }

  acs_data
}
