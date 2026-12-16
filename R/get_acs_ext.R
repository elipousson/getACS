#' Vectorized variant of [tidycensus::get_acs]
#'
#' @param ... Additional parameters passed to .fn.
#' @param .fn Function to call with parameters, Defaults to
#'   `tidycensus::get_acs`. Function must require a geography parameter and
#'   return a data frame.
#' @inheritParams vctrs::vec_recycle_common
#' @inheritParams rlang::args_error_context
#' @returns A list of data frames (using default .fn value or another function
#'   that returns a data frame).
#' @examples
#' \dontrun{
#' if (interactive()) {
#'   # TODO: Add examples
#' }
#' }
#' @rdname vec_get_acs
#' @returns A list of data frames.
#' @export
#' @importFrom tidycensus get_acs
#' @importFrom vctrs vec_recycle_common list_drop_empty vec_rep vec_assign
#'   vec_slice
vec_get_acs <- function(
  ...,
  .fn = tidycensus::get_acs,
  .size = NULL,
  .call = caller_env()
) {
  vec_tidycensus(
    ...,
    .fn = .fn,
    .size = .size,
    .call = .call
  )
}

#' @noRd
vec_tidycensus <- function(..., .fn, .size = NULL, .call = caller_env()) {
  params <- vctrs::list_drop_empty(list2(...))
  params <- vctrs::vec_recycle_common(!!!params, .size = .size, .call = .call)

  if (is_empty(params)) {
    cli_abort("{.arg ...} can't be empty.", call = .call)
  } else {
    check_required(params[["geography"]], arg = "geography", call = .call)
  }

  check_function(.fn, call = .call)

  df_list <- vctrs::vec_rep(
    list(data.frame()),
    times = length(params[[1]]),
    error_call = .call
  )

  for (i in seq_along(params[[1]])) {
    df_list <- vctrs::vec_assign(
      x = df_list,
      i = i,
      value = list(
        exec(
          .fn = .fn,
          !!!lapply(params, vctrs::vec_slice, i = i, error_call = .call)
        )
      )
    )
  }

  df_list
}

#' Warn that `cache_table` is deprecated
#'
#' tidycensus (>= 2.0.0) ignores `cache_table` and warns when it is `TRUE`, so
#' getACS no longer passes it on.
#'
#' @param fn Name of the function the user called.
#' @noRd
deprecate_cache_table <- function(
  fn,
  env = caller_env(),
  user_env = caller_env(2)
) {
  lifecycle::deprecate_warn(
    when = "0.1.1.9004",
    what = paste0(fn, "(cache_table)"),
    details = "tidycensus (>= 2.0.0) requests tables with Census API groups
      and no longer caches table variables.",
    env = env,
    user_env = user_env
  )
}

#' Dataset for each table in [tidycensus::load_variables()]
#'
#' Subject, data profile, and comparison profile tables are in separate
#' datasets from detailed (B and C) tables.
#' @noRd
acs_table_dataset <- function(table, survey = "acs5") {
  dplyr::case_when(
    startsWith(table, "S") ~ paste0(survey, "/subject"),
    startsWith(table, "DP") ~ paste0(survey, "/profile"),
    startsWith(table, "CP") ~ paste0(survey, "/cprofile"),
    .default = survey
  )
}

#' Table IDs in the variable metadata for a dataset and year
#'
#' tidycensus (>= 2.0.0) no longer caches [tidycensus::load_variables()], so
#' the table IDs are cached in `acs_cache_dir()`. Metadata for a released year
#' does not change.
#'
#' @returns A character vector of table IDs, or `NULL` if the metadata can't
#'   be loaded.
#' @noRd
load_acs_table_ids <- function(year, dataset = "acs5", cache = TRUE) {
  cache_path <- file.path(
    acs_cache_dir(),
    paste0(gsub("/", "_", dataset), "_", year, "_table_ids.rds")
  )

  if (cache && file.exists(cache_path)) {
    return(readRDS(cache_path))
  }

  variables <- rlang::try_fetch(
    suppressMessages(
      tidycensus::load_variables(year = year, dataset = dataset)
    ),
    error = function(cnd) NULL
  )

  if (is.null(variables) || !has_name(variables, "name")) {
    return(NULL)
  }

  table_ids <- unique(sub("_.*$", "", variables[["name"]]))

  if (cache) {
    saveRDS(table_ids, cache_path)
  }

  table_ids
}

#' Keep the tables that are in the variable metadata for a year
#'
#' Tables are checked against the variable metadata from
#' [tidycensus::load_variables()] (see `load_acs_table_ids()`). Missing tables
#' are dropped with a warning. If the metadata for a dataset can't be loaded,
#' its tables are kept.
#'
#' @returns The available tables.
#' @noRd
keep_available_acs_tables <- function(
  table,
  year,
  survey = "acs5",
  call = caller_env()
) {
  dataset <- acs_table_dataset(table, survey = survey)
  available <- rep(TRUE, length(table))

  for (dataset_i in unique(dataset)) {
    table_ids <- load_acs_table_ids(year = year, dataset = dataset_i)

    if (is.null(table_ids)) {
      cli::cli_inform(
        "Can't load the {.val {dataset_i}} variable metadata for {year}, so
        {.arg table} is not checked.",
        call = call
      )
      next
    }

    rows <- dataset == dataset_i
    available[rows] <- table[rows] %in% table_ids
  }

  missing <- table[!available]

  if (length(missing) > 0) {
    cli::cli_warn(
      c(
        "{cli::qty(missing)}Table{?s} {.val {missing}} {?is/are} not in the
        {.val {survey}} variable metadata for {year}.",
        "i" = "Skipping {cli::qty(missing)}{?it/them}. Use
        {.code check_table = FALSE} to download without checking."
      ),
      call = call
    )
  }

  table[available]
}

#' Check and set `output = "tidy"` in parameters passed to tidycensus
#'
#' getACS labels, percentages, reliability, and crosswalks all expect the
#' long ("tidy") data frames returned by [tidycensus::get_acs()] and
#' [tidycensus::get_decennial()]. This helper errors if any other `output` is
#' supplied and returns the parameters with `output = "tidy"` set explicitly.
#'
#' @param ... Parameters passed to tidycensus.
#' @inheritParams rlang::args_error_context
#' @returns A named list of parameters.
#' @noRd
tidy_output_params <- function(..., call = caller_env()) {
  params <- list2(...)
  output <- params[["output"]] %||% "tidy"

  if (!identical(output, "tidy")) {
    cli_abort(
      c(
        "{.arg output} must be {.val tidy}, not {.val {output}}.",
        "i" = "Use {.fn pivot_acs_wider} to reshape the returned data."
      ),
      call = call
    )
  }

  params[["output"]] <- "tidy"
  params
}

get_acs_table_alert <- function(...) {
  cli::cli_progress_step(
    "Downloading table {list2(...)[['table']]}"
  )

  suppressMessages(tidycensus::get_acs(...))
}

#' Get multiple tables or multiple geographies of ACS data
#'
#' @description
#' `r lifecycle::badge('experimental')`
#' These functions wrap [tidycensus::get_acs()] and [label_acs_metadata()] to
#' support downloading multiple tables and combining tables into a single data
#' frame or downloading data for multiple geographies. Note that while the
#' Census API does not have a specific rate or request limit when using a Census
#' API key, using these functions with a large number of tables or geographies
#' may result in errors or failed requests.
#'
#' @param table A character vector of tables.
#' @param cache_table `r lifecycle::badge("deprecated")` Ignored. tidycensus
#'   (>= 2.0.0) requests tables with Census API groups and no longer caches
#'   table variables.
#' @inheritParams tidycensus::get_acs
#' @inheritDotParams tidycensus::get_acs -output
#' @param crs Coordinate reference system to use for returned sf tibble when
#'   `geometry = TRUE` is passed to [tidycensus::get_acs()]. Defaults to `NULL`.
#' @param label If `TRUE` (default), label the returned ACS data with
#'   [label_acs_metadata()] before returning the data frame.
#' @param keep_geography If `TRUE` (default), bind geography and any supplied
#'   county or state columns to the returned data frame.
#' @param check_table If `TRUE` (default) and `table` is supplied without
#'   `variables`, check each table against the variable metadata for `year`
#'   and `survey` from [tidycensus::load_variables()] before downloading. The
#'   table IDs for each year are cached in the getACS user cache directory.
#'   Tables that are missing for the year are skipped with a warning; if none
#'   are left, an empty tibble is returned with a warning. If the metadata can't be loaded, the tables are
#'   downloaded without checking. Set to `FALSE` to skip the check.
#' @inheritParams label_acs_metadata
#' @inheritParams cli_quiet
#' @inheritParams rlang::args_error_context
#' @examples
#' \dontrun{
#' if (interactive()) {
#'   get_acs_tables(
#'     geography = "county",
#'     county = "Baltimore city",
#'     state = "MD",
#'     table = c("B01003", "B19013")
#'   )
#'
#'   get_acs_geographies(
#'     geography = c("county", "state"),
#'     state = "MD",
#'     table = c("B01003", "B19013")
#'   )
#' }
#' }
#' @export
#' @importFrom vctrs vec_cbind
#' @importFrom cli cli_progress_along col_blue symbol pb_bar pb_percent
#' @importFrom tidycensus get_acs
get_acs_tables <- function(
  geography,
  table = NULL,
  cache_table = deprecated(),
  year = 2022,
  survey = "acs5",
  variables = NULL,
  moe_level = 90,
  ...,
  crs = NULL,
  label = TRUE,
  perc = TRUE,
  reliability = FALSE,
  keep_geography = TRUE,
  geoid_col = "GEOID",
  check_table = TRUE,
  quiet = FALSE,
  call = caller_env()
) {
  if (lifecycle::is_present(cache_table)) {
    deprecate_cache_table("get_acs_tables")
  }

  cli_quiet(quiet)
  check_bool(check_table, call = call)

  survey_label <- acs_survey_label(
    survey = survey,
    year = year
  )

  .fn <- tidycensus::get_acs

  variable_col <- "variable"
  variable_labels <- NULL

  if (is_character(variables) && is_named(variables)) {
    variable_labels <- tibble::enframe(
      variables,
      name = "variable",
      value = "variable_id"
    )

    variable_col <- "variable_id"
  }

  params <- tidy_output_params(..., call = call)

  if (!is.null(table)) {
    table <- unique(table)
    if (length(table) > 50) {
      cli::cli_warn(
        "{.arg table} vectors longer than 50 may return an error from the Census API."
      )
    }

    if (is_null(variables)) {
      .fn <- get_acs_table_alert

      if (check_table && length(year) == 1) {
        table <- keep_available_acs_tables(
          table,
          year = year,
          survey = survey,
          call = call
        )

        if (length(table) == 0) {
          cli::cli_warn(
            "No tables in {.arg table} are available for {survey_label};
            returning an empty tibble.",
            call = call
          )

          return(tibble::tibble())
        }
      }
    }
  }

  geography <- unique(geography)
  check_string(geography, allow_empty = FALSE, call = call)

  acs_list <- vec_get_acs(
    geography = geography,
    table = table,
    year = year,
    survey = survey,
    variables = variables,
    moe_level = moe_level,
    !!!params,
    .fn = .fn,
    .call = call
  )

  acs_data <- list_rbind(acs_list)

  if (keep_geography) {
    acs_data <- bind_geography_params(
      acs_data,
      get_geography_params(geography = geography, year = year, ...),
      geoid_col = "GEOID",
      call = call
    )
  }

  if (is_true(params[["geometry"]])) {
    check_installed("sf", call = call)
    acs_data <- sf::st_as_sf(acs_data)

    if (!is.null(crs)) {
      acs_data <- sf::st_transform(acs_data, crs = sf::st_crs(crs))
    }
  }

  if (!label) {
    cli::cli_progress_step("Download complete")
    return(acs_data)
  }

  cli::cli_progress_step("Labelling data")

  if (!is.null(variable_labels)) {
    acs_data <- acs_data |>
      dplyr::left_join(variable_labels, by = dplyr::join_by(variable))
  }

  label_acs_metadata(
    data = acs_data,
    survey = survey,
    year = year,
    perc = perc,
    reliability = reliability,
    moe_level = moe_level,
    geoid_col = geoid_col,
    variable_col = variable_col
  )
}


#' @param geography Required character vector of one or more geographies. See
#'   <https://walker-data.com/tidycensus/articles/basic-usage.html#geography-in-tidycensus>
#'   for supported options. Defaults to `c("county", "state")` for
#'   [get_acs_geographies()]. If a supplied geography does not support county
#'   and state parameters, these options are dropped before calling
#'   [tidycensus::get_acs()]. Any required parameters are also bound to the
#'   returned data frame as new columns.
#' @param msa Name or GeoID of a metro area that should be filtered from the
#'   overall list of metro areas returned when geography or geographies  is
#'   "metropolitan/micropolitan statistical area", "cbsa", or "metropolitan
#'   statistical area/micropolitan statistical area".
#' @rdname get_acs_tables
#' @name get_acs_geographies
#' @export
#' @importFrom purrr map list_rbind
#' @importFrom cli cli_progress_along
get_acs_geographies <- function(
  geography = c("county", "state"),
  variables = NULL,
  table = NULL,
  cache_table = deprecated(),
  year = 2022,
  state = NULL,
  county = NULL,
  msa = NULL,
  survey = "acs5",
  ...,
  label = TRUE,
  perc = TRUE,
  geoid_col = "GEOID",
  quiet = FALSE,
  call = caller_env()
) {
  if (lifecycle::is_present(cache_table)) {
    deprecate_cache_table("get_acs_geographies")
  }

  cli_quiet(quiet)

  survey_label <- acs_survey_label(
    survey = survey,
    year = year
  )

  check_character(geography)
  geography <- unique(geography)
  tidy_output_params(..., call = call)

  # Signal the error from `get_acs_geography()` without the "In index: 1"
  # wrapper from `map()`; withCallingHandlers() keeps the backtrace:
  # https://purrr.tidyverse.org/reference/purrr_error_indexed.html
  acs_data <- withCallingHandlers(
    map(
      seq_along(geography),
      function(i) {
        cli::cli_progress_step(
          "Downloading data for {geography[[i]]} from {survey_label}"
        )

        get_acs_geography(
          geography = geography[[i]],
          variables = variables,
          table = table,
          year = year,
          state = state,
          county = county,
          msa = msa,
          ...,
          label = label,
          survey = survey,
          perc = perc,
          geoid_col = geoid_col,
          call = call
        )
      }
    ),
    purrr_error_indexed = function(err) {
      rlang::cnd_signal(err$parent)
    }
  )

  acs_data <- list_rbind(acs_data)

  if (is_true(list2(...)[["geometry"]])) {
    acs_data <- sf::st_as_sf(acs_data)
  }

  acs_data
}

#' @rdname get_acs_tables
#' @name get_acs_geography
#' @inheritParams get_geography_params
#' @export
#' @importFrom dplyr filter
#' @importFrom vctrs vec_cbind
get_acs_geography <- function(
  geography,
  variables = NULL,
  table = NULL,
  cache_table = deprecated(),
  year = 2022,
  state = NULL,
  county = NULL,
  msa = NULL,
  survey = "acs5",
  ...,
  label = TRUE,
  perc = TRUE,
  geoid_col = "GEOID",
  call = caller_env()
) {
  if (lifecycle::is_present(cache_table)) {
    deprecate_cache_table("get_acs_geography")
  }

  params <- get_geography_params(
    geography,
    year = year,
    state = state,
    county = county,
    call = call
  )

  acs_data <- exec(
    get_acs_tables,
    variables = variables,
    table = table,
    year = year,
    !!!params,
    survey = survey,
    ...,
    keep_geography = FALSE,
    label = label,
    perc = perc,
    geoid_col = geoid_col,
    call = call
  )

  if (
    !is_null(msa) &&
      geography %in%
        c(
          "metropolitan/micropolitan statistical area",
          "cbsa",
          "metropolitan statistical area/micropolitan statistical area"
        )
  ) {
    cli_alert_info(
      "Filtering data to {msa}"
    )

    params[["msa"]] <- msa

    acs_data <- dplyr::filter(
      acs_data,
      .data[[geoid_col]] %in% msa | .data[["NAME"]] %in% msa
    )

    stopifnot(
      nrow(acs_data) > 0
    )
  }

  acs_data <- bind_geography_params(
    acs_data,
    params,
    geoid_col = geoid_col,
    call = call
  )

  if (is_true(list2(...)[["geometry"]])) {
    acs_data <- sf::st_as_sf(acs_data)
  }

  acs_data
}

#' Get geography parameters
#'
#' Get a named list of parameters including geography and, optionally, state and
#' county, which are dropped or checked depending on whether the value is
#' required to download data at the specified geography using the Census API.
#'
#' @param geography The geography of your data.
#' @param year Survey year.
#' @param state,county State and county. Defaults to `NULL`.
#' @param allow_decennial If `TRUE`, allow geography values of "block" or
#'   "voting district" that are only supported by [tidycensus::get_decennial()].
#'   If `FALSE` (default), error on those geographies that are not supported by
#'   [tidycensus::get_acs()].
#' @inheritParams rlang::args_error_context
#' @keywords internal
#' @export
#' @importFrom vctrs list_drop_empty
get_geography_params <- function(
  geography,
  year = 2022,
  state = NULL,
  county = NULL,
  allow_decennial = FALSE,
  ...,
  call = caller_env()
) {
  check_string(geography, allow_empty = FALSE, call = call)

  if (!allow_decennial && (geography %in% c("block", "voting district"))) {
    cli_abort(
      "{.arg geography} can't be {.val {geography}} when downloading ACS data.",
      call = call
    )
  }

  if (
    has_length(year, 1) &&
      (year < 2021) &&
      (identical(geography, "metropolitan/micropolitan statistical area"))
  ) {
    # "metropolitan statistical area/micropolitan statistical area"
    cli_warn(
      c(
        "{geography} us not a supported {.arg geography} for {year} data.",
        "i" = "Setting {.arg geography} to {.val cbsa}."
      )
    )

    geography <- "cbsa"
  }

  if (geography %in% geographies_drop_state) {
    state <- NULL
    county <- NULL
  }

  if (!(geography %in% geographies_allow_county)) {
    county <- NULL
  }

  if (geography %in% geographies_require_county) {
    check_required(county, call = call)
  }

  if (geography %in% geographies_require_state) {
    check_required(state, call = call)
  }

  vctrs::list_drop_empty(
    list(
      "geography" = geography,
      "county" = county,
      "state" = state
    )
  )
}

#' Match state names, abbreviations, or FIPS codes to 2-digit FIPS codes
#'
#' @param state Character or numeric vector of state names, postal
#'   abbreviations, or FIPS codes.
#' @returns Character vector of 2-digit state FIPS codes the same length as
#'   `state`, with `NA` for any value that doesn't match.
#' @noRd
match_state_fips <- function(state) {
  fips <- dplyr::distinct(
    tidycensus::fips_codes,
    state, state_code, state_name
  )

  state <- stringr::str_to_lower(as.character(state))

  idx <- dplyr::coalesce(
    vctrs::vec_match(state, stringr::str_to_lower(fips[["state"]])),
    vctrs::vec_match(state, stringr::str_to_lower(fips[["state_name"]])),
    vctrs::vec_match(
      stringr::str_pad(state, 2, pad = "0"),
      fips[["state_code"]]
    )
  )

  fips[["state_code"]][idx]
}

#' Bind geography parameters to data as columns
#'
#' Length-1 parameters are recycled to every row. Multiple states are matched
#' to rows by the state FIPS prefix of the GEOID column; multiple counties are
#' collapsed into a single comma-separated string.
#'
#' @param data Data frame returned by [tidycensus::get_acs()] or
#'   [tidycensus::get_decennial()].
#' @param params Named list of parameters from [get_geography_params()].
#' @param geoid_col GEOID column name.
#' @inheritParams rlang::args_error_context
#' @noRd
bind_geography_params <- function(
  data,
  params,
  geoid_col = "GEOID",
  call = caller_env()
) {
  state <- params[["state"]]

  if (length(state) > 1) {
    row_fips <- stringr::str_sub(data[[geoid_col]], end = 2)
    params[["state"]] <- state[
      vctrs::vec_match(row_fips, match_state_fips(state))
    ]
  }

  if (length(params[["county"]]) > 1) {
    params[["county"]] <- stringr::str_flatten_comma(params[["county"]])
  }

  vctrs::vec_cbind(
    data,
    dplyr::tibble(!!!params, .rows = nrow(data)),
    .error_call = call
  )
}
