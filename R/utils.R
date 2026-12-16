utils::globalVariables(
  c(
    "cols",
    "column_id",
    "column_title",
    "estimate",
    "moe",
    "table_id",
    "variable",
    # Added 2023-11-04
    "name",
    "label",
    "indent",
    "GEOID",
    "what",
    "perc_cols",
    "acs_label"
  )
)

#' From `cliExtras::cli_quiet`
#'
#' @param quiet If `FALSE` (default), leave `cli.default_handler` option
#'   unchanged. If `TRUE`, set `cli.default_handler` to [suppressMessages]
#'   temporarily with [rlang::local_options()]
#' @keywords internal
cli_quiet <- function(
  quiet = FALSE,
  push = FALSE,
  .frame = rlang::caller_env()
) {
  if (rlang::is_false(quiet)) {
    return(invisible(NULL))
  }

  if (rlang::is_true(push)) {
    return(rlang::push_options("cli.default_handler" = suppressMessages))
  }

  rlang::local_options(
    "cli.default_handler" = suppressMessages,
    .frame = .frame
  )
}

#' Check if object has specified names
#' @noRd
check_has_name <- function(
  x,
  nm,
  allow_null = FALSE,
  allow_any = FALSE,
  arg = caller_arg(x),
  call = caller_env()
) {
  if (allow_null && is_null(x)) {
    return(invisible(NULL))
  }

  nm_check <- has_name(x, nm)
  has_nm <- all(nm_check)

  msg <- c(
    "{.arg {arg}} must have names {.val {nm}}",
    "i" = "{.arg {arg}} is missing {length(nm[!nm_check])} name{?s}:
    {.val {nm[!nm_check]}}"
  )

  if (allow_any) {
    has_nm <- any(nm_check)
    msg <- "{.arg {arg}} must have any of the names {.val {nm}}"
  }

  if (has_nm) {
    return(invisible(NULL))
  }

  cli_abort(msg, call = call)
}

#' Resolve the columns that identify one area (and year) in long ACS data
#'
#' Used by functions that match rows for the same area, such as
#' [replace_acs_medians()] and [replace_acs_averages()].
#'
#' @param data A data frame. If grouped, the grouping columns are always added
#'   to `by`.
#' @param by Character vector of column names, or `NULL` to use `name_col` and
#'   the "geography" and "year" columns if `data` has them.
#' @param name_col Name column. Required if `by` is `NULL`.
#' @returns A character vector of column names in `data`.
#' @noRd
resolve_acs_by <- function(
  data,
  by = NULL,
  name_col = "NAME",
  call = caller_env()
) {
  if (is.null(by)) {
    by <- c("geography", name_col, "year")
    by <- by[by == name_col | by %in% names(data)]
  }

  check_character(by, call = call)
  by <- union(by, dplyr::group_vars(data))
  check_has_name(data, by, arg = "data", call = call)

  by
}

#' Check that `by` and the variable identify each row
#'
#' Rows that share `by` and a variable would be combined (bins) or matched to
#' the wrong row (ratios), for example if `data` stacks years or weights
#' without a column in `by` to tell them apart.
#'
#' @param rows Row numbers of `data` to check.
#' @noRd
check_unique_by <- function(
  data,
  by,
  rows = seq_len(nrow(data)),
  variable_col = "variable",
  call = caller_env()
) {
  keys <- data[rows, c(by, variable_col), drop = FALSE]

  if (!vctrs::vec_duplicate_any(keys)) {
    return(invisible(NULL))
  }

  duplicate <- vctrs::vec_slice(keys, which(vctrs::vec_duplicate_detect(keys)))

  cli_abort(
    c(
      "{.arg by} and {.field {variable_col}} must identify each row of
      {.arg data}.",
      "x" = "{.field {variable_col}} {.val {duplicate[[variable_col]][[1]]}}
      has more than one row for the same {.field {by}}.",
      "i" = "Add the column that tells the rows apart (for example
      {.field year} or {.field weight}) to {.arg by}, or group {.arg data} by
      it."
    ),
    call = call
  )
}

#' Group a data frame by `groups` if there are any
#' @noRd
regroup_data <- function(data, groups = character()) {
  if (length(groups) == 0) {
    return(data)
  }

  dplyr::group_by(data, dplyr::across(dplyr::all_of(groups)))
}

#' Check if object has a specified geometry type
#' @noRd
check_geometry_is_type <- function(
  x,
  type,
  allow_null = FALSE,
  arg = caller_arg(x),
  call = caller_env()
) {
  if (!inherits_any(x, c("sfg", "sfc", "sf"))) {
    stop_input_type(
      x,
      what = c("sfg", "sfc", "sf"),
      allow_null = allow_null,
      call = call
    )
  }

  if (sf::st_is(x, type)) {
    return(invisible(NULL))
  }

  cli::cli_abort(
    "{.arg {arg}} must have {type} geometry.",
    call = call
  )
}

#' Helper for recoding based on a named list
#'
#' @keywords internal
#' @export
fct_recode_with_list <- function(
  x,
  list = NULL,
  in_order = TRUE,
  ordered = NA
) {
  check_installed("forcats")

  x <- forcats::fct_recode(x, !!!list)

  if (!in_order) {
    return(x)
  }

  forcats::fct_inorder(x, ordered = ordered)
}

#' Signal the error from a purrr map function without its index wrapper
#'
#' `map()`, `map2()` and `pmap()` wrap an error from `.f` in a
#' `purrr_error_indexed` error ("Error in `map()`: In index: 1. Caused by
#' error: ..."), so the real cause comes last. `with_purrr_parent_error()`
#' signals the original error instead. It uses [withCallingHandlers()], not
#' [tryCatch()], so the backtrace still reaches the original error:
#' <https://purrr.tidyverse.org/reference/purrr_error_indexed.html>
#'
#' @param expr A call to a purrr map function.
#' @noRd
with_purrr_parent_error <- function(expr) {
  withCallingHandlers(
    expr,
    purrr_error_indexed = function(err) {
      rlang::cnd_signal(err$parent)
    }
  )
}
