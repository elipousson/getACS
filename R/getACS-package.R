#' @section Options:
#' getACS reads these options, which you can set for a session with
#' [options()] or for every session in your `.Rprofile`:
#'
#' - `getACS.year`: The ACS end year used when `year` isn't supplied, for
#'   example by [get_acs_tables()], [get_acs_ts()], [acs_survey_label()], and
#'   [get_acs_sample_size()]. A whole number, Default: 2024. Read with
#'   [acs_default_year()]. Functions that take the year from the data, such as
#'   [replace_acs_medians()], don't use it.
#'
#' @examples
#' # Use 2023 ACS data by default for the rest of the session
#' old <- options(getACS.year = 2023)
#' acs_default_year()
#' options(old)
#' @aliases getACS-options
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @import rlang
#' @import tidyselect
#' @importFrom cli cli_abort cli_warn cli_bullets cli_alert_info
#'   cli_alert_warning
#' @importFrom purrr map list_cbind list_rbind
#' @importFrom glue glue
#' @importFrom lifecycle deprecated
## usethis namespace: end
NULL
