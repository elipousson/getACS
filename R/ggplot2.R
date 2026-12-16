#' Label a ggplot2 plot and add a caption based on an ACS survey year
#'
#' `labs_acs_survey()` uses `acs_survey_label_table()` to create a label for a
#' ggplot2 plot passed to the caption parameter of [ggplot2::labs()].
#'
#' @inheritParams acs_survey_label_table
#' @param .data Optional data frame with "table_id" column used in place of
#'   `table` if table is `NULL`. Ignored if `table` is supplied.
#' @inheritParams ggplot2::labs
#' @param collapse If caption is not `NULL`, the vector is passed to
#' @inheritDotParams ggplot2::labs
#' @keywords ggplot2
#' @export
labs_acs_survey <- function(
  ...,
  caption = NULL,
  survey = "acs5",
  year = acs_default_year(),
  prefix = "Source: ",
  table = NULL,
  .data = NULL,
  collapse = "\n"
) {
  if (!is.null(.data)) {
    table <- table %||% .data[["table_id"]]
  }

  ggplot2::labs(
    ...,
    caption = paste0(
      c(
        caption,
        acs_survey_label_table(
          survey = survey,
          year = year,
          prefix = prefix,
          table = table
        )
      ),
      collapse = collapse
    )
  )
}

#' Scales for plotting ACS data with ggplot2
#'
#' @inheritParams ggplot2::scale_x_continuous
#' @name scale_acs
#' @param perc If `TRUE`, use the `scale_x_acs_percent` or
#'   `scale_y_acs_percent`. Defaults to `FALSE`.
#' @keywords ggplot2
NULL

#' @rdname scale_acs
#' @name scale_x_acs
#' @export
scale_x_acs <- function(
  ...,
  perc = FALSE
) {
  if (perc) {
    return(scale_x_acs_percent(...))
  }

  scale_x_acs_estimate(...)
}

#' @rdname scale_acs
#' @name scale_y_acs
#' @export
scale_y_acs <- function(
  ...,
  perc = FALSE
) {
  if (perc) {
    return(scale_y_acs_percent(...))
  }

  scale_y_acs_estimate(...)
}

#' @rdname scale_acs
#' @name scale_x_acs_estimate
#' @export
scale_x_acs_estimate <- function(
  name = "Estimate",
  ...,
  labels = scales::label_comma()
) {
  ggplot2::scale_x_continuous(
    name = name,
    labels = labels,
    ...
  )
}

#' @rdname scale_acs
#' @name scale_y_acs_percent
#' @export
#' @importFrom ggplot2 scale_y_continuous
#' @importFrom scales label_percent
scale_y_acs_percent <- function(
  name = "Est. % of total",
  ...,
  labels = scales::label_percent()
) {
  ggplot2::scale_y_continuous(
    name = name,
    labels = labels,
    ...
  )
}

#' @rdname scale_acs
#' @name scale_x_acs_percent
#' @export
#' @importFrom ggplot2 scale_x_continuous
scale_x_acs_percent <- function(
  name = "Est. % of total",
  ...,
  labels = scales::label_percent()
) {
  ggplot2::scale_x_continuous(
    name = name,
    labels = labels,
    ...
  )
}

#' @rdname scale_acs
#' @name scale_y_acs_estimate
#' @export
#' @importFrom scales label_comma
scale_y_acs_estimate <- function(
  name = "Estimate",
  ...,
  labels = scales::label_comma()
) {
  ggplot2::scale_y_continuous(
    name = name,
    labels = labels,
    ...
  )
}


#' @rdname scale_acs
#' @name scale_x_acs_ts
#' @inheritParams acs_survey_ts
#' @export
scale_x_acs_ts <- function(
  name = "Year",
  ...,
  breaks = NULL,
  survey = "acs5",
  year = acs_default_year()
) {
  ggplot2::scale_x_continuous(
    name = name,
    breaks = breaks %||% suppressMessages(acs_survey_ts(survey, year)),
    ...
  )
}

#' @rdname scale_acs
#' @name scale_y_acs_ts
#' @export
scale_y_acs_ts <- function(
  name = "Year",
  ...,
  breaks = NULL,
  survey = "acs5",
  year = acs_default_year()
) {
  ggplot2::scale_y_continuous(
    name = name,
    breaks = breaks %||% suppressMessages(acs_survey_ts(survey, year)),
    ...
  )
}


#' `geom_` functions for plotting ACS data with ggplot2
#'
#' `r lifecycle::badge("experimental")`
#'
#' These functions wrap existing `{ggplot2}` functions and provide default
#' aesthetic mappings that work with the structure of input ACS data to support
#' shorter, less repetitive plotting code.
#'
#' Error bars span the estimate plus or minus the margin of error. By default
#' the lower bound is clamped at 0 (counts and percents cannot be negative) and,
#' if `perc = TRUE`, the upper bound is clamped at 1 (`perc_estimate` is a
#' fraction, not a value from 0 to 100). Use `limits` to change this. The
#' estimate itself is never clamped and rows with a missing margin of error
#' have no error bar.
#'
#' @param limits Numeric vector of length 2 with the minimum and maximum value
#'   allowed for the ends of the error bar (similar to the `limits` argument of a
#'   ggplot2 scale but applied only to the error bar interval, not to the data).
#'   Use `NA` for no limit on one end. If `NULL` (default), `limits` is `c(0,
#'   NA)` for counts and `c(0, 1)` if `perc = TRUE`. Use `c(NA, NA)` to disable
#'   clamping, e.g. for estimates of change over time. To plot percents on a 0
#'   to 100 scale, rescale the data and set `limits = c(0, 100)`.
#' @name geom_acs
#' @keywords ggplot2 internal
NULL

#' Check and set default limits for an error bar interval
#' @noRd
.errorbar_limits <- function(limits = NULL, perc = FALSE, call = caller_env()) {
  limits <- limits %||% if (perc) c(0, 1) else c(0, NA)

  if (!is.numeric(limits) && !all(is.na(limits)) || length(limits) != 2) {
    cli::cli_abort(
      "{.arg limits} must be a numeric vector of length 2 (or `NULL`).",
      call = call
    )
  }

  as.numeric(limits)
}

#' Make an error bar aesthetic mapping with limits on the interval
#' @noRd
.aes_errorbar <- function(
  min = NULL,
  max = NULL,
  ...,
  orientation = "y",
  value_col = "estimate",
  moe_col = "moe",
  perc_prefix = "perc",
  perc_sep = "_",
  perc = FALSE,
  limits = NULL
) {
  if (perc) {
    perc_cols <- acs_perc_cols(value_col, moe_col, perc_prefix, perc_sep, perc)
    value_col <- perc_cols[["value_col"]]
    moe_col <- perc_cols[["moe_col"]]
  }

  limits <- .errorbar_limits(limits, perc)

  lower <- expr(.data[[!!value_col]] - .data[[!!moe_col]])
  upper <- expr(.data[[!!value_col]] + .data[[!!moe_col]])

  if (!is.na(limits[[1]])) {
    lower <- expr(pmax(!!lower, !!limits[[1]]))
  }

  if (!is.na(limits[[2]])) {
    upper <- expr(pmin(!!upper, !!limits[[2]]))
  }

  mapping <- list(min %||% lower, max %||% upper)
  names(mapping) <- switch(
    orientation,
    y = c("xmin", "xmax"),
    x = c("ymin", "ymax")
  )

  ggplot2::aes(!!!mapping, ...)
}

#' @rdname geom_acs
#' @name aes_errorbarh
#' @inheritParams ggplot2::aes
#' @inheritParams acs_perc_cols
#' @export
#' @importFrom ggplot2 aes
aes_errorbarh <- function(
  xmin = NULL,
  xmax = NULL,
  ...,
  value_col = "estimate",
  moe_col = "moe",
  perc_prefix = "perc",
  perc_sep = "_",
  perc = FALSE,
  limits = NULL
) {
  lifecycle::deprecate_warn(
    "0.2.0",
    "aes_errorbarh()",
    details = 'Use `geom_acs_errorbar(orientation = "y")`.'
  )

  .aes_errorbar(
    xmin,
    xmax,
    ...,
    orientation = "y",
    value_col = value_col,
    moe_col = moe_col,
    perc_prefix = perc_prefix,
    perc_sep = perc_sep,
    perc = perc,
    limits = limits
  )
}

#' @rdname geom_acs
#' @name aes_errorbarv
#' @inheritParams ggplot2::aes
#' @export
#' @importFrom ggplot2 aes
aes_errorbarv <- function(
  ymin = NULL,
  ymax = NULL,
  ...,
  value_col = "estimate",
  moe_col = "moe",
  perc_prefix = "perc",
  perc_sep = "_",
  perc = FALSE,
  limits = NULL
) {
  .aes_errorbar(
    ymin,
    ymax,
    ...,
    orientation = "x",
    value_col = value_col,
    moe_col = moe_col,
    perc_prefix = perc_prefix,
    perc_sep = perc_sep,
    perc = perc,
    limits = limits
  )
}

#' @rdname geom_acs
#' @name geom_acs_errorbar
#' @inheritParams ggplot2::geom_errorbar
#' @param orientation Orientation of the error bar. `"y"` (default) draws
#'   horizontal error bars (estimate on the x-axis, as in a horizontal bar
#'   chart) and `"x"` draws vertical error bars. Follows the ggplot2
#'   convention. `NA` is treated as `"y"`.
#' @export
#' @importFrom ggplot2 geom_errorbar aes
geom_acs_errorbar <- function(
  mapping = NULL,
  data = NULL,
  ...,
  na.rm = TRUE,
  orientation = "y",
  value_col = "estimate",
  moe_col = "moe",
  perc_prefix = "perc",
  perc_sep = "_",
  perc = FALSE,
  limits = NULL
) {
  orientation <- .check_orientation(orientation)

  ggplot2::geom_errorbar(
    mapping = utils::modifyList(
      mapping %||% aes(),
      .aes_errorbar(
        orientation = orientation,
        value_col = value_col,
        moe_col = moe_col,
        perc_prefix = perc_prefix,
        perc_sep = perc_sep,
        perc = perc,
        limits = limits
      )
    ),
    data = data,
    orientation = orientation,
    na.rm = na.rm,
    ...
  )
}

#' @rdname geom_acs
#' @name geom_acs_errorbarh
#' @export
geom_acs_errorbarh <- function(mapping = NULL, data = NULL, ...) {
  lifecycle::deprecate_warn(
    "0.2.0",
    "geom_acs_errorbarh()",
    "geom_acs_errorbar(orientation = 'y')"
  )

  geom_acs_errorbar(mapping = mapping, data = data, ..., orientation = "y")
}

#' @rdname geom_acs
#' @name geom_acs_errorbarv
#' @export
geom_acs_errorbarv <- function(mapping = NULL, data = NULL, ...) {
  geom_acs_errorbar(mapping = mapping, data = data, ..., orientation = "x")
}

#' Check orientation argument (`NA` is treated as `"y"`)
#' @noRd
.check_orientation <- function(orientation, call = caller_env()) {
  if (length(orientation) == 1 && is.na(orientation)) {
    return("y")
  }

  arg_match(orientation, c("x", "y"), error_call = call)
}

#' Mapping ACS column names
#'
#' @export
#' @keywords internal
aes_acs_col <- function(
  x = "estimate",
  y = "column_title",
  fill = y
) {
  mapping <- aes()

  if (is_string(x)) {
    mapping <- utils::modifyList(
      mapping,
      ggplot2::aes(x = .data[[x]])
    )
  }

  if (is_string(y)) {
    mapping <- utils::modifyList(
      mapping,
      ggplot2::aes(y = .data[[y]])
    )
  }

  if (is_string(fill)) {
    mapping <- utils::modifyList(
      mapping,
      ggplot2::aes(fill = .data[[fill]])
    )
  }

  mapping
}

#' Creating a bar chart with error bar and scale
#'
#' Create a bar chart with [ggplot2::geom_col()] and apply an errorbar (using
#' [geom_acs_errorbar]), scale (using [scale_x_acs] or [scale_y_acs]).
#'
#' @param mapping Aesthetic mapping. Recommend leaving this as `NULL`.
#' @param x Name of the value column. Defaults to `NULL`, which uses
#'   `value_col` (or the percent value column if `perc = TRUE`), the same column
#'   used for the error bars. Any other column is an error because the error
#'   bars would not match the bars: set `value_col` and `moe_col` instead. (For
#'   backward compatibility, `x = value_col` with `perc = TRUE` uses the percent
#'   value column.) Ignored if `mapping` is supplied.
#' @param y,fill String values with column names mapped to aesthetics.
#'   Optional if `mapping` is supplied.
#' @param position Position adjustment for the bars. The error bars use a
#'   matching position: `"stack"` and `"identity"` use `"identity"` (error bars
#'   are not stacked, so stack only one bar per category) and `"dodge"` (or a
#'   [ggplot2::position_dodge()] object) uses [ggplot2::position_dodge()] with
#'   the bar width. Other positions (such as `"fill"` or `"dodge2"`) are an
#'   error unless `errorbar_params` sets `position`.
#' @inheritParams geom_acs
#' @inheritParams ggplot2::geom_col
#' @inheritParams acs_perc_cols
#' @param ... Additional parameters passed to [ggplot2::geom_col()]. These
#'   override the defaults `color = NA` and `alpha = 0.85`. Use
#'   `errorbar_params` to modify the error bar.
#' @param orientation Orientation of the bar chart. `"y"` (default, and `NA`)
#'   draws horizontal bars with the estimate on the x-axis. `"x"` draws
#'   vertical bars with the estimate on the y-axis. Follows the ggplot2
#'   convention (which differs from earlier versions of this function).
#' @param errorbar If `TRUE` (default), add an error bar layer using
#'   [geom_acs_errorbar()]. If `FALSE`, no error bar is added. Any other value
#'   (e.g. a ggplot2 layer) is returned as-is in place of the default error bar.
#' @param errorbar_params Named list of parameters passed to
#'   [geom_acs_errorbar()] if `errorbar = TRUE`. Merged with the defaults
#'   `list(linewidth = 0.5, width = 0.35)` and a `position` matching the bars
#'   (see `position`) so you only need to supply the values you want to change.
#' @param scale If `TRUE` (default), apply [scale_x_acs()] or [scale_y_acs()]
#'   to the value axis. If `FALSE`, no scale is added. Any other value (e.g. a
#'   ggplot2 scale) is returned as-is.
#' @param scale_params Parameters passed to [scale_x_acs()] or [scale_y_acs()]
#'   function if `scale = TRUE`. Defaults to `list()`.
#' @param errorbar_value,scale_value `r lifecycle::badge("deprecated")` Use
#'   `errorbar` and `scale` instead.
#' @export
#' @keywords ggplot2
geom_acs_col <- function(
  mapping = NULL,
  data = NULL,
  position = "stack",
  ...,
  x = NULL,
  y = "column_title",
  fill = y,
  value_col = "estimate",
  moe_col = "moe",
  perc_prefix = "perc",
  perc_sep = "_",
  perc = TRUE,
  orientation = "y",
  limits = NULL,
  errorbar = TRUE,
  errorbar_params = NULL,
  scale = TRUE,
  scale_params = list(),
  errorbar_value = deprecated(),
  scale_value = deprecated()
) {
  if (lifecycle::is_present(errorbar_value)) {
    lifecycle::deprecate_warn(
      "0.2.0",
      "geom_acs_col(errorbar_value)",
      "geom_acs_col(errorbar)"
    )
    errorbar <- errorbar_value
  }

  if (lifecycle::is_present(scale_value)) {
    lifecycle::deprecate_warn(
      "0.2.0",
      "geom_acs_col(scale_value)",
      "geom_acs_col(scale)"
    )
    scale <- scale_value
  }

  orientation <- .check_orientation(orientation)
  vertical <- identical(orientation, "x")

  errorbar_params <- as.list(errorbar_params)

  if (is_true(errorbar)) {
    if (!has_name(errorbar_params, "position")) {
      errorbar_params[["position"]] <- .errorbar_position(
        position,
        width = list2(...)[["width"]] %||% 0.9
      )
    }

    errorbar <- exec(
      geom_acs_errorbar,
      !!!utils::modifyList(
        list(linewidth = 0.5, width = 0.35),
        errorbar_params
      ),
      perc = perc,
      value_col = value_col,
      moe_col = moe_col,
      perc_prefix = perc_prefix,
      perc_sep = perc_sep,
      orientation = orientation,
      limits = limits
    )
  } else if (is_false(errorbar)) {
    errorbar <- NULL
  }

  if (is_true(scale)) {
    scale_fn <- if (vertical) scale_y_acs else scale_x_acs

    scale <- exec(
      .fn = scale_fn,
      !!!scale_params,
      perc = perc
    )
  } else if (is_false(scale)) {
    scale <- NULL
  }

  cols <- acs_perc_cols(
    value_col = value_col,
    moe_col = moe_col,
    perc_prefix = perc_prefix,
    perc_sep = perc_sep,
    perc = perc
  )

  x <- .check_value_x(x, cols[["value_col"]], value_col, perc)

  if (is.null(mapping)) {
    if (vertical) {
      if (identical(fill, x)) {
        fill <- y
      }

      acs_mapping <- aes_acs_col(x = y, y = x, fill = fill)
    } else {
      acs_mapping <- aes_acs_col(x = x, y = y, fill = fill)
    }
  } else {
    acs_mapping <- mapping
  }

  acs_geom <- exec(
    ggplot2::geom_col,
    !!!utils::modifyList(list(color = NA, alpha = 0.85), list2(...)),
    data = data,
    position = position,
    orientation = orientation
  )

  list(
    acs_mapping,
    acs_geom,
    errorbar,
    scale
  )
}

#' Match the error bar position to the bar position
#'
#' Error bars can't be stacked or filled like bars, so only positions where the
#' error bar can line up with the bar are allowed.
#' @noRd
.errorbar_position <- function(position, width = 0.9, call = caller_env()) {
  unsupported <- function(label) {
    cli::cli_abort(
      c(
        "Can't match the error bars to bars with {.arg position} {label}.",
        "i" = "Use {.val stack}, {.val identity}, or {.val dodge}, or set
        {.code position} in {.arg errorbar_params}."
      ),
      call = call
    )
  }

  if (is_string(position)) {
    return(switch(
      position,
      identity = ,
      stack = "identity",
      dodge = ggplot2::position_dodge(width = width),
      unsupported(paste0('"', position, '"'))
    ))
  }

  if (inherits(position, "PositionDodge2") || inherits(position, "PositionFill")) {
    unsupported(paste0("<", class(position)[[1]], ">"))
  }

  if (inherits(position, "PositionDodge")) {
    return(ggplot2::ggproto(NULL, position, width = position$width %||% width))
  }

  if (inherits(position, c("PositionStack", "PositionIdentity"))) {
    return("identity")
  }

  unsupported(paste0("<", class(position)[[1]], ">"))
}

#' Check that `x` is the column used for the error bars
#' @noRd
.check_value_x <- function(
  x,
  resolved_col,
  value_col,
  perc,
  call = caller_env()
) {
  if (is.null(x) || identical(x, resolved_col)) {
    return(resolved_col)
  }

  if (perc && identical(x, value_col)) {
    return(resolved_col)
  }

  cli::cli_abort(
    c(
      "{.arg x} must be the column used for the error bars
      ({.val {resolved_col}}), not {.val {x}}.",
      "i" = "Set {.arg value_col} and {.arg moe_col} to plot other columns."
    ),
    call = call
  )
}
