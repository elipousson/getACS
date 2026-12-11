#' Plot ACS data as a bar chart with margins of error
#'
#' `r lifecycle::badge("experimental")`
#'
#' `plot_acs_col()` creates a bar chart of ACS data (typically collapsed
#' categories with an ordered factor label column) with error bars for the
#' margin of error using [geom_acs_col()]. The plot can be faceted by
#' geography. Category order and labels come from the data: the function does
#' not recode or reorder values.
#'
#' The value axis uses `value_col` and `moe_col` (or the percent columns if
#' `perc = TRUE`) for both the bars and the error bars.
#'
#' Each panel must have one row for each category in `y`, or one row for each
#' combination of `y` and `fill`. If a panel has more than one row for a
#' category (for example, several geographies with `facet = NULL`), set `fill`
#' to the column that tells them apart and the bars and error bars are dodged.
#' Error bars can't be stacked, so `position = "stack"` (or `"identity"`) is an
#' error for these data.
#'
#' The plot gets alt text describing the chart (see [ggplot2::get_alt_text()]).
#' Set `alt` in `labs_ext_params` to replace it with a description of what the
#' data show.
#'
#' @param data An ACS data frame with estimate and margin of error columns.
#' @param position Position adjustment for the bars. If `NULL` (default), uses
#'   `"dodge"` if a panel has more than one row for a category in `y` and
#'   `"stack"` otherwise. See [geom_acs_col()] for the matching error bar
#'   position.
#' @param fill Name of a column mapped to fill. Defaults to `y`. If `fill` is
#'   `y`, the legend is hidden because the axis already labels the categories.
#' @param facet Name of a column to facet by (using
#'   [ggplot2::facet_wrap()]). Facet order follows the factor levels of the
#'   column. Set to `NULL` for no facets. Defaults to `"NAME"`.
#' @param ncol Number of facet columns. Defaults to 1.
#' @param errorbar If `TRUE` (default), add error bars for the margin of error.
#'   See [geom_acs_col()].
#' @param table Table ID or IDs used to create a source caption with
#'   [labs_acs_survey()]. If `NULL` (default), uses the unique values of the
#'   `table_id` column of `data` if present. If `FALSE` or there is no table,
#'   no source caption is added.
#' @param year Year used for the source caption. If `NULL` (default), uses the
#'   `year` column of `data`, which must have a single value. Ignored if there
#'   is no source caption.
#' @param survey Survey used for the source caption. Defaults to `"acs5"`.
#'   Ignored if there is no source caption.
#' @param labs_ext_params A named list of parameters passed to
#'   [ggplot2::labs()] (or [labs_acs_survey()] for a source caption). Use
#'   `caption` to add text before the source caption and `alt` to replace the
#'   default alt text. Use the `table`, `year`, and `survey` arguments for the
#'   source caption: `labs_ext_params` can't set them.
#' @param scale_params Parameters passed to [scale_x_acs()] or [scale_y_acs()].
#'   If `labs_ext_params` sets the label for the value axis (`x`, or `y` if
#'   `orientation = "x"`) and `scale_params` has no `name`, the scale name is
#'   left to [ggplot2::labs()] so the label is not overridden by the scale.
#' @param theme A ggplot2 theme added to the plot. There is no default theme.
#' @param addon A ggplot2 object (or list of objects) added to the end of the
#'   plot, e.g. a scale.
#' @param ... Additional named parameters passed to [geom_acs_col()] and
#'   [ggplot2::geom_col()]. Unnamed values and `mapping` are an error.
#' @inheritParams geom_acs_col
#' @returns A ggplot object.
#' @examples
#' acs_data <- data.frame(
#'   NAME = c("Area A", "Area A", "Area B", "Area B"),
#'   column_title = rep(c("Owner", "Renter"), 2),
#'   perc_estimate = c(0.4, 0.6, 0.7, 0.3),
#'   perc_moe = c(0.05, 0.05, 0.1, 0.35)
#' )
#'
#' plot_acs_col(acs_data)
#'
#' # Compare areas in one panel
#' plot_acs_col(acs_data, fill = "NAME", facet = NULL)
#' @export
#' @keywords ggplot2
plot_acs_col <- function(
  data,
  ...,
  y = "column_title",
  fill = y,
  facet = "NAME",
  ncol = 1,
  position = NULL,
  orientation = "y",
  value_col = "estimate",
  moe_col = "moe",
  perc_prefix = "perc",
  perc_sep = "_",
  perc = TRUE,
  limits = NULL,
  errorbar = TRUE,
  errorbar_params = NULL,
  scale_params = list(),
  table = NULL,
  year = NULL,
  survey = "acs5",
  labs_ext_params = NULL,
  theme = NULL,
  addon = NULL
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }

  dots <- .check_plot_dots(...)
  check_string(y)
  check_string(fill, allow_null = TRUE)
  check_string(facet, allow_null = TRUE)
  orientation <- .check_orientation(orientation)
  labs_ext_params <- .check_labs_ext_params(labs_ext_params)

  cols <- acs_perc_cols(value_col, moe_col, perc_prefix, perc_sep, perc)
  fill_col <- if (!identical(fill, y)) fill

  .check_plot_cols(
    data,
    c(y, fill_col, facet, cols[["value_col"]], if (isTRUE(errorbar)) cols[["moe_col"]])
  )

  position <- .plot_acs_col_position(data, position, y, fill_col, facet)

  # A scale name overrides labs(), so defer to labs() if it sets the value axis
  value_axis <- if (identical(orientation, "x")) "y" else "x"
  category_axis <- setdiff(c("x", "y"), value_axis)

  if (
    is.null(scale_params[["name"]]) &&
      has_name(labs_ext_params, value_axis)
  ) {
    scale_params[["name"]] <- ggplot2::waiver()
  }

  acs_plot <- ggplot2::ggplot(data = data) +
    exec(
      geom_acs_col,
      !!!dots,
      y = y,
      fill = fill,
      position = position,
      orientation = orientation,
      value_col = value_col,
      moe_col = moe_col,
      perc_prefix = perc_prefix,
      perc_sep = perc_sep,
      perc = perc,
      limits = limits,
      errorbar = errorbar,
      errorbar_params = errorbar_params,
      scale_params = scale_params
    )

  if (is.null(fill_col)) {
    acs_plot <- acs_plot + ggplot2::guides(fill = "none")
  }

  if (!is.null(facet)) {
    acs_plot <- acs_plot +
      ggplot2::facet_wrap(ggplot2::vars(.data[[facet]]), ncol = ncol)
  }

  if (!has_name(labs_ext_params, "alt")) {
    labs_ext_params[["alt"]] <- .plot_acs_col_alt(
      data,
      y = y,
      facet = facet,
      perc = perc,
      errorbar = isTRUE(errorbar),
      value_label = labs_ext_params[[value_axis]],
      category_label = labs_ext_params[[category_axis]]
    )
  }

  table <- .plot_acs_col_table(table, data)

  if (is.null(table)) {
    acs_plot <- acs_plot + exec(ggplot2::labs, !!!labs_ext_params)
  } else {
    acs_plot <- acs_plot +
      exec(
        labs_acs_survey,
        !!!labs_ext_params,
        survey = survey,
        year = .plot_acs_col_year(year, data),
        table = table
      )
  }

  if (!is.null(theme)) {
    acs_plot <- acs_plot + theme
  }

  if (!is.null(addon)) {
    acs_plot <- acs_plot + addon
  }

  acs_plot
}

#' Check that `...` only has named parameters for the geom (and no mapping)
#' @noRd
.check_plot_dots <- function(..., call = caller_env()) {
  dots <- list2(...)

  if (is_empty(dots)) {
    return(dots)
  }

  if (!is_named(dots)) {
    cli::cli_abort(
      c(
        "All arguments in {.arg ...} must be named.",
        "i" = "{.arg ...} is passed to {.fn geom_acs_col} and
        {.fn ggplot2::geom_col}."
      ),
      call = call
    )
  }

  if (has_name(dots, "mapping")) {
    cli::cli_abort(
      "{.arg ...} can't include {.arg mapping}. Use {.arg y} and {.arg fill}.",
      call = call
    )
  }

  dots
}

#' Check `labs_ext_params` doesn't set the source caption arguments
#' @noRd
.check_labs_ext_params <- function(labs_ext_params, call = caller_env()) {
  if (is.null(labs_ext_params)) {
    return(list())
  }

  if (
    !is.list(labs_ext_params) ||
      (!is_empty(labs_ext_params) && !is_named(labs_ext_params))
  ) {
    cli::cli_abort(
      "{.arg labs_ext_params} must be a named list or `NULL`.",
      call = call
    )
  }

  caption_args <- c("survey", "year", "table", "prefix", ".data", "collapse")
  clash <- intersect(names(labs_ext_params), caption_args)

  if (!is_empty(clash)) {
    cli::cli_abort(
      c(
        "{.arg labs_ext_params} can't set {.val {clash}}.",
        "i" = "Use the {.arg table}, {.arg year}, and {.arg survey} arguments
        of {.fn plot_acs_col} for the source caption."
      ),
      call = call
    )
  }

  labs_ext_params
}

#' Check that `data` has the columns used in the plot
#' @noRd
.check_plot_cols <- function(data, cols, call = caller_env()) {
  missing_cols <- setdiff(unique(cols), names(data))

  if (!is_empty(missing_cols)) {
    cli::cli_abort(
      "{.arg data} must have column{?s} {.val {missing_cols}}.",
      call = call
    )
  }

  invisible(data)
}

#' Pick the bar position from the rows in each panel
#'
#' Error bars are drawn at each estimate and can't be stacked, so more than one
#' bar per category in a panel must be dodged by a fill column.
#' @noRd
.plot_acs_col_position <- function(
  data,
  position,
  y,
  fill_col,
  facet,
  call = caller_env()
) {
  # as.data.frame() so an sf geometry column isn't kept by `[`
  data <- as.data.frame(data)
  panel_cols <- c(facet, y)

  if (anyDuplicated(data[c(panel_cols, fill_col)]) > 0) {
    cli::cli_abort(
      c(
        "{.arg data} has more than one row for some values of
        {.val {c(panel_cols, fill_col)}}, so bars would overlap.",
        "i" = "Set {.arg facet} or {.arg fill} to the column that tells these
        rows apart (such as {.val NAME} or {.val year})."
      ),
      call = call
    )
  }

  needs_dodge <- anyDuplicated(data[panel_cols]) > 0

  if (is.null(position)) {
    return(if (needs_dodge) "dodge" else "stack")
  }

  is_dodge <- identical(position, "dodge") ||
    (inherits(position, "PositionDodge") && !inherits(position, "PositionDodge2"))

  if (needs_dodge && !is_dodge) {
    cli::cli_abort(
      c(
        "{.arg position} must be {.val dodge} when a panel has more than one
        bar for a value of {.arg y}.",
        "i" = "Error bars can't be stacked, so stacked or overlapping bars
        would not line up with their error bars."
      ),
      call = call
    )
  }

  position
}

#' Get the source caption table IDs
#' @noRd
.plot_acs_col_table <- function(table, data) {
  if (isFALSE(table)) {
    return(NULL)
  }

  table <- table %||% data[["table_id"]]
  table <- unique(table[!is.na(table)])

  if (is_empty(table)) {
    return(NULL)
  }

  table
}

#' Get the source caption year from `year` or the data
#' @noRd
.plot_acs_col_year <- function(year, data, call = caller_env()) {
  if (!is.null(year)) {
    return(year)
  }

  data_year <- unique(data[["year"]])
  data_year <- data_year[!is.na(data_year)]

  if (length(data_year) == 1) {
    return(data_year)
  }

  if (is_empty(data_year)) {
    problem <- "{.arg data} has no {.field year} column."
  } else {
    problem <- "{.arg data} has more than one {.field year}."
  }

  cli::cli_abort(
    c(
      "Can't find the year for the source caption.",
      "x" = problem,
      "i" = "Supply {.arg year} or set {.code table = FALSE} for no caption."
    ),
    call = call
  )
}

#' Describe a plot_acs_col() chart for alt text
#' @noRd
.plot_acs_col_alt <- function(
  data,
  y,
  facet = NULL,
  perc = TRUE,
  errorbar = TRUE,
  value_label = NULL,
  category_label = NULL
) {
  if (!is_string(value_label)) {
    value_label <- if (perc) "percent estimates" else "estimates"
  }

  if (!is_string(category_label)) {
    category_label <- y
  }

  n_categories <- vctrs::vec_unique_count(data[[y]])

  alt <- paste0(
    "Bar chart of ACS ", value_label, " for ", n_categories,
    " categories of ", category_label
  )

  if (!is.null(facet)) {
    alt <- paste0(
      alt, ", in a separate panel for each ", facet,
      " (", vctrs::vec_unique_count(data[[facet]]), " panels)"
    )
  }

  if (errorbar) {
    alt <- paste0(alt, ", with error bars showing the 90 percent margin of error")
  }

  paste0(alt, ".")
}
