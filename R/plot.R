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
#' @param data An ACS data frame with estimate and margin of error columns.
#' @param facet Name of a column to facet by (using
#'   [ggplot2::facet_wrap()]). Facet order follows the factor levels of the
#'   column. Set to `NULL` for no facets. Defaults to `"NAME"`.
#' @param ncol Number of facet columns. Defaults to 1.
#' @param table Table ID or IDs used to create a source caption with
#'   [labs_acs_survey()]. If `NULL`, no caption is added.
#' @param year,survey Year and survey used for the source caption. Ignored if
#'   `table` is `NULL`.
#' @param labs_ext_params A named list of parameters passed to
#'   [ggplot2::labs()] (or [labs_acs_survey()] if `table` is supplied). Use
#'   `caption` to add text before the source caption.
#' @param scale_params Parameters passed to [scale_x_acs()] or [scale_y_acs()].
#'   If `labs_ext_params` sets the label for the value axis (`x`, or `y` if
#'   `orientation = "x"`) and `scale_params` has no `name`, the scale name is
#'   left to [ggplot2::labs()] so the label is not overridden by the scale.
#' @param theme A ggplot2 theme added to the plot. There is no default theme.
#' @param addon A ggplot2 object (or list of objects) added to the end of the
#'   plot, e.g. a scale.
#' @inheritParams geom_acs_col
#' @inheritDotParams geom_acs_col -mapping -data -x -y -fill -perc -limits -errorbar_params -scale_params
#' @returns A ggplot object.
#' @examples
#' acs_data <- data.frame(
#'   NAME = c("Area A", "Area A", "Area B", "Area B"),
#'   column_title = rep(c("Owner", "Renter"), 2),
#'   perc_estimate = c(0.4, 0.6, 0.7, 0.3),
#'   perc_moe = c(0.05, 0.05, 0.1, 0.35)
#' )
#'
#' plot_acs_col(acs_data, x = "perc_estimate")
#' @export
#' @keywords ggplot2
plot_acs_col <- function(
  data,
  ...,
  x = "estimate",
  y = "column_title",
  fill = y,
  facet = "NAME",
  ncol = 1,
  perc = TRUE,
  limits = NULL,
  errorbar_params = NULL,
  scale_params = list(),
  table = NULL,
  year = 2022,
  survey = "acs5",
  labs_ext_params = NULL,
  theme = NULL,
  addon = NULL
) {
  # A scale name overrides labs(), so defer to labs() if it sets the value axis
  value_axis <- if (identical(list2(...)[["orientation"]], "x")) "y" else "x"

  if (
    is.null(scale_params[["name"]]) &&
      has_name(labs_ext_params, value_axis)
  ) {
    scale_params[["name"]] <- ggplot2::waiver()
  }

  acs_plot <- ggplot2::ggplot(data = data) +
    geom_acs_col(
      ...,
      x = x,
      y = y,
      fill = fill,
      perc = perc,
      limits = limits,
      errorbar_params = errorbar_params,
      scale_params = scale_params
    ) +
    ggplot2::guides(fill = "none")

  if (!is.null(facet)) {
    acs_plot <- acs_plot +
      ggplot2::facet_wrap(ggplot2::vars(.data[[facet]]), ncol = ncol)
  }

  if (!is.null(table)) {
    acs_plot <- acs_plot +
      exec(
        labs_acs_survey,
        !!!labs_ext_params,
        survey = survey,
        year = year,
        table = table
      )
  } else if (!is.null(labs_ext_params)) {
    acs_plot <- acs_plot + exec(ggplot2::labs, !!!labs_ext_params)
  }

  if (!is.null(theme)) {
    acs_plot <- acs_plot + theme
  }

  if (!is.null(addon)) {
    acs_plot <- acs_plot + addon
  }

  acs_plot
}
