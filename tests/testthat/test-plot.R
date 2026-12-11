acs_plot_data <- function() {
  data.frame(
    NAME = factor(c("B", "B", "A", "A"), levels = c("B", "A")),
    column_title = rep(c("Owner", "Renter"), 2),
    estimate = c(10, 50, 70, 30),
    moe = c(25, 5, 10, NA),
    perc_estimate = c(0.1, 0.5, 0.7, 0.3),
    perc_moe = c(0.25, 0.05, 0.1, NA)
  )
}

skip_if_no_visual_tests <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("vdiffr")
  testthat::skip_if_not(
    identical(Sys.getenv("GETACS_VISUAL_TESTS"), "true"),
    "Set GETACS_VISUAL_TESTS=true to run vdiffr snapshot tests."
  )
}

error_data <- function(plot, layer = 2) {
  ggplot2::layer_data(plot, layer)
}

test_that("error bars are floored at 0 and keep NA rows without a bar", {
  plot <- plot_acs_col(acs_plot_data(), perc = FALSE)
  data <- error_data(plot)

  # estimate 10, moe 25
  expect_equal(c(data$xmin[1], data$xmax[1]), c(0, 35))
  expect_equal(c(data$xmin[2], data$xmax[2]), c(45, 55))
  expect_true(is.na(data$xmin[4]) && is.na(data$xmax[4]))
})

test_that("percent error bars are limited to 0 and 1 by default", {
  data <- acs_plot_data()
  data$perc_moe[2] <- 0.7

  plot <- plot_acs_col(data, perc = TRUE)
  layer <- error_data(plot)

  expect_equal(c(layer$xmin[1], layer$xmax[1]), c(0, 0.35))
  expect_equal(c(layer$xmin[2], layer$xmax[2]), c(0, 1))
})

test_that("limits can be changed or disabled", {
  data <- acs_plot_data()

  layer <- error_data(plot_acs_col(data, perc = FALSE, limits = c(NA, NA)))
  expect_equal(layer$xmin[1], -15)

  layer <- error_data(plot_acs_col(data, perc = FALSE, limits = c(NA, 40)))
  expect_equal(layer$xmax[1], 35)
  expect_equal(layer$xmax[3], 40)

  expect_error(
    plot_acs_col(data, perc = FALSE, limits = 0),
    "limits"
  )
})

test_that("vertical error bars use the same limits", {
  plot <- ggplot2::ggplot(acs_plot_data()) +
    geom_acs_col(x = "estimate", perc = FALSE, orientation = "x")
  data <- error_data(plot)

  expect_equal(c(data$ymin[1], data$ymax[1]), c(0, 35))
})

test_that("plot_acs_col() facets in factor order and adds a caption", {
  plot <- plot_acs_col(
    acs_plot_data(),
    table = "B25003",
    year = 2022,
    labs_ext_params = list(x = "Households")
  )

  built <- ggplot2::ggplot_build(plot)

  expect_equal(levels(built$layout$layout$NAME), c("B", "A"))
  expect_match(plot$labels$caption, "Table B25003")
  expect_equal(plot$labels$x, "Households")

  one_area <- acs_plot_data()[acs_plot_data()$NAME == "A", ]
  expect_null(plot_acs_col(one_area, facet = NULL)$facet$params$facets)
})

test_that("plot_acs_col() lets labs_ext_params set the value axis label", {
  data <- acs_plot_data()

  plot <- plot_acs_col(data, labs_ext_params = list(x = "% of households"))
  expect_equal(ggplot2::get_labs(plot)$x, "% of households")

  expect_equal(ggplot2::get_labs(plot_acs_col(data))$x, "Est. % of total")

  # orientation is a formal argument, so the value axis is y for "x"
  plot <- plot_acs_col(
    data,
    orientation = "x",
    labs_ext_params = list(y = "% of households")
  )
  expect_equal(ggplot2::get_labs(plot)$y, "% of households")
})

test_that("geom_acs_col() merges default parameters", {
  layers <- geom_acs_col(
    alpha = 1,
    errorbar_params = list(linewidth = 1),
    perc = FALSE
  )
  col <- layers[[2]]
  errorbar <- layers[[3]]

  expect_equal(col$aes_params$alpha, 1)
  expect_true(is.na(col$aes_params$colour %||% col$aes_params$color))
  expect_equal(errorbar$aes_params$linewidth, 1)
  expect_equal(errorbar$geom_params$width %||% errorbar$aes_params$width, 0.35)
})

test_that("deprecated functions and arguments warn", {
  lifecycle::expect_deprecated(geom_acs_errorbarh())
  lifecycle::expect_deprecated(aes_errorbarh())
  lifecycle::expect_deprecated(geom_acs_col(errorbar_value = FALSE))
  lifecycle::expect_deprecated(geom_acs_col(scale_value = FALSE))
})

test_that("plot_acs_col() dodges error bars with bars for unfaceted areas", {
  plot <- plot_acs_col(acs_plot_data(), fill = "NAME", facet = NULL)
  bars <- ggplot2::layer_data(plot, 1)
  errorbars <- error_data(plot)

  # Each error bar is centered on its bar and spans its own estimate
  expect_equal(
    (errorbars$ymin + errorbars$ymax) / 2,
    (bars$ymin + bars$ymax) / 2
  )
  expect_equal(bars$xmin, rep(0, 4))
  expect_equal(errorbars$xmin[[1]], 0)
  expect_equal(errorbars$xmax[[1]], 0.35)
})

test_that("plot_acs_col() errors instead of stacking error bars", {
  data <- acs_plot_data()

  # fill = y can't tell the areas apart
  expect_error(plot_acs_col(data, facet = NULL), "more than one row")
  expect_error(
    plot_acs_col(data, fill = "NAME", facet = NULL, position = "stack"),
    "dodge"
  )
  expect_error(
    plot_acs_col(data, fill = "NAME", facet = NULL, position = "identity"),
    "dodge"
  )
})

test_that("a user-supplied dodge position also dodges the error bars", {
  data <- acs_plot_data()

  for (position in list("dodge", ggplot2::position_dodge(width = 0.7))) {
    plot <- plot_acs_col(data, fill = "NAME", facet = NULL, position = position)
    bars <- ggplot2::layer_data(plot, 1)
    errorbars <- error_data(plot)

    expect_equal(
      (errorbars$ymin + errorbars$ymax) / 2,
      (bars$ymin + bars$ymax) / 2
    )
  }

  # The dodge width follows a custom bar width
  plot <- plot_acs_col(
    data,
    fill = "NAME",
    facet = NULL,
    position = "dodge",
    width = 0.5
  )
  expect_equal(
    (error_data(plot)$ymin + error_data(plot)$ymax) / 2,
    (ggplot2::layer_data(plot, 1)$ymin + ggplot2::layer_data(plot, 1)$ymax) / 2
  )
})

test_that("geom_acs_col() matches or rejects the bar position for error bars", {
  layers <- geom_acs_col(position = "dodge", perc = FALSE)
  expect_s3_class(layers[[3]]$position, "PositionDodge")

  layers <- geom_acs_col(perc = FALSE)
  expect_s3_class(layers[[3]]$position, "PositionIdentity")

  expect_error(geom_acs_col(position = "fill"), "position")
  expect_error(geom_acs_col(position = ggplot2::position_dodge2()), "position")

  # errorbar_params can still set the position
  layers <- geom_acs_col(
    position = "fill",
    errorbar_params = list(position = "identity")
  )
  expect_s3_class(layers[[3]]$position, "PositionIdentity")
})

test_that("x must match the column used for the error bars", {
  data <- acs_plot_data()
  data$pop <- data$estimate * 2

  expect_error(
    plot_acs_col(data, x = "pop", perc = FALSE),
    "value_col"
  )
  expect_error(geom_acs_col(x = "pop", perc = FALSE), "value_col")

  # value_col moves bars and error bars together
  data$pop_moe <- data$moe * 2
  plot <- plot_acs_col(
    data,
    value_col = "pop",
    moe_col = "pop_moe",
    perc = FALSE,
    limits = c(NA, NA)
  )
  expect_equal(ggplot2::layer_data(plot, 1)$xmax, data$pop)
  expect_equal(error_data(plot)$xmin, data$pop - data$pop_moe)

  # Backward compatible: x = value_col with perc = TRUE uses the percent column
  one_area <- data[data$NAME == "A", ]
  plot <- ggplot2::ggplot(one_area) + geom_acs_col(x = "estimate")
  expect_equal(ggplot2::layer_data(plot, 1)$xmax, one_area$perc_estimate)
})

test_that("plot_acs_col() keeps the fill legend unless fill is y", {
  data <- acs_plot_data()

  expect_equal(plot_acs_col(data)$guides$guides$fill, "none")
  expect_null(
    plot_acs_col(data, fill = "NAME", facet = NULL)$guides$guides$fill
  )
})

test_that("plot_acs_col() checks its inputs when called", {
  data <- acs_plot_data()

  expect_error(plot_acs_col(list(a = 1)), "data frame")
  expect_error(plot_acs_col(data[, -1]), "NAME")
  expect_error(plot_acs_col(data, facet = c("NAME", "column_title")), "facet")
  expect_error(plot_acs_col(data, y = "label"), "label")
  expect_error(plot_acs_col(data, perc = FALSE, moe_col = "error"), "error")

  # No margin of error column is needed without error bars
  data_no_moe <- data[setdiff(names(data), "perc_moe")]
  expect_s3_class(plot_acs_col(data_no_moe, errorbar = FALSE), "ggplot")
})

test_that("plot_acs_col() requires named dots without mapping", {
  data <- acs_plot_data()

  expect_error(plot_acs_col(data, "dodge"), "named")
  expect_error(plot_acs_col(data, mapping = ggplot2::aes()), "mapping")
})

test_that("labs_ext_params can't set the source caption arguments", {
  data <- acs_plot_data()

  expect_error(
    plot_acs_col(data, table = "B25003", labs_ext_params = list(year = 2021)),
    "year"
  )
  expect_error(plot_acs_col(data, labs_ext_params = list(table = "B1")), "table")
  expect_error(plot_acs_col(data, labs_ext_params = "Title"), "named list")
  expect_s3_class(plot_acs_col(data, labs_ext_params = list()), "ggplot")
})

test_that("plot_acs_col() takes the source caption from the data", {
  data <- acs_plot_data()
  data$table_id <- "B25003"
  data$year <- 2021

  plot <- plot_acs_col(data)
  expect_match(plot$labels$caption, "2017-2021")
  expect_match(plot$labels$caption, "Table B25003")

  expect_null(plot_acs_col(data, table = FALSE)$labels$caption)
  expect_match(plot_acs_col(data, year = 2022)$labels$caption, "2018-2022")

  # A year must come from somewhere
  data$year <- NULL
  expect_error(plot_acs_col(data), "year")
  data$year <- c(2021, 2021, 2022, 2022)
  expect_error(plot_acs_col(data), "more than one")

  # No table, no caption
  expect_null(plot_acs_col(acs_plot_data())$labels$caption)
})

test_that("plot_acs_col() adds alt text unless labs_ext_params sets it", {
  data <- acs_plot_data()

  alt <- ggplot2::get_alt_text(plot_acs_col(data))
  expect_match(alt, "percent estimates for 2 categories of column_title")
  expect_match(alt, "separate panel for each NAME \\(2 panels\\)")
  expect_match(alt, "margin of error")

  alt <- ggplot2::get_alt_text(
    plot_acs_col(
      data,
      perc = FALSE,
      errorbar = FALSE,
      facet = NULL,
      fill = "NAME",
      labs_ext_params = list(y = "Tenure")
    )
  )
  expect_match(alt, "estimates for 2 categories of Tenure")
  expect_no_match(alt, "margin of error|panel")

  alt <- ggplot2::get_alt_text(
    plot_acs_col(data, labs_ext_params = list(alt = "Most households rent."))
  )
  expect_equal(alt, "Most households rent.")
})

test_that("plot_acs_col() snapshots", {
  skip_if_no_visual_tests()

  vdiffr::expect_doppelganger(
    "plot_acs_col counts",
    plot_acs_col(
      acs_plot_data(),
      perc = FALSE,
      table = "B25003",
      year = 2022
    )
  )

  vdiffr::expect_doppelganger(
    "plot_acs_col percent",
    plot_acs_col(acs_plot_data(), perc = TRUE, ncol = 2)
  )
})
