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
    labs_ext_params = list(x = "Households")
  )

  built <- ggplot2::ggplot_build(plot)

  expect_equal(levels(built$layout$layout$NAME), c("B", "A"))
  expect_match(plot$labels$caption, "Table B25003")
  expect_equal(plot$labels$x, "Households")

  expect_null(
    plot_acs_col(acs_plot_data(), facet = NULL)$facet$params$facets
  )
})

test_that("plot_acs_col() lets labs_ext_params set the value axis label", {
  data <- acs_plot_data()

  built <- ggplot2::ggplot_build(
    plot_acs_col(data, labs_ext_params = list(x = "% of households"))
  )
  expect_equal(built$layout$resolve_label(built$layout$panel_scales_x[[1]], built$plot$labels)$primary, "% of households")

  built <- ggplot2::ggplot_build(plot_acs_col(data))
  expect_equal(built$layout$panel_scales_x[[1]]$name, "Est. % of total")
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

test_that("plot_acs_col() snapshots", {
  skip_if_no_visual_tests()

  vdiffr::expect_doppelganger(
    "plot_acs_col counts",
    plot_acs_col(acs_plot_data(), perc = FALSE, table = "B25003")
  )

  vdiffr::expect_doppelganger(
    "plot_acs_col percent",
    plot_acs_col(acs_plot_data(), perc = TRUE, ncol = 2)
  )
})
