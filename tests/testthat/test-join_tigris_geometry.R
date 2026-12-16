test_that("join_tigris_geometry() reports errors without the pmap() wrapper", {
  local_mocked_bindings(
    counties = function(...) {
      cli::cli_abort("Download failed.", class = "getACS_test_error")
    },
    .package = "tigris"
  )

  data <- data.frame(geography = "county", state = "MD", county = NA)

  err <- expect_error(
    join_tigris_geometry(data),
    class = "getACS_test_error"
  )
  expect_false(inherits(err, "purrr_error_indexed"))
})
